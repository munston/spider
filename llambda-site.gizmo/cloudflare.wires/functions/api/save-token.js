// Per-user save encryption account tokens for llambda-site.
// The site issues and binds an account claim from a Firebase ID token.
// The KEK and wrapped DEK live on the local/server gremlins side; the site
// never returns a master key or a plaintext DEK to the browser.

const TOKEN_TYPE = "llambda-save-account-v1";

// LLAMBDA-DESIGN:SITE-AUTH-ORIGIN

export async function onRequestGet(context) {
  return statusResponse(context);
}

export async function onRequestPost(context) {
  const auth = context.request.headers.get("Authorization") || "";
  if (!auth.startsWith("Bearer ")) {
    return json({ ok: false, error: "auth-required" }, 401);
  }

  const verification = await verifyFirebaseToken(auth.slice("Bearer ".length).trim(), context.env);
  if (!verification.ok) {
    return json({ ok: false, error: verification.error }, 401);
  }
  const claims = verification.claims;

  let payload = {};
  try {
    payload = await context.request.json();
  } catch (_) {
    payload = {};
  }

  const action = present(payload.action) ? payload.action.trim() : "status";
  if (action === "status") {
    return accountStatus(claims, context.env);
  }
  if (action === "issue") {
    return issueAccountToken(claims, context.env);
  }
  return json({ ok: false, error: "unknown-action", allowed: ["status", "issue"] }, 400);
}

async function statusResponse(context) {
  const auth = context.request.headers.get("Authorization") || "";
  if (!auth.startsWith("Bearer ")) {
    return json(
      {
        ok: true,
        endpoint: "save-token",
        methods: ["GET", "POST"],
        auth: "Bearer Firebase ID token",
        actions: ["status", "issue"],
        note: "Site issues account tokens; DEK wrap/unwrap uses LLAMBDA_SAVE_KEK on the local connector / gremlins process."
      },
      200
    );
  }
  const verification = await verifyFirebaseToken(auth.slice("Bearer ".length).trim(), context.env);
  if (!verification.ok) {
    return json({ ok: false, error: verification.error }, 401);
  }
  return accountStatus(verification.claims, context.env);
}

async function accountStatus(claims, env) {
  const accountId = accountIdFor(claims);
  const record = await loadRecord(env, accountId);
  return json({
    ok: true,
    action: "status",
    accountId,
    uid: claims.uid,
    email: claims.email || null,
    issued: Boolean(record),
    record: record || null,
    kekConfiguredOnSite: Boolean(env && env.LLAMBDA_SAVE_KEK),
    localProvision:
      "POST http://127.0.0.1:48731/save-token/provision with Authorization Bearer and body { accountId }"
  });
}

async function issueAccountToken(claims, env) {
  const accountId = accountIdFor(claims);
  const issuedAt = new Date().toISOString();
  const record = {
    type: TOKEN_TYPE,
    accountId,
    uid: claims.uid,
    email: claims.email || null,
    issuedAt,
    status: "issued",
    keystoreHint: "llambda-save-keystore/" + accountId + ".dek",
    note: "Call local connector provision to wrap DEK under server KEK; site does not hold plaintext DEK."
  };
  await storeRecord(env, accountId, record);
  return json({
    ok: true,
    action: "issue",
    token: record,
    next: {
      connector: "http://127.0.0.1:48731/save-token/provision",
      method: "POST",
      body: { accountId, uid: claims.uid }
    }
  });
}

export function accountIdFor(claims) {
  // Stable account key for gremlins keystore sanitizeAccount (alphanumeric + @._+-).
  const email = claims.email ? String(claims.email).trim() : "";
  if (email && /^[A-Za-z0-9@._+-]+$/.test(email)) {
    return email;
  }
  return "uid-" + String(claims.uid).replace(/[^A-Za-z0-9._+-]/g, "");
}


// Verify a Firebase ID token properly: signature, issuer, audience, expiry.
//
// decodeFirebaseClaims only reads the payload. On its own that is forgeable --
// anyone can post a hand-written JSON payload with any uid and be treated as
// that account, which is not an authentication check at all. This verifies the
// RS256 signature against Google's published signing certificates using
// WebCrypto, which is available in the Workers runtime, and then checks the
// claims that bind the token to this project and to now.
//
// FIREBASE_PROJECT_ID must be configured. Without it there is no audience to
// check against, so verification fails closed rather than accepting anything.
const GOOGLE_KEYS_URL =
  "https://www.googleapis.com/robot/v1/metadata/x509/securetoken@system.gserviceaccount.com";

export async function verifyFirebaseToken(token, env) {
  const projectId = env && env.FIREBASE_PROJECT_ID ? String(env.FIREBASE_PROJECT_ID) : "";
  if (!projectId) {
    return { ok: false, error: "firebase-project-not-configured" };
  }

  const parts = String(token || "").split(".");
  if (parts.length !== 3) {
    return { ok: false, error: "malformed-token" };
  }

  let header = null;
  let claims = null;
  try {
    header = JSON.parse(base64UrlToString(parts[0]));
    claims = JSON.parse(base64UrlToString(parts[1]));
  } catch (_) {
    return { ok: false, error: "malformed-token" };
  }

  if (!header || header.alg !== "RS256" || !header.kid) {
    return { ok: false, error: "unexpected-token-algorithm" };
  }

  const certificates = await fetchSigningCertificates();
  const certificate = certificates ? certificates[header.kid] : null;
  if (!certificate) {
    return { ok: false, error: "unknown-signing-key" };
  }

  const verified = await verifySignature(certificate, parts, header.kid);
  if (!verified) {
    return { ok: false, error: "signature-invalid" };
  }

  const now = Math.floor(Date.now() / 1000);
  if (!claims.exp || Number(claims.exp) <= now) {
    return { ok: false, error: "token-expired" };
  }
  if (claims.iat && Number(claims.iat) > now + 300) {
    return { ok: false, error: "token-issued-in-future" };
  }
  if (claims.aud !== projectId) {
    return { ok: false, error: "audience-mismatch" };
  }
  if (claims.iss !== "https://securetoken.google.com/" + projectId) {
    return { ok: false, error: "issuer-mismatch" };
  }

  const uid = claims.user_id || claims.sub || null;
  if (!uid) {
    return { ok: false, error: "no-subject" };
  }

  return {
    ok: true,
    claims: { uid: String(uid), email: claims.email || null, exp: claims.exp || null }
  };
}

let cachedCertificates = null;
let cachedCertificatesAt = 0;

async function fetchSigningCertificates() {
  const now = Date.now();
  if (cachedCertificates && now - cachedCertificatesAt < 3600 * 1000) {
    return cachedCertificates;
  }
  try {
    const response = await fetch(GOOGLE_KEYS_URL);
    if (!response.ok) {
      return cachedCertificates;
    }
    cachedCertificates = await response.json();
    cachedCertificatesAt = now;
    return cachedCertificates;
  } catch (_) {
    return cachedCertificates;
  }
}

// The published certificates are PEM X.509. WebCrypto imports SPKI, so the
// public key is taken from the certificate body.
async function verifySignature(certificatePem, parts, _kid) {
  try {
    const der = pemToBytes(certificatePem);
    const key = await crypto.subtle.importKey(
      "spki",
      spkiFromCertificate(der),
      { name: "RSASSA-PKCS1-v1_5", hash: "SHA-256" },
      false,
      ["verify"]
    );
    const signature = base64UrlToBytes(parts[2]);
    const signed = new TextEncoder().encode(parts[0] + "." + parts[1]);
    return await crypto.subtle.verify("RSASSA-PKCS1-v1_5", key, signature, signed);
  } catch (_) {
    return false;
  }
}

function pemToBytes(pem) {
  const body = String(pem)
    .replace(/-----BEGIN CERTIFICATE-----/, "")
    .replace(/-----END CERTIFICATE-----/, "")
    .replace(/\s+/g, "");
  const binary = atob(body);
  const bytes = new Uint8Array(binary.length);
  for (let i = 0; i < binary.length; i += 1) {
    bytes[i] = binary.charCodeAt(i);
  }
  return bytes;
}

function spkiFromCertificate(der) {
  const certificate = derElement(der, 0);
  const tbs = derElement(der, certificate.contentStart);
  if (certificate.tag !== 0x30 || tbs.tag !== 0x30) throw new Error("invalid certificate sequence");
  let offset = tbs.contentStart;
  let field = derElement(der, offset);
  if (field.tag === 0xa0) offset = field.end;
  for (let index = 0; index < 5; index += 1) {
    field = derElement(der, offset);
    offset = field.end;
  }
  const spki = derElement(der, offset);
  if (spki.tag !== 0x30) throw new Error("certificate has no subject public key info");
  return der.slice(spki.start, spki.end);
}

function derElement(bytes, start) {
  if (start < 0 || start + 2 > bytes.length) throw new Error("truncated der element");
  const tag = bytes[start];
  const firstLength = bytes[start + 1];
  let length = firstLength;
  let contentStart = start + 2;
  if ((firstLength & 0x80) !== 0) {
    const count = firstLength & 0x7f;
    if (count === 0 || count > 4 || contentStart + count > bytes.length) throw new Error("invalid der length");
    length = 0;
    for (let index = 0; index < count; index += 1) length = length * 256 + bytes[contentStart + index];
    contentStart += count;
  }
  const end = contentStart + length;
  if (end > bytes.length) throw new Error("der element exceeds certificate");
  return { tag, start, contentStart, end };
}

function base64UrlToBytes(value) {
  const padded = String(value).replace(/-/g, "+").replace(/_/g, "/");
  const binary = atob(padded + "===".slice((padded.length + 3) % 4));
  const bytes = new Uint8Array(binary.length);
  for (let i = 0; i < binary.length; i += 1) {
    bytes[i] = binary.charCodeAt(i);
  }
  return bytes;
}

function decodeFirebaseClaims(token) {
  const parts = token.split(".");
  if (parts.length < 2) {
    return null;
  }
  try {
    const jsonText = base64UrlToString(parts[1]);
    const data = JSON.parse(jsonText);
    const uid = data.user_id || data.sub || null;
    if (!uid) {
      return null;
    }
    return {
      uid: String(uid),
      email: data.email || null,
      exp: data.exp || null
    };
  } catch (_) {
    return null;
  }
}

function base64UrlToString(value) {
  const padded = value.replace(/-/g, "+").replace(/_/g, "/");
  const pad = padded.length % 4 === 0 ? "" : "=".repeat(4 - (padded.length % 4));
  const binary = atob(padded + pad);
  let out = "";
  for (let i = 0; i < binary.length; i += 1) {
    out += String.fromCharCode(binary.charCodeAt(i));
  }
  // Firebase claims are UTF-8 JSON; simple ASCII path is enough for uid/email.
  return out;
}

async function loadRecord(env, accountId) {
  if (env && env.SAVE_TOKEN_KV) {
    const raw = await env.SAVE_TOKEN_KV.get("save-token:" + accountId);
    if (!raw) {
      return null;
    }
    try {
      return JSON.parse(raw);
    } catch (_) {
      return null;
    }
  }
  return null;
}

async function storeRecord(env, accountId, record) {
  if (env && env.SAVE_TOKEN_KV) {
    await env.SAVE_TOKEN_KV.put("save-token:" + accountId, JSON.stringify(record));
  }
  // Without KV the issue response still returns the claim for local connector use.
}

function present(value) {
  return typeof value === "string" && value.trim().length > 0;
}

function json(value, status = 200) {
  return new Response(JSON.stringify(value, null, 2), {
    status,
    headers: {
      "Content-Type": "application/json; charset=utf-8",
      "Cache-Control": "no-store"
    }
  });
}
