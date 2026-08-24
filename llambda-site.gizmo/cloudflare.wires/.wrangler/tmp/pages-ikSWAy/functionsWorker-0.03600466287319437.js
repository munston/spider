var __defProp = Object.defineProperty;
var __name = (target, value) => __defProp(target, "name", { value, configurable: true });

// api/car-test.js
async function onRequestPost(context) {
  const auth = context.request.headers.get("Authorization") || "";
  if (!auth.startsWith("Bearer ")) {
    return json({ ok: false, error: "auth-required" }, 401);
  }
  let payload;
  try {
    payload = await context.request.json();
  } catch (_) {
    return json({ ok: false, error: "invalid-json" }, 400);
  }
  const required = ["name", "mode", "datatype", "stateful", "parametric", "parameters"];
  const missing = required.filter((key) => !present(payload[key]));
  if (missing.length) {
    return json({ ok: false, error: "missing-fields", missing }, 400);
  }
  const acceptedModes = ["bore-analyze", "matrix-test"];
  if (!acceptedModes.includes(payload.mode)) {
    return json({ ok: false, error: "invalid-mode", acceptedModes }, 400);
  }
  const acceptedMatrixSizes = ["smoke", "standard", "wide"];
  const matrixSize = present(payload.matrixSize) ? payload.matrixSize : "smoke";
  if (payload.mode === "matrix-test" && !acceptedMatrixSizes.includes(matrixSize)) {
    return json({ ok: false, error: "invalid-matrix-size", acceptedMatrixSizes }, 400);
  }
  const blocks = {
    datatypeBytes: payload.datatype.length,
    statefulBytes: payload.stateful.length,
    parametricBytes: payload.parametric.length,
    parametersBytes: payload.parameters.length
  };
  const totalBytes = blocks.datatypeBytes + blocks.statefulBytes + blocks.parametricBytes + blocks.parametersBytes;
  const compute = estimateCompute(payload.mode, matrixSize, totalBytes);
  const requestedResult = payload.mode === "bore-analyze" ? { type: "bore-analyze", expectedArtifact: "starship-bore-analyze.txt" } : { type: "matrix-test", matrixSize, expectedArtifact: "matrix-test-summary.json" };
  return json({
    ok: true,
    status: "compiler-host-not-attached",
    mode: payload.mode,
    name: payload.name,
    blocks,
    requestedResult,
    compute,
    next: "attach-stage4-runner"
  });
}
__name(onRequestPost, "onRequestPost");
async function onRequestGet() {
  return json({
    ok: true,
    endpoint: "car-test",
    methods: ["POST"],
    acceptedModes: ["bore-analyze", "matrix-test"],
    acceptedMatrixSizes: ["smoke", "standard", "wide"]
  });
}
__name(onRequestGet, "onRequestGet");
function present(value) {
  return typeof value === "string" && value.trim().length > 0;
}
__name(present, "present");
function json(value, status = 200) {
  return new Response(JSON.stringify(value, null, 2), {
    status,
    headers: {
      "Content-Type": "application/json; charset=utf-8",
      "Cache-Control": "no-store"
    }
  });
}
__name(json, "json");
function estimateCompute(mode, matrixSize, totalBytes) {
  const compileUnits = Math.max(1, Math.ceil(totalBytes / 4096));
  const runUnits = mode === "bore-analyze" ? 25 : matrixRunUnits(matrixSize);
  return {
    unit: "llambda-compute-unit",
    compileUnits,
    runUnits,
    totalUnits: compileUnits + runUnits,
    billable: false,
    basis: mode === "bore-analyze" ? "one generated car compile plus one bore analysis run" : "one generated car compile plus matrix scenario sweep"
  };
}
__name(estimateCompute, "estimateCompute");
function matrixRunUnits(matrixSize) {
  switch (matrixSize) {
    case "wide":
      return 250;
    case "standard":
      return 100;
    case "smoke":
    default:
      return 40;
  }
}
__name(matrixRunUnits, "matrixRunUnits");

// api/chat.js
var COMMAND_SURFACE = [
  { name: "submit-job", shape: "submit-job <goal>", description: "Queue a llambda-agent job." },
  { name: "swarm", shape: "swarm <goal>", description: "Fan work out through the agent lane surface." },
  { name: "status", shape: "status", description: "Inspect the current conversation or queued job state." },
  { name: "quit", shape: "quit", description: "Close an interactive Batman REPL session." }
];
async function onRequestPost2(context) {
  const auth = context.request.headers.get("Authorization") || "";
  if (!auth.startsWith("Bearer ")) {
    return json2({ ok: false, error: "auth-required" }, 401);
  }
  let payload;
  try {
    payload = await context.request.json();
  } catch (_) {
    return json2({ ok: false, error: "invalid-json" }, 400);
  }
  if (!present2(payload.message)) {
    return json2({ ok: false, error: "missing-message" }, 400);
  }
  const adapter = present2(payload.adapter) ? payload.adapter.trim() : "batman-repl";
  const agent = present2(payload.agent) ? payload.agent.trim() : "llambda-agent";
  const transcript = Array.isArray(payload.transcript) ? payload.transcript.slice(-24) : [];
  const command = detectCommand(payload.message);
  return json2({
    ok: true,
    status: "windows-msix-local-connector-required",
    agent,
    adapter,
    command,
    commandSurface: COMMAND_SURFACE,
    transcriptMessages: transcript.length,
    reply: pendingReply(agent, adapter, command)
  });
}
__name(onRequestPost2, "onRequestPost");
async function onRequestGet2() {
  return json2({
    ok: true,
    endpoint: "chat",
    methods: ["POST"],
    auth: "Bearer Firebase ID token",
    agent: "llambda-agent",
    adapter: "batman-repl",
    commandSurface: COMMAND_SURFACE
  });
}
__name(onRequestGet2, "onRequestGet");
function detectCommand(message) {
  const trimmed = message.trim();
  const head = trimmed.split(/\s+/, 1)[0] || "";
  const matched = COMMAND_SURFACE.find((command) => command.name === head);
  return matched || { name: "prompt", shape: "<free-form prompt>", description: "Send a conversational prompt to llambda-agent." };
}
__name(detectCommand, "detectCommand");
function pendingReply(agent, adapter, command) {
  return [
    agent + " is reachable through the web pane contract, but Atlas is not run by the hosted site.",
    "Adapter: " + adapter,
    "Matched surface: " + command.shape,
    "Execution model: install the signed Windows MSIX local connector and configure your own Nemotron API key locally.",
    "Next backend step: route this browser session to the user's local connector."
  ].join("\n");
}
__name(pendingReply, "pendingReply");
function present2(value) {
  return typeof value === "string" && value.trim().length > 0;
}
__name(present2, "present");
function json2(value, status = 200) {
  return new Response(JSON.stringify(value, null, 2), {
    status,
    headers: {
      "Content-Type": "application/json; charset=utf-8",
      "Cache-Control": "no-store"
    }
  });
}
__name(json2, "json");

// api/save-token.js
var TOKEN_TYPE = "llambda-save-account-v1";
async function onRequestGet3(context) {
  return statusResponse(context);
}
__name(onRequestGet3, "onRequestGet");
async function onRequestPost3(context) {
  const auth = context.request.headers.get("Authorization") || "";
  if (!auth.startsWith("Bearer ")) {
    return json3({ ok: false, error: "auth-required" }, 401);
  }
  const verification = await verifyFirebaseToken(auth.slice("Bearer ".length).trim(), context.env);
  if (!verification.ok) {
    return json3({ ok: false, error: verification.error }, 401);
  }
  const claims = verification.claims;
  let payload = {};
  try {
    payload = await context.request.json();
  } catch (_) {
    payload = {};
  }
  const action = present3(payload.action) ? payload.action.trim() : "status";
  if (action === "status") {
    return accountStatus(claims, context.env);
  }
  if (action === "issue") {
    return issueAccountToken(claims, context.env);
  }
  return json3({ ok: false, error: "unknown-action", allowed: ["status", "issue"] }, 400);
}
__name(onRequestPost3, "onRequestPost");
async function statusResponse(context) {
  const auth = context.request.headers.get("Authorization") || "";
  if (!auth.startsWith("Bearer ")) {
    return json3(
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
    return json3({ ok: false, error: verification.error }, 401);
  }
  return accountStatus(verification.claims, context.env);
}
__name(statusResponse, "statusResponse");
async function accountStatus(claims, env) {
  const accountId = accountIdFor(claims);
  const record = await loadRecord(env, accountId);
  return json3({
    ok: true,
    action: "status",
    accountId,
    uid: claims.uid,
    email: claims.email || null,
    issued: Boolean(record),
    record: record || null,
    kekConfiguredOnSite: Boolean(env && env.LLAMBDA_SAVE_KEK),
    localProvision: "POST http://127.0.0.1:48731/save-token/provision with Authorization Bearer and body { accountId }"
  });
}
__name(accountStatus, "accountStatus");
async function issueAccountToken(claims, env) {
  const accountId = accountIdFor(claims);
  const issuedAt = (/* @__PURE__ */ new Date()).toISOString();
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
  return json3({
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
__name(issueAccountToken, "issueAccountToken");
function accountIdFor(claims) {
  const email = claims.email ? String(claims.email).trim() : "";
  if (email && /^[A-Za-z0-9@._+-]+$/.test(email)) {
    return email;
  }
  return "uid-" + String(claims.uid).replace(/[^A-Za-z0-9._+-]/g, "");
}
__name(accountIdFor, "accountIdFor");
var GOOGLE_KEYS_URL = "https://www.googleapis.com/robot/v1/metadata/x509/securetoken@system.gserviceaccount.com";
async function verifyFirebaseToken(token, env) {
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
  const now = Math.floor(Date.now() / 1e3);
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
__name(verifyFirebaseToken, "verifyFirebaseToken");
var cachedCertificates = null;
var cachedCertificatesAt = 0;
async function fetchSigningCertificates() {
  const now = Date.now();
  if (cachedCertificates && now - cachedCertificatesAt < 3600 * 1e3) {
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
__name(fetchSigningCertificates, "fetchSigningCertificates");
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
__name(verifySignature, "verifySignature");
function pemToBytes(pem) {
  const body = String(pem).replace(/-----BEGIN CERTIFICATE-----/, "").replace(/-----END CERTIFICATE-----/, "").replace(/\s+/g, "");
  const binary = atob(body);
  const bytes = new Uint8Array(binary.length);
  for (let i = 0; i < binary.length; i += 1) {
    bytes[i] = binary.charCodeAt(i);
  }
  return bytes;
}
__name(pemToBytes, "pemToBytes");
function spkiFromCertificate(der) {
  const certificate = derElement(der, 0);
  const tbs = derElement(der, certificate.contentStart);
  if (certificate.tag !== 48 || tbs.tag !== 48) throw new Error("invalid certificate sequence");
  let offset = tbs.contentStart;
  let field = derElement(der, offset);
  if (field.tag === 160) offset = field.end;
  for (let index = 0; index < 5; index += 1) {
    field = derElement(der, offset);
    offset = field.end;
  }
  const spki = derElement(der, offset);
  if (spki.tag !== 48) throw new Error("certificate has no subject public key info");
  return der.slice(spki.start, spki.end);
}
__name(spkiFromCertificate, "spkiFromCertificate");
function derElement(bytes, start) {
  if (start < 0 || start + 2 > bytes.length) throw new Error("truncated der element");
  const tag = bytes[start];
  const firstLength = bytes[start + 1];
  let length = firstLength;
  let contentStart = start + 2;
  if ((firstLength & 128) !== 0) {
    const count = firstLength & 127;
    if (count === 0 || count > 4 || contentStart + count > bytes.length) throw new Error("invalid der length");
    length = 0;
    for (let index = 0; index < count; index += 1) length = length * 256 + bytes[contentStart + index];
    contentStart += count;
  }
  const end = contentStart + length;
  if (end > bytes.length) throw new Error("der element exceeds certificate");
  return { tag, start, contentStart, end };
}
__name(derElement, "derElement");
function base64UrlToBytes(value) {
  const padded = String(value).replace(/-/g, "+").replace(/_/g, "/");
  const binary = atob(padded + "===".slice((padded.length + 3) % 4));
  const bytes = new Uint8Array(binary.length);
  for (let i = 0; i < binary.length; i += 1) {
    bytes[i] = binary.charCodeAt(i);
  }
  return bytes;
}
__name(base64UrlToBytes, "base64UrlToBytes");
function base64UrlToString(value) {
  const padded = value.replace(/-/g, "+").replace(/_/g, "/");
  const pad = padded.length % 4 === 0 ? "" : "=".repeat(4 - padded.length % 4);
  const binary = atob(padded + pad);
  let out = "";
  for (let i = 0; i < binary.length; i += 1) {
    out += String.fromCharCode(binary.charCodeAt(i));
  }
  return out;
}
__name(base64UrlToString, "base64UrlToString");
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
__name(loadRecord, "loadRecord");
async function storeRecord(env, accountId, record) {
  if (env && env.SAVE_TOKEN_KV) {
    await env.SAVE_TOKEN_KV.put("save-token:" + accountId, JSON.stringify(record));
  }
}
__name(storeRecord, "storeRecord");
function present3(value) {
  return typeof value === "string" && value.trim().length > 0;
}
__name(present3, "present");
function json3(value, status = 200) {
  return new Response(JSON.stringify(value, null, 2), {
    status,
    headers: {
      "Content-Type": "application/json; charset=utf-8",
      "Cache-Control": "no-store"
    }
  });
}
__name(json3, "json");

// api/interactions.js
var SCHEMA = "LLAMBDA_INTERACTION_V1";
var MAX_RESULTS = 100;
var MAX_MESSAGES = 100;
var MAX_RESULT_BYTES = 128 * 1024;
async function onRequestGet4(context) {
  const url = new URL(context.request.url);
  const share = url.searchParams.get("share") || "";
  if (share) {
    return readShared(context.env, share);
  }
  const verified = await authenticate(context);
  if (!verified.ok) return json4({ ok: false, error: verified.error }, 401);
  const interaction = await loadOwnerInteraction(context.env, verified.claims.uid);
  return json4({ ok: true, interaction: interaction ? ownerView(interaction) : null });
}
__name(onRequestGet4, "onRequestGet");
async function onRequestPost4(context) {
  if (!sameOrigin(context.request)) {
    return json4({ ok: false, error: "unauthorized-origin" }, 403);
  }
  const verified = await authenticate(context);
  if (!verified.ok) return json4({ ok: false, error: verified.error }, 401);
  return onVerifiedPost(context, verified.claims);
}
__name(onRequestPost4, "onRequestPost");
async function onVerifiedPost(context, claims) {
  if (!storage(context.env)) {
    return json4({ ok: false, error: "interaction-storage-not-configured" }, 503);
  }
  let body;
  try {
    body = await context.request.json();
  } catch (_) {
    return json4({ ok: false, error: "invalid-json" }, 400);
  }
  const action = typeof body.action === "string" ? body.action : "ensure";
  const interaction = await ensureInteraction(context.env, claims);
  if (action === "ensure") return json4({ ok: true, interaction: ownerView(interaction) });
  if (action === "upload-result") return uploadResult(context.env, interaction, body);
  if (action === "register-connector-key") return registerConnectorKey(context.env, interaction, body);
  if (action === "upload-message") return uploadMessage(context.env, interaction, body);
  if (action === "enable-share") return enableShare(context, interaction);
  if (action === "disable-share") return disableShare(context.env, interaction);
  return json4({ ok: false, error: "unknown-action" }, 400);
}
__name(onVerifiedPost, "onVerifiedPost");
function sameOrigin(request) {
  const origin = request.headers.get("Origin") || "";
  if (!origin) return false;
  try {
    return origin === new URL(request.url).origin;
  } catch (_) {
    return false;
  }
}
__name(sameOrigin, "sameOrigin");
async function authenticate(context) {
  const auth = context.request.headers.get("Authorization") || "";
  if (!auth.startsWith("Bearer ")) return { ok: false, error: "auth-required" };
  return verifyFirebaseToken(auth.slice(7).trim(), context.env);
}
__name(authenticate, "authenticate");
async function ensureInteraction(env, claims) {
  const ownerKey = "interaction-owner:" + claims.uid;
  let id = await storage(env).get(ownerKey);
  let interaction = id ? await loadInteraction(env, id) : null;
  if (interaction) return interaction;
  id = randomId("int");
  interaction = {
    schema: SCHEMA,
    id,
    owner: claims.uid,
    created_at: (/* @__PURE__ */ new Date()).toISOString(),
    revision: 0,
    sharing: { enabled: false },
    results: [],
    connector: null,
    messages: []
  };
  await saveInteraction(env, interaction);
  await storage(env).put(ownerKey, id);
  return interaction;
}
__name(ensureInteraction, "ensureInteraction");
async function registerConnectorKey(env, interaction, body) {
  const publicKey = String(body.public_key || "").trim();
  if (!validPublicKey(publicKey)) return json4({ ok: false, error: "invalid-connector-public-key" }, 400);
  if (interaction.connector && interaction.connector.public_key === publicKey) {
    return json4({ ok: true, duplicate: true, revision: interaction.revision, connector: interaction.connector });
  }
  interaction.connector = { algorithm: "Ed25519", public_key: publicKey, registered_at: (/* @__PURE__ */ new Date()).toISOString() };
  interaction.messages = [];
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  return json4({ ok: true, duplicate: false, revision: interaction.revision, connector: interaction.connector });
}
__name(registerConnectorKey, "registerConnectorKey");
async function uploadMessage(env, interaction, body) {
  const message = body.message;
  const error = validateSignedMessage(message, interaction);
  if (error) return json4({ ok: false, error }, 400);
  const messages = Array.isArray(interaction.messages) ? interaction.messages : [];
  const existing = messages.find((entry) => entry.id === message.id && entry.public_key === message.public_key);
  if (existing) {
    if (canonicalMessage(existing) !== canonicalMessage(message) || existing.signature !== message.signature) {
      return json4({ ok: false, error: "message-id-conflict" }, 409);
    }
    return json4({ ok: true, duplicate: true, revision: interaction.revision, stored: existing });
  }
  let verified = false;
  try {
    const key = await crypto.subtle.importKey("raw", base64UrlBytes(message.public_key), { name: "Ed25519" }, false, ["verify"]);
    verified = await crypto.subtle.verify({ name: "Ed25519" }, key, base64UrlBytes(message.signature), new TextEncoder().encode(canonicalMessage(message)));
  } catch (_) {
    return json4({ ok: false, error: "signature-verification-failed" }, 400);
  }
  if (!verified) return json4({ ok: false, error: "invalid-message-signature" }, 400);
  const stored = sanitizeMessage(message);
  stored.verified = true;
  stored.received_at = (/* @__PURE__ */ new Date()).toISOString();
  interaction.messages = messages.concat([stored]).slice(-MAX_MESSAGES);
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  return json4({ ok: true, duplicate: false, revision: interaction.revision, stored });
}
__name(uploadMessage, "uploadMessage");
function validateSignedMessage(message, interaction) {
  if (!message || typeof message !== "object" || Array.isArray(message)) return "invalid-message";
  const keys = Object.keys(message).sort().join(",");
  if (keys !== "at,id,interaction_id,kind,public_key,schema,signature,text") return "invalid-message-fields";
  if (message.schema !== "LLAMBDA_SIGNED_MESSAGE_V1") return "invalid-message-schema";
  if (!Number.isSafeInteger(message.id) || message.id < 1) return "invalid-message-id";
  if (message.interaction_id !== interaction.id) return "interaction-mismatch";
  if (typeof message.at !== "string" || message.at.length < 10 || message.at.length > 64) return "invalid-message-time";
  if (typeof message.kind !== "string" || !/^[A-Za-z0-9._-]{1,64}$/.test(message.kind)) return "invalid-message-kind";
  if (typeof message.text !== "string" || new TextEncoder().encode(message.text).length > MAX_RESULT_BYTES) return "message-too-large";
  if (!interaction.connector || message.public_key !== interaction.connector.public_key) return "connector-key-mismatch";
  if (!validPublicKey(message.public_key) || !/^[A-Za-z0-9_-]{86}$/.test(message.signature)) return "invalid-signature-encoding";
  return null;
}
__name(validateSignedMessage, "validateSignedMessage");
function sanitizeMessage(message) {
  return {
    schema: message.schema,
    id: message.id,
    interaction_id: message.interaction_id,
    at: message.at,
    kind: message.kind,
    text: message.text,
    public_key: message.public_key,
    signature: message.signature
  };
}
__name(sanitizeMessage, "sanitizeMessage");
function canonicalMessage(message) {
  return [
    "LLAMBDA_CONNECTOR_MESSAGE_V1",
    message.interaction_id,
    String(message.id),
    message.at,
    message.kind,
    base64Url(new TextEncoder().encode(message.text)),
    ""
  ].join("\n");
}
__name(canonicalMessage, "canonicalMessage");
function validPublicKey(value) {
  if (!/^[A-Za-z0-9_-]{43}$/.test(value)) return false;
  try {
    return base64UrlBytes(value).length === 32;
  } catch (_) {
    return false;
  }
}
__name(validPublicKey, "validPublicKey");
async function loadOwnerInteraction(env, uid) {
  if (!storage(env)) return null;
  const id = await storage(env).get("interaction-owner:" + uid);
  return id ? loadInteraction(env, id) : null;
}
__name(loadOwnerInteraction, "loadOwnerInteraction");
async function uploadResult(env, interaction, body) {
  const result = body.result;
  const resultId = String(body.result_id || result && result.id || "").trim();
  if (!resultId || !result || typeof result !== "object" || Array.isArray(result)) {
    return json4({ ok: false, error: "invalid-result" }, 400);
  }
  if (!validEncryptedResult(result)) {
    return json4({ ok: false, error: "encrypted-result-required" }, 400);
  }
  const encoded = JSON.stringify(result);
  if (encoded.length > MAX_RESULT_BYTES) {
    return json4({ ok: false, error: "result-too-large", max_bytes: MAX_RESULT_BYTES }, 413);
  }
  const existing = interaction.results.find((entry) => entry.result_id === resultId);
  if (existing) {
    return json4({ ok: true, duplicate: true, revision: interaction.revision, stored: existing });
  }
  const stored = {
    result_id: resultId,
    received_at: (/* @__PURE__ */ new Date()).toISOString(),
    result: sanitizeResult(result)
  };
  interaction.results = interaction.results.concat([stored]).slice(-MAX_RESULTS);
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  return json4({ ok: true, duplicate: false, revision: interaction.revision, stored });
}
__name(uploadResult, "uploadResult");
async function enableShare(context, interaction) {
  const env = context.env;
  if (interaction.sharing && interaction.sharing.token_hash) {
    await storage(env).delete("interaction-share:" + interaction.sharing.token_hash);
  }
  const token = randomToken();
  const tokenHash = await sha256(token);
  interaction.sharing = {
    enabled: true,
    token_hash: tokenHash,
    enabled_at: (/* @__PURE__ */ new Date()).toISOString()
  };
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  await storage(env).put("interaction-share:" + tokenHash, interaction.id);
  const url = new URL(context.request.url);
  const shareUrl = url.origin + "/api/interactions?share=" + encodeURIComponent(token);
  return json4({ ok: true, revision: interaction.revision, share_url: shareUrl, share: token });
}
__name(enableShare, "enableShare");
async function disableShare(env, interaction) {
  if (interaction.sharing && interaction.sharing.token_hash) {
    await storage(env).delete("interaction-share:" + interaction.sharing.token_hash);
  }
  interaction.sharing = { enabled: false, disabled_at: (/* @__PURE__ */ new Date()).toISOString() };
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  return json4({ ok: true, revision: interaction.revision });
}
__name(disableShare, "disableShare");
async function readShared(env, token) {
  if (!storage(env) || token.length < 32 || token.length > 256) {
    return json4({ ok: false, error: "share-not-found" }, 404);
  }
  const tokenHash = await sha256(token);
  const id = await storage(env).get("interaction-share:" + tokenHash);
  const interaction = id ? await loadInteraction(env, id) : null;
  if (!interaction || !interaction.sharing || !interaction.sharing.enabled || interaction.sharing.token_hash !== tokenHash) {
    return json4({ ok: false, error: "share-not-found" }, 404);
  }
  return json4({ ok: true, interaction: sharedView(interaction) });
}
__name(readShared, "readShared");
function sanitizeResult(result) {
  const allowed = ["schema", "alg", "iv", "ciphertext"];
  const clean = {};
  for (const key of allowed) if (Object.prototype.hasOwnProperty.call(result, key)) clean[key] = result[key];
  return clean;
}
__name(sanitizeResult, "sanitizeResult");
function validEncryptedResult(result) {
  const keys = Object.keys(result).sort();
  if (keys.join(",") !== "alg,ciphertext,iv,schema") return false;
  return result.schema === "LLAMBDA_ENCRYPTED_RESULT_V1" && result.alg === "A256GCM" && typeof result.iv === "string" && /^[A-Za-z0-9_-]{16}$/.test(result.iv) && typeof result.ciphertext === "string" && /^[A-Za-z0-9_-]+$/.test(result.ciphertext);
}
__name(validEncryptedResult, "validEncryptedResult");
function ownerView(interaction) {
  return {
    schema: interaction.schema,
    id: interaction.id,
    created_at: interaction.created_at,
    revision: interaction.revision,
    sharing: { enabled: Boolean(interaction.sharing && interaction.sharing.enabled), enabled_at: interaction.sharing && interaction.sharing.enabled_at },
    results: interaction.results.filter((entry) => validEncryptedResult(entry.result)),
    connector: interaction.connector || null,
    messages: (interaction.messages || []).filter((entry) => entry.verified === true)
  };
}
__name(ownerView, "ownerView");
function sharedView(interaction) {
  const encryptedResults = interaction.results.filter((entry) => validEncryptedResult(entry.result));
  const messages = (interaction.messages || []).filter((entry) => entry.verified === true);
  return {
    schema: interaction.schema,
    id: interaction.id,
    revision: interaction.revision,
    updated_at: messages.length ? messages[messages.length - 1].received_at : encryptedResults.length ? encryptedResults[encryptedResults.length - 1].received_at : interaction.created_at,
    connector: interaction.connector || null,
    // aad is included per result so a fetch-only client -- one with no
    // crypto.subtle / browser runtime, reading this endpoint directly rather
    // than through interaction-report.html -- has everything AES-256-GCM
    // decrypt needs (key from the URL fragment, iv and ciphertext already
    // here, and now aad) without separately fetching and reverse engineering
    // interaction-crypto.js to learn the additionalData formula. Computed with
    // the same schema + ":" + result_id encryptResult uses, so it always
    // matches what the browser path derives implicitly.
    results: encryptedResults.map((entry) => ({
      result_id: entry.result_id,
      received_at: entry.received_at,
      result: entry.result,
      aad: entry.result.schema + ":" + entry.result_id
    })),
    messages
  };
}
__name(sharedView, "sharedView");
async function loadInteraction(env, id) {
  return storage(env).get("interaction:" + id, { type: "json" });
}
__name(loadInteraction, "loadInteraction");
async function saveInteraction(env, interaction) {
  await storage(env).put("interaction:" + interaction.id, JSON.stringify(interaction));
}
__name(saveInteraction, "saveInteraction");
function storage(env) {
  return env && env.INTERACTION_KV;
}
__name(storage, "storage");
function randomId(prefix) {
  return prefix + "_" + randomToken().slice(0, 32);
}
__name(randomId, "randomId");
function randomToken() {
  const bytes = new Uint8Array(32);
  crypto.getRandomValues(bytes);
  return base64Url(bytes);
}
__name(randomToken, "randomToken");
async function sha256(value) {
  const digest = await crypto.subtle.digest("SHA-256", new TextEncoder().encode(value));
  return Array.from(new Uint8Array(digest)).map((byte) => byte.toString(16).padStart(2, "0")).join("");
}
__name(sha256, "sha256");
function base64Url(bytes) {
  let binary = "";
  for (const byte of bytes) binary += String.fromCharCode(byte);
  return btoa(binary).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
}
__name(base64Url, "base64Url");
function base64UrlBytes(value) {
  const padded = value.replace(/-/g, "+").replace(/_/g, "/") + "===".slice((value.length + 3) % 4);
  const binary = atob(padded);
  return Uint8Array.from(binary, (character) => character.charCodeAt(0));
}
__name(base64UrlBytes, "base64UrlBytes");
function json4(value, status = 200) {
  return new Response(JSON.stringify(value, null, 2), {
    status,
    headers: { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store", "Referrer-Policy": "no-referrer" }
  });
}
__name(json4, "json");

// install/llambda-local-connector.msi.js
async function onRequestGet5(context) {
  return packageResponse(context, true);
}
__name(onRequestGet5, "onRequestGet");
async function onRequestHead(context) {
  return packageResponse(context, false);
}
__name(onRequestHead, "onRequestHead");
async function packageResponse(context, includeBody) {
  const requestUrl = new URL(context.request.url);
  const base = requestUrl.origin;
  const packageName = "llambda-local-connector.msi";
  const manifestUrl = new URL("/install/" + packageName + ".manifest.json", base);
  const manifestResponse = await context.env.ASSETS.fetch(manifestUrl);
  const manifestType = manifestResponse.headers.get("Content-Type") || "";
  if (!manifestResponse.ok || !manifestType.toLowerCase().includes("application/json")) {
    return new Response("llambda connector MSI manifest not found", { status: 404 });
  }
  let manifest;
  try {
    manifest = await manifestResponse.json();
  } catch (_) {
    return new Response("llambda connector MSI manifest invalid", { status: 500 });
  }
  const chunks = Array.isArray(manifest.chunks) ? manifest.chunks : [];
  if (chunks.length === 0) {
    return new Response("llambda connector MSI has no chunks", { status: 500 });
  }
  const headers = {
    "Content-Type": "application/x-msi",
    "Content-Disposition": 'attachment; filename="llambda-local-connector.msi"',
    "Cache-Control": "public, max-age=0, must-revalidate",
    "X-Content-Type-Options": "nosniff",
    "X-llambda-package-sha256": manifest.sha256 || ""
  };
  if (manifest.bytes) {
    headers["Content-Length"] = String(manifest.bytes);
  }
  if (!includeBody) {
    return new Response(null, { headers });
  }
  const stream = new ReadableStream({
    async start(controller) {
      try {
        for (const chunk of chunks) {
          const chunkUrl = new URL("/install/" + packageName + ".chunks/" + chunk.name, base);
          const chunkResponse = await context.env.ASSETS.fetch(chunkUrl);
          if (!chunkResponse.ok || !chunkResponse.body) {
            throw new Error("missing connector MSI chunk: " + chunk.name);
          }
          const reader = chunkResponse.body.getReader();
          while (true) {
            const part = await reader.read();
            if (part.done) {
              break;
            }
            controller.enqueue(part.value);
          }
        }
        controller.close();
      } catch (err) {
        controller.error(err);
      }
    }
  });
  return new Response(stream, { headers });
}
__name(packageResponse, "packageResponse");

// install/llambda-local-connector.msix.js
async function onRequestGet6(context) {
  return connectorResponse(context, true);
}
__name(onRequestGet6, "onRequestGet");
async function onRequestHead2(context) {
  return connectorResponse(context, false);
}
__name(onRequestHead2, "onRequestHead");
async function connectorResponse(context, includeBody) {
  const requestUrl = new URL(context.request.url);
  const base = requestUrl.origin;
  const manifestUrl = new URL("/install/llambda-local-connector.msix.manifest.json", base);
  const manifestResponse = await context.env.ASSETS.fetch(manifestUrl);
  const manifestType = manifestResponse.headers.get("Content-Type") || "";
  if (!manifestResponse.ok || !manifestType.toLowerCase().includes("application/json")) {
    return new Response("llambda connector package manifest not found", { status: 404 });
  }
  let manifest;
  try {
    manifest = await manifestResponse.json();
  } catch (_) {
    return new Response("llambda connector package manifest invalid", { status: 500 });
  }
  const chunks = Array.isArray(manifest.chunks) ? manifest.chunks : [];
  if (chunks.length === 0) {
    return new Response("llambda connector package has no chunks", { status: 500 });
  }
  const headers = {
    "Content-Type": "application/vnd.ms-appx",
    "Content-Disposition": 'attachment; filename="llambda-local-connector.msix"',
    "Cache-Control": "public, max-age=0, must-revalidate",
    "X-Content-Type-Options": "nosniff",
    "X-llambda-package-sha256": manifest.sha256 || ""
  };
  if (manifest.bytes) {
    headers["Content-Length"] = String(manifest.bytes);
  }
  if (!includeBody) {
    return new Response(null, { headers });
  }
  const stream = new ReadableStream({
    async start(controller) {
      try {
        for (const chunk of chunks) {
          const chunkUrl = new URL("/install/llambda-local-connector.msix.chunks/" + chunk.name, base);
          const chunkResponse = await context.env.ASSETS.fetch(chunkUrl);
          if (!chunkResponse.ok || !chunkResponse.body) {
            throw new Error("missing connector package chunk: " + chunk.name);
          }
          const reader = chunkResponse.body.getReader();
          while (true) {
            const part = await reader.read();
            if (part.done) {
              break;
            }
            controller.enqueue(part.value);
          }
        }
        controller.close();
      } catch (err) {
        controller.error(err);
      }
    }
  });
  return new Response(stream, { headers });
}
__name(connectorResponse, "connectorResponse");

// report.js
async function onRequestGet7(context) {
  const token = new URL(context.request.url).searchParams.get("share") || "";
  const response = await readShared(context.env, token);
  const payload = await response.json().catch(() => ({}));
  if (!response.ok || !payload.ok) {
    return page("Interaction unavailable", "This share token is unknown, revoked, or expired.", 404);
  }
  const interaction = payload.interaction || {};
  const messages = Array.isArray(interaction.messages) ? interaction.messages : [];
  const landings = messages.filter((entry) => entry && entry.kind === "landing-result");
  if (!landings.length) {
    return page("No landing results", "This interaction carries no landing results yet.", 200);
  }
  const body = landings.slice().reverse().map(renderLanding).join("\n");
  return page("llambda landing results", body, 200);
}
__name(onRequestGet7, "onRequestGet");
function renderLanding(message) {
  let result;
  try {
    result = JSON.parse(message.text);
  } catch (_) {
    return "result: unreadable payload in message " + String(message.id);
  }
  const outcome = result.ok === true ? "OK" : result.land_ok === true ? "LANDED, BUILD FAILED" : "FAILED";
  return [
    "patch:       " + String(result.patch_id || "unknown"),
    "result:      " + String(result.id),
    "outcome:     " + outcome,
    "target:      " + String(result.target || ""),
    "at:          " + String(result.at || ""),
    "land_ok:     " + String(result.land_ok),
    "build_ok:    " + String(result.build_ok),
    "diagnostics: encrypted; open the interaction report with the key to read them"
  ].join("\n");
}
__name(renderLanding, "renderLanding");
function page(title, body, status) {
  const html = '<!doctype html>\n<html><head><meta charset="utf-8"><meta name="robots" content="noindex,nofollow,noarchive"><meta name="referrer" content="no-referrer"><title>' + escapeHtml(title) + "</title></head><body>\n<h1>" + escapeHtml(title) + "</h1>\n<pre>" + escapeHtml(body) + "</pre>\n</body></html>\n";
  return new Response(html, {
    status,
    headers: {
      "Content-Type": "text/html; charset=utf-8",
      "Cache-Control": "no-store",
      "Referrer-Policy": "no-referrer"
    }
  });
}
__name(page, "page");
function escapeHtml(value) {
  return String(value).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;");
}
__name(escapeHtml, "escapeHtml");

// ../.wrangler/tmp/pages-ikSWAy/functionsRoutes-0.203598744409362.mjs
var routes = [
  {
    routePath: "/api/car-test",
    mountPath: "/api",
    method: "GET",
    middlewares: [],
    modules: [onRequestGet]
  },
  {
    routePath: "/api/car-test",
    mountPath: "/api",
    method: "POST",
    middlewares: [],
    modules: [onRequestPost]
  },
  {
    routePath: "/api/chat",
    mountPath: "/api",
    method: "GET",
    middlewares: [],
    modules: [onRequestGet2]
  },
  {
    routePath: "/api/chat",
    mountPath: "/api",
    method: "POST",
    middlewares: [],
    modules: [onRequestPost2]
  },
  {
    routePath: "/api/interactions",
    mountPath: "/api",
    method: "GET",
    middlewares: [],
    modules: [onRequestGet4]
  },
  {
    routePath: "/api/interactions",
    mountPath: "/api",
    method: "POST",
    middlewares: [],
    modules: [onRequestPost4]
  },
  {
    routePath: "/api/save-token",
    mountPath: "/api",
    method: "GET",
    middlewares: [],
    modules: [onRequestGet3]
  },
  {
    routePath: "/api/save-token",
    mountPath: "/api",
    method: "POST",
    middlewares: [],
    modules: [onRequestPost3]
  },
  {
    routePath: "/install/llambda-local-connector.msi",
    mountPath: "/install",
    method: "GET",
    middlewares: [],
    modules: [onRequestGet5]
  },
  {
    routePath: "/install/llambda-local-connector.msi",
    mountPath: "/install",
    method: "HEAD",
    middlewares: [],
    modules: [onRequestHead]
  },
  {
    routePath: "/install/llambda-local-connector.msix",
    mountPath: "/install",
    method: "GET",
    middlewares: [],
    modules: [onRequestGet6]
  },
  {
    routePath: "/install/llambda-local-connector.msix",
    mountPath: "/install",
    method: "HEAD",
    middlewares: [],
    modules: [onRequestHead2]
  },
  {
    routePath: "/report",
    mountPath: "/",
    method: "GET",
    middlewares: [],
    modules: [onRequestGet7]
  }
];

// ../../../../../Users/guyas/AppData/Roaming/npm/node_modules/wrangler/node_modules/path-to-regexp/dist.es2015/index.js
function lexer(str) {
  var tokens = [];
  var i = 0;
  while (i < str.length) {
    var char = str[i];
    if (char === "*" || char === "+" || char === "?") {
      tokens.push({ type: "MODIFIER", index: i, value: str[i++] });
      continue;
    }
    if (char === "\\") {
      tokens.push({ type: "ESCAPED_CHAR", index: i++, value: str[i++] });
      continue;
    }
    if (char === "{") {
      tokens.push({ type: "OPEN", index: i, value: str[i++] });
      continue;
    }
    if (char === "}") {
      tokens.push({ type: "CLOSE", index: i, value: str[i++] });
      continue;
    }
    if (char === ":") {
      var name = "";
      var j = i + 1;
      while (j < str.length) {
        var code = str.charCodeAt(j);
        if (
          // `0-9`
          code >= 48 && code <= 57 || // `A-Z`
          code >= 65 && code <= 90 || // `a-z`
          code >= 97 && code <= 122 || // `_`
          code === 95
        ) {
          name += str[j++];
          continue;
        }
        break;
      }
      if (!name)
        throw new TypeError("Missing parameter name at ".concat(i));
      tokens.push({ type: "NAME", index: i, value: name });
      i = j;
      continue;
    }
    if (char === "(") {
      var count = 1;
      var pattern = "";
      var j = i + 1;
      if (str[j] === "?") {
        throw new TypeError('Pattern cannot start with "?" at '.concat(j));
      }
      while (j < str.length) {
        if (str[j] === "\\") {
          pattern += str[j++] + str[j++];
          continue;
        }
        if (str[j] === ")") {
          count--;
          if (count === 0) {
            j++;
            break;
          }
        } else if (str[j] === "(") {
          count++;
          if (str[j + 1] !== "?") {
            throw new TypeError("Capturing groups are not allowed at ".concat(j));
          }
        }
        pattern += str[j++];
      }
      if (count)
        throw new TypeError("Unbalanced pattern at ".concat(i));
      if (!pattern)
        throw new TypeError("Missing pattern at ".concat(i));
      tokens.push({ type: "PATTERN", index: i, value: pattern });
      i = j;
      continue;
    }
    tokens.push({ type: "CHAR", index: i, value: str[i++] });
  }
  tokens.push({ type: "END", index: i, value: "" });
  return tokens;
}
__name(lexer, "lexer");
function parse(str, options) {
  if (options === void 0) {
    options = {};
  }
  var tokens = lexer(str);
  var _a = options.prefixes, prefixes = _a === void 0 ? "./" : _a, _b = options.delimiter, delimiter = _b === void 0 ? "/#?" : _b;
  var result = [];
  var key = 0;
  var i = 0;
  var path = "";
  var tryConsume = /* @__PURE__ */ __name(function(type) {
    if (i < tokens.length && tokens[i].type === type)
      return tokens[i++].value;
  }, "tryConsume");
  var mustConsume = /* @__PURE__ */ __name(function(type) {
    var value2 = tryConsume(type);
    if (value2 !== void 0)
      return value2;
    var _a2 = tokens[i], nextType = _a2.type, index = _a2.index;
    throw new TypeError("Unexpected ".concat(nextType, " at ").concat(index, ", expected ").concat(type));
  }, "mustConsume");
  var consumeText = /* @__PURE__ */ __name(function() {
    var result2 = "";
    var value2;
    while (value2 = tryConsume("CHAR") || tryConsume("ESCAPED_CHAR")) {
      result2 += value2;
    }
    return result2;
  }, "consumeText");
  var isSafe = /* @__PURE__ */ __name(function(value2) {
    for (var _i = 0, delimiter_1 = delimiter; _i < delimiter_1.length; _i++) {
      var char2 = delimiter_1[_i];
      if (value2.indexOf(char2) > -1)
        return true;
    }
    return false;
  }, "isSafe");
  var safePattern = /* @__PURE__ */ __name(function(prefix2) {
    var prev = result[result.length - 1];
    var prevText = prefix2 || (prev && typeof prev === "string" ? prev : "");
    if (prev && !prevText) {
      throw new TypeError('Must have text between two parameters, missing text after "'.concat(prev.name, '"'));
    }
    if (!prevText || isSafe(prevText))
      return "[^".concat(escapeString(delimiter), "]+?");
    return "(?:(?!".concat(escapeString(prevText), ")[^").concat(escapeString(delimiter), "])+?");
  }, "safePattern");
  while (i < tokens.length) {
    var char = tryConsume("CHAR");
    var name = tryConsume("NAME");
    var pattern = tryConsume("PATTERN");
    if (name || pattern) {
      var prefix = char || "";
      if (prefixes.indexOf(prefix) === -1) {
        path += prefix;
        prefix = "";
      }
      if (path) {
        result.push(path);
        path = "";
      }
      result.push({
        name: name || key++,
        prefix,
        suffix: "",
        pattern: pattern || safePattern(prefix),
        modifier: tryConsume("MODIFIER") || ""
      });
      continue;
    }
    var value = char || tryConsume("ESCAPED_CHAR");
    if (value) {
      path += value;
      continue;
    }
    if (path) {
      result.push(path);
      path = "";
    }
    var open = tryConsume("OPEN");
    if (open) {
      var prefix = consumeText();
      var name_1 = tryConsume("NAME") || "";
      var pattern_1 = tryConsume("PATTERN") || "";
      var suffix = consumeText();
      mustConsume("CLOSE");
      result.push({
        name: name_1 || (pattern_1 ? key++ : ""),
        pattern: name_1 && !pattern_1 ? safePattern(prefix) : pattern_1,
        prefix,
        suffix,
        modifier: tryConsume("MODIFIER") || ""
      });
      continue;
    }
    mustConsume("END");
  }
  return result;
}
__name(parse, "parse");
function match(str, options) {
  var keys = [];
  var re = pathToRegexp(str, keys, options);
  return regexpToFunction(re, keys, options);
}
__name(match, "match");
function regexpToFunction(re, keys, options) {
  if (options === void 0) {
    options = {};
  }
  var _a = options.decode, decode = _a === void 0 ? function(x) {
    return x;
  } : _a;
  return function(pathname) {
    var m = re.exec(pathname);
    if (!m)
      return false;
    var path = m[0], index = m.index;
    var params = /* @__PURE__ */ Object.create(null);
    var _loop_1 = /* @__PURE__ */ __name(function(i2) {
      if (m[i2] === void 0)
        return "continue";
      var key = keys[i2 - 1];
      if (key.modifier === "*" || key.modifier === "+") {
        params[key.name] = m[i2].split(key.prefix + key.suffix).map(function(value) {
          return decode(value, key);
        });
      } else {
        params[key.name] = decode(m[i2], key);
      }
    }, "_loop_1");
    for (var i = 1; i < m.length; i++) {
      _loop_1(i);
    }
    return { path, index, params };
  };
}
__name(regexpToFunction, "regexpToFunction");
function escapeString(str) {
  return str.replace(/([.+*?=^!:${}()[\]|/\\])/g, "\\$1");
}
__name(escapeString, "escapeString");
function flags(options) {
  return options && options.sensitive ? "" : "i";
}
__name(flags, "flags");
function regexpToRegexp(path, keys) {
  if (!keys)
    return path;
  var groupsRegex = /\((?:\?<(.*?)>)?(?!\?)/g;
  var index = 0;
  var execResult = groupsRegex.exec(path.source);
  while (execResult) {
    keys.push({
      // Use parenthesized substring match if available, index otherwise
      name: execResult[1] || index++,
      prefix: "",
      suffix: "",
      modifier: "",
      pattern: ""
    });
    execResult = groupsRegex.exec(path.source);
  }
  return path;
}
__name(regexpToRegexp, "regexpToRegexp");
function arrayToRegexp(paths, keys, options) {
  var parts = paths.map(function(path) {
    return pathToRegexp(path, keys, options).source;
  });
  return new RegExp("(?:".concat(parts.join("|"), ")"), flags(options));
}
__name(arrayToRegexp, "arrayToRegexp");
function stringToRegexp(path, keys, options) {
  return tokensToRegexp(parse(path, options), keys, options);
}
__name(stringToRegexp, "stringToRegexp");
function tokensToRegexp(tokens, keys, options) {
  if (options === void 0) {
    options = {};
  }
  var _a = options.strict, strict = _a === void 0 ? false : _a, _b = options.start, start = _b === void 0 ? true : _b, _c = options.end, end = _c === void 0 ? true : _c, _d = options.encode, encode = _d === void 0 ? function(x) {
    return x;
  } : _d, _e = options.delimiter, delimiter = _e === void 0 ? "/#?" : _e, _f = options.endsWith, endsWith = _f === void 0 ? "" : _f;
  var endsWithRe = "[".concat(escapeString(endsWith), "]|$");
  var delimiterRe = "[".concat(escapeString(delimiter), "]");
  var route = start ? "^" : "";
  for (var _i = 0, tokens_1 = tokens; _i < tokens_1.length; _i++) {
    var token = tokens_1[_i];
    if (typeof token === "string") {
      route += escapeString(encode(token));
    } else {
      var prefix = escapeString(encode(token.prefix));
      var suffix = escapeString(encode(token.suffix));
      if (token.pattern) {
        if (keys)
          keys.push(token);
        if (prefix || suffix) {
          if (token.modifier === "+" || token.modifier === "*") {
            var mod = token.modifier === "*" ? "?" : "";
            route += "(?:".concat(prefix, "((?:").concat(token.pattern, ")(?:").concat(suffix).concat(prefix, "(?:").concat(token.pattern, "))*)").concat(suffix, ")").concat(mod);
          } else {
            route += "(?:".concat(prefix, "(").concat(token.pattern, ")").concat(suffix, ")").concat(token.modifier);
          }
        } else {
          if (token.modifier === "+" || token.modifier === "*") {
            throw new TypeError('Can not repeat "'.concat(token.name, '" without a prefix and suffix'));
          }
          route += "(".concat(token.pattern, ")").concat(token.modifier);
        }
      } else {
        route += "(?:".concat(prefix).concat(suffix, ")").concat(token.modifier);
      }
    }
  }
  if (end) {
    if (!strict)
      route += "".concat(delimiterRe, "?");
    route += !options.endsWith ? "$" : "(?=".concat(endsWithRe, ")");
  } else {
    var endToken = tokens[tokens.length - 1];
    var isEndDelimited = typeof endToken === "string" ? delimiterRe.indexOf(endToken[endToken.length - 1]) > -1 : endToken === void 0;
    if (!strict) {
      route += "(?:".concat(delimiterRe, "(?=").concat(endsWithRe, "))?");
    }
    if (!isEndDelimited) {
      route += "(?=".concat(delimiterRe, "|").concat(endsWithRe, ")");
    }
  }
  return new RegExp(route, flags(options));
}
__name(tokensToRegexp, "tokensToRegexp");
function pathToRegexp(path, keys, options) {
  if (path instanceof RegExp)
    return regexpToRegexp(path, keys);
  if (Array.isArray(path))
    return arrayToRegexp(path, keys, options);
  return stringToRegexp(path, keys, options);
}
__name(pathToRegexp, "pathToRegexp");

// ../../../../../Users/guyas/AppData/Roaming/npm/node_modules/wrangler/templates/pages-template-worker.ts
var escapeRegex = /[.+?^${}()|[\]\\]/g;
function* executeRequest(request) {
  const requestPath = new URL(request.url).pathname;
  for (const route of [...routes].reverse()) {
    if (route.method && route.method !== request.method) {
      continue;
    }
    const routeMatcher = match(route.routePath.replace(escapeRegex, "\\$&"), {
      end: false
    });
    const mountMatcher = match(route.mountPath.replace(escapeRegex, "\\$&"), {
      end: false
    });
    const matchResult = routeMatcher(requestPath);
    const mountMatchResult = mountMatcher(requestPath);
    if (matchResult && mountMatchResult) {
      for (const handler of route.middlewares.flat()) {
        yield {
          handler,
          params: matchResult.params,
          path: mountMatchResult.path
        };
      }
    }
  }
  for (const route of routes) {
    if (route.method && route.method !== request.method) {
      continue;
    }
    const routeMatcher = match(route.routePath.replace(escapeRegex, "\\$&"), {
      end: true
    });
    const mountMatcher = match(route.mountPath.replace(escapeRegex, "\\$&"), {
      end: false
    });
    const matchResult = routeMatcher(requestPath);
    const mountMatchResult = mountMatcher(requestPath);
    if (matchResult && mountMatchResult && route.modules.length) {
      for (const handler of route.modules.flat()) {
        yield {
          handler,
          params: matchResult.params,
          path: matchResult.path
        };
      }
      break;
    }
  }
}
__name(executeRequest, "executeRequest");
var pages_template_worker_default = {
  async fetch(originalRequest, env, workerContext) {
    let request = originalRequest;
    const handlerIterator = executeRequest(request);
    let data = {};
    let isFailOpen = false;
    const next = /* @__PURE__ */ __name(async (input, init) => {
      if (input !== void 0) {
        let url = input;
        if (typeof input === "string") {
          url = new URL(input, request.url).toString();
        }
        request = new Request(url, init);
      }
      const result = handlerIterator.next();
      if (result.done === false) {
        const { handler, params, path } = result.value;
        const context = {
          request: new Request(request.clone()),
          functionPath: path,
          next,
          params,
          get data() {
            return data;
          },
          set data(value) {
            if (typeof value !== "object" || value === null) {
              throw new Error("context.data must be an object");
            }
            data = value;
          },
          env,
          waitUntil: workerContext.waitUntil.bind(workerContext),
          passThroughOnException: /* @__PURE__ */ __name(() => {
            isFailOpen = true;
          }, "passThroughOnException")
        };
        const response = await handler(context);
        if (!(response instanceof Response)) {
          throw new Error("Your Pages function should return a Response");
        }
        return cloneResponse(response);
      } else if ("ASSETS") {
        const response = await env["ASSETS"].fetch(request);
        return cloneResponse(response);
      } else {
        const response = await fetch(request);
        return cloneResponse(response);
      }
    }, "next");
    try {
      return await next();
    } catch (error) {
      if (isFailOpen) {
        const response = await env["ASSETS"].fetch(request);
        return cloneResponse(response);
      }
      throw error;
    }
  }
};
var cloneResponse = /* @__PURE__ */ __name((response) => (
  // https://fetch.spec.whatwg.org/#null-body-status
  new Response(
    [101, 204, 205, 304].includes(response.status) ? null : response.body,
    response
  )
), "cloneResponse");
export {
  pages_template_worker_default as default
};
