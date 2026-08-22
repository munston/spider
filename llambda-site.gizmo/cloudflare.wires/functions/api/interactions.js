import { verifyFirebaseToken } from "./save-token.js";

// Live remote-reader Function. A share holder GETs this path; an owner POSTs it.
//
//   GET  /api/interactions?share=TOKEN   JSON for the current share token
//   GET  /report?share=TOKEN             HTML rendering of the same share
//   POST /api/interactions               owner only (Firebase, same-origin)
//
// There is no /mcp Function and no /api/interaction (singular) Function.
// Those URLs fall through to Pages HTML. That HTML is not this API.
const SCHEMA = "LLAMBDA_INTERACTION_V1";
const MAX_RESULTS = 100;
const MAX_MESSAGES = 100;
const MAX_RESULT_BYTES = 128 * 1024;

// LLAMBDA-DESIGN:SITE-OWNER-IDENTITY
// LLAMBDA-DESIGN:SITE-AUTH-ORIGIN
// LLAMBDA-DESIGN:SITE-STORAGE
// LLAMBDA-DESIGN:SITE-CONNECTOR-KEY
// LLAMBDA-DESIGN:SITE-SIGNED-MESSAGE
// LLAMBDA-DESIGN:SITE-ENCRYPTED-RESULT
// LLAMBDA-DESIGN:SITE-SHARE-CAPABILITY
// LLAMBDA-DESIGN:SITE-AGENT-DIAGNOSTICS

export async function onRequestGet(context) {
  const url = new URL(context.request.url);
  const share = url.searchParams.get("share") || "";
  if (share) {
    return readShared(context.env, share);
  }
  const verified = await authenticate(context);
  if (!verified.ok) return json({ ok: false, error: verified.error }, 401);
  const interaction = await loadOwnerInteraction(context.env, verified.claims.uid);
  return json({ ok: true, interaction: interaction ? ownerView(interaction) : null });
}

export async function onRequestPost(context) {
  if (!sameOrigin(context.request)) {
    return json({ ok: false, error: "unauthorized-origin" }, 403);
  }
  const verified = await authenticate(context);
  if (!verified.ok) return json({ ok: false, error: verified.error }, 401);
  return onVerifiedPost(context, verified.claims);
}

// Behavioral verification enters only after the public handler has enforced
// same-origin and Firebase authentication. Production has no other caller.
export async function onVerifiedPost(context, claims) {
  if (!storage(context.env)) {
    return json({ ok: false, error: "interaction-storage-not-configured" }, 503);
  }
  let body;
  try {
    body = await context.request.json();
  } catch (_) {
    return json({ ok: false, error: "invalid-json" }, 400);
  }
  const action = typeof body.action === "string" ? body.action : "ensure";
  const interaction = await ensureInteraction(context.env, claims);
  if (action === "ensure") return json({ ok: true, interaction: ownerView(interaction) });
  if (action === "upload-result") return uploadResult(context.env, interaction, body);
  if (action === "register-connector-key") return registerConnectorKey(context.env, interaction, body);
  if (action === "upload-message") return uploadMessage(context.env, interaction, body);
  if (action === "enable-share") return enableShare(context, interaction);
  if (action === "disable-share") return disableShare(context.env, interaction);
  return json({ ok: false, error: "unknown-action" }, 400);
}

function sameOrigin(request) {
  const origin = request.headers.get("Origin") || "";
  if (!origin) return false;
  try { return origin === new URL(request.url).origin; } catch (_) { return false; }
}

async function authenticate(context) {
  const auth = context.request.headers.get("Authorization") || "";
  if (!auth.startsWith("Bearer ")) return { ok: false, error: "auth-required" };
  return verifyFirebaseToken(auth.slice(7).trim(), context.env);
}

export async function ensureInteraction(env, claims) {
  const ownerKey = "interaction-owner:" + claims.uid;
  let id = await storage(env).get(ownerKey);
  let interaction = id ? await loadInteraction(env, id) : null;
  if (interaction) return interaction;
  id = randomId("int");
  interaction = {
    schema: SCHEMA,
    id,
    owner: claims.uid,
    created_at: new Date().toISOString(),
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

export async function registerConnectorKey(env, interaction, body) {
  const publicKey = String(body.public_key || "").trim();
  if (!validPublicKey(publicKey)) return json({ ok: false, error: "invalid-connector-public-key" }, 400);
  if (interaction.connector && interaction.connector.public_key === publicKey) {
    return json({ ok: true, duplicate: true, revision: interaction.revision, connector: interaction.connector });
  }
  interaction.connector = { algorithm: "Ed25519", public_key: publicKey, registered_at: new Date().toISOString() };
  interaction.messages = [];
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  return json({ ok: true, duplicate: false, revision: interaction.revision, connector: interaction.connector });
}

export async function uploadMessage(env, interaction, body) {
  const message = body.message;
  const error = validateSignedMessage(message, interaction);
  if (error) return json({ ok: false, error }, 400);
  const messages = Array.isArray(interaction.messages) ? interaction.messages : [];
  const existing = messages.find((entry) => entry.id === message.id && entry.public_key === message.public_key);
  if (existing) {
    if (canonicalMessage(existing) !== canonicalMessage(message) || existing.signature !== message.signature) {
      return json({ ok: false, error: "message-id-conflict" }, 409);
    }
    return json({ ok: true, duplicate: true, revision: interaction.revision, stored: existing });
  }
  let verified = false;
  try {
    const key = await crypto.subtle.importKey("raw", base64UrlBytes(message.public_key), { name: "Ed25519" }, false, ["verify"]);
    verified = await crypto.subtle.verify({ name: "Ed25519" }, key, base64UrlBytes(message.signature), new TextEncoder().encode(canonicalMessage(message)));
  } catch (_) {
    return json({ ok: false, error: "signature-verification-failed" }, 400);
  }
  if (!verified) return json({ ok: false, error: "invalid-message-signature" }, 400);
  const stored = sanitizeMessage(message);
  stored.verified = true;
  stored.received_at = new Date().toISOString();
  interaction.messages = messages.concat([stored]).slice(-MAX_MESSAGES);
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  return json({ ok: true, duplicate: false, revision: interaction.revision, stored });
}

export function validateSignedMessage(message, interaction) {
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

function sanitizeMessage(message) {
  return {
    schema: message.schema, id: message.id, interaction_id: message.interaction_id,
    at: message.at, kind: message.kind, text: message.text,
    public_key: message.public_key, signature: message.signature
  };
}

export function canonicalMessage(message) {
  return ["LLAMBDA_CONNECTOR_MESSAGE_V1", message.interaction_id, String(message.id), message.at, message.kind,
    base64Url(new TextEncoder().encode(message.text)), ""].join("\n");
}

function validPublicKey(value) {
  if (!/^[A-Za-z0-9_-]{43}$/.test(value)) return false;
  try { return base64UrlBytes(value).length === 32; } catch (_) { return false; }
}

async function loadOwnerInteraction(env, uid) {
  if (!storage(env)) return null;
  const id = await storage(env).get("interaction-owner:" + uid);
  return id ? loadInteraction(env, id) : null;
}

export async function uploadResult(env, interaction, body) {
  const result = body.result;
  const resultId = String(body.result_id || (result && result.id) || "").trim();
  if (!resultId || !result || typeof result !== "object" || Array.isArray(result)) {
    return json({ ok: false, error: "invalid-result" }, 400);
  }
  if (!validEncryptedResult(result)) {
    return json({ ok: false, error: "encrypted-result-required" }, 400);
  }
  const encoded = JSON.stringify(result);
  if (encoded.length > MAX_RESULT_BYTES) {
    return json({ ok: false, error: "result-too-large", max_bytes: MAX_RESULT_BYTES }, 413);
  }
  // Idempotent by result_id alone. Comparing the stored envelope against the
  // incoming one cannot detect a conflict here: encryptResult draws a fresh
  // random IV every call, so the same report re-encrypted is never byte-equal
  // to what is already stored, and every retry looked like a collision.
  //
  // That turned a retry into a permanent deadlock. The connector refuses to
  // acknowledge a result until its signed message has been acknowledged, and
  // the message is only minted while serving /results -- so the first pass
  // always stores the result and always fails to acknowledge it, and every
  // later pass was rejected here before it could reach the acknowledgement.
  // The relay swallows its errors, so the result was re-offered for ever.
  const existing = interaction.results.find((entry) => entry.result_id === resultId);
  if (existing) {
    return json({ ok: true, duplicate: true, revision: interaction.revision, stored: existing });
  }
  const stored = {
    result_id: resultId,
    received_at: new Date().toISOString(),
    result: sanitizeResult(result)
  };
  interaction.results = interaction.results.concat([stored]).slice(-MAX_RESULTS);
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  return json({ ok: true, duplicate: false, revision: interaction.revision, stored });
}

export async function enableShare(context, interaction) {
  const env = context.env;
  if (interaction.sharing && interaction.sharing.token_hash) {
    await storage(env).delete("interaction-share:" + interaction.sharing.token_hash);
  }
  const token = randomToken();
  const tokenHash = await sha256(token);
  interaction.sharing = {
    enabled: true,
    token_hash: tokenHash,
    enabled_at: new Date().toISOString()
  };
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  await storage(env).put("interaction-share:" + tokenHash, interaction.id);
  const url = new URL(context.request.url);
  const shareUrl = url.origin + "/api/interactions?share=" + encodeURIComponent(token);
  // share is the raw token the browser POSTs to the local connector; share_url
  // is the site-facing API form of the same token.
  return json({ ok: true, revision: interaction.revision, share_url: shareUrl, share: token });
}

export async function disableShare(env, interaction) {
  if (interaction.sharing && interaction.sharing.token_hash) {
    await storage(env).delete("interaction-share:" + interaction.sharing.token_hash);
  }
  interaction.sharing = { enabled: false, disabled_at: new Date().toISOString() };
  interaction.revision += 1;
  await saveInteraction(env, interaction);
  return json({ ok: true, revision: interaction.revision });
}

export async function readShared(env, token) {
  if (!storage(env) || token.length < 32 || token.length > 256) {
    return json({ ok: false, error: "share-not-found" }, 404);
  }
  const tokenHash = await sha256(token);
  const id = await storage(env).get("interaction-share:" + tokenHash);
  const interaction = id ? await loadInteraction(env, id) : null;
  if (!interaction || !interaction.sharing || !interaction.sharing.enabled || interaction.sharing.token_hash !== tokenHash) {
    return json({ ok: false, error: "share-not-found" }, 404);
  }
  return json({ ok: true, interaction: sharedView(interaction) });
}

function sanitizeResult(result) {
  const allowed = ["schema", "alg", "iv", "ciphertext"];
  const clean = {};
  for (const key of allowed) if (Object.prototype.hasOwnProperty.call(result, key)) clean[key] = result[key];
  return clean;
}

function validEncryptedResult(result) {
  const keys = Object.keys(result).sort();
  if (keys.join(",") !== "alg,ciphertext,iv,schema") return false;
  return result.schema === "LLAMBDA_ENCRYPTED_RESULT_V1" &&
    result.alg === "A256GCM" &&
    typeof result.iv === "string" && /^[A-Za-z0-9_-]{16}$/.test(result.iv) &&
    typeof result.ciphertext === "string" && /^[A-Za-z0-9_-]+$/.test(result.ciphertext);
}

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

// The share view carries both channels, and they are not equivalent.
//
// results are ciphertext: AES-GCM envelopes this worker cannot read, decrypted
// only by a holder of the interaction key, which never reaches the server
// because it travels in a URL fragment. That is where diagnostics live.
//
// messages are signed but not sealed, so everything in one is readable by any
// holder of the share token. The connector now puts only a status projection
// there -- patch, target, time, and whether it landed and built.
//
// results was previously computed here and then dropped from the response,
// which left the encrypted channel written but unreachable: the report page
// reads interaction.results and so could never render anything, and the only
// readable copy of a landing was the plaintext one beside it.
export function sharedView(interaction) {
  const encryptedResults = interaction.results.filter((entry) => validEncryptedResult(entry.result));
  const messages = (interaction.messages || []).filter((entry) => entry.verified === true);
  return {
    schema: interaction.schema,
    id: interaction.id,
    revision: interaction.revision,
    updated_at: messages.length ? messages[messages.length - 1].received_at : (encryptedResults.length ? encryptedResults[encryptedResults.length - 1].received_at : interaction.created_at),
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

async function loadInteraction(env, id) {
  return storage(env).get("interaction:" + id, { type: "json" });
}

async function saveInteraction(env, interaction) {
  await storage(env).put("interaction:" + interaction.id, JSON.stringify(interaction));
}

function storage(env) {
  return env && env.INTERACTION_KV;
}

function randomId(prefix) {
  return prefix + "_" + randomToken().slice(0, 32);
}

function randomToken() {
  const bytes = new Uint8Array(32);
  crypto.getRandomValues(bytes);
  return base64Url(bytes);
}

async function sha256(value) {
  const digest = await crypto.subtle.digest("SHA-256", new TextEncoder().encode(value));
  return Array.from(new Uint8Array(digest)).map((byte) => byte.toString(16).padStart(2, "0")).join("");
}

function base64Url(bytes) {
  let binary = "";
  for (const byte of bytes) binary += String.fromCharCode(byte);
  return btoa(binary).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
}

function base64UrlBytes(value) {
  const padded = value.replace(/-/g, "+").replace(/_/g, "/") + "===".slice((value.length + 3) % 4);
  const binary = atob(padded);
  return Uint8Array.from(binary, (character) => character.charCodeAt(0));
}

function json(value, status = 200) {
  return new Response(JSON.stringify(value, null, 2), {
    status,
    headers: { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store", "Referrer-Policy": "no-referrer" }
  });
}