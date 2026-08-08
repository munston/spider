// The user's llambda interaction: the shared layer between the local machine
// and ChatGPT.
//
// The boundary this enforces is the whole point of the design. The local
// connector never talks to llambda; the browser does, carrying the user's
// Firebase session. ChatGPT never talks to the connector; it reads this
// interaction over MCP, and only once the user has enabled that access. So a
// compile result travels: connector -> browser (127.0.0.1) -> here -> ChatGPT.
//
// Nothing here can reach the user's machine, and nothing ChatGPT does can reach
// it either. That asymmetry is deliberate and should not be "fixed" by adding an
// outbound call from this Worker to a local connector.

import { verifyFirebaseToken, accountIdFor } from "./save-token.js";

const INTERACTION_TYPE = "llambda-interaction-v1";

// An interaction keeps a bounded history. It is a working surface for an agent
// mid-task, not an audit log, and an unbounded KV value eventually stops being
// writable at all.
const MAX_EVENTS = 200;

export async function onRequestGet(context) {
  return new Response(JSON.stringify({ ok: false, error: "interaction-endpoint-retired" }), { status: 410, headers: { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store" } });
  const authorised = await authorise(context);
  if (!authorised.ok) {
    return json({ ok: false, error: authorised.error }, authorised.status);
  }
  const record = await ensureInteraction(context.env, authorised.claims);
  const events = await loadEvents(context.env, record.interactionId);
  return json({ ok: true, interaction: publicView(record, context.request), events });
}

export async function onRequestPost(context) {
  return new Response(JSON.stringify({ ok: false, error: "interaction-endpoint-retired" }), { status: 410, headers: { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store" } });
  const authorised = await authorise(context);
  if (!authorised.ok) {
    return json({ ok: false, error: authorised.error }, authorised.status);
  }

  let payload = {};
  try {
    payload = await context.request.json();
  } catch (_) {
    payload = {};
  }

  const record = await ensureInteraction(context.env, authorised.claims);
  const action = present(payload.action) ? payload.action.trim() : "status";

  if (action === "status") {
    const events = await loadEvents(context.env, record.interactionId);
    return json({ ok: true, interaction: publicView(record, context.request), events });
  }
  if (action === "upload") {
    return uploadEvents(context, record, payload);
  }
  if (action === "enable-chatgpt") {
    return enableChatgpt(context, record);
  }
  if (action === "disable-chatgpt") {
    return disableChatgpt(context, record);
  }
  return json(
    { ok: false, error: "unknown-action", allowed: ["status", "upload", "enable-chatgpt", "disable-chatgpt"] },
    400
  );
}

async function authorise(context) {
  const auth = context.request.headers.get("Authorization") || "";
  if (!auth.startsWith("Bearer ")) {
    return { ok: false, error: "auth-required", status: 401 };
  }
  const verification = await verifyFirebaseToken(auth.slice("Bearer ".length).trim(), context.env);
  if (!verification.ok) {
    return { ok: false, error: verification.error, status: 401 };
  }
  return { ok: true, claims: verification.claims };
}

// The interaction id is minted once and then stable, so the URL a user is given
// at signup keeps working. It is random rather than derived from the account:
// a derived id would be guessable from an email address, and this id is what an
// MCP token is bound to.
async function ensureInteraction(env, claims) {
  const accountId = accountIdFor(claims);
  const existingId = await kvGet(env, "interaction:account:" + accountId);
  if (existingId) {
    const record = await kvGetJson(env, "interaction:" + existingId);
    if (record) {
      return record;
    }
  }
  const interactionId = randomId(24);
  const record = {
    type: INTERACTION_TYPE,
    interactionId,
    accountId,
    uid: claims.uid,
    email: claims.email || null,
    createdAt: new Date().toISOString(),
    chatgptEnabled: false
  };
  await kvPut(env, "interaction:" + interactionId, JSON.stringify(record));
  await kvPut(env, "interaction:account:" + accountId, interactionId);
  return record;
}

// Results arrive from the browser, which read them from the local connector.
// Their shape is fixed by the connector so the page never has to interpret
// compiler output; it only has to carry it.
async function uploadEvents(context, record, payload) {
  const incoming = Array.isArray(payload.events) ? payload.events : [];
  if (!incoming.length) {
    return json({ ok: false, error: "no-events" }, 400);
  }
  const now = new Date().toISOString();
  const accepted = incoming.slice(0, MAX_EVENTS).map((event) => normaliseEvent(event, now));
  const existing = await loadEvents(context.env, record.interactionId);
  const merged = existing.concat(accepted).slice(-MAX_EVENTS);
  await kvPut(context.env, eventsKey(record.interactionId), JSON.stringify(merged));
  return json({ ok: true, accepted: accepted.length, total: merged.length });
}

// Uploaded content is treated as data, never as instruction. Fields are copied
// by name into a known shape and everything else is dropped, so a result cannot
// smuggle extra keys through to whatever renders or reads it later.
function normaliseEvent(event, receivedAt) {
  const source = event && typeof event === "object" ? event : {};
  const kind = present(source.kind) ? source.kind.trim() : "landing-result";
  return {
    kind,
    receivedAt,
    at: present(source.at) ? source.at : receivedAt,
    collection: present(source.collection) ? source.collection : null,
    target: present(source.target) ? source.target : null,
    agent: present(source.agent) ? source.agent : null,
    ok: typeof source.ok === "boolean" ? source.ok : null,
    summary: present(source.summary) ? source.summary : "",
    diagnostics: Array.isArray(source.diagnostics)
      ? source.diagnostics.filter((line) => typeof line === "string").slice(0, 10)
      : [],
    text: present(source.text) ? source.text : null
  };
}

// Enabling ChatGPT mints a bearer token bound to this interaction. It is shown
// once, here, because the user has to paste it into ChatGPT's connector setup;
// only its hash is kept, so a leak of the stored record does not yield a
// working credential.
async function enableChatgpt(context, record) {
  const token = randomId(48);
  const digest = await sha256Hex(token);
  await kvPut(context.env, "mcp:" + digest, record.interactionId);
  const updated = Object.assign({}, record, {
    chatgptEnabled: true,
    chatgptTokenHash: digest,
    chatgptEnabledAt: new Date().toISOString()
  });
  await kvPut(context.env, "interaction:" + record.interactionId, JSON.stringify(updated));
  return json({
    ok: true,
    action: "enable-chatgpt",
    interaction: publicView(updated, context.request),
    mcp: {
      url: originOf(context.request) + "/mcp",
      token,
      note: "Add this as an MCP connector in ChatGPT. The token is shown once and grants read-only access to this interaction."
    }
  });
}

async function disableChatgpt(context, record) {
  if (record.chatgptTokenHash) {
    await kvDelete(context.env, "mcp:" + record.chatgptTokenHash);
  }
  const updated = Object.assign({}, record, {
    chatgptEnabled: false,
    chatgptTokenHash: null,
    chatgptDisabledAt: new Date().toISOString()
  });
  await kvPut(context.env, "interaction:" + record.interactionId, JSON.stringify(updated));
  return json({ ok: true, action: "disable-chatgpt", interaction: publicView(updated, context.request) });
}

// The token hash never leaves the Worker.
//
// boardUrl is the address an agent is given. The id in it is the capability, so
// it is only useful once the user has enabled access -- /i/<id> answers 404
// until then, and again after they disable it.
function publicView(record, request) {
  return {
    interactionId: record.interactionId,
    url: originOf(request) + "/interaction.html",
    boardUrl: originOf(request) + "/i/" + record.interactionId,
    boardJsonUrl: originOf(request) + "/i/" + record.interactionId + "?format=json",
    email: record.email || null,
    createdAt: record.createdAt,
    chatgptEnabled: Boolean(record.chatgptEnabled),
    mcpUrl: originOf(request) + "/mcp"
  };
}

export function eventsKey(interactionId) {
  return "interaction:" + interactionId + ":events";
}

export async function loadEvents(env, interactionId) {
  const raw = await kvGet(env, eventsKey(interactionId));
  if (!raw) {
    return [];
  }
  try {
    const parsed = JSON.parse(raw);
    return Array.isArray(parsed) ? parsed : [];
  } catch (_) {
    return [];
  }
}

export function originOf(request) {
  try {
    return new URL(request.url).origin;
  } catch (_) {
    return "https://llambda.net";
  }
}

export async function sha256Hex(value) {
  const bytes = new TextEncoder().encode(value);
  const digest = await crypto.subtle.digest("SHA-256", bytes);
  return [...new Uint8Array(digest)].map((b) => b.toString(16).padStart(2, "0")).join("");
}

// A pseudo-random id, from the platform CSPRNG.
//
// The id in a user's URL is the capability that protects their board, so it has
// to be unguessable rather than merely unique. crypto.getRandomValues is the
// cryptographic generator; Math.random is not and must never be used here.
// Each hex character carries 4 bits, so the 24-character interaction id is 96
// bits and the 48-character token is 192.
function randomId(hexLength) {
  const bytes = new Uint8Array(Math.ceil(hexLength / 2));
  crypto.getRandomValues(bytes);
  return [...bytes]
    .map((b) => b.toString(16).padStart(2, "0"))
    .join("")
    .slice(0, hexLength);
}

export function kv(env) {
  return env && env.INTERACTION_KV ? env.INTERACTION_KV : null;
}

async function kvGet(env, key) {
  const store = kv(env);
  return store ? store.get(key) : null;
}

async function kvGetJson(env, key) {
  const raw = await kvGet(env, key);
  if (!raw) {
    return null;
  }
  try {
    return JSON.parse(raw);
  } catch (_) {
    return null;
  }
}

async function kvPut(env, key, value) {
  const store = kv(env);
  if (!store) {
    throw new Error("INTERACTION_KV is not bound");
  }
  await store.put(key, value);
}

async function kvDelete(env, key) {
  const store = kv(env);
  if (store) {
    await store.delete(key);
  }
}

function present(value) {
  return typeof value === "string" && value.trim().length > 0;
}

function json(value, status = 200) {
  return new Response(JSON.stringify(value, null, 2), {
    status,
    headers: { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store" }
  });
}
