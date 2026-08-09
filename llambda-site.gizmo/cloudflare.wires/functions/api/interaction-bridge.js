// The browser-side bridge, served as a module the interaction page imports.
//
// This is the only thing that touches both sides. It reads landing results from
// the local connector on 127.0.0.1, posts them into the user's authenticated
// llambda interaction, and acknowledges them locally so a reload cannot upload
// the same result twice. Both halves run in the user's browser, under the
// user's session, on the user's machine.
//
// It is served from a function rather than written as a static asset so the
// connector origin and the endpoint paths stay in one place with the Worker code
// that consumes them.

const MODULE = `
const CONNECTOR = "http://127.0.0.1:48731";

// A connector that is not running is the normal case, not an error worth
// shouting about: the user may simply not have started it yet.
export async function connectorHealth() {
  try {
    const response = await fetch(CONNECTOR + "/health", { mode: "cors" });
    if (!response.ok) return { running: false };
    return { running: true, health: await response.json() };
  } catch (_) {
    return { running: false };
  }
}

// Results the connector has not yet seen acknowledged.
export async function pendingResults() {
  const response = await fetch(CONNECTOR + "/results", { mode: "cors" });
  if (!response.ok) throw new Error("connector returned " + response.status);
  const body = await response.json();
  return Array.isArray(body.results) ? body.results : [];
}

async function acknowledge(id) {
  await fetch(CONNECTOR + "/results/" + id + "/ack", { method: "POST", mode: "cors" });
}

// Carry everything pending up to the interaction, then acknowledge locally.
//
// Acknowledgement happens only after the upload is accepted, so a failed upload
// leaves the result pending and it is retried next time rather than lost.
export async function syncResults(idToken) {
  const pending = await pendingResults();
  if (!pending.length) return { uploaded: 0 };

  const events = pending.map((r) => ({
    kind: "landing-result",
    at: r.at,
    collection: r.collection,
    target: r.target,
    agent: r.agent,
    ok: r.ok,
    summary: r.summary,
    diagnostics: r.diagnostics
  }));

  const response = await fetch("/api/interaction", {
    method: "POST",
    headers: { "Authorization": "Bearer " + idToken, "Content-Type": "application/json" },
    body: JSON.stringify({ action: "upload", events })
  });
  if (!response.ok) throw new Error("upload failed: " + response.status);

  for (const result of pending) {
    await acknowledge(result.id);
  }
  return { uploaded: pending.length };
}

export async function interactionStatus(idToken) {
  const response = await fetch("/api/interaction", {
    headers: { "Authorization": "Bearer " + idToken }
  });
  if (!response.ok) throw new Error("interaction status failed: " + response.status);
  return await response.json();
}

export async function enableChatgpt(idToken) {
  const response = await fetch("/api/interaction", {
    method: "POST",
    headers: { "Authorization": "Bearer " + idToken, "Content-Type": "application/json" },
    body: JSON.stringify({ action: "enable-chatgpt" })
  });
  if (!response.ok) throw new Error("enable failed: " + response.status);
  return await response.json();
}

export async function disableChatgpt(idToken) {
  const response = await fetch("/api/interaction", {
    method: "POST",
    headers: { "Authorization": "Bearer " + idToken, "Content-Type": "application/json" },
    body: JSON.stringify({ action: "disable-chatgpt" })
  });
  if (!response.ok) throw new Error("disable failed: " + response.status);
  return await response.json();
}
`;

export async function onRequestGet() {
  return new Response("// retired: use /static/chat.js with /api/interactions\n", {
    status: 410,
    headers: {
      "Content-Type": "text/javascript; charset=utf-8",
      "Cache-Control": "no-store"
    }
  });
}
