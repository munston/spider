// The user's chatboard: their interaction URL, readable by the agent.
//
// This is the address a user hands to an agent. The interaction id in the path
// is the capability: it is random and unguessable, and it is minted per account
// at first sign-in, so the URL is stable and belongs to exactly one person.
//
// Reading is gated on the user having enabled agent access on their interaction
// page. Before they enable it the URL returns 404, so an id that leaks before
// consent still shows nothing. Disabling closes it again.
//
// Two representations of the same thing: HTML for a person to look at, JSON for
// an agent to parse. Content negotiation picks by Accept header, and ?format=
// overrides for the common case of a fetcher that sends Accept: */*.

import { loadEvents } from "../api/interaction.js";

const RECENT_LIMIT = 50;

export async function onRequestGet(context) {
  return new Response(JSON.stringify({ ok: false, error: "plaintext-interaction-retired" }), { status: 410, headers: { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store" } });
  const id = context.params && context.params.id ? String(context.params.id) : "";
  const interaction = await loadInteraction(context.env, id);

  // Not found and not-enabled are deliberately the same answer. Distinguishing
  // them would confirm that an id exists to someone who should not have it.
  if (!interaction || !interaction.chatgptEnabled) {
    return notFound(wantsJson(context.request));
  }

  const events = await loadEvents(context.env, interaction.interactionId);
  const recent = events.slice(-RECENT_LIMIT).reverse();

  if (wantsJson(context.request)) {
    return json({
      ok: true,
      interactionId: interaction.interactionId,
      count: recent.length,
      messages: recent.map(toMessage)
    });
  }
  return html(renderBoard(interaction, recent));
}

// The agent reads this shape. Field names say what they are so a reader needs no
// schema: whether it compiled, what broke, and what the local side said.
function toMessage(event) {
  return {
    at: event.at || event.receivedAt || null,
    kind: event.kind || "landing-result",
    target: event.target || null,
    agent: event.agent || null,
    ok: typeof event.ok === "boolean" ? event.ok : null,
    summary: event.summary || event.text || "",
    diagnostics: Array.isArray(event.diagnostics) ? event.diagnostics : []
  };
}

async function loadInteraction(env, id) {
  if (!/^[a-f0-9]{8,64}$/.test(id)) {
    return null;
  }
  const store = env && env.INTERACTION_KV ? env.INTERACTION_KV : null;
  if (!store) {
    return null;
  }
  const raw = await store.get("interaction:" + id);
  if (!raw) {
    return null;
  }
  try {
    return JSON.parse(raw);
  } catch (_) {
    return null;
  }
}

function wantsJson(request) {
  const url = new URL(request.url);
  const format = (url.searchParams.get("format") || "").toLowerCase();
  if (format === "json") {
    return true;
  }
  if (format === "html") {
    return false;
  }
  const accept = request.headers.get("Accept") || "";
  return accept.includes("application/json") && !accept.includes("text/html");
}

function renderBoard(interaction, recent) {
  const rows = recent.length
    ? recent.map(renderRow).join("\n")
    : "<li class=\"empty\">Nothing reported yet. Upload results from your interaction page.</li>";
  return [
    "<!doctype html>",
    "<html>",
    "<head>",
    "  <meta charset=\"utf-8\">",
    "  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    "  <title>llambda chatboard</title>",
    "  <link rel=\"stylesheet\" href=\"/static/site.css\">",
    "</head>",
    "<body>",
    "<main>",
    "  <h1>llambda chatboard</h1>",
    "  <p>Recent reports from the local machine, newest first.</p>",
    "  <ul class=\"chatboard\">",
    rows,
    "  </ul>",
    "  <p class=\"foot\">Machine-readable: add <code>?format=json</code> to this URL.</p>",
    "</main>",
    "</body>",
    "</html>"
  ].join("\n");
}

function renderRow(event) {
  const verdict = event.ok === true ? "OK" : event.ok === false ? "FAILED" : "";
  const head = [event.at, event.target, event.agent ? "agent " + event.agent : "", verdict]
    .filter((part) => part)
    .map(escapeHtml)
    .join(" &middot; ");
  const summary = escapeHtml(event.summary || event.text || "");
  const diagnostics = (event.diagnostics || [])
    .map((line) => "      <pre>" + escapeHtml(line) + "</pre>")
    .join("\n");
  return [
    "    <li class=\"" + (event.ok === false ? "failed" : "ok") + "\">",
    "      <div class=\"head\">" + head + "</div>",
    "      <div class=\"summary\">" + summary + "</div>",
    diagnostics,
    "    </li>"
  ]
    .filter((part) => part)
    .join("\n");
}

// Everything rendered here came from an upload. It is escaped on the way out so
// a diagnostic containing markup is shown as text rather than becoming markup.
function escapeHtml(value) {
  return String(value === null || value === undefined ? "" : value)
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;")
    .replace(/'/g, "&#39;");
}

function notFound(asJson) {
  if (asJson) {
    return json({ ok: false, error: "not-found" }, 404);
  }
  return new Response("<!doctype html><html><body><h1>Not found</h1></body></html>", {
    status: 404,
    headers: { "Content-Type": "text/html; charset=utf-8", "Cache-Control": "no-store" }
  });
}

function html(body, status = 200) {
  return new Response(body, {
    status,
    headers: { "Content-Type": "text/html; charset=utf-8", "Cache-Control": "no-store" }
  });
}

function json(value, status = 200) {
  return new Response(JSON.stringify(value, null, 2), {
    status,
    headers: {
      "Content-Type": "application/json; charset=utf-8",
      "Cache-Control": "no-store",
      "Access-Control-Allow-Origin": "*"
    }
  });
}
