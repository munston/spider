// A shared interaction's landing results as a plain readable page.
//
// The JSON at /api/interactions?share=... already carries this, but retrieval
// agents routinely refuse it: they follow HTML and drop application/json, and
// several treat an /api/ path as non-content. The browser report page is no
// better for them, because it ships an empty shell and decrypts in the client,
// so a fetcher that does not run WebCrypto sees only "Decrypting compilation
// reports...".
//
// This route serves the same bytes readShared already exposes, rendered as
// text/html so an ordinary fetch can read it. It is deliberately not a new
// disclosure: the signed messages it prints are the ones sharedView already
// returns in clear to any holder of the token. Encrypted results are not
// touched here, and no decryption key is ever accepted or required.
import { readShared } from "./api/interactions.js";

export async function onRequestGet(context) {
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

// One landing, flattened. Reports the recorded outcome rather than inferring
// it: a result that landed but failed to compile is a distinct state from one
// that never landed, and the diagnostics belong to whichever it was.
function renderLanding(message) {
  let result;
  try {
    result = JSON.parse(message.text);
  } catch (_) {
    return "result: unreadable payload in message " + String(message.id);
  }
  const diagnostics = Array.isArray(result.diagnostics) ? result.diagnostics : [];
  const outcome = result.ok === true ? "OK" : result.land_ok === true ? "LANDED, BUILD FAILED" : "FAILED";
  const lines = [
    "patch:       " + String(result.patch_id || "unknown"),
    "result:      " + String(result.id),
    "outcome:     " + outcome,
    "summary:     " + String(result.summary || ""),
    "target:      " + String(result.target || ""),
    "agent:       " + String(result.agent || ""),
    "at:          " + String(result.at || ""),
    "land_ok:     " + String(result.land_ok),
    "build_ok:    " + String(result.build_ok),
    "diagnostics: " + (diagnostics.length ? "" : "(none)")
  ];
  for (const diagnostic of diagnostics) {
    const rendered = typeof diagnostic === "string" ? diagnostic : JSON.stringify(diagnostic);
    for (const line of String(rendered).split("\n")) lines.push("  " + line);
  }
  return lines.join("\n");
}

function page(title, body, status) {
  const html =
    "<!doctype html>\n<html><head><meta charset=\"utf-8\">" +
    "<meta name=\"robots\" content=\"noindex,nofollow,noarchive\">" +
    "<meta name=\"referrer\" content=\"no-referrer\">" +
    "<title>" + escapeHtml(title) + "</title></head><body>\n" +
    "<h1>" + escapeHtml(title) + "</h1>\n<pre>" + escapeHtml(body) + "</pre>\n</body></html>\n";
  return new Response(html, {
    status,
    headers: {
      "Content-Type": "text/html; charset=utf-8",
      "Cache-Control": "no-store",
      "Referrer-Policy": "no-referrer"
    }
  });
}

function escapeHtml(value) {
  return String(value)
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;");
}
