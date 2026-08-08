// The remote MCP server ChatGPT connects to.
//
// This is the Streamable HTTP transport: JSON-RPC 2.0 over HTTPS POST, which is
// what a remote MCP client can reach. The connector's own MCP endpoint on
// 127.0.0.1 is a different server for a different reader -- the browser -- and
// is unreachable from here by design. ChatGPT sees only what the user's browser
// has uploaded into their interaction.
//
// Authorisation is a bearer token the user minted by enabling ChatGPT access on
// their interaction page. Only the token's SHA-256 is stored, and it resolves to
// exactly one interaction, so a token grants read access to that interaction and
// to nothing else on the site.
//
// Everything exposed is read-only. There is deliberately no tool that lands a
// patch, writes to the interaction, or reaches the user's machine: ChatGPT
// proposes patches as content, and a human on the local side decides whether to
// land them.

import { loadEvents, sha256Hex, kv } from "./api/interaction.js";

const PROTOCOL_VERSION = "2024-11-05";
const SERVER_NAME = "llambda-interaction";
const SERVER_VERSION = "0.1.0";

export async function onRequestOptions() {
  return new Response(JSON.stringify({ ok: false, error: "mcp-endpoint-retired" }), { status: 410, headers: { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store" } });
  return new Response(null, { status: 204, headers: corsHeaders() });
}

// A GET here is how a person checks the endpoint is alive. The MCP transport
// itself is POST, so this only advertises, and never leaks interaction content.
export async function onRequestGet(context) {
  return new Response(JSON.stringify({ ok: false, error: "mcp-endpoint-retired" }), { status: 410, headers: { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store" } });
  return json(
    {
      ok: true,
      server: SERVER_NAME,
      transport: "streamable-http",
      protocolVersion: PROTOCOL_VERSION,
      auth: "Bearer token from your llambda interaction page",
      note: "POST JSON-RPC 2.0 to this URL. Enable ChatGPT access on your interaction to mint a token."
    },
    200
  );
}

export async function onRequestPost(context) {
  return new Response(JSON.stringify({ ok: false, error: "mcp-endpoint-retired" }), { status: 410, headers: { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store" } });
  let request = null;
  try {
    request = await context.request.json();
  } catch (_) {
    return rpc(rpcError(null, -32700, "parse error"), 400);
  }

  // A notification carries no id and takes no reply at all.
  const isNotification = request && typeof request === "object" && request.id === undefined;
  const id = request && request.id !== undefined ? request.id : null;
  const method = request && typeof request.method === "string" ? request.method : "";

  // initialize is answered before authorisation so a client can discover the
  // server and report a clean auth failure on the first real call instead of an
  // opaque one during handshake.
  if (method === "initialize") {
    return rpc(
      rpcResult(id, {
        protocolVersion: PROTOCOL_VERSION,
        capabilities: { tools: {} },
        serverInfo: { name: SERVER_NAME, version: SERVER_VERSION }
      })
    );
  }
  if (method === "ping") {
    return rpc(rpcResult(id, {}));
  }
  if (isNotification) {
    return new Response(null, { status: 204, headers: corsHeaders() });
  }

  const interactionId = await authorise(context);
  if (!interactionId) {
    return rpc(rpcError(id, -32001, "unauthorised: enable ChatGPT access on your llambda interaction"), 401);
  }

  if (method === "tools/list") {
    return rpc(rpcResult(id, { tools: TOOLS }));
  }
  if (method === "tools/call") {
    return callTool(context, id, request.params || {}, interactionId);
  }
  return rpc(rpcError(id, -32601, "method not found: " + method));
}

const TOOLS = [
  {
    name: "list_results",
    description:
      "List compile and landing results the user's local machine has uploaded to this llambda interaction. " +
      "Each result says whether the patch landed and compiled, and carries compiler diagnostics when it failed. " +
      "Use this to see whether a patch you proposed succeeded, and to read the errors if it did not.",
    inputSchema: {
      type: "object",
      properties: {
        only_failures: { type: "boolean", description: "Return only results that failed." },
        limit: { type: "number", description: "Maximum results to return, newest last." }
      },
      additionalProperties: false
    }
  },
  {
    name: "list_messages",
    description:
      "List messages the user left locally for you, as opposed to compile results. Read only.",
    inputSchema: { type: "object", properties: {}, additionalProperties: false }
  }
];

async function callTool(context, id, params, interactionId) {
  const name = params && typeof params.name === "string" ? params.name : "";
  const args = params && typeof params.arguments === "object" && params.arguments ? params.arguments : {};
  const events = await loadEvents(context.env, interactionId);

  if (name === "list_results") {
    let results = events.filter((event) => event.kind === "landing-result");
    if (args.only_failures === true) {
      results = results.filter((event) => event.ok === false);
    }
    const limit = Number.isFinite(args.limit) && args.limit > 0 ? Math.floor(args.limit) : results.length;
    return rpc(rpcResult(id, toolText(renderResults(results.slice(-limit)))));
  }
  if (name === "list_messages") {
    const messages = events.filter((event) => event.kind === "message");
    return rpc(rpcResult(id, toolText(renderMessages(messages))));
  }
  return rpc(rpcError(id, -32602, "unknown tool: " + name));
}

function renderResults(results) {
  if (!results.length) {
    return "No landing results have been uploaded to this interaction yet.";
  }
  return results
    .map((r) => {
      const head =
        r.at + "  " + (r.target || "unknown target") + "  agent " + (r.agent || "unknown") +
        (r.ok === true ? "  OK" : r.ok === false ? "  FAILED" : "  UNKNOWN") +
        (r.summary ? ": " + r.summary : "");
      const detail = (r.diagnostics || []).map((line) => "\n    " + line).join("");
      return head + detail;
    })
    .join("\n");
}

function renderMessages(messages) {
  if (!messages.length) {
    return "No messages have been uploaded to this interaction yet.";
  }
  return messages.map((m) => m.at + ": " + (m.text || m.summary || "")).join("\n");
}

// Resolve the bearer token to an interaction, by hash. A token is never stored
// in the clear, so a token that is not registered simply fails to resolve.
async function authorise(context) {
  const header = context.request.headers.get("Authorization") || "";
  if (!header.startsWith("Bearer ")) {
    return null;
  }
  const token = header.slice("Bearer ".length).trim();
  if (!token) {
    return null;
  }
  const store = kv(context.env);
  if (!store) {
    return null;
  }
  const digest = await sha256Hex(token);
  return await store.get("mcp:" + digest);
}

function toolText(body) {
  return { content: [{ type: "text", text: body }], isError: false };
}

function rpcResult(id, result) {
  return { jsonrpc: "2.0", id, result };
}

function rpcError(id, code, message) {
  return { jsonrpc: "2.0", id, error: { code, message } };
}

function rpc(body, status = 200) {
  return json(body, status);
}

function corsHeaders() {
  return {
    "Access-Control-Allow-Origin": "*",
    "Access-Control-Allow-Methods": "GET, POST, OPTIONS",
    "Access-Control-Allow-Headers": "Authorization, Content-Type",
    "Access-Control-Max-Age": "86400"
  };
}

function json(value, status = 200) {
  return new Response(JSON.stringify(value, null, 2), {
    status,
    headers: Object.assign(
      { "Content-Type": "application/json; charset=utf-8", "Cache-Control": "no-store" },
      corsHeaders()
    )
  });
}
