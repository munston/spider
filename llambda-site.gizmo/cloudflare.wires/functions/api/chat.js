const COMMAND_SURFACE = [
  { name: "submit-job", shape: "submit-job <goal>", description: "Queue a llambda-agent job." },
  { name: "swarm", shape: "swarm <goal>", description: "Fan work out through the agent lane surface." },
  { name: "status", shape: "status", description: "Inspect the current conversation or queued job state." },
  { name: "quit", shape: "quit", description: "Close an interactive Batman REPL session." }
];

export async function onRequestPost(context) {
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

  if (!present(payload.message)) {
    return json({ ok: false, error: "missing-message" }, 400);
  }

  const adapter = present(payload.adapter) ? payload.adapter.trim() : "batman-repl";
  const agent = present(payload.agent) ? payload.agent.trim() : "llambda-agent";
  const transcript = Array.isArray(payload.transcript) ? payload.transcript.slice(-24) : [];
  const command = detectCommand(payload.message);

  return json({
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

export async function onRequestGet() {
  return json({
    ok: true,
    endpoint: "chat",
    methods: ["POST"],
    auth: "Bearer Firebase ID token",
    agent: "llambda-agent",
    adapter: "batman-repl",
    commandSurface: COMMAND_SURFACE
  });
}

function detectCommand(message) {
  const trimmed = message.trim();
  const head = trimmed.split(/\s+/, 1)[0] || "";
  const matched = COMMAND_SURFACE.find((command) => command.name === head);
  return matched || { name: "prompt", shape: "<free-form prompt>", description: "Send a conversational prompt to llambda-agent." };
}

function pendingReply(agent, adapter, command) {
  return [
    agent + " is reachable through the web pane contract, but Atlas is not run by the hosted site.",
    "Adapter: " + adapter,
    "Matched surface: " + command.shape,
    "Execution model: install the signed Windows MSIX local connector and configure your own Nemotron API key locally.",
    "Next backend step: route this browser session to the user's local connector."
  ].join("\n");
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
