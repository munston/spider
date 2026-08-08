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
  const totalBytes =
    blocks.datatypeBytes +
    blocks.statefulBytes +
    blocks.parametricBytes +
    blocks.parametersBytes;
  const compute = estimateCompute(payload.mode, matrixSize, totalBytes);
  const requestedResult =
    payload.mode === "bore-analyze"
      ? { type: "bore-analyze", expectedArtifact: "starship-bore-analyze.txt" }
      : { type: "matrix-test", matrixSize, expectedArtifact: "matrix-test-summary.json" };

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

export async function onRequestGet() {
  return json({
    ok: true,
    endpoint: "car-test",
    methods: ["POST"],
    acceptedModes: ["bore-analyze", "matrix-test"],
    acceptedMatrixSizes: ["smoke", "standard", "wide"]
  });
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

function estimateCompute(mode, matrixSize, totalBytes) {
  const compileUnits = Math.max(1, Math.ceil(totalBytes / 4096));
  const runUnits =
    mode === "bore-analyze"
      ? 25
      : matrixRunUnits(matrixSize);
  return {
    unit: "llambda-compute-unit",
    compileUnits,
    runUnits,
    totalUnits: compileUnits + runUnits,
    billable: false,
    basis:
      mode === "bore-analyze"
        ? "one generated car compile plus one bore analysis run"
        : "one generated car compile plus matrix scenario sweep"
  };
}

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
