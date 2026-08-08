export async function onRequestGet(context) {
  return connectorResponse(context, true);
}

export async function onRequestHead(context) {
  return connectorResponse(context, false);
}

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
    "Content-Disposition": "attachment; filename=\"llambda-local-connector.msix\"",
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
            if (part.done) { break; }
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
