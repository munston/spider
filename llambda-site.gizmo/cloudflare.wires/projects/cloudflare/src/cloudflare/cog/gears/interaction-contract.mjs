import assert from "node:assert/strict";
import cryptoModule from "node:crypto";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

if (!globalThis.crypto) globalThis.crypto = cryptoModule.webcrypto;
const here = path.dirname(fileURLToPath(import.meta.url));
const wireRoot = path.resolve(here, "../../../../../..");
const apiPath = path.join(wireRoot, "functions", "api", "interactions.js");
const api = await import(new URL("file:///" + apiPath.replaceAll("\\", "/")));

class MemoryKv {
  constructor() { this.values = new Map(); }
  async get(key, options) { const value = this.values.get(key); return value === undefined ? null : options && options.type === "json" ? JSON.parse(value) : value; }
  async put(key, value) { this.values.set(key, String(value)); }
  async delete(key) { this.values.delete(key); }
}

const checks = [];
function pass(name) { checks.push(name); console.log("gear:" + name + ":ok"); }
async function body(response) { return JSON.parse(await response.text()); }
function b64(bytes) { return Buffer.from(bytes).toString("base64url"); }
function request(action, extra = {}, origin = "https://llambda.net") {
  return new Request("https://llambda.net/api/interactions", { method: "POST", headers: { "Content-Type": "application/json", "Origin": origin }, body: JSON.stringify({ action, ...extra }) });
}

const kv = new MemoryKv();
const env = { INTERACTION_KV: kv };
const claims = { uid: "owner-a", email: "owner@example.test" };
const first = await api.ensureInteraction(env, claims);
assert.equal(first.id, (await api.ensureInteraction(env, claims)).id);
assert.notEqual(first.id, (await api.ensureInteraction(env, { uid: "owner-b" })).id);
pass("authenticated-owner-stability");

let response = await api.onRequestPost({ request: request("ensure", {}, "https://evil.example"), env });
assert.equal(response.status, 403); assert.equal((await body(response)).error, "unauthorized-origin");
response = await api.onRequestPost({ request: request("ensure"), env });
assert.equal(response.status, 401); assert.equal((await body(response)).error, "auth-required");
pass("forbidden-auth-and-origin");

response = await api.onVerifiedPost({ request: request("ensure"), env }, claims);
assert.equal(response.status, 200); assert.equal((await body(response)).interaction.id, first.id);
assert.equal((await api.onVerifiedPost({ request: request("ensure"), env: {} }, claims)).status, 503);
pass("authenticated-dispatch-and-storage");

const keyPair = await crypto.subtle.generateKey("Ed25519", true, ["sign", "verify"]);
const publicKey = b64(await crypto.subtle.exportKey("raw", keyPair.publicKey));
response = await api.registerConnectorKey(env, first, { public_key: publicKey });
assert.equal((await body(response)).duplicate, false);
const revisionAfterKey = first.revision;
response = await api.registerConnectorKey(env, first, { public_key: publicKey });
assert.equal((await body(response)).duplicate, true); assert.equal(first.revision, revisionAfterKey);
pass("connector-key-registration-idempotency");

async function signedMessage(id, text) {
  const message = { schema: "LLAMBDA_SIGNED_MESSAGE_V1", id, interaction_id: first.id, at: "2026-08-09T08:55:00Z", kind: "landing-result", text, public_key: publicKey, signature: "" };
  message.signature = b64(await crypto.subtle.sign("Ed25519", keyPair.privateKey, new TextEncoder().encode(api.canonicalMessage(message))));
  return message;
}
const diagnostic = "BadOnPurpose.hs:4:31: error: Couldn't match type '[Char]' with 'Int'";
const message = await signedMessage(1, JSON.stringify({ ok: false, summary: "compile failed", diagnostics: [diagnostic] }));
response = await api.uploadMessage(env, first, { message }); assert.equal((await body(response)).stored.verified, true);
const revisionAfterMessage = first.revision;
response = await api.uploadMessage(env, first, { message }); assert.equal((await body(response)).duplicate, true); assert.equal(first.revision, revisionAfterMessage);
response = await api.uploadMessage(env, first, { message: await signedMessage(1, "conflicting body") }); assert.equal(response.status, 409);
response = await api.uploadMessage(env, first, { message: { ...message, id: 2, text: "tampered" } }); assert.equal(response.status, 400);
pass("ed25519-valid-tamper-and-conflict");

const encrypted = { schema: "LLAMBDA_ENCRYPTED_RESULT_V1", alg: "A256GCM", iv: "AAAAAAAAAAAAAAAA", ciphertext: "AQIDBA" };
response = await api.uploadResult(env, first, { result_id: "result-1", result: encrypted }); assert.equal(response.status, 200);
const resultRevision = first.revision;
response = await api.uploadResult(env, first, { result_id: "result-1", result: encrypted }); assert.equal((await body(response)).duplicate, true); assert.equal(first.revision, resultRevision);
assert.equal((await api.uploadResult(env, first, { result_id: "result-1", result: { ...encrypted, ciphertext: "BQYH" } })).status, 409);
assert.equal((await api.uploadResult(env, first, { result_id: "bad", result: { ...encrypted, extra: true } })).status, 400);
pass("encrypted-schema-idempotency-and-conflict");

response = await api.enableShare({ request: request("enable-share"), env }, first);
const shareOne = (await body(response)).share_url.split("share=")[1];
const shared = (await body(await api.readShared(env, shareOne))).interaction;
assert.equal(shared.messages[0].text.includes(diagnostic), true); assert.equal(Object.hasOwn(shared, "results"), false);
const verifyKey = await crypto.subtle.importKey("raw", Buffer.from(shared.connector.public_key, "base64url"), "Ed25519", false, ["verify"]);
assert.equal(await crypto.subtle.verify("Ed25519", verifyKey, Buffer.from(shared.messages[0].signature, "base64url"), new TextEncoder().encode(api.canonicalMessage(shared.messages[0]))), true);
pass("agent-readable-verified-diagnostics");

response = await api.enableShare({ request: request("enable-share"), env }, first);
const shareTwo = (await body(response)).share_url.split("share=")[1];
assert.notEqual(shareOne, shareTwo); assert.equal((await api.readShared(env, shareOne)).status, 404); assert.equal((await api.readShared(env, shareTwo)).status, 200);
await api.disableShare(env, first); assert.equal((await api.readShared(env, shareTwo)).status, 404);
pass("share-rotation-and-revocation");

const generator = fs.readFileSync(path.join(wireRoot, "projects", "cloudflare", "src", "cloudflare", "lib", "Cloudflare", "Site", "Generate.hs"), "utf8");
const chatText = new TextDecoder("utf-8", { fatal: false }).decode(fs.readFileSync(path.join(wireRoot, "public", "static", "chat.js")));
for (const token of ["upload-message", "upload-result", "/messages/", "/results/", "resultAck.ok", "register-connector-key"]) { assert.ok(generator.includes(token)); assert.ok(chatText.includes(token)); }
assert.ok(chatText.indexOf("upload-message") < chatText.indexOf("/messages/")); assert.ok(chatText.indexOf("upload-result") < chatText.indexOf("/results/"));
for (const token of ["Waiting for a patch", "result.interaction_id === interaction.id", "report.interaction_id === interaction.id"]) { assert.ok(generator.includes(token)); assert.ok(chatText.includes(token)); }
pass("source-generated-relay-coherence");

const manifest = JSON.parse(fs.readFileSync(path.join(wireRoot, "public", "install", "llambda-local-connector.msix.manifest.json"), "utf8").replace(/^\uFEFF/, ""));
const chunks = manifest.chunks.map((chunk) => fs.readFileSync(path.join(wireRoot, "public", "install", "llambda-local-connector.msix.chunks", chunk.name)));
assert.equal(chunks.reduce((sum, chunk) => sum + chunk.length, 0), manifest.bytes);
assert.equal(cryptoModule.createHash("sha256").update(Buffer.concat(chunks)).digest("hex"), manifest.sha256.toLowerCase());
const installer = fs.readFileSync(path.join(wireRoot, "public", "install", "llambda-local-connector-install.ps1"), "utf8");
assert.ok(installer.indexOf("hash mismatch") < installer.indexOf("certutil.exe -addstore")); assert.ok(installer.includes(manifest.sha256));
pass("package-manifest-chunk-integrity");

const packageScript = fs.readFileSync(path.join(wireRoot, "scripts", "package-local-connector.bat"), "utf8");
const verifier = fs.readFileSync(path.join(wireRoot, "scripts", "verify-user-package.ps1"), "utf8");
for (const name of ["llambda-local-connector.exe", "llambda-micron.exe"]) { assert.ok(packageScript.includes("copy_payload") && packageScript.includes(name)); assert.ok(verifier.includes("$required") && verifier.includes(name)); }
for (const name of ["atlas.exe", "nemotron.exe", "elliot.exe", "gizmo-runtime.exe"]) { assert.ok(packageScript.includes("non-broker binary") && packageScript.includes(name)); assert.ok(verifier.includes("$forbiddenBins") && verifier.includes(name)); }
for (const token of ["CONNECTOR_VERSION", "connector-source-version.txt", "connector-payload-version.txt", "-Version \"%CONNECTOR_VERSION%\""]) assert.ok(packageScript.includes(token));
assert.equal(/-Version \"\d+\.\d+\.\d+\.\d+\"/.test(packageScript), false);
const collectionDeploy = fs.readFileSync(path.resolve(wireRoot, "..", "..", "deploy-site.bat"), "utf8");
for (const token of ["rwat-version.exe", "bump-and-stamp", "installer.bat", "INSTALLED_VERSION", "RELEASE_VERSION"]) assert.ok(collectionDeploy.includes(token));
pass("connector-version-publication-provenance");
const deploy = fs.readFileSync(path.join(wireRoot, "scripts", "deploy-site.bat"), "utf8");
const wrapper = fs.readFileSync(path.join(wireRoot, "scripts", "deploy-llambda-site.bat"), "utf8");
assert.equal(deploy.includes("installer.bat"), false);
for (const stage of ["package-local-connector.bat", "--check-proforma", "--generate-site", "--deploy-site"]) assert.ok(deploy.includes(stage));
assert.equal(/C:\\Users\\/i.test(wrapper), false);
pass("package-and-deployment-seams");

console.log("llambda-site-behavior-cog:ok");
console.log("gear-count:" + checks.length);
