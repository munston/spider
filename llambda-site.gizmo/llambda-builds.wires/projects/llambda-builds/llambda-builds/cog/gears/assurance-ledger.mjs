import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const requestedScope = process.argv[2] === "--scope" ? process.argv[3] : null;
const here = path.dirname(fileURLToPath(import.meta.url));
const rootIndex = process.argv.indexOf("--root");
let root = rootIndex >= 0 ? path.resolve(process.argv[rootIndex + 1]) : here;
while (!fs.existsSync(path.join(root, ".git")) && path.dirname(root) !== root) root = path.dirname(root);
const assuranceDir = path.resolve(here, "../../assurance");
const requirements = JSON.parse(fs.readFileSync(path.join(assuranceDir, "required-scopes.json"), "utf8"));
const ledgers = fs.readdirSync(assuranceDir).filter((name) => name.endsWith(".json") && name !== "required-scopes.json").map((name) => JSON.parse(fs.readFileSync(path.join(assuranceDir, name), "utf8")));
const selected = requestedScope ? ledgers.filter((ledger) => ledger.scope === requestedScope) : ledgers;

assert.ok(selected.length > 0, "no assurance ledger selected");
for (const ledger of selected) assert.equal(ledger.format, "LLAMBDA_ASSURANCE_LEDGER_V1");
if (!requestedScope) {
  const present = new Set(selected.map((ledger) => ledger.scope));
  for (const scope of requirements.required_scopes) assert.ok(present.has(scope), "missing required assurance scope: " + scope);
}

const decisions = selected.flatMap((ledger) => ledger.decisions || []);
const ids = decisions.map((decision) => decision.id);
assert.equal(new Set(ids).size, ids.length, "duplicate assurance decision id");
const markerIds = new Set();
const cogSources = [
  "llambda-site.gizmo/cloudflare.wires/projects/cloudflare/src/cloudflare/lib/Cloudflare.hs",
  "llambda-site.gizmo/llambda-builds.wires/projects/llambda-builds/llambda-builds/lib/LlambdaBuilds.hs"
].map((file) => fs.existsSync(path.join(root, file)) ? fs.readFileSync(path.join(root, file), "utf8") : "").join("\n");
let gearCount = 0;

for (const decision of decisions) {
  assert.match(decision.id, /^[A-Z][A-Z0-9-]+$/);
  assert.ok(Array.isArray(decision.artefacts) && decision.artefacts.length > 0, decision.id + " has no artefacts");
  assert.ok(typeof decision.cog_route === "string" && decision.cog_route.startsWith("cog-"), decision.id + " has no cog route");
  assert.ok(cogSources.includes(decision.cog_route), decision.id + " cog route is not exposed by go-is");
  assert.ok(Array.isArray(decision.gears) && decision.gears.length > 0, decision.id + " has zero gears");
  assert.ok(Array.isArray(decision.links) && decision.links.length > 0, decision.id + " has no gearbox links");
  assert.ok(decision.mutation && decision.mutation.gear && decision.mutation.remove_token && decision.mutation.expected, decision.id + " has no mutation proof");
  const gearNames = new Set(decision.gears.map((gear) => gear.name));
  assert.equal(gearNames.size, decision.gears.length, decision.id + " duplicates a gear name");
  const texts = new Map();
  for (const gear of decision.gears) {
    const absolute = path.join(root, gear.artefact);
    assert.ok(fs.existsSync(absolute), decision.id + " missing gear artefact " + gear.artefact);
    const text = fs.readFileSync(absolute, "utf8");
    texts.set(gear.name, text);
    for (const match of text.matchAll(/LLAMBDA-DESIGN:([A-Z][A-Z0-9-]+)/g)) markerIds.add(match[1]);
  }
  for (const artefact of decision.artefacts) assert.ok(fs.existsSync(path.join(root, artefact)), decision.id + " missing observable artefact " + artefact);
  for (const link of decision.links) {
    assert.ok(gearNames.has(link.left) && gearNames.has(link.right), decision.id + " link names an absent gear");
    assert.ok(Array.isArray(link.tokens) && link.tokens.length > 0, decision.id + " link has no mutual tokens");
    for (const token of link.tokens) {
      assert.ok(texts.get(link.left).includes(token), decision.id + " left gear lacks " + token);
      assert.ok(texts.get(link.right).includes(token), decision.id + " right gear lacks " + token);
    }
  }
  const mutationText = texts.get(decision.mutation.gear);
  assert.ok(mutationText, decision.id + " mutation gear is absent");
  const damaged = mutationText.replaceAll(decision.mutation.remove_token, "");
  const affected = decision.links.filter((link) => link.left === decision.mutation.gear || link.right === decision.mutation.gear);
  assert.ok(affected.length > 0, decision.id + " mutation does not touch a link");
  assert.ok(affected.some((link) => link.tokens.some((token) => !damaged.includes(token))), decision.id + " mutation is not detectable");
  gearCount += decision.gears.length;
}

for (const ledger of selected) assert.ok(gearCount >= ledger.minimum_gears, ledger.scope + " gear count fell below floor");
if (!requestedScope) assert.ok(gearCount >= requirements.minimum_total_gears, "global gear count fell below floor");
assert.deepEqual([...markerIds].sort(), [...new Set(ids)].sort(), "design marker and ledger IDs differ");

console.log("assurance-ledger:ok");
console.log("assurance-scope:" + (requestedScope || "global"));
console.log("decision-count:" + decisions.length);
console.log("gear-count:" + gearCount);
console.log("mutation-count:" + decisions.length);
