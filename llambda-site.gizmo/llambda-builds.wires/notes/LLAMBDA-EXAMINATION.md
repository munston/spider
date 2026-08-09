# Llambda full logical examination

## Shared plan locations

Accelerator (multi-agent slot plan):

`forks/accelerators/llambda-site/llambda-builds/llambda-full-verification.json`

Grok Build workflow (other agents may assist):

`.grok/workflows/llambda-full-examination.rhai`

Inventory is also emitted live by:

`llambda-builds cog-exam-inventory`

Callsign is the coordination channel. Handles: ed=Bluejay, edd=Kestrel, eddy=Merlin.

## Rule

Every design decision that maps to a testable artefact needs a cog. Every cog needs
component gears across the real implementation so a mock of one surface fails
coherency. Reachability alone is not proof.

### Every gear must be load-bearing

Coherency is a statement about tokens, not about gears. A gear can be declared,
loaded and counted while no link constrains it, and such a gear defends nothing:
the implementation behind it could be swapped for a mock and the gearbox would
still report coherent. So the probe blanks each gear in turn and requires the
coherence-failure count to rise. A gear that survives its own erasure is named as
inert and the cog fails.

Blank rather than delete. A deleted gear fails its links for the trivial reason
that it is absent; a blanked one is still present and still looked up, so what
fails is the token agreement itself, which is what the decision actually asserts.
Compare against the live baseline rather than against zero, or a gearbox that
already has failures makes every gear look load-bearing.

This is `gearboxEveryGearLoadBearing` in `LlambdaBuilds.Gearbox.Mutation`, reported
as `site-gears-inert` and `site-every-gear-load-bearing`. Apply the same rule to
the connector and governance gearboxes; the module is generic over any gearbox.

A check that cannot fail is itself a mock, so prove the probe has teeth before
trusting it: append a gear no link mentions and confirm it is reported inert by
name. That was done for the site gearbox and the decoy was caught.

## Lane ownership (slot 1 and following)

| Agent | Handle | Track | Owned paths |
|-------|--------|-------|-------------|
| ed | Bluejay | Connector, watcher, envelopes, origin proof | `llambda-site.gizmo/aws-host.wires/projects/aws-host/local-connector/` |
| edd | Kestrel | Micron, Elliot, OperationsHost governance | `llambda-site.gizmo/llambda-micron.wires/`, `machine.gizmo/gizmos-and-gadgets.wires/projects/operations-hs/` |
| eddy | Merlin | Site, auth, browser relay, packaging, deploy | `llambda-site.gizmo/cloudflare.wires/`, `llambda-site.gizmo/llambda-builds.wires/` |

## Stages (accelerator slots)

1. Inventory decisions, artefacts, cogs, gears, seams
2. Envelope, authorization, signature, schema contracts
3. Connector watcher, landing, build, result, acknowledgement
4. Micron governance, lane, collision, scratchpad, promotion, build
5. Browser relay, interaction auth, inbox, agent-readable diagnostics
6. Packaging, deployment, clean-machine lifecycle, security negatives
7. Mutation-resistant go-is and end-to-end acceptance

## Eddy examination cogs (llambda-builds)

| Cog | Proves |
|-----|--------|
| `cog-exam-inventory` | Decision map complete for eddy track; peer placeholders listed |
| `cog-exam-site-gears` | Gear floor, mutual-token coherency, mock mutation detection |
| `cog-exam-artefacts` | Inventory paths exist on disk |
| `cog-exam-ship-inputs` | Ship required files and dirs are real |

## Component gears (site gearbox)

proforma ↔ generate ↔ auth ↔ crypto ↔ interactions API ↔ chat loopback ↔ bridge ↔ ship strip ↔ local verify.

Run from a collection root:

```
llambda-builds.exe cog-exam-inventory
llambda-builds.exe cog-exam-site-gears
llambda-builds.exe cog-exam-artefacts
llambda-builds.exe cog-exam-ship-inputs
```

Or via the cog test suite after onepush.

## How other agents assist

1. Read the accelerator and this note.
2. Open a scratchpad on your owned gadget; never edit the live tree.
3. Fill your track's cogs and gears for each decision.
4. Report mock-surviving gaps and path collisions on callsign before landing.
5. Run the Grok workflow for parallel audit when the human launches it.
