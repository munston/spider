# Machine.Wires — Onboarding

*A modular, junction-based workspace for parallel, agent-driven development.*

This note is a map of the whole system: what it is, the problem it solves, the
model it is built on, and how to drive it. It lives beside `elliot.bat`, the
Forks landing gate for agent work (see §8).

---

## 1. What this is, and what it's for

Machine.Wires is a workspace where independent Haskell projects are composed,
built, and evolved **in parallel** without stepping on each other. It has three
cooperating layers:

- **Wires** — the self-hosting build/codegen tooling (`buttons`, `garrage`,
  `gofur`, `wires`, `codfish`, `folders`). It turns package descriptors into real
  Cabal packages with a uniform entry point and a uniform build lifecycle.
- **Gizmos & Gadgets (G&G)** — the composition and capability layer
  (`gizmo-runtime.exe`). It decides which projects can see and use each other,
  and how, without dissolving their boundaries.
- **Forks** (`operations-hs`) — the durable change protocol: per-agent **lanes**,
  capture, amalgamation, promotion, and verification.

**The goal is parallel lanes for development.** Several agents (human or
automated) each work on a bounded piece — a *gadget* — on their own *lane*, a
scoped worktree. Their work is captured, amalgamated against a moving accepted
target, verified, and promoted. Because each gadget is a bounded module and every
cross-boundary dependency is an explicit **junction**, parallel work stays
isolated by construction: a lane can only edit the part it owns, and can only
*see* what a junction grants it.

---

## 2. The layered model

### Wires — the unit of code

A **Wires project** is a normal Cabal package plus small descriptors (`.nut`,
`.bolt`, `.cog`, `.garrage`) and a uniform entry point called **go-is**:

```haskell
go :: String -> [String] -> IO String
```

Every tool in the system — `wires`, `buttons`, `gizmo-runtime`, `elliot` — exposes
this same `go` shape, so they can be dispatched uniformly. Generated `exe/Main.hs`
just forwards argv into `go`; the `cog` test harness runs the package's
`verifiedRoutes` against `go` to check it.

Wires also owns the **build lifecycle**, driven by `buttons` over four stratified
phases: `.build → .install → .test → .document`. The convenience wrapper is
**onepush** (see §5).

### Gadget — a promoted Wires project

A **gadget** is a `<name>.wires` folder: exactly one promoted Wires project, with
its own root, its own `bin/`, and its own onepush lifecycle. Its identity is the
`.wires` suffix — that alone makes its onepush addressable, independent of any
composition.

### Gizmo — a composition of gadgets

A **gizmo** is a `<name>.gizmo` folder containing a `<name>.gadgets` **authority
file** and one or more sibling `<gadget>.wires` folders. The collection root is
`<name>.gizmos`, which holds one or more `.gizmo` folders.

```
<name>.gizmos/                 collection root
  <name>.gizmo/                a gizmo (one composition)
    <name>.gadgets             the authority file
    <gadget>.wires/            a gadget (a promoted Wires project)
    <gadget>.wires/            another gadget
```

The `.gadgets` authority is the single source of truth for the composition:
which gadgets exist, what each exposes, and which junctions connect them.

### Junction — controlled visibility

A **junction** grants a *consumer* gadget **discovery + use** of a *provider*'s
exposed surface — libraries (a Cabal view) and programs (bin surfaces) — **without
granting edit access**. Junctions are how a project uses another's tools/libraries
*without housing a copy of them*.

Two forms:

- **Intra-gizmo**: `junction consumer provider libs=… bins=…` — both gadgets live
  in the same gizmo.
- **Cross-gizmo**: the consumer's authority declares `use-gizmo <alias>
  path=<other.gadgets>` and junctions to a qualified provider `alias:provider`.

The runtime resolves both, computing effective Cabal views (with correct `../`
paths) and scoped bin surfaces per gadget.

### Machine / G&G — the capability gate

`gizmo-runtime.exe` (the Machine host, exposed as *gizmos-and-gadgets*) reads the
authority and acts as a **capability gate**:

- renders each gadget's permitted Cabal view and scoped bin surface,
- **provisions** programs by resolving them to the owner's `bin/` and running
  them in place — never via ambient PATH, never by copying,
- enforces owned-vs-borrowed boundaries,
- performs the composition operations (§6).

Design authority for silo layers, `GadgetContext`, cross-gizmo tests, and
`use-foundation` expansion:
[`gizmos-and-gadgets.wires/docs/capability-silo-architecture.md`](gizmos-and-gadgets.wires/docs/capability-silo-architecture.md).
Distributed job semantics are separate:
[`ring.gizmo/ring.wires/docs/llambda-agent-grounding.md`](../ring.gizmo/ring.wires/docs/llambda-agent-grounding.md).

### Access model — owned vs use-only

Every surface a gadget can see is classified:

- **owned** — the gadget's own roots. Writable.
- **use-only** — anything reached through a junction. Discoverable and runnable,
  **but not editable.**

A junction never grants edit rights. The *only* way to edit a provider is a
**Forks lane** into the specific part being worked on (§7) — which is exactly what
keeps parallel work safe.

---

## 3. Why this shape enables parallel development

- **Boundaries are real.** A gadget is a self-contained module with owned roots.
  Two agents editing two gadgets cannot collide, because neither can write outside
  its own root.
- **Dependencies are explicit and read-only.** If gadget A needs a library or tool
  from gadget B, that is a junction: A *discovers and uses* B, but cannot change
  B. No hidden coupling, no accidental edits across the boundary.
- **Tools are provisioned, not vendored.** A new project junctions to the Wires
  gizmo for `buttons`, `garrage`, etc. It houses none of them; they are resolved
  live from their owner. This keeps modules small and their tool versions
  consistent.
- **Edit is lane-scoped.** Changing a provider means opening a per-agent Forks
  lane on the part under work. Lanes are captured, amalgamated against the moving
  accepted target, verified, and promoted — so many agents can advance different
  parts in parallel and merge deterministically.
- **Cross-location sync.** Because edits travel as bounded lanes, a lane can be
  synchronized to/from remote locations (e.g. via a GitHub adapter) without
  exposing the rest of a gadget.

---

## 4. Glossary

| Term | Meaning |
|------|---------|
| **Wires project** | A Cabal package with descriptors and a `go` entry (go-is). |
| **Gadget** | A `<name>.wires` folder: one promoted Wires project. |
| **Gizmo** | A `<name>.gizmo` folder: a `.gadgets` authority + sibling gadgets. |
| **`.gadgets`** | The authority file — the composition's source of truth. |
| **Junction** | Discovery + use of a provider's libs/bins by a consumer. No edit. |
| **`use-gizmo`** | Import another gizmo's authority to junction across the boundary. |
| **Machine / G&G** | `gizmo-runtime.exe`, the capability gate over the composition. |
| **onepush** | A gadget's built-in build/install/test/document lifecycle. |
| **Forks** | The lane/capture/amalgamate/promote change protocol (`operations-hs`). |
| **Lane** | A per-agent scoped worktree — the unit of parallel, editable work. |
| **Elliot** | Forks landing gate (`submit`, `amalgamate`, `promote`, …) for Dexter-family agents; also exposes lifecycle passthrough (`onepush`, `install`) via gizmo-runtime — not Atlas/Dexter job control. |

---

## 5. The gadget lifecycle: endpoints & onepush

Every gadget carries relocatable endpoint scripts at its root:

- `onepush.{bat,sh}` — run build → install → (test → document). `--install-only`
  stops after install.
- `installer.{bat,sh}` — bootstrap: build the tools and lay down empty phase lists.
- `uninstaller.{bat,sh}` — clean generated artifacts.

The gate targets these uniformly: it sets the working directory to the gadget root
and calls the script.

```
gizmo-runtime gadget-onepush   <file.gadgets> <gadget> [args…]
gizmo-runtime gadget-install   <file.gadgets> <gadget> [args…]
gizmo-runtime gadget-uninstall <file.gadgets> <gadget> [args…]
```

onepush drives `buttons` over the phase lists; the tools it needs (`buttons`,
`garrage`, `gofur`, `wires`) are resolved through the gadget's junctions, so a
junctioned gadget never needs a local copy of the Wires toolchain.

---

## 6. Composition operations (gizmo-runtime)

The gate can reshape the composition structurally. All are authority-aware: they
move `.wires` folders, requalify junctions, recompute each moved gadget's
`cabal.project` (`../` paths recalculated for the new location), regenerate and
re-junction the button lifecycle, regenerate onepush, and validate.

| Command | Effect |
|---------|--------|
| `create-agent-gizmo <auth> <consumer> <name> <engine>` | Scaffold a new agent gizmo (hello-style package, endpoints, junctions). |
| `merge-gizmo <target.gadgets> <source.gizmo>` | Fold a whole gizmo into the target; dissolve the source. |
| `merge-gadget <target.gadgets> <source.gadgets> <gadget>` | Move one gadget from a source gizmo into the target. |
| `split-gadget <auth> <gadget>` | Lift one gadget out into its own new gizmo (junctions requalified cross-gizmo). |
| `delete-gizmo-path <auth> <path.gizmo>` | Safely remove a generated gizmo. |
| `refresh-gizmo-path <auth> <path.gizmo>` | Regenerate a gizmo's onepush/junction wiring in place. |

Read-only introspection: `inspect`, `check`, `context`, `plan`, `render-cabal`,
`render-bin-surface`, `resolve-program[-path]`, `guard-path`, `locate-onepush`,
`locate-endpoint`.

`merge` and `split` are inverses: split a gadget out, merge it back, and the
authority round-trips.

---

## 7. Forks — the parallel-lane protocol (operations-hs)

Forks is where parallel development actually happens. At a gadget:

- `gadget-init` creates the gadget integration branch and per-agent lanes
  (`origin/gadget-agents/<gizmo>/<gadget>/<agent>`).
- Agents edit their lane worktrees.
- `gadget-land-json-file` lands a change onto a lane (via a replay ledger).
- `amalgamate-all` captures each agent's diff, replays against the moving accepted
  target, preserves conflicts, and aligns the lanes.
- `gadget-promote` advances the accepted target when the work is fresh and
  verified, writing a promotion receipt.

The gate and gizmos give this its safety: a lane can only touch what the authority
says it owns; everything else is use-only.

---

## 8. Elliot — code landing gate

`elliot` is **not** Atlas or Dexter. It does not submit broker jobs or run swarms.
Dexter-family agents (e.g. Gremlin via `--elliot-submit` and junctioned `elliot`)
use it to land Forks JSON: `submit`, `assist-submit`, `amalgamate`, `promote`,
`accept-epoch`, and related verbs over gizmo-runtime.

Run bare `elliot.bat` for the **REPL** (agent + target persisted in `elliot.config`):

```
elliot(<agent> -> <target>)> help
  submit / amalgamate / promote   land work via Forks (primary agent use)
  onepush [args…]                 lifecycle passthrough on target gadget only
  help / quit
```

`onepush`, `install`, and `uninstall` are **mechanical** gate calls into gadget
lifecycle scripts — useful for bootstrap (`installer.bat` stage 3 calls `elliot.bat`
this way; that file is write-protected). They do not make Elliot the operator of
Atlas, Dexter, Gremlin cognition, or Nemotron.

Non-interactively, `elliot` also exposes `config`, `check`, `surface`, `resolve`,
`wires`, composition ops (`merge-gizmo`, `detach`, …), and `create-agent-gizmo`.
Elliot owns only interface state; G&G owns the gate; Forks owns landing semantics.

---

## 9. Directory layout (this machine)

```
machine.gizmos/
  machine.gizmo/
    machine.gadgets                  the machine authority
    self.wires/                      the Wires toolchain (folders/buttons/garrage/gofur/wires/codfish)
    gizmos-and-gadgets.wires/        the Machine host (operations-hs, merlin, gizmo-runtime)
    elliot.wires/                    the Elliot interface agent (a merged-in gadget)
    elliot.bat / elliot.config       Elliot's launcher + interface state
  ring.gizmo/                        Ring protocol library (GADT depth, LLambda, Header)
  nvidia.gizmo/                      two-gadget model gizmo (nvidia + gremlin wires roots)
  <agent>.gizmo/                     other agent gizmos, junctioned to the machine
```

`installer.bat` / `installer.sh` drive **every `gadget` line** in each sibling `.gadgets` file (not only the gizmo-named gadget), so multi-gadget gizmos like `nvidia.gizmo` install both `nvidia` and `gremlin`.

Agent gizmos that shell out to junctioned programs carry gate coordinates in a sibling `*.config` file (same `key=value` pattern as `elliot.config`). Example: `dexter.gizmo/dexter.config` holds `authority`, `consumer`, and `runtime` so dexter can call `gizmo-runtime resolve-program-path` for junctioned bins such as `atlas`.

`self` provides the toolchain; `gizmos-and-gadgets` provides the gate and Forks;
each agent gadget junctions in for tools and command surfaces without housing them.

---

## 10. Quick start

1. `elliot.bat` → enter the REPL.
2. `targets` → see the gadgets you can act on.
3. `agent <you>` and `target <gadget>` → point yourself at a piece of work.
4. `onepush --install-only` → build + install that gadget through the gate.
5. Use the Forks verbs to land, amalgamate, and promote your lane's work.

The invariant to remember: **you own your gadget; everything else you reach is
discover-and-use only; to change it, open a lane.** That is what lets many hands
build in parallel without collision.
