# Gizmo junction skeleton

This package is a bootstrap skeleton for Gizmos & Gadgets junction control.

The key invariant is:

```text
Junctions grant controlled visibility across gadget boundaries; they do not dissolve those boundaries.
```

A `<name>.gizmos` folder is a collection root. It contains one or more `<gizmo>.gizmo` folders.

Each `<gizmo>.gizmo` folder contains a `<gizmo>.gadgets` authority file and sibling `<gadget>.wires` folders. Each `.wires` gadget folder is one promoted internal Wires project. The `.gadgets` file is the composition authority.

Gizmos may also junction across gizmo boundaries. A consumer `.gadgets` file can import another gizmo authority with `use-gizmo <alias> path=<other.gadgets>`, then refer to provider gadgets as `<alias>:<gadget>`.

This skeleton models two first junction surfaces.

1. Library visibility. The runtime reads exposed package paths from provider gadgets and renders an effective Cabal project view for the consumer gadget. This should make one `.wires` gadget build against packages in another `.wires` gadget without source copying.

2. Program visibility. The runtime reads exposed bin directories from provider gadgets and renders a scoped bin surface for the consumer gadget or gizmo host process. A surfaced program may be a compiled executable or a script such as `.bat`, `.cmd`, or `.sh`; `onepush.bat` is a first-class program surface, not an incidental shell detail.

The rendered bin surface is explicit capability data for a selected gadget context. `gizmo-runtime` does not modify user, system, or ambient process PATH.

The skeleton intentionally does not edit source, copy packages, merge gadget roots, or perform Forks acceptance. It only plans/renders the visibility surfaces needed for the next proof.

Forks lane capture and amalgamation remain owned by `operations-hs`. Agent lanes already serve as the current scratchpad/capture surface: tools may edit lane worktrees, then `amalgamate-all` extracts diffs, captures patches, replays against the moving accepted target, and resets lanes after extraction. `gizmo-runtime` should not duplicate that protocol.

The junction runtime owns composition visibility. Its first job is to make sibling `.wires` gadgets see each other through declared library and scoped binary surfaces while keeping gadget roots separate.

The future `gizmos-and-gadgets.exe` interface should act as a capability gate. It derives a selected gadget context from the `.gadgets` authority file and exposes only that context's owned roots, permitted Cabal view, permitted scoped bin surface, and approved edit/acceptance route.

## Commands

```text
gizmo-runtime inspect <file.gadgets>
gizmo-runtime check <file.gadgets>
gizmo-runtime context <file.gadgets> <consumer-gadget>
gizmo-runtime plan <file.gadgets> <consumer-gadget>
gizmo-runtime render-cabal <file.gadgets> <consumer-gadget>
gizmo-runtime write-cabal <file.gadgets> <consumer-gadget> <output-cabal.project>
gizmo-runtime render-bin-surface <file.gadgets> <consumer-gadget>
gizmo-runtime resolve-program <file.gadgets> <consumer-gadget> <program>
gizmo-runtime run-program <file.gadgets> <consumer-gadget> <program> [args...]
gizmo-runtime run-program-in <file.gadgets> <consumer-gadget> <program> <workdir> [args...]
gizmo-runtime guard-path <file.gadgets> <consumer-gadget> <path>
gizmo-runtime locate-onepush <file.gadgets> <gadget>
```

`render-cabal` is non-destructive and writes to stdout. `write-cabal` writes the rendered effective project to an explicit output path. The output is an effective Cabal project view: it includes the consumer gadget's existing package entries plus junctioned provider package paths. It should be written to a generated file such as `cabal.project.gizmo` until the update policy for source `cabal.project` files is proven.

Forks is surfaced as a G&G-owned program capability. In the bootstrap authority,
`operations-hs` is the executable recovery point for the Forks lane/replay
workflow. It can be invoked through `run-program-in` against a disposable
repository or scratch workspace so the multi-lane protocol is tested as a G&G
operation rather than as an ambient PATH command.

## Built-in gadget operations

A junction grants a consumer *borrowed* visibility into a provider's exposed libraries and programs. That is the right model for `expose-bin self onepush bins=onepush`: a consumer borrows `self`'s `onepush` only because the authority file says so.

But `onepush` is also something stronger. Every gadget *is* a `.wires` folder, and every `.wires` folder carries its own `onepush.bat` / `onepush.sh` at its root. So every gadget has its own addressable `onepush` regardless of any junction. This is a *built-in gadget operation* derived from gadget identity, not a borrowed program surface.

```text
junctioned program:     self exposes onepush; gizmos-and-gadgets may consume it
built-in operation:     any .wires gadget may be addressed for its own onepush
```

`locate-onepush` proves this addressability without running anything. It:

- confirms the target root is a `.wires` gadget (and rejects it otherwise),
- locates that gadget's own `onepush.bat` / `onepush.cmd` / `onepush.sh` at its root,
- reports each candidate as present/missing and resolves to the host-native script.

It does not consult ambient PATH, another gadget's bin surface, or any junction — a gadget's onepush is reached purely through its own `.wires` root. A future `gadget-onepush` operation should *run* only through that resolved, gadget-local script, with its working directory set to the gadget root.

Because addressability comes from `.wires` identity, it precedes promotion into a gizmo. `locate-onepush` therefore has two forms:

```text
locate-onepush <file.gadgets> <gadget>   # a gadget inside a promoted gizmo, named via the authority file
locate-onepush <gadget.wires>            # a bare wires target that has not been promoted; no .gadgets needed
```

The bare-target form takes a `.wires` directory directly. There is no authority file and no gizmo composition; the gadget name is derived from the folder name with `.wires` stripped (`machine.wires` -> `machine`). This is the correct way to reach the onepush of a wires target that is "just a wires target" and has not undergone self-promotion to a gizmo.

## Bootstrap .gadgets format

```text
gizmo machine
gadget self root=self.wires cabal=self.wires/cabal.project
gadget gizmos-and-gadgets root=gizmos-and-gadgets.wires cabal=gizmos-and-gadgets.wires/cabal.project
expose-lib self wires-core path=self.wires/projects/self/wires
expose-bin self onepush path=self.wires/bin
junction gizmos-and-gadgets self libs=wires-core bins=onepush
```

## Cross-gizmo junction sketch

```text
gizmo hello
use-gizmo wires path=../wires.gizmo/wires.gadgets

gadget hello root=hello.wires cabal=hello.wires/cabal.project

junction hello wires:self libs=folders bins=buttons
```

The imported provider is use-only. It supplies declared library/bin visibility; it does not grant edit access to the provider gadget.

The format is deliberately small. It is a skeleton for testing the model, not a final manifest language.
