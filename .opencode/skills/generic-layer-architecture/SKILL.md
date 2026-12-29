---
name: generic-layer-architecture
description: "Reference for the legacy generic gridded-component layer in superstructure/generic/ outside graph/: OuterMetaComponent and lifecycle submodules, StateRegistry, Connection classes, ComponentSpec/VariableSpec/StateItemSpec, ClassAspect/StateItemAspect, ComponentSpecParser, ExtensionTransform family, vertical/ grids, the GRAPH_MODE_* selector, MAPL.generic.* ctest targets and CMake layout. Load before reading or editing those files."
compatibility: opencode
---

# MAPL3 Generic Layer Architecture — Implementation Reference

**Audience:** coding agents and developers working in
`superstructure/generic/` **outside** `superstructure/generic/graph/`.
That subdirectory (the explicit dependency-graph architecture) has its
own, separately maintained documentation set — see
`docs/graph/README.md` / skill `graph-architecture` — and is treated
here only as a dependency this layer calls into (§2.4 in `interfaces-and-graph-seam.md`), never
re-described.

**Relationship to other docs:**
- `docs/graph/` — the graph-native layer's own docs. Read those for
  `ComponentGraph`/`GraphBuilder`/`NodeId`/`StateItemNode` work.
- `openspec/specs/generic/*/spec.md` — machine-checkable
  requirement/scenario specs for landed, generic-layer-specific
  capabilities (field-name-propagation, standard-name-enforcement,
  expression-vertical-dim-resolution). Treat as authoritative for the
  behavior they cover.
- `openspec/specs/internal-checkpoint/spec.md` — landed checkpoint
  (restart) requirements.
- `openspec/changes/archive/` — landed, folded-in proposals; removed
  from the tree, read one with `git show
  graph-phase-5-archive:openspec/changes/archive/<date>-<name>/design.md`
  (for example `2026-11-11-hierarchy-wide-forward-network`; `git ls-tree -d
  graph-phase-5-archive:openspec/changes/archive/` lists the names). Each
  directory's `proposal.md`/`design.md` is the primary record of *why*
  a piece of this layer looks the way it does; this skill cites them
  rather than restating their reasoning.
- **This skill** — a navigational layer on top of the above, written for
  quick orientation without re-reading ~34,000 lines of source across
  ~140 files. Where this skill and the sources it cites disagree, the
  sources win — this skill may lag.

All facts below were verified by reading the actual source tree,
`CMakeLists.txt` files, and `git log`/`git show` output on 2026-10-21,
unless marked **[ASSUMPTION]**. On 2026-10-21 `ctest -L ESSENTIAL` passed
65/65 on NAG 7.2.41 and on gfortran; the commands in §4 (`references/build-and-test.md`) use the
`with-nag`/`with-gfortran` wrappers described in the root `AGENTS.md`.

## When to read what

Before editing under `superstructure/generic/` also read `superstructure/generic/AGENTS.md`. All paths below are
repo-relative or relative to this skill's directory; read only the reference the task needs. "§N" in the text and in
headings is the old `docs/generic/ARCHITECTURE.md` section number; the stub there maps each old section to its new
file, and the table below does the same for the later sections.

| The task | Read |
|---|---|
| Top-level files (`GenericGridComp`, `API.F90`, `GraphBuilder` entry files), `OuterMetaComponent/` lifecycle submodules (§1.1, §1.2) | `references/module-map-core.md` |
| `registry/` (`StateRegistry`, `ExtensionFamily`), `connection/` (`Connection` family), `ComponentSpecParser/` (§1.3-§1.5) | `references/module-map-registry-connections-parser.md` |
| `specs/` (`ComponentSpec`, `VariableSpec`, `StateItemSpec`, aspects), `transforms/`, `vertical/` (§1.6-§1.8) | `references/module-map-specs-transforms-vertical.md` |
| CMake layout, the seven `MAPL.generic.*` ctest targets, build/test commands (§3, §4) | `references/build-and-test.md` |
| Why a decision was taken, what is scheduled or not (§5, §6) | `references/decisions-and-phases.md` |
| Dependency direction, `StateItemSpec`/`AspectMap`, `GRAPH_MODE_*`, lifecycle call sites into the graph layer, `superstructure/component/` (§2.1-§2.5) | `references/interfaces-and-graph-seam.md` |
| Anything inside `superstructure/generic/graph/` or `GraphBuilder*.F90` internals | skill `graph-architecture` |

This `SKILL.md` keeps the preamble and "0. What is the generic layer" below.

## 0. What is "the generic layer," and what is out of scope here

`superstructure/generic/` (CMake target `MAPL.generic`) is the single
library that implements:
- the user-facing `GenericSetServices`/`GenericGridComp` entry points
  every MAPL gridded component goes through,
- the private per-component state type (`OuterMetaComponent`) and its
  ~65 lifecycle-phase submodules,
- the YAML-driven `ComponentSpec` description of a component's
  variables, children, and connections, and its parser,
- the legacy imperative `StateRegistry`/`Connection`/`ExtensionFamily`
  coupler machinery that resolves those connections and builds
  automatic unit/typekind/regrid couplers,
- the `ClassAspect`/`StateItemAspect` family of per-variable metadata
  descriptors the legacy machinery dispatches on,
- the `Transform` (legacy `ExtensionTransform`) family of concrete data
  converters (units, typekind, regrid, time-interpolate, normalize,
  conservative-regrid),
- vertical-grid support (`ModelVerticalGrid`, `FixedLevelsVerticalGrid`),
- and the **integration points** (`GraphBuilder*.F90`) that let a parallel,
  explicit-dependency-graph implementation (`superstructure/generic/
  graph/`) run alongside or in place of the legacy path, selected by
  `mapl_GraphMode_mod`'s 3-way switch (per hierarchy).

**Out of scope for this skill:** everything under
`superstructure/generic/graph/` itself (graph-neutral core:
`GraphNode`/`ComponentGraph`/`DependencyNetwork`/`StateItemCharacteristic`/
`Transform` (graph-native) /callbacks/route handles — 89 non-test files,
~12,300 lines). Fully documented in `docs/graph/`. This skill documents
only the *rest* of `superstructure/generic/`, plus the handful of
integration files (`GraphBuilder*.F90`, `OuterMetaComponent*`) that sit
at the seam between the two and are needed to understand how legacy
code calls into the graph layer — those files are also covered by
skill `graph-architecture`, `references/graphbuilder-integration.md` in more depth; this skill only notes
the call-site shape (§2.4 in `interfaces-and-graph-seam.md`), not their internals.

**Also out of scope / noted but not detailed:** `superstructure/
component/` (sibling directory: `GriddedComponentDriver`/
`ComponentDriver` — the generic layer depends on it, not the reverse;
see §2.5 in `interfaces-and-graph-seam.md`) and `infrastructure/` (e.g. `infrastructure/vertical/
vertical_grid/` which owns `VerticalGrid`/`VerticalGridSpec`/
`VerticalGridFactory`, consumed but not defined by `superstructure/
generic/vertical/`).
