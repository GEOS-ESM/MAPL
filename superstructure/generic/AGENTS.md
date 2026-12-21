# AGENTS.md — `superstructure/generic/` (non-graph)

Scoped instructions for coding agents working anywhere under
`superstructure/generic/`. The repo-root `AGENTS.md` also applies.

## Routing: which skill applies?

- If your task touches `superstructure/generic/graph/`, `ComponentGraph`,
  `GraphBuilder`, `NodeId`, `StateItemNode`, `HierarchyGraph`,
  `StateItemCharacteristic`, or any `GraphBuilder*.F90` file: **load the
  skill `graph-architecture`** (`.opencode/skills/graph-architecture/`) and
  read `docs/graph/CONVENTIONS.md` before editing. `docs/graph/GLOSSARY.md`
  maps the legacy names in this tree to their graph counterparts.
- Otherwise, for `OuterMetaComponent`, `StateRegistry`, `Connection`/
  `SimpleConnection`/`MatchConnection`, the `specs/` spec/aspect hierarchy
  (`ComponentSpec`, `VariableSpec`, `StateItemSpec`, `ClassAspect`,
  `StateItemAspect`), `ComponentSpecParser`, `transforms/`
  (`ExtensionTransform` family), or `vertical/`: **load the skill
  `generic-layer-architecture`**
  (`.opencode/skills/generic-layer-architecture/`). Its `SKILL.md` has the
  scope and a routing table; its `references/` hold the module map, the
  seam to the graph layer, the build/test facts (the seven `MAPL.generic.*` ctest targets) and
  the previous decisions.

## Source of truth, in order of authority

1. The actual source files (`superstructure/generic/*`, excluding `graph/`).
2. `openspec/changes/archive/*/{design.md,proposal.md}` for the decision in
   question (removed from the tree; read with `git show
   graph-phase-5-archive:openspec/changes/archive/<date>-<name>/design.md`).
   The skill's `references/decisions-and-phases.md` has the index.
3. `openspec/specs/generic/*/spec.md`, `openspec/specs/internal-checkpoint/spec.md`.
4. The skill `generic-layer-architecture` and `docs/generic/README.md`.

## General build/test

See `.opencode/skills/mapl-build`, `.opencode/skills/mapl-testing`, and
`.opencode/skills/compiler-switching`, with this correction: this repo uses
`superstructure/generic/` and `MAPL.generic.*` ctest target names, not
`generic3g`/`MAPL.generic3g.*`, and the `with-nag`/`with-gfortran` wrappers
of the root `AGENTS.md`. The generic skill's `references/build-and-test.md`
lists the seven real target names and what each tests.
