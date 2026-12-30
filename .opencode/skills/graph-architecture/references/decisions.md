# Architectural decisions in force and roadmap pointer

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` sections: 5, 6. Headings keep the old section numbers.

## 5. Architectural decisions still in force

Primary records are the archived changes (`openspec/changes/archive/`,
removed from the tree; see the recovery command in the header); read the
relevant `design.md` before changing the area.

- **Shared storage keyed by `HierarchyId`** (`2026-10-17-hierarchy-wide-component-graph`,
  D1): not threaded pointers, not a bare singleton.
- **Explicit ownership sets, no reverse `NodeId→owner` map** (D2).
- **Propagation is one recursive mirror step per level** (D3). An
  earlier "search the subtree" design was rejected: it needed a
  connection to trigger and materialized nothing at intermediate levels.
- **Export visibility is a walk, not a push** (D4): a hierarchy-wide
  consumer reads the exports by walking the component tree
  (`build_qualified_export_namespace`), with no list the producer pushes up.
- **Qualified-path resolution stays a tree walk** (D5).
- **Composite-member non-addressability and connection direction are
  explicit, test-covered requirements** (D6).
- **Freeze is one hierarchy-wide call** (D7).
- **One forward network per hierarchy** (plan task C4): owned by
  `HierarchyGraph`, not by each component. A pull through it reaches a
  producer whichever component declared the edge; per-component networks
  split one data path across networks. Write-back networks stay per
  component and an ordinary pull never follows them; a callback's put
  network is pulled by MAPL inside `execute` (one per Invoker import and
  Handler State, built for an argument converted for the Invoker). Each
  pull walks one network. Wording reference:
  `docs/graph/spec/06-dependency-network.md` §6.2 and
  `spec/07-component-graph.md` REQ-CG-004.
- **Geometry is a graph node** (incomplete `ESMF_Field` tagged
  `MAPL_STATEITEM_GEOM`), so a component may derive its geom from
  children.
- **Graph shape dispatch is independent of legacy** (phases 7a/7b/7c):
  `ItemShapeCharacteristic`, `ExpressionTransform`, and wildcard
  fan-in duplicate rather than call `ClassAspect`/`ExtensionTransform`.
- **Characteristic dispatch** (phase 12,
  `2026-10-19-phase-12-characteristic-dispatch-wiring`): six further
  axes (Attributes, UngriddedDims, StandardName, QuantityType,
  Conservation, Normalization) wired into `make_characteristics`
  alongside Units, TypeKind, and VerticalGrid; ItemShape was
  added by 7a. The `Expression` characteristic (EXPRESSION items only)
  is a further factory in the same registry.
- **Restart compatibility** (phase 13): the item's `RESTART_MODE`
  characteristic is built at advertise and written to ESMF Info on the
  alias by `populate_one` (through `sync_per_alias_to_info`), mirroring
  `FieldClassAspect%add_to_state`.

## 6. Roadmap pointer

Each landed phase has an archived change (in `openspec/changes/archive/` of
the tag `graph-phase-5-archive`): 5a/5a2 (characteristics), 5b (ordinary
inout, direct alias), 7a, 7b, 7c (Wildcard only), 9, 10a-d, 11a/b, 12,
16 (`hierarchy-wide-component-graph`), 17-19. Phase 13 (restart) and
phases 20-21 (`MAPL.generic.components.quiet`, `apps/graph_diagnostic`
21-1..21-3) landed as commits without an archived change of that name.
Not built: 5b2 (general inout), 5c (compiled execution), 21-4
(optional batch mode), 6a (legacy retirement). The authoritative list
is `docs/graph/spec/20-implementation-roadmap.md` §20.4; verify an
individual phase against `git log` before relying on this skill.
