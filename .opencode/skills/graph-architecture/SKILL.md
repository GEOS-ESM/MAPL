---
name: graph-architecture
description: "Reference for the MAPL3 dependency-graph layer (superstructure/generic/graph/, GraphBuilder*.F90): ComponentGraph, HierarchyGraph, NodeId scope, layering rule, StateItemNode, characteristics and build_transform status, adding a characteristic, extension chains, forward network and freeze, lifecycle call sites, callbacks, known limitations, MAPL.generic.graph tests. Load before reading or editing those files, or for tasks naming these terms."
compatibility: opencode
---

# MAPL3 Graph Architecture — Implementation Reference

**Audience:** coding agents and developers working on the graph-native
dependency architecture in this MAPL3 checkout.

**Scope of this skill:** the tree as it is now. Session narratives,
debugging stories, and per-change task accounting live in
`docs/graph/history/`. Conventions live in `docs/graph/CONVENTIONS.md`;
legacy-to-graph vocabulary in `docs/graph/GLOSSARY.md`.

**Relationship to other docs (authority order if they disagree):**
1. The source (`superstructure/generic/`, `superstructure/generic/graph/`).
2. `openspec/specs/graph/*/spec.md` — landed, machine-checkable
   requirement/scenario specs, one directory per capability.
3. `docs/graph/spec/` — the narrative design specification (`01`-`20`).
   Can lag; `[RE-EVALUATED]` marks sections amended after implementation.
4. `docs/graph/*.md` topic files (see `docs/graph/README.md`).
5. **This skill** (`SKILL.md` and `references/`) — a navigational summary.

No openspec change is active. Landed changes were archived as
`openspec/changes/archive/<date>-<name>/`, which is removed from the tree;
read one with `git show graph-phase-5-archive:openspec/changes/archive/<date>-<name>/design.md`
(`git ls-tree -d graph-phase-5-archive:openspec/changes/archive/` lists the
names): `characteristic-separation-of-concerns`
(Phase B of `docs/graph/history/separation-of-concerns.md`),
`hierarchy-wide-forward-network` (plan task C4, one forward network per
hierarchy), `hierarchy-wide-component-graph`, and phases 7a/7b/7c and 12.
Where this skill and the `design.md` of `characteristic-separation-of-concerns`
disagree about characteristics, the descriptor or status resolution,
that `design.md` wins.


Last verified: 2026-12-29 against `07f47d2d9`; earlier stamps 2026-12-21 against `8deeb5bff` and 2026-12-02 against `40d3b86bf` (SERVICE sections 2026-12-15 against `998e7027d`); per-section stamps: `references/verification-log.md`.
**[ASSUMPTION]** marks stay in the references. Section numbers in headings are the old
`docs/graph/ARCHITECTURE.md` numbers (the stub there maps old sections to files).

## When to read what

Before editing graph source also read `docs/graph/CONVENTIONS.md`. Design rules to keep: `docs/graph/INVARIANTS.md`. Legacy vocabulary: `docs/graph/GLOSSARY.md`.
Paths are repo-relative or relative to this skill's directory. Read only the matching row. The layering rule and
`NodeId` scope are inline below.

| The task | Read |
|---|---|
| Which file or module owns what in `graph/` (module table) | `references/module-table.md` |
| Decisions in force (shared storage, one forward network, freeze), phases, roadmap | `references/decisions.md` |
| Which characteristics have a real `build_transform`, which are unsupported or incompatible (coverage only) | `references/build-transform-coverage.md` |
| One characteristic's rules (Geometry, VerticalGrid, VerticalOrientation, QuantityType, read-back, ...); status resolution, DEFERRED fill, harvest, Info writes, factories | `references/characteristic-details.md` (per kind); `references/characteristic-status-and-harvest.md` (status, DEFERRED, harvest, factories) |
| Extension chains, `covered_kinds`, `build_chain`, field/bundle materialization, `advertise_one` | `references/extension-chains-and-materialization.md` |
| Expression items and expression evaluation | `references/expression-items.md` |
| Concrete Transform behavior (`graph/transforms/`: units, typekind, regrid, vertical, bracket) | `references/transforms-implementation.md` |
| Adding or converting a characteristic | `docs/graph/adding-a-characteristic.md` (checklist); open one of the files above only when a step names it (the old `references/characteristics-and-transforms.md` is now an index) |
| `GraphBuilder*.F90` submodules, item-class coverage, aliasing the legacy export | `references/graphbuilder-integration.md` |
| Lifecycle call order in `OuterMetaComponent/`, import/export port tables | `references/lifecycle-and-ports.md` |
| What graph mode does not do yet | `references/known-limitations.md` |
| ctest targets, graph test files | `references/build-and-test.md` |
| Verification stamps | `references/verification-log.md` |
| Callbacks, route handles | `docs/graph/callbacks.md`, `docs/graph/route-handles.md` |
| One class in depth (nodes, identities, network, transforms, methods, export) | the topic file in the `docs/graph/README.md` topic map |
| A scenario, a parity question, a rules-matrix outcome | skill `graph-scenarios-and-rules` |
| Requirement IDs, rationale beyond the decisions | `docs/graph/spec/` (never load `20-implementation-roadmap.md` whole), `docs/graph/open-questions.md` |
| The legacy layer | skill `generic-layer-architecture` |


## 2. Important interfaces and dependencies

### 2.1 Layering rule (hard; enforced by review, not by the compiler)

```
ComponentGraph / DependencyNetwork / GraphNode* / GraphStateItem
    MUST NOT depend on OuterComponent, StateRegistry, or any
    component-hierarchy implementation type.            (REQ-CG-002)

GraphBuilder
    is the ONLY layer permitted to depend on both the graph core
    AND OuterMetaComponent / StateRegistry.             (08-graph-builder.md §8.3)
```

Graph code also must not call into the legacy `specs/*Aspect`,
`registry/`, or `transforms/` layers; see `CONVENTIONS.md`.

### 2.2 `NodeId` scope

- `NodeId`/`DependencyNetworkId` are valid **hierarchy-wide**.
- A `ComponentGraph` holds a `HierarchyId` (value, not pointer) and
  resolves shared maps via `get_hierarchy_resources`. The pointer it
  returns is used within one routine and not stored.
- `OuterMetaComponent%get_hierarchy_graph()` returns the hierarchy's one
  `HierarchyGraph` (the `graph` of that component's `HierarchyResources`);
  the same pointer rule applies.
- Each `ComponentGraph` keeps a private set of the ids it registered
  (`own_node_ids`, queried with `owns_node()`).
- The hierarchy has exactly one **forward** `DependencyNetwork`, owned by
  `HierarchyGraph` and created with the hierarchy. Every edge that carries
  data toward a consumer goes into it (ordinary connections, extension
  chains, expression evaluations, collections, geometry edges, and the get
  side of a callback argument), whichever component's declaration produced
  the edge. Every `ComponentGraph` reports the same id from
  `get_forward_network_id`; there is no per-component default network and
  no `get_default_network_id`. A `ComponentGraph` owns only the
  **write-back** networks it makes with `create_network` (the return edge of an
  inout borrower, and a callback **put network**: one per Invoker import and
  matched Handler State, shared by that State's methods, which exists only for
  an argument converted for the Invoker). An ordinary pull never follows one;
  MAPL pulls a put network by id inside `execute`, before the Handler's
  procedure, and an inout return network is never pulled. `ComponentGraph%update(node_id, network_id=, rc=)`
  walks exactly one network: the forward network unless `network_id` names
  another.
  The transform `PortBindingTable` and the reuse index are shared the same
  way; the advertised-item resource index stays per component.
- `HierarchyGraph%add_dependency` into the forward network (reached through
  `ComponentGraph%add_dependency`, which first checks its own lifecycle and
  that the network is the forward network or one it owns): both ids must be
  registered in the hierarchy; an identical re-add is a no-op, and a second,
  different producer into a `StateItemNode` fails naming the item
  (`HierarchyGraph%forward_producer_conflict`; the `ComponentGraph` method
  of that name forwards to it). The failure text starts with
  `HierarchyGraph:`. Edges into a `TransformGraphNode` are not
  limited. For ordinary and inout-borrower pairings, connection resolution
  checks first and records a pair-level `connection_conflicts` entry
  instead of failing the pass: the second producer is skipped and the first
  stays (`record_second_producer`, called at
  `GraphBuilder_ConnectionMatching_smod.F90`; the inout borrower
  case at `GraphBuilder_ConnectionDestinations_smod.F90`). Only a second producer resolved in the same
  connect pass is seen: an import settled by an earlier pass is skipped
  silently. Wildcard fan-in, expression, callback-collection
  and geometry edges have no pre-check and hit the `add_dependency`
  assertion. `Test_ForwardNetworkErrors.pf`
  and `Test_ForwardNetwork.pf` cover the graph side.
- Cross-component edges connect two real `NodeId`s directly:
  `add_dependency`/`validate`/`bind_port`/`add_import_port`/
  `add_export_port` accept an id owned by `this` **or** registered
  anywhere in the hierarchy (`allowed_foreign_node` for the port tables;
  `HierarchyGraph%has_node` in `add_dependency`, `bind_port` and
  `validate_network`; both are an association check on `get_node(id)`,
  never a reverse lookup). `bind_port` additionally checks that the node is
  a registered `TransformGraphNode` that declared the port and, for a
  kind-constrained port, that a `StateItemNode` target has the matching
  variant.
- There are no proxy nodes: a cross-component edge always joins two real
  `NodeId`s. `push_geometry_to_child` (`GraphBuilder_Geometry_smod.F90`)
  connects the parent's and child's real geometry nodes.
- `freeze()` is one hierarchy-wide operation: the
  `GENERIC_INIT_GRAPH_FREEZE` phase runs once at the true hierarchy
  root and `GraphBuilder_Freeze_smod.F90` freezes every component's
  `ComponentGraph` (each validates and freezes its own write-back
  networks), then validates and freezes the forward network once
  (`HierarchyGraph%freeze_forward_network`, idempotent; reached through
  `ComponentGraph%freeze_forward_network`), then runs the hierarchy-wide
  convergence check (any remaining unresolved required import is a hard
  failure).
  `graphbuilder_resolve_connections` is made idempotent by
  `connections_already_resolved()`/`mark_connections_resolved()`
  (`OuterMetaComponent/connections_resolved.F90`), not by `is_frozen()`.
