# Generic layer: registry, connection, ComponentSpecParser

Part of skill `generic-layer-architecture` (`.opencode/skills/generic-layer-architecture/SKILL.md`).
Old `docs/generic/ARCHITECTURE.md` sections: 1.3, 1.4, 1.5. Headings keep the old section numbers; "§N" in the text is an old number
(the table in `SKILL.md` and the stub `docs/generic/ARCHITECTURE.md` map them to files).

### 1.3 `registry/` — legacy `StateRegistry` and extension bookkeeping (20 files, 1638 lines)

| File | Responsibility |
|---|---|
| `StateRegistry.F90` | The type declaration + all module-procedure interfaces (public API surface). Holds per-component maps keyed by `VirtualConnectionPt`/`ActualConnectionPt`. |
| `StateRegistry_Lifecycle_smod.F90` | Construction, naming, basic existence queries (`has_virtual_pt`). |
| `StateRegistry_Hierarchy_smod.F90` | Subregistry (child-registry) management: `add_subregistry`, `has_subregistry`, `get_subregistry_by_name`. |
| `StateRegistry_Extensions_smod.F90` | `add_virtual_pt`, `add_family`, `add_primary_spec` — the `ExtensionFamily` bookkeeping for a given virtual connection point. |
| `StateRegistry_Propagation_smod.F90` | `propagate_unsatisfied_imports_{all,subregistry,virtual_pt}` and (by symmetry, confirmed in source) the export-propagation counterpart — the legacy, unconditional one-level-up bubbling that `GraphBuilder_ImportExportPropagation_smod.F90`'s `run_propagate_hook`/`run_export_propagate_hook` now parallel on the graph side (see skill `graph-architecture`, `references/graphbuilder-integration.md` for the full graph-side account of why this was replicated, not reused, there). |
| `StateRegistry_Actions_smod.F90` | `allocate_items`, `add_to_states` (populates a real `ESMF_State`/`ESMF_FieldBundle` from registry contents), `filter` (pattern-matching query). |
| `StateRegistry_SetGeometry_smod.F90` | `set_geometry` — pushes an `ESMF_Geom`/`VerticalGrid` pair onto every registered item through `GeomAspect%set_component_geom` / `VerticalGridAspect%set_component_vertical_grid`; an aspect the item declared itself is left alone (explicit `MAPL_GridCompSetGeometry` passes `force_replace` and wins). |
| `AbstractRegistry.F90` | Bare abstract marker type (empty, no deferred methods) — `StateRegistry`'s nominal parent; exists for a possible future second concrete registry, not currently used for polymorphic dispatch anywhere found in this pass. |
| `ExtensionFamily.F90` | Tracks the set of `StateItemSpec`s that are mutually related by extension (one "primary" spec plus its couplers' derived specs), keyed by `VirtualConnectionPt`. |
| Container files: `ActualPtSpecPtrMap.F90`, `ActualPtComponentDriverMap.F90`, `VirtualPtStateItemPtrMap.F90`, `VirtualPtStateItemSpecMap.F90`, `ActualPtStateItemSpecMap.F90`, `StateItemVector.F90`, `RegistryPtr.F90`, `RegistryPtrMap.F90`, `ActualPtVector.F90`, `ActualPtVec_Map.F90`, `VirtualPtFamilyMap.F90` | gFTL map/vector instantiations backing the above. |

This is the legacy imperative coupler machinery. It is **still the
sole producer of a component's real `ESMF_State`** under the default
`GRAPH_MODE_REGISTRY` (see §2.3 in `interfaces-and-graph-seam.md`), and remains active and tested
regardless of graph-layer progress. Per skill `graph-architecture`
("Roadmap pointer" in `references/decisions.md`), legacy `StateRegistry` retirement ("Phase 6a") is explicitly gated
on a five-item prerequisite list in `docs/graph/spec/
20-implementation-roadmap.md` §20.4.11 — **do not treat this directory
as dead code**; it has no scheduled removal date, only a list of
graph-side prerequisites that must land first.

### 1.4 `connection/` — the `Connection` family (10 files, 1256 lines)

| File | Responsibility |
|---|---|
| `Connection.F90` | Abstract base: `get_source`/`get_destination`/`activate`/`connect`, all deferred, plus non-deferred queries the graph integration asks instead of a `select type`: `effective_source_name(dst_short_name)` (default: the destination's own name), `is_pairwise()` (default false) and `is_reexport()` (default false). |
| `ConnectionPt.F90`, `ConnectionPtVector.F90` | A resolved (component, item-name) address and its vector container. |
| `VirtualConnectionPt.F90`, `VirtualConnectionPtVector.F90` | An *unresolved* connection endpoint (declared name, before matching). |
| `ActualConnectionPt.F90` | A resolved endpoint bound to a real `StateItemSpec`. |
| `SimpleConnection.F90` | A connection with explicit, named source and destination (`ConnectionPt` pair) — the ordinary case. Overrides `effective_source_name` (the declared source name) and `is_pairwise` (true). |
| `MatchConnection.F90` | A connection matching by pattern/wildcard rather than an explicit pair; overrides `is_pairwise` (true) and shares `connect`/structural-resolution logic with `SimpleConnection` on the graph-integration side (see skill `graph-architecture`, `references/graphbuilder-integration.md`, note on `source_satisfies_import`/`for_each_connection_pair`). |
| `ReexportConnection.F90` | Re-exports an already-connected item under a different name/level; overrides `is_reexport` (true); it is skipped by the pairwise resolution (`is_pairwise` is false) and handled by `run_reexport_hook`. |
| `ConnectionVector.F90` | gFTL vector of `class(Connection)`. |

`StateRegistry` and the `Connection` family are used directly by the
`superstructure/generic/` graph integration code. The `GraphBuilder*`
submodules ask a `Connection` through its virtual methods
(`effective_source_name`, `is_pairwise`, `is_reexport`) rather than a
`select type` on the concrete subtype. This family and `specs/` are the two
that both the legacy path and the graph integration layer depend on directly.

### 1.5 `ComponentSpecParser/` — YAML → `ComponentSpec` (9 files, 1034 lines)

| File | Responsibility |
|---|---|
| `parse_component_spec.F90` | Top-level entry: parses one component's full YAML block into a `ComponentSpec`. |
| `parse_children.F90`, `parse_child.F90` | Recursively parses the `children:` list into `ChildSpec`s. |
| `parse_connections.F90` | Parses the `connections:` list into `Connection` objects (dispatches to `SimpleConnection`/`MatchConnection`/`ReexportConnection` construction based on YAML shape). |
| `parse_var_specs.F90` | Parses the `variables:`/import/export list into `VariableSpec`s; calls `to_itemtype` (below) per entry. |
| `parse_geometry_spec.F90` | Parses the `geometry:` block into a `GeometrySpec`. |
| `parse_setservices.F90` | Resolves the named user `SetServices` procedure. |
| `parse_timespec.F90` | Parses run-phase timestep/alarm configuration. |
| `to_itemtype.F90` | Classifies a variable's declared item type (`field`/`expression`/`vector`/`service`/`wildcard`/`bracket`/`vector_bracket`) from its YAML `class:`/`expression:` keys. **This is the file actually compiled** — see the top-level duplicate's note in §1.1 in `module-map-core.md`. |
