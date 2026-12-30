# Generic layer: top-level files and OuterMetaComponent

Part of skill `generic-layer-architecture` (`.opencode/skills/generic-layer-architecture/SKILL.md`).
Old `docs/generic/ARCHITECTURE.md` sections: 1.1, 1.2. Headings keep the old section numbers; "§N" in the text is an old number
(the table in `SKILL.md` and the stub `docs/generic/ARCHITECTURE.md` map them to files).

## 1. Module map

### 1.1 Top-level integration/entry-point files (`superstructure/generic/*.F90`)

| File | Module | Lines | Responsibility |
|---|---|---|---|
| `API.F90` | `mapl_generic_api` | 124 | Umbrella `use`-and-re-`public` module; the one file most external code should `use` instead of reaching into individual generic-layer modules directly. |
| `Generic.F90` | `mapl_Generic` | 14 | A second, much smaller umbrella (re-exports a handful of symbols: `OuterMetaComponent`, `MAPL_GridCompCreate`, `VerticalGrid`/`ModelVerticalGrid`, `ChildSpec`, `UserSetServices`, OpenMP support). **[ASSUMPTION]** Not itself referenced by any other `CMakeLists.txt`/`.F90` file found by a repo-wide grep in this pass; likely a legacy or convenience alias module. Verify before assuming it is dead — not confirmed unreachable, only confirmed *unused by anything this pass searched*. |
| `MAPL_Generic.F90` | `mapl_Generic_mod` | 1332 | The real, long-standing "generic" facade: thin wrapper procedures (`MAPL_AddImportSpec`, `MAPL_AddExportSpec`, etc.) intended to be backward-compatible with MAPL2-era call sites, delegating to `OuterMetaComponent`/`InnerMetaComponent` methods. |
| `GenericGrid.F90` | `mapl3_GenericGrid` | 14 | Tiny re-export shim. |
| `GenericGridComp.F90` | `mapl_GenericGridComp_mod` | 390 | `GenericSetServices`/`GridCompCreate` — the actual ESMF ally wiring. Declares the generic init phases (`MAPL_PROPAGATE_GRID`, `MAPL_ADVERTISE`, `MAPL_REALIZE`) that a user gridcomp's own phases can be appended to with `_PRE`/`_POST`. |
| `ComponentSpecParser.F90` + `ComponentSpecParser/` (9 files, 1034 lines) | `mapl_ComponentSpecParser_mod` | 146 (+ submodules) | Parses a component's YAML `ComponentSpec` (children, connections, variable specs, geometry spec, set-services, timespec) into the `specs/` type hierarchy. See §1.5 in `module-map-registry-connections-parser.md`. |
| `to_itemtype.F90` | *(submodule of `mapl_ComponentSpecParser_mod`)* | 56 | **[NOTE]** An apparently-stale **duplicate** of `ComponentSpecParser/to_itemtype.F90` lives at the top level. The top-level copy is one `case` arm *ahead* (`'vector_bracket'` → `MAPL_STATEITEM_VECTORBRACKET`) of the one actually compiled (`ComponentSpecParser/to_itemtype.F90`, wired via `esma_add_fortran_submodules` at `CMakeLists.txt:124-130`); the top-level file is **not referenced by any `CMakeLists.txt`** in this checkout (confirmed by grep) and is therefore not compiled. Treat the `ComponentSpecParser/` copy as the real one; the top-level file looks like an accidental leftover from a refactor, not a second valid implementation. Do not edit the top-level copy expecting it to take effect. |
| `UserSetServices.F90` | `mapl_UserSetServices_mod` | 238 | Wraps a user's own `SetServices` procedure pointer/interface so `OuterMetaComponent` can invoke it uniformly. |
| `MethodPhasesMap.F90` | `mapl_MethodPhasesMap_private_mod` | 191 | Maps ESMF phase names/indices for init/run methods. |
| `InnerMetaComponent.F90` | `mapl_InnerMetaComponent_mod` | 84 | The *inner* gridcomp's private state (distinct from `OuterMetaComponent`, the wrapping component MAPL itself creates). Holds the user's own `GridComp`, its own `Clock`, and a pointer back to the owning `OuterMetaComponent`. |
| `OuterMetaComponent.F90` + `OuterMetaComponent/` (64 files, 3089 lines) | `mapl_OuterMetaComponent_mod` | 857 (+ submodules) | The central component-hierarchy type. See §1.2. |
| `OuterMetaComponentDriverResolver.F90` | `mapl_OuterMetaComponentDriverResolver_mod` | 84 | Small helper resolving a child's `GriddedComponentDriver` from an `OuterMetaComponent`. |
| `GraphScenarioBootstrap.F90` | `mapl_GraphScenarioBootstrap_mod` | 135 | Test/scenario-harness bootstrap helper (YAML-driven fixture setup for scenario tests and the `graph_diagnostic` app). |
| `GraphResolutionEntry.F90`, `GraphResolutionEntryVector.F90` | `mapl_GraphResolutionEntry_mod`, `...Vector_mod` | 42, 14 | Structured resolution-report record type used by `GraphBuilder`'s lifecycle hooks (shared with the graph layer; documented in depth in skill `graph-architecture`). |
| `GraphBuilder.F90` + eleven `GraphBuilder_*_smod.F90` | `mapl_GraphBuilder_mod` | 1206 (+ 11 submodules) | The graph integration layer. **Documented in skill `graph-architecture`, `references/graphbuilder-integration.md`** — listed here only because the files live in this directory; this doc does not re-describe their internals. |
| `MAPL3_Deprecated.F90` | `mapl_Deprecated_mod` | 13 | Marker module for deprecated-symbol bookkeeping. |
| `RestartHandler.F90` | `mapl_RestartHandler_mod` | 220 | Read/write-restart orchestration helper used by `OuterMetaComponent/write_restart.F90` / `read_restart.F90`. |
| `RunEntryPoint.F90`, `EntryPointVector.F90` | `mapl_RunEntryPoint_mod`, `mapl_EntryPointVector_mod` | 11, 15 | Tiny supporting types for registering custom run-phase entry points (`set_entry_point.F90`). |
| `OpenMP_Support.F90` | `mapl_OpenMP_Support_mod` | 461 | OpenMP thread/region helpers used by generic-layer run-phase dispatch. |

### 1.2 `OuterMetaComponent/` — the component-hierarchy type and its lifecycle

`OuterMetaComponent.F90` (857 lines) declares the type's full private
state and every type-bound-procedure interface; the 64 files in
`OuterMetaComponent/` are its submodules (one procedure or tightly
related group per file), totaling 3089 lines. This is the largest
single type in the generic layer by procedure count.

Key state owned by `OuterMetaComponent` (from its own `use` list and
declarations, `OuterMetaComponent.F90:1-30`):
- a `HierarchyId` (`mapl_HierarchyId_mod`) + local `ComponentGraph`
  (`mapl_ComponentGraph_mod`) — the graph-layer attachment point.
- a `NodeId` for its own run-phase `MethodGraphNode`
  (`get_run_phase_method_node_id`/`set_run_phase_method_node_id`).
- a `StateRegistry` (`mapl_StateRegistry_mod`) — the legacy coupler
  machinery, still the only producer of a component's real `ESMF_State`
  under the default `GRAPH_MODE_REGISTRY`.
- a `GriddedComponentDriverMap` of children (`children`), each entry a
  `GriddedComponentDriver` (owned by sibling `superstructure/
  component/`, not this layer — see §2.5 in `interfaces-and-graph-seam.md`).
- a `ComponentSpec` (the parsed YAML description) and a `ChildSpec`.
- a `CheckpointControls` value and vertical-grid/geometry state
  (`GeomId`, `VerticalGrid`).

Representative submodule groupings (not exhaustive — see
`CMakeLists.txt:99-122` for the authoritative file list):

| Group | Files | Covers |
|---|---|---|
| Construction/teardown | `new_outer_meta.F90`, `init_meta.F90`, `free_outer_meta.F90`, `attach_outer_meta.F90`, `get_outer_meta_from_outer_gc.F90` | Allocating and attaching an `OuterMetaComponent` to an ESMF `GridComp`'s private state. |
| Child management | `add_child_by_spec.F90`, `get_num_children.F90`, `get_child_name.F90`, `get_child_by_name.F90`, `get_child_driver.F90`, `get_child_outer_meta.F90`, `get_child_component_spec.F90`, `get_child_component_graph.F90`, `apply_to_children_custom.F90` | Building and querying the child hierarchy. `add_child_by_spec` resolves a child's own `app_provenance` section and adds the inherited pairs it does not set; `init_meta` resolves a hierarchy root's section. |
| Init-phase lifecycle | `initialize_advertise.F90`, `initialize_modify_advertised.F90`, `initialize_realize_provided.F90`, `initialize_accept_transfer.F90`, `initialize_realize_accepted.F90`, `initialize_graph_freeze.F90`, `initialize_geom_a.F90`, `initialize_geom_b.F90`, `initialize_set_clock.F90`, `initialize_user.F90`, `initialize_read_restart.F90` | The ordered sequence of generic init sub-phases; see §2.4 in `interfaces-and-graph-seam.md` for the verified call order inside `initialize_advertise.F90`. |
| Run-phase dispatch | `run_children.F90`, `run_child_by_name.F90`, `run_custom.F90`, `run_user.F90`, `run_clock_advance.F90`, `recurse.F90` | Recursing a given ESMF phase index down the child hierarchy (`recurse_`, `OuterMetaComponent/recurse.F90:12`) and dispatching user vs. generic run code. |
| Connections | `connect_all.F90`, `advertise_variable.F90` | Drives the legacy `Connection`/`StateRegistry` resolution for a component's declared connections. |
| Geometry/vertical grid | `set_geom.F90`, `get_geom.F90`, `get_geom_id.F90`, `has_geom.F90`, `propagate_geom_to_children.F90`, `set_vertical_grid.F90`, `get_vertical_grid.F90` | `propagate_geom_to_children` (`OuterMetaComponent/propagate_geom_to_children.F90:10`) pushes a parent's geometry down to any child whose `component_spec%geometry_spec%kind == GEOMETRY_FROM_PARENT`. |
| Restart | `write_restart.F90`, `read_restart.F90`, `get_checkpoint_dir.F90`, `ensure_memory_checkpoint.F90`, `get_memory_checkpoint_state.F90` | Delegates to `RestartHandler.F90`; `write_restart` passes the inherited `app_provenance` map to `RestartHandler`, which writes it as global attributes of each checkpoint file; see §5 in `decisions-and-phases.md` (internal/memory checkpoint decisions). |
| Graph-layer attachment | `graph_mode_accessors.F90` (`graph_mode()`, `graph_populates_user_states()`, `materialize_extensions_enabled()`, read from the hierarchy's `HierarchyResources`), `get_component_graph.F90`, `get_child_component_graph.F90`, `get_run_phase_method_node_id.F90`, `set_run_phase_method_node_id.F90`, `connections_resolved.F90` | Accessors `GraphBuilder*.F90` uses; documented from the graph side in skill `graph-architecture`. |
| Misc accessors | `get_name.F90`, `get_gridcomp.F90`, `get_hconfig.F90`, `set_hconfig.F90`, `get_phases.F90`, `get_internal_state.F90`, `get_logger.F90`, `get_registry.F90`, `get_component_spec.F90`, `get_user_gc_driver.F90`, `set_entry_point.F90`, `start_timer.F90`, `stop_timer.F90`, `finalize.F90` | Plain field accessors and small utility procedures. |
