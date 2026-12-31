# GraphBuilder integration layer

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` sections: 1.2, 1.3, 2.5, 2.6, 2.7. Headings keep the old section numbers.

### 1.2 Integration layer (`superstructure/generic/`, top level)

`GraphBuilder.F90` is the public module: the `GraphBuilder`
type (stateless; every method is `nopass` and takes the
`OuterMetaComponent`) and cross-submodule interfaces. Eighteen submodules;
connection resolution is split by concern across six of them (one
holding helpers shared by more than one of the other five — see
`docs/graph/history/separation-of-concerns.md` task D1):

| File | Responsibility |
|---|---|
| `GraphBuilder_Advertising_smod.F90` | `advertise_one` creates `StateItemNode`s from `VariableSpec`; `VariableSpec%make_characteristics` (called on the stored descriptor) fills the characteristics map, `declared_item_type` and `fill_value` |
| `GraphBuilder_ConnectionResolution_smod.F90` | Connection-resolution helpers shared by more than one of the next five files (`push_warnings`, `push_entry`, `record_second_producer`, `effective_source_name`, `is_wildcard_member_shape`, `wildcard_import_has_match`, `for_each_connection_pair`, `source_satisfies_import`, `find_export_node`, `find_export_node_id`, `resolve_local_node_id`, `is_ordinary_resolvable_import`, `mutable_descriptor`) |
| `GraphBuilder_ConnectionMatching_smod.F90` | Match-connection resolution (`resolve_match_connection`, `for_each_matching_import`); unsatisfied-import checks (`graphbuilder_check_unsatisfied_imports`, `graphbuilder_unresolved_import_node_ids`, `connection_resolves_import`); activation of the items a connection matches (`graphbuilder_activate_connected_items`) |
| `GraphBuilder_ConnectionDestinations_smod.F90` | Destination-kind resolution for a matched connection: inout-borrower aliasing (`resolve_inout_destination`), callback destinations (`resolve_callback_destination`), Wildcard fan-in (`resolve_wildcard_destination`) |
| `GraphBuilder_ImportExportPropagation_smod.F90` | Import mirroring (`run_propagate_hook`) and export propagation (`run_export_propagate_hook`) up the hierarchy; re-export passthrough (`run_reexport_hook`, `reexport_one`); qualified-name resolution |
| `GraphBuilder_PayloadMaterialization_smod.F90` | Aliasing of a legacy export's Field or FieldBundle (`try_alias_export_field`, `find_alias_owner`, the "Aliasing the legacy export" section); export payload creation (`ensure_export_payload`: the one place that tries the alias first and creates a payload only when none was found; called twice from `resolve_one_pair` and once per expression input from `build_expression_evaluation`); chain-link materialization (`materialize_extension_chain`, `check_materializable`). Every item-class allowlist test here (chain-input gate in `ensure_export_payload`, both sides of `check_materializable`, the link check in `materialize_extension_chain`) is `is_graph_creatable_class`, each keeping its own failure message |
| `GraphBuilder_ExpressionResolution_smod.F90` | Expression names check (`run_expression_hook`, `check_expression_item`) and per-consumer evaluation (`build_expression_evaluation`) |
| `GraphBuilder_Freeze_smod.F90` | Hierarchy-wide freeze and convergence check (`run_graph_freeze_hook`): freezes every component's graph, then the hierarchy's forward network once (`freeze_forward_network`) |
| `GraphBuilder_Geometry_smod.F90` | Geometry push/pull (`run_geometry_hook`); its edges go in the forward network. `resolve_geometry_from_child` (pull) and `push_geometry_to_child` (push) are thin wrappers over one direction-parameterized `wire_geometry`, which adds the edge (or an extension chain when the characteristics mismatch) on the graph that owns the destination node: the component's own for a pull, the child's for a push. The push skips a component's own `FROM_CHILD` provider, which would close a cycle (`graphbuilder_resolve_geometry`). The same file holds the deferred-characteristic passes: `graphbuilder_resolve_deferred` and `graphbuilder_harvest_deferred`, whose `fill_deferred_from_handle` reads a bundle's geom through `get_unowned_geom` (`module-table.md`) |
| `GraphBuilder_CallbackWiring_smod.F90` | Wildcard/regex callback-argument wiring against the flattened qualified-export namespace. Matches are bound as members of a collection State. A member that agrees with the Invoker's side is used in place. A member that differs only in a kind that opts in to callback conversion (`build_return_transform`; today only units) gets a private forward chain to a new Invoker item and, when some method hands the argument to the Handler, a put chain back into the member (`find_or_build_extension_chain` with `put_leg` and `target_node_id`) in a put network owned by the collection's `ComponentGraph` and shared by the State's methods (`convert_callback_argument`). Any other difference, units that cannot convert, a non-Field member, and a contract with call scalars are named errors at connect. |
| `GraphBuilder_CallbackRealization_smod.F90` | Realization of each Handler's callback composite State at REALIZE_ACCEPTED (members created and completed, aliases shared with the INTERNAL item), and `realize_callback_copies`, which gives the converted Invoker items their Fields. A no-op unless the graph populates the real user states |
| `GraphBuilder_CallbackExecution_smod.F90` | Invoker-side `execute`: the iterator over the bound Handler members and `CallbackMemberHandle%execute()`. For a converted member each argument the method reads is sent first (advance the Invoker item's revision, pull the owner item through the put network), the Handler's procedure runs once, then each argument it writes is pulled back through the forward network after advancing the owner's revision. MAPL attaches `MAPL_NOT_IMPLEMENTED_METHOD` under every declared method before Handler code runs, so a method the Handler never attached fails in `EsmfStateMethodInvoker` naming the State and method; a Handler with no work to do in a method attaches `MAPL_NOOP_METHOD` and the call still happens |
| `GraphBuilder_LifecycleHooks_smod.F90` | Wrappers called from `OuterMetaComponent` lifecycle sites: advertise, activate, connect, populate-state hooks; logs `GraphResolutionEntry` results |
| `GraphBuilder_ServicePort_smod.F90` | Temporary SERVICE support, deleted when SERVICE is retired: the SERVICE bundle at advertise (`service_port_create_bundle`), the SERVICE pair walk and its checks (`graphbuilder_service_port_connect`, type-bound `service_port_connect`), and the predicates its hooks in other files call. Its header lists every hook; `git grep -n service_port_` finds them |
| `GraphBuilder_RunPhaseNode_smod.F90`, `GraphBuilder_RunPhasePull_smod.F90` | Dormant `MethodGraphNode` construction (no lifecycle hook builds the run-phase node; nothing reads or invokes it); run-phase pull and advance. `run_pull_hook` runs `ComponentGraph%update` on each of the component's own advertised imports before its user run, through the hierarchy's forward network, so it reaches a producer wherever the connection was declared; `run_advance_hook` advances the revision of its own advertised exports after a successful run. Both are no-ops outside `GRAPH` mode |
| `GraphBuilder_StatePopulation_smod.F90` | Populates the real `ESMF_State` from graph nodes (`graph` mode only; a no-op in `registry` and `both`). Optional `own_only` for advertise time; `populate_descendants` walks every descendant; `graphbuilder_populate_outer_state` fills the parent-visible outer states at realize_accepted (switch on). `collect_spec_entries` (declared items of the wanted intents, each with its resource-index node id, as private `SpecEntry` records) is the one intent filter behind `graphbuilder_populate_state`, `graphbuilder_populate_outer_state`, `populate_descendants` and `graphbuilder_allocate_activated`; `insert_alias` is the one add-or-replace of a named Field or FieldBundle alias plus `sync_alias_info`, used by `populate_one` and `populate_export_port` |
| `GraphBuilder_Visualization_smod.F90` | DOT/JSON enrichment |

Also: `GraphResolutionEntry*.F90` (structured resolution report),
`GraphScenarioBootstrap.F90` (YAML-driven fixture setup used by scenario
tests and `apps/graph_diagnostic`), `OuterMetaComponent.F90` +
`OuterMetaComponent/` (submodule files; owns a `HierarchyId`, a
`ComponentGraph`, child drivers, and the legacy `StateRegistry`;
`get_hierarchy_graph()` returns a pointer to the hierarchy's one
`HierarchyGraph`, valid within one routine, not to be stored).

Three shared walk helpers, all using the same internal-procedure callback
idiom (the caller passes a host-associated internal procedure as `op`, so no
context type is needed): `for_each_connection_pair`
(`GraphBuilder_ConnectionResolution_smod.F90`, the one Match/Simple loop for
the three connection-resolution passes); `for_each_child` (module-private) /
`for_each_descendant` (`GraphBuilder.F90`, public for the same gfortran
cross-submodule linkage reason as `is_self`; pre-order over the component
tree, the op can clear its `descend` flag to skip a subtree); and
`for_each_state_item_node` (`graph/StateItemNodeWalk.F90`, a
`StateItemNode`-filtered walk over a graph's own `get_node_ids()`, skipping
null or non-`StateItemNode` targets; it stops at the first failing `op`, so
an `op` that must see every node reports success itself).

`superstructure/generic/tests/` holds `Test_GraphBuilder_*.pf` (one per
submodule area), `Test_ComponentHierarchyGraph.pf` (includes the
`find_export_port`, `has_export_port` and `has_import_port_value` lookups),
`Test_GraphBuilderPropagation.pf`,
`Test_GraphBuilderEquivalence.pf`, `Test_GraphEquivalenceHarness.pf`,
`Test_GraphModeDemonstration.pf`, `Test_GraphMode.pf`,
`Test_GraphBuilderMaterializeGate.pf` (materialization gates, export
aliasing by owner walk and for bundle exports `test_alias_*`, graph-created
VECTOR and BRACKET bundles for exact-match exports and chain inputs, bundle
chain links, and graph-mode state population, including bundles
(`test_populate_state_*bundle*`) and the outer-state population tests
`test_populate_outer_state_*`), `Test_GraphGeometryHook.pf`,
`Test_ForwardNetworkErrors.pf` (the forward-producer error message),
`Test_GraphAddressStability.pf` (with the graph owning the user states, the
data address of a BRACKET-to-FIELD import, of a regridded BRACKET-to-FIELD
import and of the members of a regridded VECTOR import stays fixed over run
steps; fixture `graph-scenarios/bracket_time_interp`),
`Test_GraphBuilder_ConnectionResolution.pf` (includes the Wildcard and
callback paths with a qualified source component such as `MID/SRC`: members
and descendants bind with names relative to the source, a missing source
fails with `status /= 0`), `Test_GraphBuilder_RunPhaseNode.pf` (the dormant run-phase builder, and that
`run_connect_hook` leaves the run-phase NodeId invalid), and
the fixtures `tests/scenarios/` (legacy YAML scenarios) and
`tests/graph-scenarios/` (graph-mode fixtures). `Test_Scenarios.pf` also has
`check_legacy_couplers` (`lifecycle-and-ports.md`, "Lifecycle call sites") and the bundle scenarios `vector_regrid` and
`bracket_regrid`; the BRACKET export of the latter is declared in code by
`tests/gridcomps/ProtoBracketGridComp.F90`, since YAML cannot declare a
bracket. The Field vertical scenarios `vertical_regridding`,
`vertical_alignment_regrid`, `vertical_alignment_with_grid` and
`vertical_alignment_same_grid` (each `chain: [vertical]`) and
`vertical_orientation_flip` (`chain: [orientation]`) are `graph_ready`, as are
the VECTOR scenarios `vector_1` (`chain: [geometry, vertical]`),
`vector_vertical_regrid` (`chain: [vertical]`) and `vector_orientation_flip`
(`chain: [orientation]`); `vertical_regridding_2` and `vertical_regridding_3`
(model grids) are not (`scenario_table()`, 54 entries). The scenario checker's `step_kind`
names a step that changes both the vertical grid and the orientation
`vertical`.

Regrid scenarios built on the Field and bracket cases: `bracket_regrid_r8`
(`chain: [geometry, item_shape, typekind]`), `regrid_units` and
`regrid_units_r8` (`[geometry, units]` and `[geometry, units, typekind]`) and
`regrid_vertical` (`[geometry, vertical]`). A `graph:` connection's
`conservative` key reads the regridder param of the chain's horizontal regrid
step (`regrid`, `bracket_regrid` assert `false`). The scenarios shaped like
ExtData use `tests/gridcomps/ProtoExtDataBracketGridComp.F90`, a provider
that declares a BRACKET export with no geometry and records, in its own
`GENERIC::INIT_REALIZE_PROVIDED` phase, the geom, typekind, stagger,
`regridder_param_info` and (per setservices entry) ungridded dims or a vertical grid
on the bundle, as ExtData's `PrimaryExport%complete_export_spec` does:
`extdata_bracket_conserve` (CONSERVE read back; `graph_ready`) and
`extdata_bracket_ungridded` (extra dimension read back; `graph_ready`).
`extdata_bracket_3d` (a vertical grid and stagger recorded by the provider)
is not `graph_ready` and runs under `MAPL.generic.scenarios.pending` (see `known-limitations.md`).

### 1.3 Specification-to-source correspondence

`docs/graph/spec/README.md` has the authoritative document map. Key
pairs: `03` ↔ `GraphNode` family; `05` ↔ `id_types/`; `06` ↔
`DependencyNetwork.F90`; `07` ↔ `ComponentGraph.F90`; `08` ↔
`GraphBuilder*.F90`; `02` ↔ `OuterMetaComponent`; `18` ↔
`characteristics/`.


### 2.5 `GraphBuilder.F90` and submodules: `public ::` rule

Any plain (non-`module` interface) helper declared in `GraphBuilder.F90`
and called from a submodule needs an explicit `public ::` line. NAG
accepts a missing one; gfortran fails at link with `Undefined symbols`.

### 2.6 Resolution coverage by item class

| Item class | Graph-mode path |
|---|---|
| FIELD, FIELDBUNDLE, STATE | Ordinary resolution + characteristic extension chain. A geometry mismatch on a FIELDBUNDLE or STATE builds no step (see `known-limitations.md`, not planned). A plain STATE or FIELDBUNDLE (no members, no callback interface; `is_graph_passthrough_class`, `is_passthrough_node`) is an opaque pass-through: advertise gives it an empty container (where the graph fills the user states), the component fills it, connections and re-exports alias it, and the unit and geometry checks never look inside. A plain STATE wired to a composite STATE is refused (`plain_composite_state_mismatch`) |
| VECTOR, BRACKET (geometry mismatch) | The extension chain holds a `HorizontalBundleRegridTransform` link of the item's class (BRACKET→FIELD adds time interpolation after it). `materialize_extension_chain` completes a VECTOR or BRACKET link as an `ALLOCATED` memberless `FieldBundle` of that type; the Transforms create the members at compute. A link declared any other non-FIELD class is refused with `unsupported_item_class:<class>` (`materialize_extension_chain`). `check_materializable` admits FIELD, VECTOR and BRACKET on both sides (`is_graph_creatable_class`; a BRACKET import is admitted unconditionally, not only for a chain input); SERVICE and every other class give `unsupported_item_class:<class>`. A VECTOR or BRACKET export the graph consumes (exact match, or the input of a chain) is not aliased from legacy when none is there: the graph's advertise-created bundle is completed in place with its members by `try_materialize_field_extension` (`with_members`), or, where the graph fills the user states, marked `ACTIVE` and completed with its members by its owner's `allocate_activated`; a legacy bundle in the owner's user export state is aliased instead when the switch is off (the "Aliasing the legacy export" section). A VECTOR with a vertical-grid or orientation mismatch gets a vertical Transform link of the item's class (`VerticalColumnRegridTransform` or `VerticalFlipTransform`, bundle branch), a memberless bundle filled at compute like the horizontal link; a BRACKET's vertical link is a Field link, because the time interpolation makes it a Field first. A chain link takes its declared class from its `ITEM_SHAPE` entry (`StateItemDescriptor%take_declared_item_type_from_shape`; an EXPRESSION shape gives FIELD) |
| BRACKET → FIELD | `ItemShapeCharacteristic` + `BracketTimeInterpolationTransform` |
| VECTORBRACKET | Not handled: legacy only (matrix: VECTOR unsupported, others incompatible). `to_itemtype` in the compiled parser does not parse `'vector_bracket'`. Horizontal regrid and time interpolation are planned (see `known-limitations.md`) |
| EXPRESSION | Placeholder export; names check in `graphbuilder_run_expression_hook`; one `ExpressionTransform` (N:1) evaluation per consumer, built in `resolve_one_pair` |
| WILDCARD | `resolve_wildcard_destination` (fan-in of every matching FIELD producer as composite members; other shapes are skipped) |
| SERVICE | Temporary support, retired with SERVICE (`GraphBuilder_ServicePort_smod.F90`). Outside registry mode every SERVICE node (the provider's export, each subscriber's import) gets its own empty `MAPL_FIELDBUNDLETYPE_SERVICE` bundle at advertise, `ACTIVE` so the created-payload paths leave it alone. `resolve_one_pair` skips a SERVICE pair after `set_has_subscribers` (no edge, no alias, no `check_materializable`). `service_port_connect`, called from `initialize_accept_transfer.F90` after the connect hook, walks the component's connections in declaration order and, for each SERVICE pair, adds `MAPL_NamedAlias` members of the subscriber's INTERNAL Fields (in `items` order, read from `StateItemDescriptor%get_service_port_items`) to the subscriber's bundle and to the provider's, once per pair (reuse key `SERVICE_PAIR:`). Each member is resolved against a probe of the provider component's geometry, vertical grid and empty ungridded dims (`VariableSpec%make_service_port_characteristics`); a mismatch, a duplicate member name, an item that is not an INTERNAL Field, or a component subscribing to itself fails the pair (fatal in `GRAPH` mode, a warning in `both` mode). `populate_one` puts the node's own bundle in both the import and export states. A SERVICE item has no GEOMETRY entry (`make_geometry_characteristic`): its members are checked against the provider component's geom, and an entry nothing fills would fail freeze for a provider with no geom (`service_provider_no_geom`). `is_ordinary_resolvable_import` keeps an unresolved SERVICE import from being propagated to an ancestor |
| Callback arguments | `GraphBuilder_CallbackWiring_smod.F90` (wiring and conversion), `GraphBuilder_CallbackRealization_smod.F90`, `GraphBuilder_CallbackExecution_smod.F90` |

### 2.7 Aliasing the legacy export (`try_alias_export_field`)

With the user-state switch off, resolution aliases the export's real payload
from the legacy user export state instead of creating one. With the switch
on (`graph_populates_user_states()`) it returns `found = .false.` at once,
because the state holds the node's own created Field.

- It takes the export **port name** (`effective_source_name`, the key
  `find_export_node_id` uses), not the node's short name. A qualified source
  component (`a/b`) is resolved with `resolve_qualified_component`.
- `find_alias_owner` walks the export-port tables down from the source
  component to the component whose user export state holds the item, and
  returns that component plus a `sub_path` (the nested States inside its
  export state down to the item; empty at the top level). The item is read
  there under the leaf name. A name without `/` is the component's own
  export or re-export (`sub_path` empty). A `<child>/<leaf>` port is either
  passed up unchanged from a deeper level (a child carries the same port
  name: recurse) or is that child's own export (the child is named `<child>`
  and has a port `<leaf>`). Otherwise a name with a `/` that the component
  itself exports (for example a stat gridcomp's `A/QV_MIN`) is its own
  export: the component is returned with `sub_path` equal to everything
  before the last `/`, because legacy `FieldClassAspect%add_to_state` puts
  that Field under the leaf in the nested State `<sub_path>`. Port names are
  qualified once, at the immediate parent, so a split at the last `/` alone
  is wrong for a port propagated through two or more ancestors. No owner found gives `found = .false.`.
- `try_alias_export_field` reads the leaf from that sub-state through the
  read-only `find_substate`: it walks the `sub_path` levels
  without creating any, and a level that is absent, or not a State, gives
  `found = .false.` (nothing to alias yet, as for a missing item). Only
  the owner's own export state is searched; the alias is made under the leaf
  name.
- By item kind in the owner's state: a Field is aliased with
  `MAPL_NamedAlias` and set as the node payload (a created placeholder is
  destroyed unless it shares its host with the alias); a `FieldBundle`
  (VECTOR or BRACKET export) is aliased the same way. A payload
  that is only created is replaced and destroyed: the placeholder Field of
  a node declared FIELD, or an advertise-created VECTOR or BRACKET bundle
  with its members (`MAPL_FieldBundleDestroy`). A legacy Field aliased over
  a created bundle destroys it the same way. A bundle already completed
  by a connection is not destroyed when later replaced by an alias. Any
  other kind (a nested State), or no item, gives `found = .false.` without
  failure and the caller falls through to its existing path.
- An expression input is not aliased unless its declared item type is FIELD:
  `ExpressionTransform` reads every input with `get_field`, so `build_expression_evaluation` reports
  `unsupported_item_class:<class>` at resolve time, before the alias call.
- The Wildcard and callback paths resolve a qualified source component
  (`MID/SRC`) with `resolve_qualified_component`, like the other paths; the
  namespace entry names are relative to that source component.
