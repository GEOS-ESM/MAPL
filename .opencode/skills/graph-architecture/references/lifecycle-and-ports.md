# Import-port tables and lifecycle call sites

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` sections: 2.3, 2.4. Headings keep the old section numbers.

### 2.3 Import-port table vs. resource index

- **Resource index** (`ComponentGraph%get_resource_index`): populated
  only for a directly advertised item (`advertise_one`).
- **Import-port table** (`get_import_ports`/`add_import_port`): directly
  advertised imports **and** imports mirrored up from a child. A mirrored
  entry deliberately has no resource-index entry.
- **Export-port table**: directly advertised exports and propagated
  exports. A propagated export's `StateItemNode%short_name` is never
  rewritten; `ComponentGraph%get_export_port_name()` (a sparse
  `PortId→qualified_name` side map) carries the ancestor-qualified name
  `child_name/short_name`, qualified once, at the immediate parent. It returns `''` for a node that is not a candidate (not an exported port).
- `for_each_matching_import` walks the import-port table, so it finds
  mirrored imports like direct ones. Never re-derive a destination's
  `NodeId` with `resolve_local_node_id` (resource-index lookup); use the
  found `StateItemNode%get_node_id()`. Same for `find_export_node_id`.
- Composite members are not independently addressable: they appear in no
  resource index or port table.
- `ComponentGraph` scans its own private port tables in place for three
  lookups, instead of a caller deep-copying the table with
  `get_export_ports`/`get_import_ports` and scanning by hand:
  `find_export_port(name, node_id)` (first match in `PortId` order, skips
  `''` names and non-`StateItemNode` targets), `has_export_port(id, name)`
  (exact `(id, name)` pair, the diamond case) and
  `has_import_port_value(node_id)` (`NodeId` match on the import-port
  values). `find_export_node` (`GraphBuilder_ConnectionResolution_smod.F90`,
  the hot path for connection/expression lookups) is a thin wrapper over
  `find_export_port` and does not copy the port table.

### 2.4 Lifecycle call sites (all in `OuterMetaComponent/`)

| File | Sequence |
|---|---|
| `initialize_advertise.F90` | `recurse()` (children first) → `self_advertise` → `gb%run_advertise_hook` → `gb%run_reexport_hook` → legacy `process_connections` → `gb%run_activate_hook` → `gb%run_propagate_hook` → `registry%propagate_unsatisfied_imports` → `gb%run_export_propagate_hook` → `registry%propagate_exports` → either `gb%run_populate_state_hook(..., own_only=.true.)` (user-state switch on) or `registry%add_to_states(mode='user')` |
| `initialize_accept_transfer.F90` | `gb%run_connect_hook`, then `gb%service_port_connect` (temporary SERVICE support; `graphbuilder-integration.md`), then `gb%run_expression_hook`, then `gb%run_populate_state_hook` |
| `initialize_geom_b.F90` | `gb%run_geometry_hook` |
| `initialize_realize_accepted.F90` | `recurse()` → user phase → legacy `registry%allocate` → `gb%allocate_activated` → user-state `add_to_states(mode='user')` (switch off only) → outer states: `gb%run_populate_outer_hook` (switch on, `GRAPH` mode) or `registry%add_to_states(mode='outer')` |
| `initialize_graph_freeze.F90` | `gb%run_graph_freeze_hook` (root only) |
| `run_user.F90` | import couplers (legacy) → `gb%run_pull_hook` → user run → `gb%run_advance_hook` → export couplers (legacy); both coupler loops are skipped when `graph_populates_user_states()`, and so is the import-coupler initialize in `initialize_user.F90` |

The graph mode, the user-state switch and the extension-materialization
switch are per hierarchy, stored in the hierarchy's `HierarchyResources`:
`init_meta.F90` creates the hierarchy with the root's mode (the root's
`graph_mode` hconfig key, else the `mapl: graph_mode:` framework default), and
`add_child_by_spec.F90` fails a child that asks for a different mode.
`OuterMetaComponent%graph_mode()`, `graph_populates_user_states()` and
`materialize_extensions_enabled()` read them (`OuterMetaComponent/graph_mode_accessors.F90`);
tests set them with the `HierarchyRegistry` per-hierarchy setters.

`run_reexport_hook` runs after `run_advertise_hook` and before export
propagation: for each `ReexportConnection` it adds an export port named by
the re-export destination, bound to the source's existing node (an own
INTERNAL-intent node by resource index, or a descendant export's node by
port name). A repeat of the same name and node is a no-op; a different node
fails (`reexport_one`).
The internal gets no port or mirror of its own.

With the user-state switch off (default) legacy fills the real user states and
the graph creates, completes and aliases Fields, creates and completes VECTOR
and BRACKET bundles (`graphbuilder-integration.md`, "Resolution coverage by item class"), and aliases the legacy FieldBundle of a VECTOR
or BRACKET export (`graphbuilder-integration.md`, "Aliasing the legacy export"); `populate` inserts only completed Fields
(never a bundle). With the switch off it writes only the real import state
and skips INTERNAL and EXPORT, which legacy filled and its gridcomp holds
(`populate_one`). At accept_transfer, off: legacy fills
the real user states, then the call site passes scratch states (real import
state, throwaway export and internal) to the populate hook. On, in `GRAPH` mode: legacy
user-state population is skipped (`initialize_advertise`,
`initialize_realize_accepted`), the call site passes the real user states,
and `populate` fills the real user import, internal and export states and
completes INTERNAL Fields. In that mode the legacy import and export couplers
do not run, and the import couplers are not
initialized: their payload Fields are never
written, so running them would convert the unwritten fill value. The graph
pulls the imports itself (`run_pull_hook`) and advances the exports
(`run_advance_hook`). With the switch off, in `REGISTRY` mode and in `BOTH`
mode the couplers still run.
`Test_Scenarios.pf` `check_legacy_couplers` asserts, for the four units
scenarios that set the switch (`invalidate`, `units_mismatch_run_phase`,
`grandparent_units_run_phase`, `units_and_typekind_mismatch`), that every
legacy coupler's `import[1]` and `export[1]` Field still holds the fill
sentinel, compared by bits (`check_legacy_couplers`).

With the switch on, population runs twice. At the end of ADVERTISE the hook runs with `own_only`: only the
component's own user states, each item's own created Field, with the
non-structural keys written through `SYNC_PHASE_ADVERTISED` (units, standard
name, long name, ...; never geom or typekind), no child walk, no completion
and no allocation (`write_advertised_keys`). A user
gridcomp that reads its own state in `INIT_MODIFY_ADVERTISED` therefore
finds its items. `populate_one` is substate-aware (`get_target_substate`,
shared with the export-port walk): a qualified name `A/E_A1` is inserted as
`E_A1` in substate `A`. With the switch off, `own_only` is a no-op, which
keeps the key write off graph-created Fields. The advertise-time call is
hook style: a failure is logged as a warning by `report_if_failed` and advertise continues. The accept_transfer pass then repeats the insert (add-or-replace
by alias name, so it is idempotent) and walks every descendant, not only
direct children (`populate_descendants`), each against the forward network;
below the direct children an import with no producer yet gets no
own-created fallback, because an ancestor whose connection supplies it
inserts the right Field and the fallback would replace it. Default
activation is recorded at advertise (`advertise_single` marks the Field or
bundle ACTIVE with `activate_node`): every INTERNAL, every EXPORT when the
component sets `activate_all_exports`, every non-callback IMPORT when it
sets `activate_all_imports`. `populate` only describes created items; at
realize_accepted `allocate_activated` allocates each ACTIVE item whose
descriptor is complete by then, an IMPORT only under `activate_all_imports`
and with no producer edge. A connected export and each chain link or
expression result the connection added are only marked ACTIVE at connect;
the same pass allocates them (unnamed nodes through
`for_each_state_item_node`, memberless). Beyond the first hop,
`find_materialized_predecessor` counts an ACTIVE node that this pass will
allocate (`will_be_allocated`) as the producer, so an import can alias it
before allocation. Any other unconnected export or import stays created, never
allocated. With the switch on, `populate` also walks the component's
export-port table (`populate_export_ports`, `populate_export_port`). Each port's bound-node
Field is aliased into the user export state under the PORT's name: a renamed
re-export or a re-exported INTERNAL. A port is skipped only when the
declared export of the same name resolves to the same node; a same-named re-export of a child's export is a different node
and is added. An INTERNAL-bound port is completed and allocated; an
export-bound port is only described, so it stays `CREATED`/`GRIDSET`.
A node holding neither a Field nor a FieldBundle is skipped. A propagated port (a slash in the name)
is skipped by the user passes (advertise and accept_transfer): the
`include_propagated` argument is false for them, and a propagated child
export is written only to the outer export state, as legacy does. `sync_alias_info` writes the
per-alias keys (long_name, restart mode) on each alias. With the switch off,
or in `BOTH` mode, the walk adds nothing.

Bundles: with the switch on, `populate_one` and `populate_export_port` read
the node's payload with `get_item_if_materialized` (a Field or a FieldBundle)
and insert a bundle as a named alias, like a Field. A VECTOR or
BRACKET export goes into the user and outer export states; an import is
found by the producer walk (`find_materialized_predecessor` accepts a bundle
payload that is not merely created); an unconnected VECTOR import keeps its
own empty bundle, and an unconnected export keeps its empty bundle too.
`allocate_activated` completes a VECTOR internal with its two members, as it
does a Field internal. With the switch off legacy fills the states and the
graph adds only Fields. `sync_alias_info` does nothing for a
bundle alias. A SERVICE item is the exception: with the switch on,
`populate_one` puts its own bundle in both the import and the export
state (user and outer), as legacy `ServiceClassAspect%add_to_state`
does, and never walks predecessors.

The graph also fills the **outer** import and export states, the ones the
parent sees, at `INIT_REALIZE_ACCEPTED` (not accept_transfer: a child's accept_transfer fill runs before the parent's
connect step). `gb%run_populate_outer_hook` calls
`graphbuilder_populate_outer_state`: a third populate call,
on the outer `MultiState`, reusing `populate_one` (declared IMPORT and
EXPORT items only, `own_only` false, own-created fallback allowed) and then
`populate_export_ports` with `include_propagated` true, so a propagated
`child/E` lands in a substate of the outer export state, made by
`get_substate` as `FieldClassAspect%add_to_state` does
(`populate_export_port`). INTERNAL items and
descendants are skipped: each component fills its own outer states at its
own realize_accepted. The user and outer aliases are two named aliases of one
`ESMF_Field` (`Test_GraphModeDemonstration.pf`,
`test_switch_on_outer_states_share_user_fields`). A hook failure is a
warning, like the other hooks (`report_if_failed`). The legacy path that stays:
with the switch off, or outside `GRAPH` mode (the switch is gated by
`graph_populates_user_states()`),
`registry%add_to_states(mode='outer')` fills the outer states at
`initialize_realize_accepted.F90`; in `REGISTRY` and `BOTH` mode legacy also fills
them at accept_transfer. The graph
does not write position-labelled names such as `T(1)`; their expectation
items carry `legacy_only: true`, which `Test_Scenarios` skips when it applied
the switch (the `legacy_only` test in `check`).

`MAPL_SCENARIO_GRAPH_OWNS_USER_STATES` turns the switch on in
`Test_Scenarios` for every scenario, and a `scenario_table()` entry can set
`graph_owns_user_states` for one scenario (`scenario_reexport_twice`,
`regrid`, `regrid_r8`, `regrid_units`, `regrid_units_r8`, `regrid_vertical`,
`vector_regrid`, `bracket_regrid`, `bracket_regrid_r8`,
`extdata_bracket_conserve`, `extdata_bracket_ungridded`, `invalidate`,
`vertical_regridding`, `vertical_orientation_flip`, `vector_1`,
`vector_vertical_regrid`, `vector_orientation_flip`,
`expression_per_consumer_r8` (graph mode only), and the `graph-scenarios` `plain_field`,
`units_mismatch_run_phase`, `grandparent_units_run_phase`,
`units_and_typekind_mismatch` and `graphbuilder_propagation` do;
`scenario_table()` in `Test_Scenarios.pf`). Either way the switch is
on only in `GRAPH` mode (`this%graph_owns_states` in `Scenario%setup`). Scenarios
that do not yet pass with the switch on are recorded in the tasks.md 3.41a,
3.41b and 3.44 Status; `scenario-parity.md` lists the measured rows. `statistics_real` keeps the flag off because, with the switch on, `graph_freeze:characteristics_resolved` fails: GEOMETRY is still DEFERRED at freeze on 33 `stat` items (`mirror_geom` internals and the VECTOR stats' exports), not because of the slash-named export alias (`scenario-parity.md`, `statistics_real` row).

`run_propagate_hook` must follow `run_activate_hook`: an import resolved
by a connection declared at this level must be reflected before this
level's mirroring step reads child state, or it is needlessly mirrored
upward. Legacy registry calls and graph hooks both run unconditionally;
`graph_mode()` only gates whether the graph result feeds the real
`ESMF_State` (see skill `generic-layer-architecture`, `references/interfaces-and-graph-seam.md`, "`GRAPH_MODE_*`" section).

Activation. With the user-state switch on, `run_activate_hook` also calls
`graphbuilder_activate_connected_items` (`GraphBuilder_ConnectionMatching_smod.F90`):
for every Match or Simple connection (connect-all is a MatchConnection) it
marks the graph's created Field or bundle of each matched destination import
and of the exact-name source export `ACTIVE`, as legacy `Connection%activate`
does for its specs. A provider that serves only the exports it finds `ACTIVE`
(ExtData's `get_active_items`) depends on this, and it runs in
`INIT_ADVERTISE`, before `INIT_REALIZE_PROVIDED`. `payload_is_created` counts
`ACTIVE` like `CREATED`: the item is still not realized. Nothing is written
without the switch, and an unconnected export stays `CREATED`.

Provider read-back ordering. A provider that learns a value at realize time
(ExtData, for the regrid method and the ungridded dims of a file variable)
records it on its export in `GENERIC::INIT_REALIZE_PROVIDED`. At advertise
the graph wrote only the non-structural keys (`own_only` populate). The
STRUCTURAL write of the descriptor onto a created export happens in the full
`populate_state` at accept_transfer (`describe_created_field`), after the
connect hook's `graphbuilder_harvest_deferred`. The harvest therefore has to
run first, and does: otherwise that write would overwrite the provider's
recorded value with the declared one. A Field export stays `GRIDSET`
(created) and is completed later from its Info, so it carries the harvested
dims too.
