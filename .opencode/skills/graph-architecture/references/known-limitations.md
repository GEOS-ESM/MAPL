# Known limitations (current)

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` sections: 3. Headings keep the old section numbers.

## 3. Known limitations (current)

- Callbacks work on one grid. A member on another grid is an error at connect. A member in different units than the contract states is converted: the Invoker works on its own copy, built by a private forward chain after the Handler's procedure and a put chain before it (`put_leg`, `target_node_id`), and MAPL pulls the put network inside `execute` (`docs/graph/callbacks.md`, "Units conversion"). Only units opts in (`build_return_transform`). A converted argument in a contract with call scalars, two converted arguments that alias one owner item and are both sent back, a put (or first `inout`) of an argument no earlier method returned, and an Invoker whose put interleaves with another caller's on the same owner item are limits (the last is unchecked; components run sequentially).
- `WeightedDeltaBackTransform` and `ConservativeColumnFillTransform` cannot be two steps of one put network yet. Both produce the owner item, so an intermediate item is needed between them, but each uses the port name `owner` for its input and its output, and a port name has one binding per network. They need a different output port name first. The delta-back alone works in place.
- A horizontal regrid is built only for a pair whose two sides hold an
  `ESMF_Geom` (`characteristic-details.md`, Geometry). An id-only geometry pair, and a geometry mismatch on a
  FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE or WILDCARD item, are reported
  unsupported, so the graph leaves those connections unwired. A VECTOR or
  BRACKET geometry mismatch builds a `HorizontalBundleRegridTransform` chain
  whose links are memberless bundles filled at compute; units and typekind
  steps on a VECTOR are built too. VECTORBRACKET and plain FIELDBUNDLE
  have no bundle Transform. Status of each unsupported case (owner
  decisions, 2026-12-02):
  - **Not planned:** FIELDBUNDLE (a plain bundle gets no transforms, as
    legacy `StateClassAspect`); SERVICE (being replaced by callbacks).
    Under the temporary SERVICE support, a SERVICE member on another grid
    is an error at connect, not a regrid.
    STATE: a plain STATE or FIELDBUNDLE is an opaque pass-through (issue #5613, `graphbuilder-integration.md`, "Resolution coverage by item class"); a STATE with members or a callback interface is a composite and is not.
    Also not planned: an id-only geometry pair (no geom to regrid between). They stay
    reported unsupported by design.
  - **Planned:** VECTORBRACKET horizontal regrid and time interpolation (the
    owner expects use cases). `VECTORBRACKET`→`VECTOR` stays `UNSUPPORTED` in
    `ItemShapeCharacteristic` until then.
  - **Unchanged:** WILDCARD (fan-in is resolved by `resolve_wildcard_destination`; a
    geometry step is not built).
- A regrid with a dynamic mask (CONSERVE, and the mask a read-back ExtData
  note carries) of a field that has ungridded dimensions goes through
  `EsmfRegridder` `regrid_ungridded`, whose `get_slice` takes a rank-3
  pointer. A vertical field with one more dimension (rank 4) therefore
  fails there (status 13), in legacy as well; it is not a graph issue
  (found with `extdata_bracket_3d` before the proto was split).
- An export marked deferred (`DEFERRED_VERTICAL_GRID`,
  `DEFERRED_VERTICAL_STAGGER`, `DEFERRED_VERTICAL_ALIGNMENT` in `deferred=`)
  takes its provider's recorded vertical grid, vertical stagger and
  orientation instead of settling from component defaults. Without the markers,
  when the export lives
  in a component with no vertical grid, GEOM_B drops the undeclared
  vertical-grid entry and gives the stagger entry NONE before the provider's
  own phase records them, and the connection fails with `no registered
  extension provider for mismatched characteristic B:I_ED:VERTICAL_STAGGER`.
  ExtData and the scenario provider `ProtoExtDataBracketGridComp` mark all
  three. Geometry's regrid method and UngriddedDims are read back
  (`characteristic-details.md`).
- SERVICE is being retired in favor of callbacks; until then the graph has
  temporary, limited SERVICE support (`GraphBuilder_ServicePort_smod.F90`,
  plan task `C2-service-exports`, #5597; `graphbuilder-integration.md`,
  "Resolution coverage by item class"). Its limits: no Transform of any
  kind, so a member on another grid or vertical grid, or with ungridded
  dimensions, is an error at connect (fatal in `GRAPH` mode, a warning in
  `both` mode); units and typekind are not compared; DU/SS bins are not
  split into members; an unconnected SERVICE import is not propagated to an
  ancestor, and a provider is the connection's `src_comp` (no family
  connects to propagated subscribers).
 A VECTOR or BRACKET export is created by the graph (`extension-chains-and-materialization.md`; `graphbuilder-integration.md`, "Resolution coverage by item class"), but a
  user that reads the members of a chain-tip import bundle at init sees
  none until the first compute: chain links are memberless. A BRACKET
  export with no `bracket_size`, or more than 2, fails at connect with a
  message.
- The vertical steps cover a Field and a VECTOR. A pair of any other bundle
  class (FIELDBUNDLE, VECTORBRACKET) or of SERVICE, STATE or WILDCARD with a
  vertical-grid or orientation mismatch is reported unsupported; a BRACKET
  needs none, because it is a Field before the vertical step.
- A vertical regrid is built only between two grids that both hold level
  values for their one shared dimension (fixed-levels grids), at level
  centers, for R4 and R8 and linear interpolation. A model grid on either side (its
  levels are a PLE/ZLE field) and a non-`CENTER` stagger are
  reported unsupported at connect (`vertical_regridding_2` and
  `vertical_regridding_3` stay `graph_ready = .false.`), and so is a
  stagger-only mismatch. A Basic grid against a fixed or model grid of another
  level count fails `build_transform` (no common dimension), as in legacy.
  An orientation-only mismatch gets a `VerticalFlipTransform`, except where
  either grid is Basic: a Basic grid has no direction, so the pair builds no
  step and the data are copied in the export's level order, with a connect-time
  warning only when the Basic side has an explicit alignment opposite to the
  partner's real direction. Legacy errors at connect for a Basic pair whose
  alignments differ (`make_transform` needs a common physical dimension and
  `BasicVerticalGrid%get_coordinate_field` fails), so no scenario covers it
  (`scenario-parity.md`).
- An expression whose consumer has precision R8 (`expression_per_consumer_r8`)
  cannot run end to end with the user-state switch off: the legacy couplers
  run and fail on the expression item. With the switch on they are skipped
  and the scenario passes: its table entry sets `graph_owns_user_states`
  and it runs ready, in graph mode only (see `docs/graph/scenario-parity.md`).
- No run-phase node is built at connect time: `graphbuilder_build_run_phase_node`
  and `OuterMetaComponent%get_run_phase_method_node_id` are dormant, because
  nothing invokes the node and its arguments are keyed by short name only (a
  component with an import and an export of one name cannot be built).
  Reviving it needs a graph-mode skip of the legacy run call. The
  `graph: nodes:` count of a scenario's root graph
  therefore holds no run-phase node.
- The outer states are written by the graph only with the user-state switch
  on in `GRAPH` mode (`lifecycle-and-ports.md`, "Lifecycle call sites"); otherwise legacy fills them. The outer
  population covers Fields and, with the switch on, VECTOR and BRACKET
  bundles (`graphbuilder_populate_outer_state` reuses `populate_one`), and never writes
  position-labelled names (`T(1)`).
- User-state population covers Fields and, with the switch on, VECTOR and
  BRACKET bundles (empty at advertise, see `lifecycle-and-ports.md`, "Lifecycle call sites"); states and composites are
  not populated at advertise or later. Items a
  user gridcomp advertises itself with `mapl_GridCompAdvertiseVariable` are
  not in the graph, so they are not populated (tasks.md 3.44 Status).
- Export-port population: a port name that collides with an existing
  non-port item replaces it silently (no duplicate-name assertion).
  The port walk reads the
  component's own export-port table and has no depth limit; the walk over
  the declared imports and exports of the descendants reaches every
  descendant (`populate_descendants`). Composites are not populated. The scenarios that still fail with the switch on are in the
  tasks.md 3.41b and 3.44 Status.
- `find_materialized_predecessor` skips a created-only Field and reports
  not found past one; payload readers must tolerate EMPTY and GRIDSET
  Fields.
- Some mismatches are detected but not repaired (see `build-transform-coverage.md`, `characteristic-details.md`): VerticalGrid
  for a model grid, a non-`CENTER` stagger or an item class other
  than FIELD and VECTOR, VerticalStagger, VerticalOrientation for an item
  class other than FIELD and VECTOR, a QuantityType
  basis-only mismatch, VECTORBRACKET→VECTOR, and Geometry for an id-only
  pair or a FIELDBUNDLE, VECTORBRACKET, SERVICE, STATE or WILDCARD item
  (which of these are planned: first bullet).
- A mirrored (propagated) import is not inserted into the real
  `ESMF_State` under a child-qualified name (archived task 6.7 of
  `hierarchy-wide-component-graph`; needs a new branch in
  `graphbuilder_populate_state`).
- Ordinary inout in the general case (Phase 5b2) is blocked on a design
  addendum (`spec/20-implementation-roadmap.md`).
- Mismatched kinds are ordered by the tip's
  `ItemShapeCharacteristic%get_extension_order` in
  `resolve_characteristics`; each step replaces its `covered_kinds` on the
  tip.
- Legacy retirement (`registry/`, `specs/*Aspect`, legacy `transforms/`)
  is not started. Its graph-side prerequisites in roadmap §20.4.11 (3b2,
  7a, 7b, 7c, 12, 13) have all landed.
