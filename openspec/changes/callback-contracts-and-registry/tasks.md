## 0. Probes (no production code) — done, see `tasks-done.md`

## 1. Data model — done, see `tasks-done.md`

## 2. Info support — done, see `tasks-done.md`

## 3. Registration file

- [x] 3.1 CRC-32 utility over a file's bytes (utils), with a known-vector
  test.
- [x] 3.2 Loader: read `./callback_interfaces.yaml` with HConfig, build
  and validate every entry, register all or none; errors name file,
  interface, key and legal names. Tests: `toy_scaling` loads exactly;
  F9; MF2; MF3; unknown key; missing file leaves an empty registry
  marked "no file". Depends on 1.x.
- [x] 3.3 Call the loader from `MaplFramework%initialize`; "no file
  found" error on first interface lookup with an empty no-file
  registry. Test under a `mapl_pFUnit_Initialize_mod` executable.
- [x] 3.4 Freeze and startup report in `mapl_cap_create` before
  `make_driver` (path, CRC-32, sorted interfaces with version and
  summary). Test F10 (registration after freeze) and the report text.
- [x] 3.5 Shipped files: `callback_interfaces_test.yaml` (toy_scaling)
  and `callback_interfaces_geos.yaml` (ships no interfaces yet;
  `turbulent_mixing` is 9.1's own deliverable); header comments
  documenting duplicate-key behavior (from 0.1, scoped to scalar keys --
  a duplicated name inside `arguments:`/`methods:`/`attributes:`/
  `call_scalars:` is a hard load error, not silently shadowed); CMake
  `install(FILES ... DESTINATION etc)`; per-test copy into the ctest
  working directory. The MF1b/MF2/MF3/F11/F12 test-only variants belong
  to their own slice test directories under decision 18, not this
  shared file; they land with the tasks that build those directories
  (4.3, 8.3, ...), not here.
  Status (2026-12-08): the GEOS file and its constants module moved to
  `gridcomps/callback_test/` as a test copy, and the `install` rule is
  gone; GEOS owns the real file and MAPL installs no registration file.
- [x] 3.6 Hand-written constants modules for `toy_scaling` and
  `turbulent_mixing`, with a test that each constant names something in
  the loaded file.
- [x] 3.7 YAML key `callback_interface: <name>` for imports and STATE
  exports in `parse_var_specs`, and the matching `make_VariableSpec`
  keyword; resolve by name through the registry; unregistered-name
  error. Tests.

## 4. Conformance

- [x] 4.1 Violation list type and message formatter (header plus one
  line per violation, wording as in the conformance spec). Unit tests on
  formatted text.
- [x] 4.2 Extend `export_conforms_to_interface`: optional arguments,
  dims, all violations returned; declared-Handler mismatch becomes a
  wiring error, undeclared keeps skip-and-report. Update
  `Test_GraphBuilder_CallbackWiring.pf`. Depends on 1.1, 3.7, 4.1.
- [x] 4.3 `check_callback_state_conformance` on a realized `ESMF_State`:
  presence, kind, attribute presence/type/allowed, unknown keys, rules
  after attributes, weights and weight geometry; defaults recorded.
  Tests on hand-built States covering F1-F8 and MF1, MF1b, MF4-MF8,
  P4, P5. Depends on 1.x, 2.1, 4.1.
  (P5 is unlabeled in the spec; it is the design note's pairing P5,
  the spec scenario "Extra member and foreign attribute are accepted".)
- [x] 4.4 `MAPL_CallbackGetAttribute` (namespace from the State's
  recorded interface, host-argument member or State host, default,
  undeclared name lists legal names) and `MAPL_CallbackSetScalar` (name,
  type -- the declared writer is a documented convention, not checked,
  design.md decision 11). Tests on hand-built States. Depends on 2.1,
  4.3.

## 5. Invoker-side execution (critical path; owner designs, subagents author)

- [x] 5.0 `CallbackArgumentSpec` gains a `units` field, interface side
  only: scalar YAML key `units:` on an interface argument (`$<name>`
  declares a placeholder, any other value is a concrete unit --
  distinguish by the leading `$`, no HConfig-shape polymorphism needed
  here since an interface's `units:` is always a scalar).
  `declare_argument`/the loader (3.2) store it and expose placeholder
  name vs. concrete unit; two arguments in one interface naming the same
  placeholder are thereby linked (whatever unit a Handler eventually
  binds applies to both). No Handler-side binding or validation here --
  that needs the Handler's own `units: {<name>: '<unit>'}` YAML, which
  does not exist until 5.1. Tests on hand-built interfaces (`toy_scaling`
  or a new fixture). Depends on 1.1, 3.2. Design: design.md decision 21
  (unit placeholder YAML), decision notes topic A-units (D1-D3).
- [x] 5.1 Realize each Handler's callback State as an `ESMF_State`
  holding its member items. A plain `declare_member` is a new,
  framework-allocated field: geometry from the Handler's component;
  units from the interface's concrete value (5.0), or, for a placeholder,
  from the Handler's own `units: {<name>: '<unit>'}` binding (new YAML
  key on `declare_member`, told apart from a concrete scalar with
  `ESMF_HConfigIsScalar`/`ESMF_HConfigIsMap` as `parse_var_specs.F90`
  already does for other polymorphic keys); every placeholder the
  interface declares must be bound before the callback State is
  realized. `alias: <name>` makes the member a zero-copy view of an
  existing Handler item (geometry/typekind/units come from the aliased
  item, no units binding needed). A minimal `members:` YAML map (name ->
  `{alias:, units:}`) on a callback-State EXPORT reaches `declare_member`
  for plain/aliased members (nested composite members stay
  Fortran-API-only for now); a `members:` entry only answers a FIELD-kind
  interface argument -- reject loudly at parse/advertise time otherwise.
  Record the interface name in each callback State's Info. Template
  expansion (`alias: <pattern>` with `template: true`) is its own task,
  5.1b. Depends on 5.0. Design: design.md decision 21 (unit placeholder
  binding, alias YAML, minimal `members:` YAML, FIELD-only `members:`),
  decision notes topics A-units (D1-D3) and B.
- [x] 5.1b `alias: <pattern>` with `template: true` on `declare_member`:
  expand it, via the existing wildcard-matching regex code already used
  for import names, into one callback State per matching internal item,
  each containing one member (e.g. `alias: 'TR.*'` with `template: true`
  on an interface's `tracer` argument yields three sibling callback
  States, one per `TR001`/`TR002`/`TR003`, each with its own single
  `tracer` member). No YAML shape required yet (Fortran-API-only, same as
  nested composite members). Split out from 5.1 (owner 2026-11-23) after
  cumulative review found it unimplemented; landing 5.1 without it is
  additive since nothing downstream needs it. Depends on 5.1. Design:
  design.md decision 21 (alias/template YAML). Owner 2026-11-23/24:
  zero matches is allowed (no State, no error); a literal alias with
  `template: true` is allowed (one State); every other (non-template)
  member is copied into each expanded State; each expansion gets a
  generated short name `<declared>_<matched item>` and records its
  declared name, so a connection or re-export naming the declared name
  takes every expansion (design.md decision 21, "Same-named Handlers
  merge through re-export"). This task owns re-export-by-declared-name:
  `reexport_one` currently matches a source only by its export-port
  name, so re-exporting a template's declared name will not yet pick up
  its expansions (each expansion's own generated short name is a
  separate port) until this task wires that lookup.
  Landed (`dda7ae4d7`): expansion in `advertise_one`,
  `graphbuilder_realize_callback_states` and `collect_qualified_exports`
  through the shared `matching_internal_item_names`;
  `find_export_ids_by_declared_name` in `reexport_one` is the
  declared-name fallback, tried only when the literal-name lookup finds
  nothing. gfortran-only trap found and avoided: a gFTL `StringVector`
  read across a call into a `recursive` procedure inside the per-match
  loop corrupted its array descriptor; matched names are copied into a
  plain character array first.
- [x] 5.1d Re-export merge and plain-name callback match. (1)
  `reexport_one`: when the destination name is already taken by a
  different node and both are callback exports declaring the same
  interface, add the new source under the same name instead of failing.
  Re-exporting a merged name carries every source along. (2)
  `resolve_callback_import`: for a callback-interface import with a
  plain (unqualified) `src_name`, match every export of `src_comp`
  itself under that name, meaning its own exports by declared callback
  name plus every re-exported source under it. There is no search below
  `src_comp`. Zero matches give an empty collection, not an unresolved
  import; an explicit `/`-qualified path keeps the ordinary rule (zero
  matches stays unresolved). Regex `src_name` is unchanged. Adds the
  declared-name field that 5.1b sets.
  Owner decisions 2026-11-24 (tentative until real-world experience);
  design.md decision 21, "Same-named Handlers merge through re-export".
  Status: done. `reexport_add_or_merge`/`callback_exports_mergeable`
  (`GraphBuilder_ConnectionResolution_smod.F90`) implement the merge;
  `find_export_port_node_ids` (`GraphBuilder.F90`, public for
  cross-submodule use) collects every node under a port name, used by
  both `reexport_one`'s source lookup (carries every merged source along)
  and `resolve_callback_import`'s merged-name candidate check.
  `resolve_callback_import` ORs the pre-existing exact-qualified-name
  match with two literal-only cases: `src_comp`'s own export by declared
  callback name (`VariableSpec%callback_declared_name`/
  `get_callback_declared_name`, unset by anything yet - 5.1b sets it),
  and any export whose real NodeId is registered under a port named
  `src_name` in `src_comp`'s own export-port table. No descendant search
  by bare name. `check_one`/`connection_pt_pair_resolves`
  (`GraphBuilder_ConnectionResolution_smod.F90`) share one predicate,
  `callback_zero_match_is_empty`, that treats a plain (unqualified)
  `src_name` as resolved to an empty collection only when there are zero
  matches *and* zero rejected candidates; a rejected candidate (wrong
  interface, or declared but non-conforming) or an explicit
  `/`-qualified path with zero matches stays unresolved.
- [ ] 5.1e Match-count option on a callback import: require `>= 0`
  (default), `>= 1`, or `== 1` matching Handler States, checked when the
  collection is resolved (covers both an empty template and a
  plain-name match). Backlog (owner 2026-11-24: keep both the must-match
  and the only-one cases in the backlog). Depends on 5.1d.
- [x] 5.1a A `members:` YAML entry can declare a vertical grid/stagger
  (`dims:`/`vertical_dim_spec:`/`vertical_grid:`), matching what an
  ordinary top-level item's YAML can already express. Design: design.md
  decision 21 ("Minimal YAML syntax for declaring a Handler's
  callback-State members", 5.1a sub-bullet). Depends on 5.1.
- [x] 5.1c `member_dims` (the callback-conformance dims helper in
  `GraphBuilder_CallbackWiring_smod.F90`) read only vertical info, so a
  real rank-3 `xyz` member and a rank-1 `dims: z` + stagger member (5.1a's
  side effect) were indistinguishable. Done: the argument-dims vocabulary
  is now `xyz`, `xy`, `z` (`z` = vertical only; `CallbackArgumentSpec`,
  the registration-file loader and its messages). `member_dims` reads the
  member's horizontal dims spec together with its vertical info: gridded +
  vertical = `xyz`, gridded only = `xy`, vertical only = `z`, neither =
  matches no argument dims (reported as "has no horizontal or vertical
  dims"). A mirrored or unset spec stays undeterminable and is skipped as
  before. No shipped interface file uses `z`; the test Handler
  (`ConfigurableCallbackHandler`) rejects a `z` argument loudly rather
  than building a 2-D field for it. Depends on 5.1a.
- [x] 5.2a Fill the Invoker's collection State with each matched Handler's
  callback State (`fill_callback_collections`); `ESMF_MethodExecute`-backed
  `EsmfStateMethodInvoker`; `ESMF_StateAddReplace` stale-item-kind fix
  (remove-then-add). Depends on 5.1.
- [x] 5.2b Production `build_callback_state_binding`/
  `build_callback_method_binding` calls for every collection member.
  **Superseded in part: the `provides:`/`receives:` wiring described here
  was removed in 5.2e and the keys are a parse-time error since 5.2f (see
  5.2e-5.2g and design.md decision 24); the production calls and the
  `CallbackMethodBindingMap` remain.** Owner
  decision 2026-11-23: the Invoker declares its argument providers with
  YAML keys on its callback IMPORT entry, `provides: {<argument>: <own
  item>}` for `get` and `receives: {<argument>: <own item>}` for `put`;
  minimal working code first. Depends on 5.2a. Design: design.md
  decision 21 ("How an Invoker names its own argument providers").
  - **Status:** done (commit trailer `Plan-Task: CB5-Execute-5.2b`). Wired
    at CONNECT inside `resolve_callback_destination`; bindings stored in
    a new `CallbackMethodBindingMap` field on the collection's own
    `StateItemNode`, keyed by `callback_method_binding_key(member
    qualified name, method name)`, for 5.3 to read. Known gap reported,
    not fixed: no mechanism moves data in the OUT/`receives:` direction
    (put networks are never pulled by `ComponentGraph%update()`).
    Proposed design.md addition (decision 21): "Production binding wires
    `get`/`provides:` argument data movement end to end (forward network
    + extension chain), but `put`/`receives:` argument values are not
    pulled anywhere in the graph yet -- `ComponentGraph%update()` walks
    only the hierarchy's one forward network. Fixing this needs either a
    put-network execution path (e.g. a `graph%update_network(network_id)`
    entry point) or redesigning `receives:` items to share NodeIds with
    the Handler member instead of an edge (`provides:` already moves
    data end to end and needs no such change); deferred as out of scope
    for 5.2b (priority: minimal working code)." NAG ESSENTIAL 74/74 and
    gfortran ESSENTIAL 74/74 both green.
- [ ] 5.2c Fortran API counterpart to the YAML callback declarations
  (Handler `members:`, Invoker `provides:`/`receives:`), as ordinary
  state items have one (owner 2026-11-23: wanted eventually for most or
  all user-configured callbacks; not a priority now). Depends on 5.2b.
- [ ] 5.2i An argument's `typekind` cannot be declared or checked: an R4
  member passes where the Invoker expects R8 and fails only at pointer
  access; a plain YAML member is always R4. Needs a `typekind` key on
  the argument and on a YAML `members:` entry.
- [ ] 5.2j An argument's vertical stagger (center or edge) cannot be
  declared; a member with no recorded stagger gets the benefit of the
  doubt in `check_field_rank`.
- [ ] 5.2k The level count (vertical grid) is not compared at connect:
  `check_callback_members_compatible` probes only units and geometry
  (`make_compatibility_characteristics`), and `check_field_rank` checks
  rank and ungridded-dimension count, not extents.
- [ ] 5.2l Units are compared as strings (`1` vs `kg kg-1` differ); no
  unit-algebra comparison.
- [ ] 5.2m Ungridded dimensions and non-grid geometries (mesh, exchange
  grid) cannot be declared; waits for a use case. A splitting mechanism
  is planned, design TBD (owner reply on the PR).
- [ ] 5.2n Fortran API ergonomics, all three together, before GEOS code
  uses callbacks: a validated `MAPL_CallbackSetAttribute`;
  `MAPL_CallbackGetScalar` (a Handler reads call scalars today with raw
  `MAPL_InfoGetShared` and a hand-built key); a `MAPL_`-level wrapper
  taking the gridcomp for the Invoker's collection iteration (today via
  `mapl_GraphBuilder_mod` and `OuterMetaComponent`).
- [ ] 5.2o Possible later option, not planned: a YAML `attributes:` block on a
  Handler export that assigns attribute values (attributes are mostly
  per tracer and best set in source).
- [x] 5.3 Invoker API: an iterator over one collection's bound Handlers
  (advance, done, current) -- not count-and-index; qualified-name access
  and detailed error behavior (loud `_FAIL` vs. a `found` out-argument)
  deliberately left open past this task. `current()` returns a handle
  (exact type name open) wrapping the member's `ESMF_State` plus its
  already-resolved `ComponentGraph` pointer and method `NodeId`, with
  `%execute(method, rc)` (check-if-needed, pre-call pull, the procedure,
  post-call advance; failure propagation; unknown-method error) and
  `%get_state()` for `MAPL_CallbackGetAttribute`/`MAPL_CallbackSetScalar`,
  which stay free functions. Same-grid get/put test. Design: design.md
  decision 21 (Invoker API shape, amended 2026-11-23).
  - **Status:** done (commit trailer `Plan-Task: CB5-Execute-5.3`).
    `CallbackCollectionIterator`/`CallbackMemberHandle` added to
    `GraphBuilder.F90`, implemented in `GraphBuilder_CallbackExecution_smod.F90`;
    `%execute()` still cannot move `put`/`receives:` data (known gap,
    unchanged by this task).
- [x] 5.2d Callback wiring failures are fatal in every graph mode
  (design.md decision 23).
  - **Status:** done (commit trailer `Plan-Task: CB-T1-FatalCallbackReports`).
    `resolve_callback_destination` failures are collected through
    `resolve_connections`/`run_connect_hook` (`callback_failures`) and fail
    `initialize_accept_transfer`; the reuse entry and forward edge are
    registered after the binding loop. Each step of
    `resolve_callback_destination` sets its own report (step and matched
    member); the underlying message of a deeper step is not captured
    (logger text is not available), only logged. Activate-time detection
    stays advisory. A collection node registered before a failed binding
    stays in the graph unreferenced: `ComponentGraph` has no node removal.
    Covered by hook-level tests in `Test_GraphBuilder_CallbackWiring.pf`
    (declared Handler failure, materialize failure, optional argument
    absent, conforming control, no collector); the phase-level failure
    message has no test of its own, and the per-member binding report has
    no hook-level test since no binding step fails on a conforming Handler.
- [x] 5.2e Minimal binding: nothing of the Invoker's is wired into a member.
  - **Status:** done (commit trailer `Plan-Task: CB-M1-MinimalBinding`).
    Optional arguments the server State omits are skipped in
    `build_callback_state_binding`/`build_callback_method_binding`. Removed:
    `build_callback_provider_maps`, `resolve_invoker_item_id`, the
    provider arguments of `build_callback_bindings_for_match`/
    `build_callback_method_binding`, `wire_callback_argument` (and its
    descriptor helper), the per-method put network,
    `pull_callback_get_arguments`/`advance_callback_put_arguments`, and the
    get/put endpoint maps of `CallbackMethodBinding` (it now holds only the
    method node id). `provides:`/`receives:` still parse into
    `VariableSpec` but binding ignores them. A method nothing attached to the
    server State is a no-op in `EsmfStateMethodInvoker` (a warning is
    logged once per State and method, see 5.2f; a "must attach" flag is a
    later option). Added `Test_CallbackStoragePinning.pf` (distinct member
    Fields and attributes for two owners, in-place alias member).
    `provides:`/`receives:` are now rejected at parse time (5.2f), and the
    Handler-first sibling order and both-order get/put tests are in 5.2g.
- [x] 5.2f Compatibility check at connect; `provides:`/`receives:` rejected.
  - **Status:** done (commit trailer `Plan-Task: CB-M2-CompatCheck`).
    `build_callback_bindings_for_match` checks every bound member against
    the Invoker's grid, and against the interface's concrete unit when the
    interface declares one (a `$` placeholder or no unit compares nothing).
    A mismatch is a fatal error naming the argument, the Handler, the
    Invoker and the differing kinds ("in this version"); a units difference
    that converts is no longer one (see 6.5). The Invoker side
    is a probe spec that carries only units and geometry
    (`VariableSpec%make_compatibility_characteristics`), so no other kind
    is compared. An Invoker component with no geometry yet compares no
    geometry; that fallback is logged at debug level. A member with a
    still-DEFERRED characteristic is a fatal error naming the kind, tested
    for geometry; the conflict branch (a MIRRORED member) cannot be built
    because a MIRRORED export is refused at advertise.
    `provides:`/`receives:` are a parse-time error anywhere, and
    the dead `callback_provides`/`callback_receives` fields and
    `parse_callback_provider_map` are deleted. A declared method nothing
    attached to the server State is still a no-op in
    `EsmfStateMethodInvoker`, now with a warning naming the method and the
    State, logged once per State and method (the run loop would repeat it
    every call). Tests: `Test_CallbackCompatibility.pf` (alias and plain
    member on another grid, other units, same grid and units, undeclared
    unit, deferred geometry).
- [x] 5.2g Realization clean-up: a member always owns its storage; nested
  collection members; the interface id on the iterator and handle.
  - **Status:** done (commit trailer `Plan-Task: CB-M3-RealizationCleanup`).
    `realize_callback_member` no longer looks for a forward-network
    predecessor; a plain member gets its own Field and an alias member is
    the owner's INTERNAL Field, whichever sibling is realized first.
    `fill_callback_collection` nests each member by component path: the
    collection holds substate `DU` holding the server State
    `MIXING_CB_DU001` (a path lookup `DU/MIXING_CB_DU001` works); members
    with no path stay flat. The graph-side member names (iterator,
    handle, method binding keys) were then the qualified name; since 9.2b
    they are `callback_member_key` (`<src_comp>/<qualified name>`,
    unprefixed for `<self>`).
    The iterator and every handle carry the Invoker import's callback
    interface id (`CallbackMemberHandle%get_interface_id`), for the lazy
    check in 5.4. An empty path segment, or a member name that is the
    leading path of another ('DU' next to 'DU/cb'), fails with a message.
    Tests in `Test_CallbackStoragePinning.pf`: get/put reach the other side
    for plain and alias members in both sibling orders (one fixture gives
    the Invoker the members' geometry so connect compares grids), path
    lookup, a path two levels deep, empty segments, name collision, handle
    interface id, two Invokers of one server.
- [x] 5.2h Docs for the in-place model (design.md decision 24).
  - **Status:** done (commit trailer `Plan-Task: CB-M4-Docs`; docs only).
    design.md decision 24 supersedes, for this version, the 5.2b
    `provides:`/`receives:` bullet and the put-direction gap bullet,
    decision 13's Invoker-side copy and regrid default, the get-edges-in-
    the-forward-network and put-network sentences (Context, decision 12),
    and decisions 19 and 20; it records same grid and units in place,
    mismatch fatal at connect, cross-grid later. `docs/graph/callbacks.md`
    rewritten to the in-place model (the compatibility check, nested
    collection members, unattached methods, many Invokers; a "removed"
    note); `docs/graph/spec/15-callbacks.md` 15.10 and REQ-CB-016 annotated.
    Spec delta `callback-wiring`: new requirement "A callback member shares
    the Invoker's grid and units" with the scenario "Mismatch is an error",
    the transform, regrid-default, weighted-delta and column-fill
    requirements marked deferred, execution requirement reworded (no
    pre-call/post-call networks), scenarios added for unattached methods,
    omitted optional arguments, two Invokers and nested lookup.
- [x] 5.4 Hook the lazy conformance check (4.3) into 5.3 and add the
  explicit collection check request.
  - **Status:** done (commit trailer `Plan-Task: CB5-5.4-LazyConformance`).

## 6. Callback-argument transforms

- [x] 6.1 **Superseded (design.md decision 24): its wiring was removed in
  5.2e; a grid or units difference is now a fatal error at connect (5.2f).
  The transforms 6.2-6.4 stay; 6.5 would reintroduce Invoker-side copies.**
  `wire_callback_argument` compares real member descriptors;
  Invoker-side copies take the Invoker's geometry; default regrid param
  first-order conservative. Test: Handler on another grid gets a regrid
  on `get` and on `put`. Depends on 5.1.
- [x] 6.2 `SnapshotTransform` (value copy on the `get` return path, only
  when a regrid lies between). Stand-alone test.
- [x] 6.3 `WeightedDeltaBackTransform` (ports value, snapshot,
  weight_invoker, weight_owner, owner). Stand-alone test M2 with exact
  numbers, and an unweighted case.
- [x] 6.4 `ConservativeColumnFillTransform` with fill diagnostic;
  `non_negative` as a never-compared characteristic. Stand-alone test
  with the M4 numbers.
- [ ] 6.5 Wire 6.2-6.4 into per-method networks (later cross-grid design,
  decision 24) for `put_flavour: value`
  arguments; same-grid case writes directly (no snapshot). Depends on
  5.x, 6.1-6.4.
  - **Status:** units step done: a units difference that converts gives
    the Invoker a copy, with a private forward chain and one put network
    per (Invoker import, Handler State) instead of per-method networks; a
    units difference that cannot convert is still fatal at connect (5.2f).
    Wiring 6.2-6.4 for a grid difference remains.

## 7. Test tools

- [x] 7.1 Configurable Handler: callback States from the registry,
  `state_attributes`, `member_attributes`, `geometry`, `supply`
  (constant, profile), `record` under `mapl_mock/` and as export fields,
  `non_negative`. Tests of construction and conformance without an
  Invoker. Recording tests depend on 5.x (not done here).
- [x] 7.2 Configurable Handler `supply: function` using the state
  arithmetic parser extended with `lon`, `lat`, `level`. Check first
  that `superstructure/state/ArthParser.md`'s parser fits; stop and
  report if not.
- [ ] 7.3 Configurable Invoker: collection by regex, schedule, record.
  Depends on 5.x.
- [ ] 7.4 Configurable Handler expectations (call order, counts,
  bounds, budget identity). Later scope, after 8.x.

## 8. First slice: toy_scaling

- [ ] 8.1 Small real Handler and small real Invoker test gridcomps
  (Invoker uses `select case` with an error default).
  Status: the same-grid "request a computation" example `scale_field`
  exists in `gridcomps/callback_test/` (`Test_ScaleFieldLifecycle.pf`).
- [ ] 8.2 Pairings P1-P5 on the two-grid setup.
- [ ] 8.3 Failing setups F1-F12 end to end, each asserting its message.
  F11 asserts the behavior recorded in 0.1.

## 9. GEOS slice: turbulent_mixing

- [x] 9.1 `turbulent_mixing` entry in the GEOS file, as in the design
  note (`mix_like` with `host_argument: mixed_quantity`). Amended
  2026-11-24 (design.md decision 22): `bottom_boundary`'s `allowed:`
  widens to all four conditions (`neumann_homogeneous`, `neumann`,
  `robin`, `dirichlet`); no new interface argument added.
  Status: the file and `TurbulentMixingConstants` now live in
  `gridcomps/callback_test/` as the test copy of a contract GEOS owns; MAPL
  installs no GEOS registration file.
- [x] 9.2a `mapl_TurbulentMixingStep_mod`
  (`gridcomps/callback_test/TurbulentMixingStep.F90`): per-`mix_like`-class
  operator dispatch using the delivered `air_mass`, `neumann`/`dirichlet`'s
  constants as TestInvoker-internal (design.md decision 22), realized flux
  as an Invoker-owned diagnostic (no interface-level contract for it), and
  the unused-argument check (MF9), with its own unit tests
  (`Test_TurbulentMixingStep.pf`, against `build_configurable_handler`-built
  `ESMF_State`s, 9.3's pattern). M9 (column-solver positivity, all four
  conditions) is already fully covered by `Test_ImplicitColumnDiffusion.pf`
  and not retested here.
- [x] 9.2b `TurbulentMixingTestInvoker` production `ESMF_GridComp` wrapper:
  `SetServices`/`Run`, `provides:`/`receives:` wiring, and a real collection
  iterator loop calling 9.2a's `run_turbulent_mixing_step` per Handler.
  `TurbulentMixingTestInvoker.F90`, `MockTracerOwner.F90` and
  `Test_TurbulentMixingLifecycle.pf` (a GCM built from YAML, graph mode on,
  full phase sequence, in `callback_test_gridcomp.tests`) cover one owner
  with one or two Invokers, two dust-like owners into one Invoker, the robin
  owner (three members), a Handler named differently from the import, an
  import declared in YAML, two owners merged by a re-export, the two
  conformance failures (value not allowed, attribute missing, each failing
  the first run before any mixing) and an owner with no methods attached.
  The first real-lifecycle use found four gaps (the legacy StateRegistry
  connect/activate runs for every connection in every graph mode and knew
  nothing about callbacks), all closed:
  - A, B, C (many owners per Invoker, name equality with the import, a YAML
    FIELD import against a Handler's STATE export, the import payload
    destroyed by `StateClassAspect%connect_to_export`, `ReexportConnection`
    "virtual point already exists"): design.md decision 25. The legacy
    connections skip callback items; one import has one collection fed by
    any number of connections, members named `<src_comp>/<qualified name>`.
    `Test_CallbackLegacySkip.pf` covers the skip;
    `test_callback_import_fed_by_two_connections_has_one_collection` the
    collection.
  - D (a Handler with three or more members crashed under gfortran): fixed
    by CB-GapD-RegisterNodeCopy: `HierarchyGraph%register_node` stores a
    `StateItemNode` or `MethodGraphNode` as an empty node filled in place by
    the type's `copy_from`, which rebuilds each nested map entry by entry
    (`GraphStateItem`, `StateItemDescriptor` and `MethodGraphNode` got
    `copy_from` too). `Test_RegisterNodeCopy.pf` covers both node types. The
    `MethodGraphNode` map-copy test failed on the unfixed route (gfortran
    crash, valgrind invalid reads in `get_arguments`) and passes now. Other
    node types and the concrete adapters hold no gFTL map and are inserted
    as before.
    Still open, same gfortran defect class (function-result or assignment
    copies of a populated map, not the register route): `StateItemNode`
    `get_payload`/`set_payload`/`new_StateItemNode`; payload copies into
    `ComponentGraph_DemandDrivenUpdate.F90` (~227, ~256);
    `GraphStateItem%state_members()`/`field_bundle_members()` function
    results; `StateItemDescriptor%get_characteristics()` function-result
    copies at `SetSharedCharacteristic.F90:192`,
    `VariableSpec/make_characteristics.F90:216`,
    `GraphBuilder_CallbackWiring_smod.F90` (the member/caller map copies in
    `check_callback_members_compatible`),
    `GraphBuilder_ConnectionMatching_smod.F90:332` and
    `GraphBuilder_ExpressionResolution_smod.F90:256-341`;
    `MethodGraphNode%get_arguments()`/`get_argument_bindings()` function
    results. The `get_payload_ptr` comment in `StateItemNode.F90` (a populated
    map copy segfaults nondeterministically) dates from the graph import
    (9bd622071, 2026-11-12), before this diagnosis; it is probably this
    defect, not re-verified.
  Minor, not fixed: a YAML `members:` entry cannot set `typekind` and a plain
  member is always R4 while `run_turbulent_mixing_step` reads R8, so every
  member in the fixtures is an alias of an INTERNAL item; there is no
  `MAPL_CallbackSetAttribute` (an owner builds the Info key
  `<interface>/<attribute>` and calls `MAPL_InfoSetShared`); the
  unattached-method warning (`EsmfStateMethodInvoker`) is logged once per
  State and method from a process-wide set with no reset, so counting it
  in a test depends on test order; a YAML callback import must give
  `vertical_dim_spec`; no Cap/GEOS.x path turns graph-owns-user-states on,
  so callback States exist only in test code.
- [x] 9.3 Mock tracer owners on the three owner geometries.
- [x] 9.4 Test matrix M1, M3-M9 and MF1-MF9 (M2 is 6.3).
  - **Status:** done for everything the same-grid slice can reach (commit
    trailers `Plan-Task: CB-9.4-minimal`, `CB-9.4-addendum`). Deferred to
    6.5: the budget closure and the column fill of M3 and M4 (the connect
    failures are tested). Per label, the test that covers it (all
    lifecycle tests are in `Test_TurbulentMixingLifecycle.pf`):
    - M1: `test_invoker_mixes_owner_in_place`,
      `test_four_bottom_boundaries_close_their_budgets` (a heat and a
      moisture owner; the owner's own Field is mixed in place and the
      values are hand-checked), and
      `test_collection_entry_has_no_transform`
      (the collection's entry is the owner's own export NodeId, and no
      transform node is a neighbor of it or of its members in the forward
      network). Not covered: `realized_surface_upward_flux`
      bound by the owner (the shipped interface has no such argument).
    - M2: task 6.3.
    - M3, M4: connect fails for a coarser or finer owner,
      `test_coarser_owner_fails_at_connect`,
      `test_finer_owner_fails_at_connect`. Deferred to 6.5: the budget
      closure and the column fill on those grids.
    - M5-M8 (neumann_homogeneous, neumann, robin, dirichlet), same grid:
      `test_four_bottom_boundaries_close_their_budgets` (the budget
      identity plus F = 0, F = 1 for moisture, F = -rho v_d c*_L). For
      dirichlet the budget identity is tautological (the Invoker computes
      the flux from that sum); its independent checks are the hand-solved
      column, the pinned value c*_L = 2 and the flux 3/2.
      The coarser half is the connect failure above; its budget closure
      waits for 6.5.
    - M9 (positivity of the robin M-matrix): the solver level in
      `Test_ImplicitColumnDiffusion.pf`, and through the lifecycle in
      `test_robin_owner_with_zeros_stays_nonnegative` (a robin owner,
      air mass [1, 3], a column with an exact zero, two steps: every layer
      >= 0 with no fill and the column equals the hand-solved one: heat,
      kappa 1, dt 1, dry_deposition_velocity 5 so the robin term is 6,
      operator [[2,-1],[-1,10]] c_new = m c_old, start [0, 3], so step 1
      is [9, 18]/19 and step 2 is [144, 117]/361; a flipped off-diagonal
      sign would give a top layer of -9/19). The
      mock owners give a constant kappa per class, so a non-uniform kappa
      is solver level only; the step has no fill diagnostic to read.
    - Extra: `test_nonuniform_air_mass_conserves_the_weighted_total` (air
      mass [1, 3], mass-weighted total unchanged, exact column).
    - MF1: `test_owner_without_air_mass_fails_before_mixing` (fails at
      connect, not at the first run) and `Test_CallbackStateConformance.pf`.
      MF1b, MF4: `Test_CallbackStateConformance.pf`.
      MF2: `test_weight_of_unknown_argument`; MF3:
      `test_weight_not_extensive`, `test_weight_optional_but_weighted_required`
      (all in `Test_CallbackRegistrationLoader.pf`).
    - MF5, MF6: `test_owner_with_disallowed_value_fails_before_mixing`,
      `test_owner_with_missing_attribute_fails_before_mixing`.
    - MF7: `test_robin_owner_without_velocity_fails_before_mixing`.
    - MF8: `test_unknown_member_key_fails_before_mixing` (the legal names
      come out alphabetical: bottom_boundary, mix_like).
    - MF9: `test_unused_argument_is_rejected_by_the_invoker` (the
      Invoker's own message; the framework accepts) and
      `Test_TurbulentMixingStep.pf`.
    - Realized-State rank check: `check_field_rank` in
      `CallbackStateConformance.F90` compares a FIELD member's rank and
      ungridded-dim count (and its recorded vertical stagger) with its
      argument's dims (xyz = geom dims + 1 with one ungridded vertical,
      xy = geom dims with none, z = rank 1 with one ungridded vertical);
      `Test_CallbackStateConformance.pf` (`test_rank_*`, including a
      mesh, a location stream and a 2-D field with an ungridded dim that
      is not a vertical). The rules are in the conformance spec and
      design.md decision 9. End to end:
      `test_member_aliasing_a_3d_item_fails_before_mixing` (a member
      left at the default dims `xy` that aliases a 3-D item). A member
      that declares the wrong dims never reaches this check: connect
      fails first (`test_resolve_callback_import_declared_dims_mismatch_*`).

## 10. Docs

- [x] 10.1 `docs/graph/callbacks.md`: contracts, registration file,
  conformance, execution, transforms, test tools.
  - **Status:** done (commit trailer `Plan-Task: CB-10-Docs`; docs only).
    Rewritten as one document with an opening overview and the worked
    `turbulent_mixing` example; covers the contract, the registration file
    and registry, conformance (both stages), wiring and the compatibility
    check, execution, the same-grid limit, the test tools and what is not
    built.
- [x] 10.2 User guide section on the registration file (location,
  format, report, duplicate-key behavior, Invoker coding rule).
  - **Status:** done (commit trailer `Plan-Task: CB-10-Docs`; docs only).
    `docs/user_guide/docs/callback_registration_file.md`, linked from
    `docs/user_guide/README.md` as section 3.12.
- [ ] 10.3 `docs/graph/ARCHITECTURE.md` callback rows (meta batch).
  Deferred: on the main line that file is a stub and the architecture
  lives in skills this branch does not have; do it when the branches
  converge.

## 11. GraphModeSwitch

- [x] 11.1 Production switch for graph mode: the framework key
  `mapl: graph_mode: registry|both|graph` (default `registry`).
  - **Status:** done (commit trailer `Plan-Task: CB-GraphModeSwitch-A`).
    One process-wide switch read in `MaplFramework%initialize` sets graph
    mode, graph ownership of the user States and extension
    materialization together (`graph/GraphModeConfig.F90`). `both` logs one
    warning line; an invalid value fails initialization naming the key; no
    environment variable. The unwired-callback warning names the key. A
    per-hierarchy mode is a later step, after the branches merge.
