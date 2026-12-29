# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

<!-- mlc-disable -->
## [Unreleased]
<!-- mlc-enable -->

### Added

- MAPL3G graph mode: a callback argument whose member is in other units than
  the contract states now works. The Invoker gets its own converted copy,
  filled through a private forward chain after the Handler's procedure and
  sent back through a put network before it. Units only; a member on
  another grid, units that cannot convert, a converted argument in a
  contract with call scalars, and a converted argument put before any get
  are named errors. Components are assumed to run sequentially, so
  callers cannot interleave puts on one owner item.
- MAPL3G graph mode: a plain `STATE` or `FIELDBUNDLE` item (no members, no
  callback interface) is carried as an empty `ESMF_State` or
  `ESMF_FieldBundle` that the component fills, and is aliased along
  connections and re-exports as in legacy. Connecting two such items needs
  no transform; mismatched item classes are still refused (#5613).
- MAPL3G graph mode is now chosen per hierarchy. `mapl: graph_mode:` sets the
  default for every new hierarchy, a root component's own `graph_mode` key in
  its hconfig overrides it for that hierarchy, and a child that asks for a
  different mode than its hierarchy is an error. Two hierarchies in one
  process can run in different modes. The process-global test setters
  (`set_graph_mode`, `set_graph_owns_user_states`,
  `set_materialize_extensions`) and their bare getters are removed; tests
  use the per-hierarchy setters of `mapl_HierarchyRegistry_mod`.
- Added `get_fortran_comm` (`MAPLPy_Get_Comm`) to `MAPL_PythonBridge` to retrieve the ESMF VM MPI communicator (#5642, ported from #5447).
- Added CF `time_bnds` (and fixed `hour`/`minute` swap and integer day division) in `apps/forcing_converter/` (#5642, ported from #5643).
- MAPL3G graph mode: a typekind can be marked deferred
  (`deferred=MAPL_DeferredCharacteristics([MAPL_DEFERRED_TYPEKIND])`
  on `MAPL_GridCompAddSpec`) on a plain export or
  an internal, so the graph takes the typekind the component records on the
  item in its own phase. The statistics components use it for their
  internals and exports, which fixes the typekind mismatch of
  `TimeAverage` and the other time statistics in graph mode.
  `MAPL_FieldGet` of a typekind nobody recorded now returns the mirror
  sentinel instead of failing.
- MAPL3G graph mode: ExtData declares its exports with the vertical grid,
  vertical stagger and vertical alignment marked deferred, as it already
  did for the ungridded dimensions, so the graph takes what ExtData records
  on the export once it has read the file. Before, a 3-D or staggered
  variable could not connect to an import that declares a vertical
  dimension.
- MAPL3G graph mode: `misc: activate_all_exports` now allocates the
  component's exports at realize-accepted time, as legacy does, whether or
  not anything consumes them. The component test `case18` (a vector
  ExtData export the graph cannot yet connect) therefore moves to the
  graph-mode known failures: it passed before only because nothing was
  compared.
- MAPL3G graph mode: a connection now marks the items it matches `ACTIVE`
  (both ends, connect-all included), as legacy `Connection%activate` does, so
  that a provider which serves only active exports, such as ExtData, sees
  them. A created item that is `ACTIVE` still counts as created.
- MAPL3 graph layer: temporary, limited support for SERVICE items
  (`class: service`), so a GEOS component with a service finds its bundle
  in graph mode. Each subscriber's INTERNAL fields named in `items:` are
  shared in place in its own bundle and the provider's, which appear in
  both the import and export state. A member on another grid or vertical
  grid, a member with ungridded dimensions, a duplicate member name or a
  component subscribing to itself is an error at connect. Units and
  typekind are not compared. SERVICE is being retired in favor of
  callbacks, and this support is deleted with it. Legacy (registry) mode
  is unchanged.
- Added the `mapl:` configuration key `callback_interfaces`, which names
  the callback registration file (#5600). A configured file that is missing
  is an error at start-up; without the key MAPL reads
  `./callback_interfaces.yaml` and tolerates it missing, as before. MAPL
  installs `geos_callback_interfaces.yaml` from GEOS_FieldDictionary to
  `etc/` when that checkout has it, the way it installs
  `geos_field_dictionary.yaml`.
- Added graph-mode variants (`_graph` and `_both`) of the MAPL3G component
  tests: `graph_mode:` is inserted under `mapl:` in each case's
  configuration. Variants listed in
  `tests/MAPL3G_Component_Testing_Framework/test_cases/graph_mode_known_failures.txt`
  are labelled `PENDING`; the others are `ESSENTIAL`.
- MAPL3 graph layer (off by default; selected with `mapl: graph_mode`):
  explicit deferred markers (`ungridded_dims`, `vertical_dim_spec`,
  `vertical_grid`, `vertical_alignment` set to `deferred`) let an item take
  its value from the provider it connects to, including on internal items; a
  concrete conflict is an error. Bracket inputs of a `Derived` expression are
  time-interpolated before the expression is evaluated. A provider's
  horizontal regrid method and geometry are read back from its export.
  Hierarchy-wide graph operations moved from `ComponentGraph` to
  `HierarchyGraph`. Architecture documentation moved into on-demand skills
  under `.opencode/skills/`. Legacy (registry) mode is unchanged.
- Added `docs/graph/INVARIANTS.md`: the rules of the MAPL3 graph architecture
  that a design or a PR must not break, each with its reason, and which of
  them are transition rules that end when legacy is retired.
- Added callback contracts and a callback registry to the MAPL3 graph
  layer: a registration file of named callback interfaces
  (`callback_interfaces.yaml`), a frozen interface registry, conformance
  checks of realized States against the interfaces, and Invoker-side method
  execution with regrid-aware argument wiring. Callbacks run only in graph
  mode, which is now selected with the `mapl: graph_mode` configuration key.
  Without a registration file nothing changes. See
  `docs/graph/callbacks.md` and `docs/user_guide/docs/callback_registration_file.md`.
- Added `MAPL_PythonCall` (`python/PythonCall/`, built only with the CMake option `MAPL_ENABLE_PYTHON`, default OFF): calls a plain Python function with Fortran arrays shared as numpy views, scalars and strings by keyword, an optional `comm=`, `result=` and `device='gpu'` (arrays copied to and from the GPU with cupy), Python exceptions returned as `rc`, optional argument declarations (`MAPL_PythonCall.mapl_function`) checked before the call and by `MAPL_PythonCheck`, with arguments added to a `MAPL_PythonArgs` by `MAPL_PythonAddArg` and removed by `MAPL_PythonClearArgs`. See `docs/python-call/design.md`.
- Added `app_provenance` to component yaml files, first set in the cap
  gridcomp yaml (`file:` naming a flat key/value yaml and/or inline
  `attributes:`). Every component inherits the flattened map; a child's own
  `app_provenance` section adds or overrides keys for that child and its
  descendants. Checkpoint and History NetCDF files write the map as
  global attributes. Keys must be CF-style names; values must be non-null
  scalars of at most 256 characters without control characters, or
  non-empty lists of at most 256 integers or reals (written as 1-D
  attributes; a list with any real is written as real64). Integer scalars
  and lists use int32 across its full range, including -2147483648, and
  int64 outside that range.
- Added the `callback-contracts-and-registry` OpenSpec change proposal
  (planning artifacts only, no code): a registration file of named
  callback interfaces (argument/attribute/rule/call-scalar schema), a
  frozen interface registry, realized-State conformance checks, and
  Invoker-side method execution with regrid-aware argument wiring. See
  `docs/graph/plans/callback-contracts-and-registry.md` and
  `openspec/changes/callback-contracts-and-registry/`.
- Added agent-oriented architecture documentation for MAPL3 (`AGENTS.md`, `docs/ARCHITECTURE.md`, `docs/decisions.md`, `docs/generic/`, one `ARCHITECTURE.md` per layer and for cap, History, ExtData and geometry)
- Add hack so that edge level geos-chem inputs can be read and correctly identified as edge instead of centers
- Enforced the `standard_name` convention between a connected Import and
  Export (GEOS-ESM/MAPL#5413). A new `StandardNameAspect`
  (`superstructure/generic/specs/StandardNameAspect.F90`), modeled directly
  on `UnitsAspect`, checks agreement via the standard `AspectMap`
  connection-resolution `matches()` machinery: equal values connect
  silently; an Import may declare a wildcard/unset `standard_name` to
  accept any Export; an Export with no declared `standard_name` warns but
  still connects (never a fatal error); a genuine disagreement is a fatal
  error in the new `STRICT` `ValidationMode` and a warning (Export's value
  wins) in the default `PERMISSIVE` mode. `standard_name` is now a single,
  unaliased, field-wide value (like `units`) rather than the per-connection-
  endpoint value it briefly became; `long_name` is unaffected and keeps its
  existing per-alias/inheritance behavior. For a `Vector` item, whose
  `standard_name` is a compound `"(name1,name2)"` encoding of two
  independent component names, agreement is checked per component.
  `FieldDictionary`-driven `long_name`/`units` defaulting from a declared
  `standard_name` (`VariableSpec`) is now unconditional - the
  `use_field_dictionary` opt-in flag has been removed (**BREAKING**: any
  code passing `use_field_dictionary=` to `make_VariableSpec`/
  `MAPL_GridCompAddSpec` will need to drop the argument); a `standard_name`
  absent from the dictionary is likewise a fatal error in strict mode. The
  previously-unused `ValidationMode`/`FieldDictionaryConfig`
  (`infrastructure/field_dictionary/`) are now wired into
  `MaplFramework%initialize_field_dictionary`, which accepts either the
  existing bare-string `field_dictionary: <path>` cap.yaml key or a new
  mapping form, `field_dictionary: {path: ..., validation_mode: strict|permissive}`.
  Default mode is permissive, so existing configurations are unaffected
  until a run opts into strict mode.
- Added CI verification step to `.github/actions/ci-build-and-test-mapl/action.yml`
  that checks for and fails if any static libraries (`*.a`) are installed in
  standalone MAPL builds.
- Added ability to output on a set of fixed pressure or height levels in History3G
- Extended History and StatisticsGridComp so one can take the average, min, max, accumulation, and variance of vectors
- Added per-field restart bootstrapping (GEOS-ESM/MAPL#5459). With the
  component's `mapl: misc: restart: bootstrap: true`, a field missing from an
  existing restart file keeps its initial value and is marked as bootstrapped,
  and the rest of the file is read normally; with `bootstrap: false`, a missing
  field is an error naming the field and the file. When the restart file
  itself is missing, every non-SKIP field is marked as bootstrapped; a state
  whose fields are all SKIP reads nothing, so its file may be missing even
  with `bootstrap: false`.
  Components can query the mark with `MAPL_FieldGet(field, bootstrapped=...)`
- ExtData now supports the `update_frequency`, `update_reference_time` and
  `update_offset` sampling keys, with the same behavior as MAPL2. Added
  component test case29.
- ExtData now detects ungridded dimensions in the files it reads. The new
  `ungridded_dims_from_metadata` (`infrastructure/geom_io/SharedIO.F90`,
  exported as `mapl_ungridded_dims_from_metadata`) is the read-side inverse of
  `add_ungridded_dimensions`: it returns an `UngriddedDims` for every
  dimension of a variable that is not a geom (gridded) dimension, the vertical
  dimension, or `time`. `VerticalCoordinate` now records the file's vertical
  dimension name in `file_lev_name`. Added unit tests
  (`Test_UngriddedDimsFromMetadata.pf`) and component test case46.
- Added an explicit dependency graph for the generic layer
  (`superstructure/generic/graph/`, built by `GraphBuilder`). Each state item
  is a node with a `NodeId` and a descriptor of characteristics (item shape,
  geometry, vertical grid, units, typekind, ...). Where a connected export
  and import differ, extension nodes holding a `Transform` are inserted: units
  and typekind conversion (Field, VECTOR), horizontal regrid (Field, VECTOR,
  BRACKET), vertical regrid between fixed-level grids and orientation flip
  (Field, VECTOR), and bracket time interpolation. Not yet repaired: vertical
  stagger, vertical regrid from a model grid, quantity-type basis, FieldBundle
  and VectorBracket items, SERVICE, STATE and WILDCARD items for geometry and
  vertical steps, and others; see `docs/graph/ARCHITECTURE.md`.
  `graph_diagnostic.x` exports the graph as DOT/JSON. The graph is built and
  run alongside the legacy path. The global graph mode (`mapl_GraphMode_mod`:
  `registry`, `graph`, `both`; only test code sets another value) decides who
  populates the ESMF states; by default the legacy path still does. The graph
  logs `GraphBuilder:` warnings for problems it finds and fails initialization
  when an EXPRESSION item cannot be resolved or is unsupported. It does not
  yet replace the legacy path. Also see `docs/graph/GLOSSARY.md` and
  `superstructure/generic/AGENTS.md`.
- Added a configurable callback mock State (mark 1, GEOS-ESM/MAPL#5534):
  `mapl_ConfigurableCallback_mod`/`mapl_ConfigurableCallbackSpec_mod`
  (`superstructure/state/`) build a YAML-configured `ESMF_State` for testing
  client code that calls `ESMF_MethodExecute` on a State. The mock records
  each call's attributes and field values and the call order, can fail on
  demand with a configured `userRc`, and can supply attributes and field
  values for the client to read back. See `docs/mapl3/configurable-callback.md`.
- The members of a service bundle (a `MAPL_STATEITEM_SERVICE` import or export)
  now carry the short name of the subscriber's item, as a `NamedAlias` of the
  subscribed field. Before, a member had no name of its own (ESMF's generated
  name), so a service provider could not tell the subscribed fields apart except
  through their `standard_name`. The data is shared with the subscriber's item,
  as before. `FieldClassAspect%add_to_bundle` has a new optional `name` argument.
- Added mapl config option `suppress_field_name_warnings` to suppress warnings when standard and short-names are not in field dictionary

### Changed

- MAPL3G: the explicit deferred markers on `MAPL_GridCompAddSpec` are now one
  optional `deferred=` argument holding a `MAPL_DeferredCharacteristics` set
  (kinds `MAPL_DEFERRED_UNGRIDDED_DIMS`, `_TYPEKIND`, `_VERTICAL_GRID`,
  `_VERTICAL_STAGGER`, `_VERTICAL_ALIGNMENT`). The five separate `*_deferred`
  logical arguments and the matching `VariableSpec` fields are removed. The
  YAML keys are unchanged.
- MAPL3G graph mode: MAPL attaches `MAPL_NOT_IMPLEMENTED_METHOD` to every
  method a callback interface declares, before any Handler code runs, and a
  Handler's own attach replaces it. Calling a method the Handler did not attach
  now fails with an error naming the callback State and the method, instead of
  logging a warning and doing nothing (#5619). A Handler with no work to do in
  a method attaches the new `MAPL_NOOP_METHOD`. Both are available through
  `use MAPL`, and `StateAddMethod` now replaces a method already attached under
  the same label.
- Modified  GEMV_r4 in FieldBLAS.F90 to do the matmul multiplication in R8. This achieves zero-diff with MAPL2	
- Enable GNU Fortran malloc profiling on Linux, using `mallinfo2` when available.
- ExtData time interpolation now matches MAPL2 ExtData2G arithmetic,
  `(L + alpha*(R-L))*scale + offset`, to remove round-off differences.
  `PrimaryExport` sets the bracket `interpolation_weights` to
  `[offset, scale, alpha]` (previously per-field weights with the scale
  folded in). `TimeInterpolateTransform` and the graph
  `BracketTimeInterpolationTransform` consume that layout, treat
  alpha 0 or 1 as a copy of one bracket, and R8 now writes
  `MAPL_UNDEFINED_REAL64`. Out-of-tree producers of bracket weights must
- Skip FORD pull request builds for Markdown changes unrelated to FORD.
- Build CI reports a build gate even when builds are skipped for Markdown-only,
  OpenSpec-only, or OpenCode-only changes.
- CircleCI skips expensive build and run jobs for Markdown-only pull requests,
  while reporting a required workflow gate.
- `AbstractMeter` (`mp_utils/profiler/AbstractMeter.F90`) now declares
  `get_min_cycle`, `get_max_cycle`, `get_mean_cycle`, `get_num_cycles`,
  `get_standard_deviation` and `get_relative_deviation` as deferred
  bindings; `AdvancedMeter`'s existing implementations are unchanged and
  now satisfy them. **Possibly breaking** for any out-of-tree type that
  extends `AbstractMeter` directly (not `AdvancedMeter`/`DistributedMeter`):
  it must now implement these six methods to compile. Five reporting
  columns (`MinCycleColumn`, `MaxCycleColumn`, `MeanCycleColumn`,
  `NumCyclesColumn`, `StdDevColumn`) no longer `select type` to
  `AdvancedMeter` to call these getters, removing a silently-swallowed
  `class default` error path in two of them. No behavior change for any
  in-tree caller.
- Geometry and vertical-grid construction moved from the factories to the
  specs: `GeomSpec` now provides `make_geom`, `make_file_metadata`,
  `make_gridded_dims` and `make_variable_attributes`, and
  `VerticalGridSpec` provides `make_grid`. `GeomFactory` and
  `VerticalGridFactory` only build specs from HConfig or file metadata.
  Building a geom or vertical grid no longer requires its factory to be
  registered.

- Update CI to use Baselibs 8.34.0 by default

- pFUnit tests now need pFUnit 4.22.0 or newer (GEOS-ESM/MAPL#5535). A failure passed up the call stack by `_VERIFY`/`_RC` or a failing `_RETURN` is reported as one exception with a traceback (pFUnit `propagate`), so a test asserts only the original error and no longer needs one `@assertExceptionRaised('status=1')` per call level. Non-test behaviour is unchanged.

- The members of a field bundle in a checkpointed state (`MAPL_StateGet` into a
  bundle, used by the netCDF and in-memory checkpoints) are named
  `<bundle>_<member name>` instead of `<bundle>_<index>`, so a checkpoint no
  longer depends on the order in which the members were added. A member with no
  name of its own (ESMF's generated name, for example the members of a vector)
  keeps `<bundle>_<index>`, and so does a member whose name is already used in
  the bundle (`<bundle>_<name>_<index>`). **BREAKING for regression data**: the
  variables of service bundles (`TRADV`, `MTR`, ...), `TRI`-like bundles and
  named aerosol bundles (`DU_AERO_DP`, ...) have new names in checkpoint files, so
  baselines that contain them must be regenerated. Their values do not change.
- Items marked `restart_skip` are no longer written to netCDF checkpoints (`RestartHandler%write`); the in-memory checkpoint is unchanged. A checkpoint file whose items are all `restart_skip` is no longer written. This changes the checkpoint files, so the checkpoint regression baselines were regenerated (variables dropped from files; some files absent)
- Internal refactor of connection resolution in the graph layer
  (`superstructure/generic/GraphBuilder_ConnectionResolution_smod.F90`,
  GEOS-ESM/MAPL#5505): folded the three duplicated per-connection dispatch
  loops into one shared iterator, the duplicated reporting calls into one
  helper, and the duplicated read-only "does the source satisfy this
  import" checks into one shared function. No behavior change; verified
  zero-diff against the full `MAPL.generic.*` test suite. The same file
  was then split by concern into six files (`GraphBuilder_ConnectionMatching_smod.F90`,
  `GraphBuilder_ConnectionDestinations_smod.F90`,
  `GraphBuilder_ImportExportPropagation_smod.F90`,
  `GraphBuilder_PayloadMaterialization_smod.F90`,
  `GraphBuilder_ExpressionResolution_smod.F90`, and a slimmed-down
  `GraphBuilder_ConnectionResolution_smod.F90` holding only shared
  helpers), also with no behavior change.
- `FixedLevelsVerticalGrid` now derives the vertical direction from the
  physical dimension: for `height` and `altitude`, increasing levels mean `UP`
  (before: `DOWN` for any increasing levels); `pressure`, `depth`, `layer` and
  other names keep increasing = `DOWN`. For such a height grid an explicit
  `vertical_alignment: upward` now means stored in grid order; see
  `docs/mapl3/vertical-alignment.md`.
- A geometry (`geom`) or vertical grid (`vertical_grid`) that a variable declares
  for itself in its spec is no longer overwritten by the component-wide
  `MAPL_GridCompSetGeom` or `MAPL_GridCompSetVerticalGrid`. Before, every
  registered item took the component's value; now an item that declared its own
  keeps it, and only items without one take the component's. The explicit
  per-item `MAPL_GridCompSetGeometry` still replaces the item's value, which is
  then also kept against a later component-wide call.
  Connection matching of two items whose horizontal dims spec is
  `HORIZONTAL_DIMS_NONE` on both sides no longer looks at their geoms (they
  match), and a `HORIZONTAL_DIMS_MIRROR` dims spec is treated as equal to any
  other dims spec (the geoms are still compared).
- `make_VariableSpec` (and so `MAPL_GridCompAddSpec`) now fails at spec creation
  for an expression that is not an export, a wildcard that is not an import,
  a bracket or vector bracket on an import (before, only connecting it failed),
  and an explicit mirror value on anything but an import or an expression
  export.
  Component names must now be unique across the whole hierarchy, not only
  among siblings; `MAPL_GridCompAddChild` fails on a repeated name.
- Connection matching (`MatchConnection`, e.g. the cap's Root-to-History `connect_all`) is now case-sensitive, like explicit connections: a History entry must use the export's exact case (`MOIST/CAPE`, not `moist/cape`). `VirtualConnectionPt%matches` drops `REG_ICASE`, and `StateRegistry%filter` looks a pattern without regex metacharacters up in its map instead of scanning every item (**BREAKING** for configurations that relied on case-insensitive matching).
- Conserve, bilinear, patch, and conserve_2nd regridding now create their masks with `handleAllElements = .false.` to match MAPL2
- Activated `superstructure/generic/tests/field_dictionary_test.yaml` (a
  checked-in fixture that had never actually been loaded by anything) as
  the default-path `FieldDictionary` for all six of
  `superstructure/generic/tests/`'s pFUnit binaries
  (`MAPL.generic.scenarios/.transforms/.vertical/.aspects/.components/.core`),
  so MAPL's own test suite - especially the YAML-driven scenario tests -
  finally exercises `FieldDictionary`-driven `long_name`/`units` defaulting
  and `standard_name` enforcement against real data. Converged every one of
  `MAPL.generic.scenarios`'s scenario directories onto the dictionary and
  switched that binary from the default permissive `ValidationMode` to
  `STRICT` (via a new `Initialize_strict()` entry point alongside the
  existing `Initialize()` in `mapl_pFUnit_Initialize_mod`,
  `pfunit/MAPL_Initialize.F90` - no other pFUnit binary is affected). This
  is the first MAPL test coverage that genuinely exercises `STRICT`
  enforcement end-to-end against realistic scenario fixtures (previously
  only isolated `Test_Aspects.pf`/`Test_FieldDictionary.pf` unit tests
  exercised `STRICT` in isolation).

  Reaching full coverage required resolving several classes of pre-existing
  issue that permissive mode's warn-and-continue behavior had always
  masked, none of them dictionary gaps as such:
  - Genuinely inconsistent naming: human-sentence `standard_name`s in
    `statistics`/`statistics_real` converged to proper CF `snake_case`
    identifiers (`surface_temperature`, `surface_air_pressure`,
    `specific_humidity`, `air_pressure_at_sea_level`; also fixed a
    stray-whitespace bug in a vector field's compound-encoded name), and
    several distinctly-suffixed synthetic names in `vertical_regridding_2`/
    `_3` (`air_pressure_ple_edge`/`air_pressure_c_center`/
    `air_pressure_dyn_center`, `temperature_dyn_center`/
    `temperature_phys_center`) consolidated onto plain `air_pressure`/
    `air_temperature`.
  - Incidental Import/Export `standard_name` placeholder mismatches with no
    dependent test behavior - each side had simply been given its own
    independent auto-generated name rather than the value it actually
    receives over the connection - fixed by making the Import side match
    its connected Export across: the `I_A1`/`E_A1`/`Z_A1` family
    (`scenario_1`, `scenario_2`, `propagate_geom`); the `A1`/`A3`/`B2`
    family shared by `3d_specs`, `precision_extension`,
    `precision_extension_3d`, and `ungridded_dims`; the `E_A`/`I_B` pair
    shared by `vertical_regridding` and all three `vertical_alignment_*`
    scenarios; `export_dependency`'s `E1`/`I1` pair; and
    `history_wildcard`'s undocumented `huh1` override (removed, now
    inherits from its connection instead).
  - Two scenarios (`names_1`, `expression`) had deliberately declared a
    disagreeing `standard_name` specifically to exercise permissive-mode's
    "warn but connect anyway, Export's value wins" behavior. Per
    maintainer direction that behavior was not worth preserving as a
    dedicated scenario, so both were changed to agree instead (the
    *observed* `standard_name` was already the Export's value either way,
    so no `expectations.yaml` changes were needed) and their explanatory
    comments updated accordingly.
  - `superstructure/generic/tests/gridcomps/ProtoStatGridComp.F90` hardcoded
    `standard_name='<unknown>'` (`StandardNameAspect`'s own "not set"
    sentinel) as if it were a real declared name - fixed by omitting the
    argument.
  - Two real framework bugs, both a "goal spec built by copying an
    unrelated field's `AspectMap` wholesale, overriding some aspects but
    not `StandardNameAspect`" - see `### Fixed`
    (`VerticalGridAspect%make_transform`, `ExpressionClassAspect%make_transform`).
  - `field_dictionary_test.yaml` gained dictionary entries for every
    remaining `standard_name` used anywhere in `superstructure/generic/tests/scenarios/`.
- Renamed the load-balance public API and exported the direction constants through the
  `mp_utils` umbrella, which previously omitted them and forced clients to `use
  mapl_LoadBalance_mod` directly: `MAPL_BalanceCreate`/`MAPL_BalanceGet`/`MAPL_BalanceWork`/
  `MAPL_BalanceDestroy` are now `MAPL_LoadBalancerCreate`/`MAPL_LoadBalancerGet`/
  `MAPL_LoadBalancerRun`/`MAPL_LoadBalancerDestroy`, and `MAPL_Distribute`/`MAPL_Retrieve` are
  now `MAPL_LOADBALANCER_DISTRIBUTE`/`MAPL_LOADBALANCER_RETRIEVE`. The old names are gone.
  The module and its file were renamed to match: `mapl_LoadBalance_mod` in
  `mp_utils/MAPL_LoadBalance.F90` is now `mapl_LoadBalancer_mod` in
  `mp_utils/MAPL_LoadBalancer.F90`
- Enforced minimum supported gfortran versions (14.4, 15.2, 16.1) in `CMakeLists.txt`
  via a `CMAKE_Fortran_COMPILER_VERSION` check that fails the configure step with
  `FATAL_ERROR` on older, buggy compiler releases; with this floor in place, the
  `__GFORTRAN__`-guarded workaround subroutines for direct assignment to
  derived-type actual results (previously needed due to a gfortran bug) were
  removed from `GenericGridComp.F90`, `StateRegistry_Extensions_smod.F90`,
  `GenericCoupler.F90`, and `add_child_by_spec.F90` in favor of plain assignment;
  also re-enabled the DTIO `write(formatted)` code in `MultiState.F90` and the
  `Test_WriteYaml.pf` tests, which were previously disabled for gfortran
- `MAPL_FieldBundleFilter` now takes a predicate object, an extension of the
  new abstract type `MAPL_FieldPredicate` with a `remove(this, field, rc)`
  method, instead of a predicate procedure, so a predicate can carry the data
  it needs as components (**BREAKING**: callers that pass a procedure must
  wrap it in a `MAPL_FieldPredicate` extension). The alternative, an internal
  procedure predicate that uses its host's variables, crashes under ifx.
- Updated `components.yaml`
  - ESMA_env v5.28.0
    - Update to GEOSpyD 26.7.2 Python 3.14
    - Update to Baselibs 8.34.0
      - GFE v1.31.0
          - fArgParse v1.12.0
          - pFUnit v4.22.0
          - yaFyaml v1.7.3
          - pFlogger v1.19.1
  - ESMA_cmake v4.54.0
    - Make ESMA_cmake reentrant
    - Fix issue with quad precision detection test
    - Fixes for Flang and NVIDIA compilers
    - Add `USE_EXTERNAL_MAPL` option to allow use of MAPL installation in GEOSgcm, etc.
    - Fixes for NVHPC ng compiler
    - Add OS detection

### Fixed

- MAPL3G graph mode: unit conversion leaves undefined cells undefined.
  Incompatible units (for example `m` and `s`) are reported as a
  connection conflict during connection resolution instead of failing
  at run time.
- Ported fixes from `release/v2` (#5642):
  - ExtData (`AbstractDataSetFileSelector`): snap `find_any_file` onto `ref_time + n*file_frequency` and skip the trial loop for single-file datasets (from #5480).
  - ExtData (`ExtDataSample`): default-initialize `exact` to `.false.` and `time_interpolation` to `.true.` (from #5575).
  - Profiler (`AdvancedMeter`): add the NAG per-DSO OpenMP initialization workaround in `new_AdvancedMeter` (from #5390).
  - NCIO: skip incomplete placeholder fields in checkpoint read/write, strip `::` prefixes when writing bundle variables, and record the `from_bundle` attribute via `ESMF_Info` (from #5477, #5495).
  - LocStream (`MAPL_LocStreamMod`): guard `Local_GeoLocation` association in `LocStreamGet` under `__GFORTRAN__` for `tilelons` and `tilelats` (from #4901).
- Fixed three small cleanups from the MAPL3 graph work (#5625):
  `Test_TimeVariance.pf` is now built and run by `MAPL.statistics.tests`;
  `Test_AspectMap.pf` `test_copy` no longer calls `ftn_end` on a
  non-target map; source comments name `HierarchyGraph_DemandDrivenUpdate`
  instead of the old `ComponentGraph_DemandDrivenUpdate`.
- `MakeDirectory`, `RemoveDirectory` and `RemoveFile` in `utils/OS.F90` no
  longer build unquoted `mkdir`/`rmdir`/`rm` shell commands for
  `execute_command_line` (GEOS-ESM/MAPL#5464). They call C `mkdir`, `rmdir`
  and `unlink` directly (`bind(C)`), so paths containing spaces or shell
  metacharacters work and no shell is forked. `force` keeps its meaning
  (`mkdir -p` / `rm -f` semantics). The root-only `make_directory` helper in
  `CapDriver.F90` was removed in favor of calling `mapl_MakeDirectory` on the
  root process directly. `test_DirPath.pf`, `pfio_ctest_io.F90` and the
  `raw_bw` benchmark now use the OS utilities instead of shelling out, and
  `test_OS.pf` gained coverage of the whole OS API.

- Fixed `FileLock.acquire` (GEOS-ESM/MAPL#5461): it checked `OSError.errno` on the
  class instead of the caught exception, so a held lock raised immediately
  instead of waiting. Also fixed the `IOerror` typo in `python/MAPL/exp.py`, the
  silent exit on tile input in `apps/split_restart.py`, the deprecated
  `MPI_Type_extent` in `MpiMutex`, and a dead assignment in `MpiMutex.release`
  (GEOS-ESM/MAPL#5465).
- Initialized `ExtDataSample%exact` to `.false.` (and `time_interpolation` to `.true.`) in `ExtDataSample.F90` type definition and `set_defaults()`, fixing non-deterministic `MAPL_UNDEF` fill values when an ExtData YAML export omits `sample:` (also fixed on `release/v2` in #5575).
- Distinguished provider-delegated graph characteristics (`DELEGATED`) from deferred characteristics eligible for component defaults (`DEFERRED`), preventing component defaults from filling explicit deferred markers for ungridded dimensions, vertical stagger, vertical grid, and vertical orientation (GEOS-ESM/MAPL#5640).
- Fixed `CubedSphereGeomSpec` equality, which compared the Schmidt
  factors with `/=` joined by `.and.` (so two different stretched grids
  could compare equal and identical ones unequal), and
  `get_mapl_geom_from_spec`, which used a vector position as the key into
  the id-keyed `mapl_geoms` map; two lookups for the same spec now return
  the same `MaplGeom`.
- `FieldBundleGet` (`FieldBundleGet.F90`) now returns the `GeomManager` geom for the bundle's grid (new `get_unowned_geom` in `infrastructure/geom/UnownedGeom.F90`, with `GeomManager%has_mapl_geom`) instead of creating a new `ESMF_Geom` on each call. The new geom never compared equal to the cached one, so bundle-to-field couplers (e.g. ExtData imports) reallocated their output field every step, changing the import's data address and leaking a geom per step. The bundle's own geom is not returned because ESMF destroys it when the bundle empties (#5541).
- The graph freeze check (`GraphBuilder_Freeze_smod.F90`) no longer reports a DEFERRED characteristic on an export that no connection pairs with an import, such as an ExtData export no component imports; each one printed a "still DEFERRED at freeze" FAIL traceback. A new `StateItemNode%has_subscribers()` flag records the pairing; it is set before the pair's outcome, so an export whose pair is still waiting is still reported. Imports are checked as before (#5541).
- netCDF checkpoints written by `RestartHandler%write` now have a written `time`
  variable (value 0). Before, `time` was defined
  in the file but never written, so it held the netCDF fill value
  (`9.96921e+36`). The checkpoint regression baselines were regenerated.
- `VirtualConnectionPt%matches` (`VirtualConnectionPt.F90`) now frees the regex it
  compiles. Without `regfree`, every wildcard match (e.g. the cap's Root-to-History
  `MatchConnection` from `connect_all`) leaked the compiled pattern and glibc's DFA tables;
  in a GEOS Moist standalone regression with 281 History fields this was ~6 GB per PET.
  Patterns without regex metacharacters (plain names, as in the cap's History imports) are now compared as strings instead of compiling a regex; this took about 1.5-2 s off each GEOS Moist standalone regression test.
- `get_or_create_outer_meta` (`GenericGridComp.F90`) no longer leaves a
  spurious `esmf_usercompgetinternalstate Failure` error in every
  `PET*.ESMF_LogFile`. It probed for the outer meta with a labelled
  `ESMF_InternalStateGet`, which ESMF logs as an error when the label is
  absent (always the case for the cap gridcomp). It now checks the label
  list first.

- History collection imports now mirror the ungridded dimensions of the
  exports they are connected to, so fields with ungridded dimensions can be
  written by History.
- Field broadcast (`FieldsAreBroadcastConformable`/`FieldCopy`) now supports
  any number of extra trailing dimensions rather than exactly one.
- Fixed logging of resource values that contain `%` (e.g. file-name templates
  such as `%y4%m2%d2`): the HConfig value loggers passed the message to
  pFlogger as its format string, which then failed with "not enough position
  arguments". Each `%` in the logged value is now escaped as `%%`.

- The MAPL3G Component Testing Framework tests that use `dryrun.rc`
  (which run `extdata_dryrun_check.py`) now use `Python3_EXECUTABLE`
  instead of a bare `python3`, and are skipped with a CMake warning when
  the Python `netCDF4` package is not available
- Fixed locality of symbols for Python -> Fortran call in MAPLPy
- Fixed a spurious `standard_name` convention violation raised while
  resolving a vertical regrid between two mismatched vertical grids
  (`VerticalGridAspect%make_transform`, GEOS-ESM/MAPL#5413). Building the
  criteria for looking up/extending the vertical coordinate field (e.g.
  `PLE`/`ZLE`) copied the *payload* field's entire `AspectMap` wholesale and
  then overrode only `UnitsAspect` with the coordinate field's own units;
  `StandardNameAspect` was not similarly overridden, so the coordinate
  field's lookup incorrectly inherited the payload's `standard_name` as a
  match requirement. Since the coordinate field is a different physical
  quantity than the payload (e.g. payload `air_temperature` vs. coordinate
  `air_pressure`), this failed in `STRICT` `ValidationMode` (and warned
  spuriously in the default permissive mode) for essentially every
  cross-vertical-grid connection with a real, distinct `standard_name` on
  each side. The coordinate-field aspect map now also overrides
  `StandardNameAspect` (to unchecked), matching the existing treatment of
  `UnitsAspect`.
- Fixed the same class of bug as above in a second location:
  `ExpressionClassAspect%make_transform` builds a `goal_spec` to look
  up/extend each of an `expression:` field's referenced variables (e.g. `A`,
  `B` in `E_sum: {expression: A + B}`) by copying the expression's own
  `AspectMap` wholesale and overriding only `CLASS_ASPECT_ID`; a referenced
  variable's own `standard_name` (e.g. `A`'s) was therefore spuriously
  compared against the expression's unrelated declared `standard_name`
  (e.g. `E_sum`'s), which is fatal under `STRICT` (and warns spuriously
  under permissive) essentially any time an expression declares its own
  `standard_name` and differs from any of its operands - the normal case,
  since an expression's result is a different quantity than any single
  operand. The `goal_spec`'s `StandardNameAspect` is now also overridden (to
  unchecked), matching the existing `CLASS_ASPECT_ID` treatment.
- Fixed two `standard_name`-enforcement bugs found while wiring MAPL's own
  test suite up to a real `FieldDictionary` (see `### Changed` above).
  (1) `VariableSpec`'s `MAPL_STATEITEM_VECTOR` case defaulted a Vector's two
  split component names to the literal string `'unknown'` when no
  `standard_name` was declared at all, instead of leaving them unset;
  `StandardNameAspect` only treats its own `'<unknown>'` sentinel as a
  wildcard, so the literal `'unknown'` was treated as a real, specified
  name and produced spurious "standard_name convention violation" warnings
  for every such Vector (e.g. the statistics gridcomp's internal vector
  accumulators) connecting to any vector with a real name. (2)
  `StandardNameAspect%connect_to_export` unconditionally copied the
  export's (possibly unallocated) `standard_name` onto the import side,
  which both crashed with an "ALLOCATABLE ... is not currently allocated"
  runtime error once (1) was fixed and stopped masking it, and would have
  incorrectly discarded the import's own declared name whenever the export
  side legitimately declared none.
- Avoided passing the HConfig geometry-factory predicate as an internal
  procedure callback, fixing a Flang 23 crash on hardened macOS systems; see
  [LLVM #223705](https://github.com/llvm/llvm-project/issues/223705).
- Avoided passing the file-metadata geometry-factory predicate as an internal
  procedure callback, preventing the same Flang 23 crash in metadata-based
  geometry creation; see [LLVM #223705](https://github.com/llvm/llvm-project/issues/223705).
- Fixed Generic components created through direct SetServices to inherit their parent VM, preventing communicator-context exhaustion during repeated setup.
- Fixed corrupted cubed-sphere coordinate endpoints in NAG-generated output
- Fixed detection of NetCDF quantization and Zstandard support when using Spack
- Fixed documentation workflows so manual runs publish only from trusted branches and v2 and MAPL3 documentation deployments preserve each other's output
- Removed deployment and build-cache credentials from pull request jobs and restricted PR workflow tokens to read-only access
- Fixed a dangling pointer in `ExtDataFileReader` caused by a missing `target` attribute on `ExtDataReader`
- Fixed `expression` state items (`expression: (A + B)/C`) requiring an explicit
  `vertical_dim_spec` even when it references at least one variable. The
  omitted-key case previously left `VerticalGridAspect`'s vertical stagger at an
  invalid sentinel while `VariableSpec::make_VerticalGridAspect` could still mark
  the aspect resolved purely because a component-level vertical grid resource was
  available, failing with "BasicVerticalGrid should have been connected to a
  different subclass before this is called." An initial fix that forced a
  genuinely mirrored state in `create()` (relying on the same
  mirror-from-connection/`ExtendTransform` mechanism `GeomAspect` already uses)
  did not hold up: a component-level vertical grid resource
  (`MAPL_GridCompSetVerticalGrid`) unconditionally overwrites *every* item's
  `VerticalGridAspect` status to resolved once declared, regardless of what
  `create()` set it to, silently undoing the forced mirror before the item is
  ever connected. `ExpressionClassAspect` now instead directly resolves its own
  vertical stagger (and vertical grid, if applicable) from whichever of its
  referenced variables are already resolved at the time - first on a best-effort
  basis in `create()`, and again (more reliably, since by then referenced
  variables and any component-level override have had a chance to settle) at
  actual connection time in `make_transform`. The same logic also validates
  consistency: if the expression's own vertical stagger is (or resolves to) a
  concrete value and any of its resolved referenced variables disagree, that is
  a hard error naming the conflicting items, rather than allowing arithmetic on
  dimensionally incompatible operands. A referenced variable that is not yet
  resolved - or not yet even registered - is skipped rather than treated as an
  error. Expressions with no referenced variables (e.g. a literal/constant
  expression) are unaffected and still require an explicit `vertical_dim_spec`.
- Fixed `ServiceClassAspect` `create()` omitting to set the FieldBundle allocation status
- Fixed a bug with ACG caused by validation of vertical stagger
- Fixed a bug that prevented regridding methods that require dynamic masking from applying the dynamic mask in ExtData.
  `EsmfRegridderParam%make_info` serialized only the routehandle param, so the dynamic mask
  was dropped when ExtData passed the param to the field bundle as `ESMF_Info`; the mask
  (type, `handleAllElements`, kind, src/dst values) is now round-tripped. `RoutehandleParam`
  serialization also now supports `CONSERVE_2ND`, `PATCH` and `NEAREST_STOD`, which
  previously failed. `CONSERVE_2ND` now maps to `ESMF_REGRIDMETHOD_CONSERVE_2ND` instead of
  plain `ESMF_REGRIDMETHOD_CONSERVE`, so ExtData outputs for masked regrids and `CONSERVE_2ND`
  may change. Added `Test_EsmfRegridderParam.pf`

- Fixed a NAG compile-time error in `EsmfRegridder.F90`
  ("Redeclaration of symbol EQUAL_TO from USEd module MAPL_DYNAMICMASK_MOD"),
  surfaced by a recent extension of `mapl_DynamicMask_mod` that grew a
  module-private `equal_to` specific procedure behind its `operator(==)`
  interface. The bare `use mapl_DynamicMask_mod` collided with
  `EsmfRegridderParam`'s own `equal_to` type-bound-procedure target name.
  Restricted to `use mapl_DynamicMask_mod, only: DynamicMask,
  operator(/=)` - the only two entities this file actually uses.
- Fixed a crash in `RestartHandler` when a state's restart-eligible bundle ends up empty
  after filtering (e.g. a component whose exports are all unallocated because nothing is
  connected downstream and `activate_all_exports` is off). The state's non-zero item count
  passed the existing guard, but `MAPL_FieldBundleGetGeom` on the empty bundle returned an
  uninitialized geom and `ESMF_InfoGetFromHost` then failed in `GeomGetId`. `write_bundle_`
  and `read_bundle_` now return early when the bundle holds no fields, resolving a
  pre-existing TODO
- Fixed an ifort internal compiler error in `GraphBuilder.F90` by replacing
  self-referencing array-constructor growth (`x = [x, y]`) of an allocatable
  `QualifiedExportEntry` array with an explicit allocate/copy/`move_alloc`
  temporary.
- Avoided passing the HConfig geometry-factory predicate as an internal
  procedure callback, fixing a Flang 23 crash on hardened macOS systems; see
  [LLVM #223705](https://github.com/llvm/llvm-project/issues/223705).
- Avoided passing the file-metadata geometry-factory predicate as an internal
  procedure callback, preventing the same Flang 23 crash in metadata-based
  geometry creation; see [LLVM #223705](https://github.com/llvm/llvm-project/issues/223705).
- Extended History and StatisticsGridComp so one can take average, min, max, accumulation, and variance for vectors
- Fixed Generic components created through direct SetServices to inherit their parent VM, preventing communicator-context exhaustion during repeated setup.
- Fixed corrupted cubed-sphere coordinate endpoints in NAG-generated output
- Fixed detection of NetCDF quantization and Zstandard support when using Spack
- Fixed documentation workflows so manual runs publish only from trusted branches and v2 and MAPL3 documentation deployments preserve each other's output
- Removed deployment and build-cache credentials from pull request jobs and restricted PR workflow tokens to read-only access
- Dangling pointer in ExtDataFileReader due to a missing target attribute on ExtDataReader
- Fixed omission of setting FieldBundle allocation status in create() for ServiceClassAspect
- Fixed `standard_name`/`long_name` Field metadata being collapsed to a single,
  field-wide value across a connection. Because a connected Import's `ESMF_Field`
  is an `ESMF_NamedAlias` of its Export's field, and aliases share one underlying
  `ESMF_Info` host, only the Export side's declared `standard_name`/`long_name`
  ever survived; an Import (or a re-export several hops away) that declared its
  own value had it silently discarded. Each connection endpoint - Export, Import,
  and any intermediate transform/coupler hop - now persists its own
  `standard_name`/`long_name` in a per-`NamedAlias`-id namespace of the shared
  `ESMF_Info` (the same pattern already used for `restart_mode`). An endpoint
  that declares neither now inherits its predecessor's value (one-directional,
  downstream only) instead of resolving to a hardcoded `'unknown'`.
  `MAPL_FieldGet(field, standard_name=, long_name=)` resolves the value for the
  specific alias represented by the `field` handle passed in; no signature
  change was needed since callers already hold the correct alias from a specific
  `ESMF_State`.
- Fixed two further gaps in the `standard_name`/`long_name` propagation above.
  (1) An `expression:`-derived export (e.g. `E_sum: {expression: A+B,
  standard_name: "foo", long_name: "bar"}`) always lost its declared name: its
  `ExpressionClassAspect` never carried `standard_name`/`long_name` at all, and
  because `ExpressionClassAspect` never "matches" a `FieldClassAspect`, any
  connection into it - including an implicit same-name match (the mechanism
  `MAPL_GridCompConnectAll`/History's `var_list: {source: ...}` use) - always
  went through `StateItemSpec%make_extension`'s aspect substitution, which
  unconditionally replaced it with the consumer's own nameless goal aspect.
  `ExpressionClassAspect` now carries its declared name, and a new
  `inherit_descriptive_metadata` hook (default no-op on `StateItemAspect`,
  overridden on `FieldClassAspect`) lets the superseded aspect hand its name to
  its replacement when the replacement doesn't already have its own. (2) Even
  for plain Fields, `MAPL_FieldGet`'s alias-scoped read had no symmetric
  counterpart in `MAPL_FieldSet`, which still wrote to a single unaliased slot;
  a consumer that duplicates a field via `ESMF_FieldCreate` (as History's
  `create_alias_field` does, rather than `ESMF_NamedAlias`) gets its own,
  different alias id, so the name written under the original field's id was
  never found. `MAPL_FieldSet` now writes `standard_name`/`long_name` through
  the same alias-scoped path `MAPL_FieldGet` reads from, and
  `create_alias_field` explicitly re-copies the names across its field
  duplication.
- Fixed `standard_name`/`long_name` always resolving to `'unknown'` for
  fields placed into a `FieldBundle` (`class: service`, `class: vector`,
  `class: bracket`, `class: vector_bracket`). `FieldClassAspect%add_to_bundle`
  adds a field via a plain `ESMF_FieldBundleAdd`, not `ESMF_NamedAlias`, so it
  never went through the alias-scoped write path added for #5399; any field
  later retrieved from such a bundle resolved `ESMF_NamedAliasGet` to id=0,
  an empty slot. `standard_name`/`long_name` are now attached via
  `FieldClassAspect%update_payload` at field-creation time - the same point
  every other characteristic aspect (units, typekind, geom, ...) attaches its
  metadata - so the unaliased field's own id=0 slot is populated before it is
  ever placed in a bundle. `VectorClassAspect`, `BracketClassAspect`, and
  `VectorBracketClassAspect` each drove their per-component field through a
  local `update_payload` helper that forwarded to sibling aspects but never
  invoked the component's own `update_payload`; fixed to call it.
- Closed a remaining gap in the `standard_name`/`long_name` alias-scoping
  above: the base (unnamespaced) `FieldInfoSetInternal`/`FieldInfoGetInternal`
  overload still accepted `standard_name`/`long_name` as plain, non-aliased
  keys - a leftover from before the per-`NamedAlias`-id scheme, and a footgun
  for any future caller. `MAPL_FieldCreate`/`FieldEmptyComplete`
  (`field_empty_complete` in `FieldCreate.F90`) used exactly that path, so a
  field built via `MAPL_FieldCreate(..., standard_name=, long_name=)` had its
  name written to a key `MAPL_FieldGet` - which always reads through the
  alias-scoped overload - could never find, resolving to `'unknown'`
  regardless of any `FieldClassAspect` involvement. `standard_name`/
  `long_name` are now handled entirely inside `field_info_set_internal`/
  `field_info_get_internal` themselves (like every other item there - units,
  typekind, ...), with a `named_alias_id` argument that scopes just those two
  keys to their own per-alias namespace; `MAPL_FieldSet`/`MAPL_FieldGet`/
  `FieldClassAspect%add_to_state` each resolve their own alias id once and
  pass it through in the same call as everything else. `FieldBundleInfo`'s
  unrelated bundle-wide "field prototype" template (describing the bundle as
  a whole, not any specific Field's own identity) passes a fixed `id=0`.
- Fixed `superstructure/state/StateGet.F90`'s `state_get_bundle` (used to
  serialize a `State` into a synthetic `FieldBundle`, e.g. for I/O) silently
  dropping `standard_name`/`long_name`/`restart_mode` when re-aliasing a
  `FieldBundle` member field: it called bare `ESMF_NamedAlias`, which has no
  knowledge of MAPL's per-`NamedAlias`-id metadata, so the field's brand new
  alias id resolved to defaults regardless of what the source field carried.
  Added `MAPL_NamedAlias` (`infrastructure/field/FieldNamedAlias.F90`) as the
  one place that wraps `ESMF_NamedAlias` for `ESMF_Field` and additionally
  copies `standard_name`/`long_name`/`restart_mode` from the source field's
  own resolved alias id onto the new alias's own (different) id; every
  `ESMF_NamedAlias(field, ...)` call site in MAPL - `state_get_bundle` and
  each `ClassAspect%add_to_state`/`connect_to_import` that creates a Field
  alias - now goes through it. `MAPL_NamedAlias` also accepts
  `ESMF_FieldBundle`/`ESMF_State` (used by the bundle/vector/bracket/service/
  state `ClassAspect`s' own `add_to_state`), as a plain pass-through: MAPL
  does not attach per-alias-id metadata to bundles (their `standard_name`/
  `long_name` "field prototype" template lives at a single fixed id, shared
  by every alias of the same bundle) or to nested states today, so there is
  nothing to propagate for those two - they are included so every
  `ESMF_NamedAlias` call in MAPL shares one consistent, safe name.

- Fixed `LatLonDecomposition`'s topology constructor to pack out zero-extent bins returned
  by `mapl_GetPartition()` when a LatLon grid is too coarse to be decomposed onto the
  requested `nx`/`ny` topology given ESMF's `min_extent=2` constraint, and updated
  `LatLonGeomFactory`'s `fill_coordinates` to use `grid_has_de`/`grid_get_interior` so PETs
  that legitimately own no DE in that case are skipped instead of crashing; added
  `Test_LatLonZeroDE.pf` and a `LatLonDecomposition` unit test covering this case
- Fixed several crashes affecting ranks with no local decomposition element (DE)
  for a field's grid (the "coarse grid, extra PET" scenario), continuing the
  `LatLonDecomposition`/`LatLonGeomFactory` fix above: `pFIOServerBounds` gained
  a `has_de` argument so a no-DE rank still reports the true, shared
  `global_start`/`global_count` (required since pfio's server sizes its shared
  read/write buffer from one arbitrary representative message per collective
  `request_id`), zeroing only its own local `file_shape`; `ExtDataFileReader`
  and `GridPFIO` (History/Restart read+write, plus coordinate writing) now call
  their collective pfio requests unconditionally on every rank instead of
  skipping no-DE ranks, since `ClientThread`'s `request_id` counter is local
  and unsynchronized and skipping it on some ranks desyncs which request a
  given rank's data belongs to; and `FieldGetCptr`/`assign_fptr`'s common
  `get_cptr` now returns a zero-size result instead of crashing for a no-DE
  field, transparently fixing `FieldCopy`, `FieldBLAS`, `FieldUtilities`,
  and `FieldCondensedArray`.
- Added regression test coverage for the no-local-DE fixes above: new
  `Test_FieldPointerUtilities.pf` and `Test_pFIOServerBounds.pf` exercise
  `FieldGetCptr`/`assign_fptr`/`FieldCopy` and `pFIOServerBounds` directly on
  no-DE ranks/inputs, and existing `Test_FieldBLAS.pf`/`Test_FieldArithmetic.pf`/
  `Test_FieldCondensedArray_private.pf` gained no-DE variants (also adding the
  first coverage at all for `FieldSet`/`FieldIsConstant`).

- Ensured all libraries created by MAPL are built as shared libraries by
  adding `TYPE SHARED` to `MAPL.raster_to_mesh` in
  `infrastructure/geom/Mesh/raster_to_mesh/CMakeLists.txt` and `SHARED` to
  `MAPL.Apps.tests.acg3` in `apps/tests/acg3/CMakeLists.txt`, and replaced
  the stale `MAPL.shared` dependency with `MAPL.utils` and `MAPL.enums`.
- Fix bugs in ACG that generated AddSpec calls without arguments.

- Updated the bracket `interpolation_weights` in the `ProtoExtDataBracketGridComp` test gridcomp and in `test_bracket_expression_interpolates_before_evaluating` to the `[offset, scale, alpha]` layout introduced by the ExtData time interpolation change, which left `MAPL.generic.components` and `MAPL.generic.scenarios.shard0` to `shard5` failing (#5641).

### Removed

- Removed the stale top-level `udunits2f/` copy; the build uses
  `utils/udunits2f/` (GEOS-ESM/MAPL#5465).
- Removed `GeomFactory%supports_spec`, the factory-side `make_geom`/
  `make_file_metadata`/`make_gridded_dims`/`make_variable_attributes`,
  `MaplGeom%get_factory()`, and `VerticalGridManager%find_factory_for_spec`
  (superseded by the spec methods above).

- Removed obsolete `BUILD_SHARED_MAPL` CMake option and unused
  `MAPL_LIBRARY_TYPE` variable from root `CMakeLists.txt` and `INSTALL.md`, as
  MAPL3 exclusively builds shared libraries.

### Deprecated

<!-- mlc-disable -->
## [v3.0.0-alpha.3] - 2026-09-25
<!-- mlc-enable -->

### Added

- Enforced `standard_name` agreement across connected Imports and Exports
  (GEOS-ESM/MAPL#5413). Unset Import names accept any Export; an unnamed
  Export warns but connects. Mismatches warn and use the Export name by default,
  or fail in strict mode. Vector component names are checked individually.
  Configure strict mode with
  `field_dictionary: {path: ..., validation_mode: strict}`; the existing
  `field_dictionary: <path>` form remains valid and defaults to permissive.
- Added optional `coordinate_tolerance` for comparing file-based LatLon grids
  (GEOS-ESM/MAPL#5385). It is a fraction of the new grid's spacing; ExtData
  collections default to `0.1` (10%) and can specify `0` for exact comparison.
  Other geom clients default to exact comparison.
- Added in-memory checkpoint/restart support.
- Added vector statistics (average, min, max, accumulation, and variance) in
  History and StatisticsGridComp.
- Added `MAPL_FieldApplyUserRoutine`/`MAPL_FieldBundleApplyUserRoutine` and
  `MAPL_FieldGetPointerToSlice` for applying a routine to R4/R8 field slices.
- Added `MAPL_StateMerge` to combine states without allocating new field memory,
  and `StateGetPointer` overloads for paired vector-field pointers.
- Added per-variable units, precision, averaging type, and regridding method
  for History collections.
- Added `extdata_dryrun_check.py` to predict ExtData input files, optionally
  checking file existence and narrowing by NetCDF time axes; added
  `log_files_read` to record files actually read.
- Added `latlon_to_face.py` for converting cubed-sphere NetCDF files to the
  MAPL/GEOS face layout.
- Added `skip_restart_write` to the CapDriver HConfig to suppress restart-file
  writes when set to `true`.
- Added an external pfio server GridComp and server lifecycle support for
  History; added named default input/output server constants.
- Added PythonBridge to the MAPL interface.

### Changed

- Declared `standard_name`s now always supply FieldDictionary
  defaults for `long_name` and `units`. Remove `use_field_dictionary=` from
  `make_VariableSpec`/`MAPL_GridCompAddSpec` calls; strict mode also rejects
  names missing from the dictionary.
- Split `cap.yaml` into `mapl.yaml`, `cap_driver.yaml`, and
  `cap_gridcomp.yaml`; `mapl.yaml` points to the driver config, which points
  to the gridcomp config. Renamed `model_petcount`/`has_model_petcount` to
  `app_petcount`/`has_app_petcount`, and `mapl_Cap_mod` to
  `mapl_CapDriver_mod`.
- `Regrid_Util.x` now uses fargparse: multi-character options
  require `--` (e.g. `--ogrid` instead of `-ogrid`); `-i` and `-o` remain.
  It can also read options from a YAML file.
- ExtData vector-variable lists now use YAML sequences instead of
  semicolon-separated strings.
- The default RouteHandle line type is now `LINETYPE_GREAT_CIRCLE` for all
  methods.
- MAPL applications now follow an explicit six-call lifecycle
  (`MAPL_Initialize`, `MAPL_CreateServers`, `MAPL_CapCreate`,
  `MAPL_RunServers`, `MAPL_CapRun`, `MAPL_Finalize`). Server ownership and
  initialization were refactored; local servers are created for model PETs
  even when remote servers are configured. The last server's `num_nodes`
  accepts `'*'`.
- DSO-backed child `setServices` ownership moved into child configurations;
  startup via `ESMF_GridCompCreate`/`ESMF_GridCompSetServices` is supported.
- `UserSetServices` replaces `AbstractUserSetServices`; the `user_setservices`
  interface was removed in favor of `ProcSetServices`/`DSOSetServices`
  constructors. Use `ESMF_InternalStateSet`/`ESMF_InternalStateGet` in place of
  the MAPL user-component internal-state wrappers.
- ACG Writer accepts AddSpec arguments in any order.
- `run_extdata` and `run_history` now default to false in CapGridComp.
- `MAPL_Initialize` can return the parsed app config to Cap create/run, so
  `cap_driver.yaml` is read only once.
- ESMF 9.0.0 is now the minimum supported version; the build uses
  `ESMA_cmake`'s dependency targets and version checks.
- MAPL phases now align more closely with NUOPC phases.
- The Discover NAG CI workflow skips fork PRs unless a maintainer reruns it;
  PR jobs now use read-only tokens without deployment or build-cache credentials.

### Fixed

- Corrected `standard_name` matching in vertical-grid and expression
  transforms: coordinate fields and expression operands no longer inherit
  unrelated names from the field being transformed. Unnamed vector components
  and unnamed Exports no longer cause spurious mismatches or crashes.
- Fixed a Flang 23 crash in HConfig and file-metadata geometry creation on
  hardened macOS systems ([LLVM #223705](https://github.com/llvm/llvm-project/issues/223705)).
- Generic components created with direct SetServices now inherit their parent's
  VM, preventing communicator-context exhaustion.
- Fixed cubed-sphere coordinate endpoints with NAG, and NetCDF quantization
  and Zstandard detection with Spack.
- Fixed ExtDataFileReader's dangling pointer, History's R8 exports and
  cubed-sphere corner longitudes, and missing restart coordinate data.
- Fixed FieldBundleRead when input and output grid classes differ.
- Documentation deployments for v2 and MAPL3 no longer overwrite each other.
- Expression fields with referenced variables can infer their vertical stagger
  and grid without `vertical_dim_spec`; conflicting operand staggers now fail
  explicitly. Constant expressions still require `vertical_dim_spec`.
- LatLon grids with zero-extent decomposition bins no longer crash on PETs
  without a DE.
- Field-wide `standard_name` and per-alias `long_name` now survive connections,
  re-exports, expression fields, bundles, History copies, and state-to-bundle
  conversion. `restart_mode` is also preserved when fields are re-aliased.

<!-- mlc-disable -->
## [v3.0.0-alpha.2] - 2026-06-12
<!-- mlc-enable -->

### Changed

- Renamed MAPL public exports to all have "MAPL_" prefix.

<!-- mlc-disable -->
## [v3.0.0-alpha.1] - 2026-06-12
<!-- mlc-enable -->

### Added

- `FieldBundleFilter` for filtering field bundles by predicate.
- Generic checkpointing support: `MAPL_GridCompSetCheckpoint` added to public
  API; `StatisticsGridComp` and `GridComp` now use the generic checkpoint mechanism.
- `MAPL_GridCompAddChild`: new overloads accepting either a setservices procedure
  or a DSO name + procedure name.
- `MAPL_GriddedComponentDriver` and `MAPL_DriverInitializePhases` added to
  public API.
- `StatisticsGridComp`: extended to support variance of a single field.
- `FieldBundleGetPointerToData`: added REAL64 overloads for 2D/3D index/name variants.
- `MAPL_STATEITEM_VECTOR` item type support in ACG spec files.
- `PFIO` layer now has a public API umbrella.
- Re-export `PackedDateCreate`, `PackedTimeCreate`, `PackedDateTimeCreate`, and
  `StrTemplate` through the top-level `MAPL` umbrella module.
- `to_string` (`integer_to_string`) added to `mapl_StringUtilities`.
- Added ACG option to leave vstagger entry blank for 2D fields

### Changed

- **MAPL v3 directory restructuring complete**: consolidated sources into
  `infrastructure/`, `superstructure/`, `enums/`, `utils/`, `mp_utils/`, and
  `base/`; renamed `gridcomps/` subdirectories to canonical lowercase names;
  removed all `3g` suffixes from module and directory names; unified the
  `mapl3g_` module namespace under `mapl_`.
- **Public API lockdown**: all layer umbrella modules now carry explicit
  `private` + `public ::` declarations. Internal shim files dissolved; symbols
  routed through proper export umbrellas.
- **Namespace standardization**: all internal module names follow the
  `mapl_<Name>_mod` convention. Unprefixed enum constants and types renamed to
  `MAPL_`-prefixed equivalents. Temporary backward-compatible aliases for unprefixed
  names are provided where needed (e.g. `VerticalStaggerLoc` enums) pending
  updates in downstream consumers.
- `MAPL_GridCompAddVarSpec` replaced by `MAPL_GridCompAddSpec` (avoids exposing
  `VariableSpec` through `use MAPL`); old interface removed.
- `Cap.F90` and `GEOS.F90` moved into `mapl/`; `CapGridComp` now invoked via DSO.
- CI updated to Baselibs 8.32.0 and circleci-tools orb v5; `components.yaml`
  updated to ESMA_env v5.22.0 / GEOSpyD 26.3.2.

### Fixed

- Various compiler fixes: NVHPC build failure in `OpenMP_Support.F90`; `ifx`
  linker issue with error-handling thunks; NAG dangling pointer in checkpoint
  directory helper; IEEE trap suppression for sNaN on `-Ktrap=fp` builds.
- `VariableSpec`/`VectorClassAspect`: fixed vector component naming lifecycle
  (names now resolved at create-time rather than deferred to add-to-state).
- ACG lookup mappings made bidirectional so aliases and actual values are
  interchangeable in spec files.

### Removed

- Legacy error handling interfaces `MAPL_RTRN`, `MAPL_Vrfy`, `MAPL_ASRT`, and
  `mapl_ExceptionHandling_mod`.
- Dead code: `utils/TimeUtilities.F90`, `ESMF_Subset.F90`, and other unused modules.

<!-- mlc-disable -->
## [v3.0.0-alpha.0] - 2026-05-15
<!-- mlc-enable -->

### Added

- Add [`docs/mapl3/diffs-from-mapl2.md`](docs/mapl3/diffs-from-mapl2.md) — a comprehensive
  overview of the architectural and user-facing differences between MAPL v3 and MAPL v2.
  This document covers component structure, connections, field specifications, resource
  files, Cap/time-loop changes, History3G, ExtData, the new Statistics component,
  clocks, and build system changes.  It is intended as the primary migration reference
  for developers and users moving from MAPL2 to MAPL3.
- Add [`docs/mapl3/api-changes.md`](docs/mapl3/api-changes.md) — a procedure-level
  reference of core framework API changes: stubbed-out V2 procedures, new MAPL3
  framework entry points (`MAPL_initialize`, `MAPL_finalize`, `MaplFramework`),
  and replacements for lifecycle, child management, field specs, connectivity,
  resource access, and timer APIs.

## Previous Versions

- **Note to Developers**: For MAPL v2 changes, please refer to the CHANGELOG.md for specific tags or for the [CHANGELOG.md in the `release/v2` branch}(https://github.com/GEOS-ESM/MAPL/blob/release/v2/CHANGELOG.md). From now on, all MAPL v3 changes will be documented in this CHANGELOG.md file. The `release/v2` branch will continue to maintain its own CHANGELOG.md for v2-specific changes until the end of support for MAPL v2.
