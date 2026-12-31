# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

<!-- mlc-disable -->
## [Unreleased]
<!-- mlc-enable -->

### Changed

- MAPL3G graph mode (graph fills the user states): a connection no longer
  allocates. The connected export and each extension-chain link or
  expression result are marked `ACTIVE` at connect, and the owner's
  `graphbuilder_allocate_activated` allocates them at realize-accepted (#5682) (#5713).
- Cancel in-progress PR CI workflow runs when a pull request is closed or merged (#5694).
- MAPL3G graph mode: default activation (`INTERNAL`, `activate_all_exports`, `activate_all_imports`) is now recorded as `ACTIVE` at advertise, and a single `graphbuilder_allocate_activated` pass (renamed from `graphbuilder_allocate_default_activated`) allocates every `ACTIVE` item at realize-accepted; `populate_state` no longer allocates `INTERNAL` items (#5682).
- Renamed graphbuilder_allocate_internals to graphbuilder_allocate_default_activated to reflect that not only `INTERNAL` items are allocated, but now also `EXPORT` items and unconnected non-callback `IMPORT` items as necessary (#5678).

### Added

- `GeomManager%add_external_geom` registers a caller-built grid geom (#4698) (#5693).
- MAPL3G graph mode: `misc: activate_all_imports` now allocates unconnected
  non-callback imports at realize-accepted time, matching legacy mode (#5671).
- MAPL3G graph mode: a callback argument whose member is in different units than
  the contract states is now converted, through a private forward chain after
  the Handler's procedure and a put network before it. A member on another grid,
  units that cannot convert, a converted argument in a contract with call
  scalars, and a converted argument put before any get are named errors (#5669).
- MAPL3G graph mode: a plain `STATE` or `FIELDBUNDLE` item (no members, no
  callback interface) is carried as an empty `ESMF_State` or `ESMF_FieldBundle`
  that the component fills, and is aliased along connections and re-exports as
  in legacy. Mismatched item classes are still refused (#5662).
- MAPL3G graph mode is now chosen per hierarchy: `mapl: graph_mode:` sets the
  default, a root component's own `graph_mode` hconfig key overrides it, and a
  child that asks for a different mode than its hierarchy is an error. The
  process-global test setters `set_graph_mode`, `set_graph_owns_user_states` and
  `set_materialize_extensions` and their bare getters are removed; tests use the
  per-hierarchy setters of `mapl_HierarchyRegistry_mod` (#5659).
- Added `get_fortran_comm` (`MAPLPy_Get_Comm`) to `MAPL_PythonBridge` to retrieve the ESMF VM MPI communicator (#5642, ported from #5447).
- Added CF `time_bnds` (and fixed `hour`/`minute` swap and integer day division) in `apps/forcing_converter/` (#5642, ported from #5643).
- MAPL3G graph mode: a typekind can be marked deferred
  (`deferred=MAPL_DeferredCharacteristics([MAPL_DEFERRED_TYPEKIND])` on
  `MAPL_GridCompAddSpec`) on a plain export or an internal, so the graph takes
  the typekind the component records on the item. The statistics components use
  it, which fixes the typekind mismatch of `TimeAverage` and the other time
  statistics. `MAPL_FieldGet` of a typekind nobody recorded now returns the
  mirror sentinel instead of failing (#5649).
- MAPL3G graph mode: ExtData declares its exports with the vertical grid,
  vertical stagger and vertical alignment deferred, so a 3-D or staggered
  variable can connect to an import that declares a vertical dimension (#5648).
- MAPL3G graph mode: `misc: activate_all_exports` now allocates the component's
  exports at realize-accepted time, as legacy does. Component test `case18` (a
  vector ExtData export the graph cannot yet connect) moves to the graph-mode
  known failures (#5647).
- MAPL3G graph mode: a connection now marks the items it matches `ACTIVE` (both
  ends, connect-all included), as legacy `Connection%activate` does, so a
  provider that serves only active exports, such as ExtData, sees them (#5647).
- MAPL3 graph layer: temporary, limited support for SERVICE items (`class:
  service`), so a GEOS component with a service finds its bundle in graph mode.
  Each subscriber's INTERNAL fields named in `items:` are shared in place in its
  bundle and the provider's. A member on another grid or vertical grid, a member
  with ungridded dimensions, a duplicate member name, or a component subscribing
  to itself is an error at connect; units and typekind are not compared. SERVICE
  is being retired in favor of callbacks, and this support goes with it (#5645).
- Added the `mapl:` configuration key `callback_interfaces`, which names the
  callback registration file. A configured file that is missing is an error at
  start-up; without the key MAPL reads `./callback_interfaces.yaml` and
  tolerates it missing. MAPL installs `geos_callback_interfaces.yaml` from
  GEOS_FieldDictionary to `etc/` when that checkout has it (#5627).
- Added graph-mode variants (`_graph` and `_both`) of the MAPL3G component
  tests, which insert `graph_mode:` under `mapl:` in each case's configuration.
  Variants listed in
  `tests/MAPL3G_Component_Testing_Framework/test_cases/graph_mode_known_failures.txt`
  are labelled `PENDING`; the others are `ESSENTIAL` (#5646).
- MAPL3 graph layer (off by default; selected with `mapl: graph_mode`): explicit
  deferred markers (`ungridded_dims`, `vertical_dim_spec`, `vertical_grid`,
  `vertical_alignment` set to `deferred`) let an item take its value from the
  provider it connects to, including on internal items, and a concrete conflict
  is an error. Bracket inputs of a `Derived` expression are time-interpolated
  before evaluation, and a provider's horizontal regrid method and geometry are
  read back from its export. Hierarchy-wide graph operations moved from
  `ComponentGraph` to `HierarchyGraph`. Legacy (registry) mode is unchanged
  (#5594).
- Added `docs/graph/INVARIANTS.md`: the rules of the MAPL3 graph architecture
  that a design or PR must not break, each with its reason (#5610).
- Added callback contracts and a callback registry to the MAPL3 graph layer: a
  registration file of named callback interfaces (`callback_interfaces.yaml`), a
  frozen interface registry, conformance checks of realized States, and
  Invoker-side method execution with regrid-aware argument wiring. Callbacks run
  only in graph mode, selected with the `mapl: graph_mode` key; without a
  registration file nothing changes. See `docs/graph/callbacks.md` and
  `docs/user_guide/docs/callback_registration_file.md` (#5587).
- Added `MAPL_PythonCall` (`python/PythonCall/`, built only with the CMake
  option `MAPL_ENABLE_PYTHON`, default OFF), which calls a plain Python function
  with Fortran arrays shared as numpy views, scalars and strings by keyword,
  optional `comm=`, `result=` and `device='gpu'` (arrays copied with cupy), and
  Python exceptions returned as `rc`. Optional argument declarations
  (`MAPL_PythonCall.mapl_function`) are checked before the call and by
  `MAPL_PythonCheck`; arguments are added to a `MAPL_PythonArgs` with
  `MAPL_PythonAddArg` and removed with `MAPL_PythonClearArgs`. See
  `docs/python-call/design.md` (#5588).
- Added `app_provenance` to component yaml files, first set in the cap gridcomp
  yaml (`file:` naming a flat key/value yaml and/or inline `attributes:`). Every
  component inherits the flattened map, a child's own `app_provenance` adds or
  overrides keys for it and its descendants, and Checkpoint and History NetCDF
  files write the map as global attributes. Keys must be CF-style names; values
  must be non-null scalars of at most 256 characters, or non-empty lists of at
  most 256 integers or reals. Integers are written as int32 within its range and
  int64 outside it, and a list with any real is written as real64 (#5585).
- Added the `callback-contracts-and-registry` OpenSpec change proposal (planning
  artifacts only, no code) for callback interfaces, the interface registry and
  Invoker-side method execution. See
  `docs/graph/plans/callback-contracts-and-registry.md` and
  `openspec/changes/callback-contracts-and-registry/` (#5587).
- Added agent-oriented architecture documentation for MAPL3 (`AGENTS.md`, `docs/ARCHITECTURE.md`, `docs/decisions.md`, `docs/generic/`, one `ARCHITECTURE.md` per layer and for cap, History, ExtData and geometry) (#5493)
- Add hack so that edge level geos-chem inputs can be read and correctly identified as edge instead of centers (#5478)
- Added CI verification step to `.github/actions/ci-build-and-test-mapl/action.yml`
  that checks for and fails if any static libraries (`*.a`) are installed in
  standalone MAPL builds (#5429).
- Added ability to output on a set of fixed pressure or height levels in History3G (#5424)
- Added per-field restart bootstrapping (GEOS-ESM/MAPL#5459). With `mapl: misc:
  restart: bootstrap: true`, a field missing from an existing restart file keeps
  its initial value and is marked as bootstrapped; with `bootstrap: false`, a
  missing field is an error naming the field and the file. When the restart file
  itself is missing, every non-SKIP field is marked as bootstrapped. Components
  query the mark with `MAPL_FieldGet(field, bootstrapped=...)` (#5470).
- ExtData now supports the `update_frequency`, `update_reference_time` and
  `update_offset` sampling keys, with the same behavior as MAPL2. Added
  component test case29 (#5473).
- ExtData now detects ungridded dimensions in the files it reads, using the new
  `ungridded_dims_from_metadata` (`infrastructure/geom_io/SharedIO.F90`,
  exported as `mapl_ungridded_dims_from_metadata`), the read-side inverse of
  `add_ungridded_dimensions`. `VerticalCoordinate` now records the file's
  vertical dimension name in `file_lev_name` (#5479).
- Added an explicit dependency graph for the generic layer
  (`superstructure/generic/graph/`, built by `GraphBuilder`). Each state item is
  a node with a `NodeId` and a descriptor of characteristics, and extension
  nodes holding a `Transform` are inserted where a connected export and import
  differ: units and typekind conversion, horizontal regrid, vertical regrid
  between fixed-level grids and orientation flip, and bracket time
  interpolation. `graph_diagnostic.x` exports the graph as DOT/JSON. A graph
  mode (`mapl_GraphMode_mod`: `registry`, `graph`, `both`) decides who populates
  the ESMF states, and by default the legacy path still does. The graph logs
  `GraphBuilder:` warnings and fails initialization when an EXPRESSION item
  cannot be resolved or is unsupported. See `docs/graph/GLOSSARY.md` and
  `superstructure/generic/AGENTS.md` (#5502).
- Added a configurable callback mock State (GEOS-ESM/MAPL#5534):
  `mapl_ConfigurableCallback_mod` and `mapl_ConfigurableCallbackSpec_mod`
  (`superstructure/state/`) build a YAML-configured `ESMF_State` for testing
  client code that calls `ESMF_MethodExecute`. The mock records each call's
  attributes, field values and order, can fail on demand with a configured
  `userRc`, and can supply attributes and field values for the client to read
  back. See `docs/mapl3/configurable-callback.md` (#5544).
- The members of a service bundle (a `MAPL_STATEITEM_SERVICE` import or export)
  now carry the short name of the subscriber's item, as a `NamedAlias` of the
  subscribed field, so a service provider can tell them apart without the
  `standard_name`. `FieldClassAspect%add_to_bundle` has a new optional `name`
  argument (#5555).
- Added mapl config option `suppress_field_name_warnings` to suppress warnings when standard and short-names are not in field dictionary (#5475)

### Changed

- The default pflogger configuration is now the readable `default_logging.yaml`,
  compiled into MAPL and installed to `etc/` as a template for a
  `pflogger_cfg_file`; the logging behavior is unchanged, and the minimum
  pFlogger is now 1.18.1 (#5686).
- Field-dictionary and standard-name warnings now go to the logger
  `MAPL.field_dictionary`, which the default pflogger configuration filters to
  rank 0, so a mismatch is printed once instead of once per PE. A user
  `pflogger_cfg_file` replaces this default (#5680).
- MAPL3G: the explicit deferred markers on `MAPL_GridCompAddSpec` are now one
  optional `deferred=` argument holding a `MAPL_DeferredCharacteristics` set
  (kinds `MAPL_DEFERRED_UNGRIDDED_DIMS`, `_TYPEKIND`, `_VERTICAL_GRID`,
  `_VERTICAL_STAGGER`, `_VERTICAL_ALIGNMENT`). The five `*_deferred` logical
  arguments and the matching `VariableSpec` fields are removed; the YAML keys
  are unchanged (#5664).
- MAPL3G graph mode: MAPL attaches `MAPL_NOT_IMPLEMENTED_METHOD` to every method
  a callback interface declares before any Handler code runs, so calling a
  method the Handler did not attach now fails with an error naming the callback
  State and the method, instead of logging a warning. A Handler with no work to
  do in a method attaches the new `MAPL_NOOP_METHOD`. Both are available through
  `use MAPL`, and `StateAddMethod` now replaces a method already attached under
  the same label (#5663).
- Modified  GEMV_r4 in FieldBLAS.F90 to do the matmul multiplication in R8. This achieves zero-diff with MAPL2 (#5661)
- Enable GNU Fortran malloc profiling on Linux, using `mallinfo2` when available (#5637).
- ExtData time interpolation now matches MAPL2 ExtData2G arithmetic, `(L +
  alpha*(R-L))*scale + offset`, to remove round-off differences. `PrimaryExport`
  sets the bracket `interpolation_weights` to `[offset, scale, alpha]`;
  `TimeInterpolateTransform` and the graph `BracketTimeInterpolationTransform`
  consume that layout, treat alpha 0 or 1 as a copy of one bracket, and R8 now
  writes `MAPL_UNDEFINED_REAL64`. Out-of-tree producers of bracket weights must
  adopt the new layout (#5611).
- Skip FORD pull request builds for Markdown changes unrelated to FORD (#5632).
- Build CI reports a build gate even when builds are skipped for Markdown-only,
  OpenSpec-only, or OpenCode-only changes (#5602).
- CircleCI skips expensive build and run jobs for Markdown-only pull requests,
  while reporting a required workflow gate (#5602).
- `AbstractMeter` (`mp_utils/profiler/AbstractMeter.F90`) now declares
  `get_min_cycle`, `get_max_cycle`, `get_mean_cycle`, `get_num_cycles`,
  `get_standard_deviation` and `get_relative_deviation` as deferred bindings.
  **Possibly breaking** for any out-of-tree type that extends `AbstractMeter`
  directly rather than `AdvancedMeter` or `DistributedMeter`: it must now
  implement these six methods. No behavior change for in-tree callers (#5560).
- Geometry and vertical-grid construction moved from the factories to the specs:
  `GeomSpec` now provides `make_geom`, `make_file_metadata`, `make_gridded_dims`
  and `make_variable_attributes`, and `VerticalGridSpec` provides `make_grid`.
  `GeomFactory` and `VerticalGridFactory` only build specs, so building a geom
  or vertical grid no longer requires its factory to be registered (#5564).

- Update CI to use Baselibs 8.34.0 by default (#5537)

- pFUnit tests now need pFUnit 4.22.0 or newer (GEOS-ESM/MAPL#5535). A failure
  passed up the call stack by `_VERIFY`/`_RC` or a failing `_RETURN` is reported
  as one exception with a traceback, so a test asserts only the original error.
  Non-test behaviour is unchanged (#5537).

- The members of a field bundle in a checkpointed state (`MAPL_StateGet` into a
  bundle, used by the netCDF and in-memory checkpoints) are named
  `<bundle>_<member name>` instead of `<bundle>_<index>`, so a checkpoint no
  longer depends on the order in which the members were added. A member with no
  name of its own keeps `<bundle>_<index>`, and a member whose name is already
  used in the bundle gets `<bundle>_<name>_<index>`. **BREAKING for regression
  data**: the variables of service bundles (`TRADV`, `MTR`, ...), `TRI`-like
  bundles and named aerosol bundles (`DU_AERO_DP`, ...) have new names in
  checkpoint files, so baselines that contain them must be regenerated; their
  values do not change (#5556).
- Items marked `restart_skip` are no longer written to netCDF checkpoints
  (`RestartHandler%write`), and a checkpoint file whose items are all
  `restart_skip` is no longer written; the in-memory checkpoint is unchanged.
  The checkpoint regression baselines were regenerated (#5549).
- Internal refactor of connection resolution in the graph layer
  (`GraphBuilder_ConnectionResolution_smod.F90`, GEOS-ESM/MAPL#5505): duplicated
  dispatch loops, reporting calls and source-satisfies-import checks were folded
  into shared helpers, and the file was split by concern into
  `GraphBuilder_ConnectionMatching_smod.F90`,
  `GraphBuilder_ConnectionDestinations_smod.F90`,
  `GraphBuilder_ImportExportPropagation_smod.F90`,
  `GraphBuilder_PayloadMaterialization_smod.F90` and
  `GraphBuilder_ExpressionResolution_smod.F90`. No behavior change (#5505).
- `FixedLevelsVerticalGrid` now derives the vertical direction from the
  physical dimension: for `height` and `altitude`, increasing levels mean `UP`
  (before: `DOWN` for any increasing levels); `pressure`, `depth`, `layer` and
  other names keep increasing = `DOWN`. For such a height grid an explicit
  `vertical_alignment: upward` now means stored in grid order; see
  `docs/mapl3/vertical-alignment.md` (#5502).
- A geometry (`geom`) or vertical grid (`vertical_grid`) that a variable
  declares in its spec is no longer overwritten by the component-wide
  `MAPL_GridCompSetGeom` or `MAPL_GridCompSetVerticalGrid`; only items without
  their own take the component's value. The explicit per-item
  `MAPL_GridCompSetGeometry` still replaces the item's value. Connection
  matching of two items whose horizontal dims spec is `HORIZONTAL_DIMS_NONE` on
  both sides no longer compares their geoms, and `HORIZONTAL_DIMS_MIRROR` is
  treated as equal to any other dims spec (#5502).
- `make_VariableSpec` (and so `MAPL_GridCompAddSpec`) now fails at spec creation
  for an expression that is not an export, a wildcard that is not an import, a
  bracket or vector bracket on an import, and an explicit mirror value on
  anything but an import or an expression export. Component names must now be
  unique across the whole hierarchy, not only among siblings;
  `MAPL_GridCompAddChild` fails on a repeated name (#5502).
- Connection matching (`MatchConnection`, for example the cap's Root-to-History
  `connect_all`) is now case-sensitive, like explicit connections: a History
  entry must use the export's exact case (`MOIST/CAPE`, not `moist/cape`).
  **BREAKING** for configurations that relied on case-insensitive matching
  (#5501).
- Conserve, bilinear, patch, and conserve_2nd regridding now create their masks with `handleAllElements = .false.` to match MAPL2 (#5450)
- Renamed the load-balance public API and exported the direction constants
  through the `mp_utils` umbrella:
  `MAPL_BalanceCreate`/`MAPL_BalanceGet`/`MAPL_BalanceWork`/`MAPL_BalanceDestroy`
  are now
  `MAPL_LoadBalancerCreate`/`MAPL_LoadBalancerGet`/`MAPL_LoadBalancerRun`/`MAPL_LoadBalancerDestroy`,
  and `MAPL_Distribute`/`MAPL_Retrieve` are now
  `MAPL_LOADBALANCER_DISTRIBUTE`/`MAPL_LOADBALANCER_RETRIEVE`. The old names are
  gone, and module `mapl_LoadBalance_mod` (`mp_utils/MAPL_LoadBalance.F90`) is
  now `mapl_LoadBalancer_mod` (`mp_utils/MAPL_LoadBalancer.F90`) (#5433).
- Enforced minimum supported gfortran versions (14.4, 15.2, 16.1) in
  `CMakeLists.txt`: older releases fail at configure with `FATAL_ERROR`. With
  this floor, the `__GFORTRAN__` workarounds for assignment to derived-type
  actual results were removed from `GenericGridComp.F90`,
  `StateRegistry_Extensions_smod.F90`, `GenericCoupler.F90` and
  `add_child_by_spec.F90`, and the DTIO `write(formatted)` code in
  `MultiState.F90` and the `Test_WriteYaml.pf` tests were re-enabled (#5259).
- `MAPL_FieldBundleFilter` now takes a predicate object, an extension of the new
  abstract type `MAPL_FieldPredicate` with a `remove(this, field, rc)` method,
  instead of a predicate procedure (**BREAKING**: callers that pass a procedure
  must wrap it in a `MAPL_FieldPredicate` extension). An internal-procedure
  predicate that uses its host's variables crashes under ifx (#5470).
- Updated `components.yaml` to ESMA_env v5.28.0 (GEOSpyD 26.7.2 with Python
  3.14, and Baselibs 8.34.0 with GFE v1.31.0, fArgParse v1.12.0, pFUnit v4.22.0,
  yaFyaml v1.7.3 and pFlogger v1.19.1) and ESMA_cmake v4.54.0 (reentrant
  ESMA_cmake, quad-precision detection fix, Flang and NVIDIA compiler fixes, the
  `USE_EXTERNAL_MAPL` option to use a MAPL installation in GEOSgcm, NVHPC ng
  fixes, and OS detection) (#5421, #5537).

### Fixed

- `MAPL_get_abort_handler` is now a subroutine returning the handler through its argument, to work around a NAG 7.2 internal compiler error and module-file corruption with a procedure-pointer function result (#5692).
- Benchmark, profiler-example, `raster_to_mesh` and `noleap_calendar` drivers
  now call `MAPL_initialize_error_handling()` after initializing MPI or ESMF,
  so a failed `_VERIFY` aborts all ranks through `MPI_Abort` instead of
  leaving them hung (#5681).
- `MAPL_EQsatSET` and `NullStatistic%get_alarm` now call `MAPL_abort` instead of a bare `error stop` (the `MAPL_MODE` option is removed from `SatVapor`), and `Orbits_Track` returns a non-zero `rc` for a non-positive time step instead of hanging or stopping. `MAPL_get_abort_handler` is new (#5677).
- Test harness: `ESMF_TestCase` now frees the sub-communicator that pFUnit 4.22
  `makeSubcontext` creates for each `ESMF_TestMethod` case, which was leaked
  once per case (#5675).
- MAPL3G graph mode: unit conversion leaves undefined cells undefined, and
  incompatible units (for example `m` and `s`) are reported as a connection
  conflict during connection resolution instead of failing at run time (#5667).
- Ported fixes from `release/v2` (#5642):
  - ExtData (`AbstractDataSetFileSelector`): snap `find_any_file` onto `ref_time + n*file_frequency` and skip the trial loop for single-file datasets (from #5480).
  - ExtData (`ExtDataSample`): default-initialize `exact` to `.false.` and `time_interpolation` to `.true.` (from #5575).
  - Profiler (`AdvancedMeter`): add the NAG per-DSO OpenMP initialization workaround in `new_AdvancedMeter` (from #5390).
  - NCIO: skip incomplete placeholder fields in checkpoint read/write, strip `::` prefixes when writing bundle variables, and record the `from_bundle` attribute via `ESMF_Info` (from #5477, #5495).
  - LocStream (`MAPL_LocStreamMod`): guard `Local_GeoLocation` association in `LocStreamGet` under `__GFORTRAN__` for `tilelons` and `tilelats` (from #4901).
- Fixed three small cleanups from the MAPL3 graph work: `Test_TimeVariance.pf`
  is now built and run by `MAPL.statistics.tests`, `Test_AspectMap.pf`
  `test_copy` no longer calls `ftn_end` on a non-target map, and source comments
  name `HierarchyGraph_DemandDrivenUpdate` instead of
  `ComponentGraph_DemandDrivenUpdate` (#5626).
- `MakeDirectory`, `RemoveDirectory` and `RemoveFile` in `utils/OS.F90` no
  longer build unquoted `mkdir`/`rmdir`/`rm` shell commands
  (GEOS-ESM/MAPL#5464). They call C `mkdir`, `rmdir` and `unlink` through
  `bind(C)`, so paths with spaces or shell metacharacters work, and `force`
  keeps its meaning. `CapDriver.F90` calls `mapl_MakeDirectory` on the root
  process instead of its own `make_directory` helper, and `test_OS.pf` now
  covers the whole OS API (#5471).

- Fixed `FileLock.acquire` (GEOS-ESM/MAPL#5461), which checked `OSError.errno`
  on the class instead of the caught exception, so a held lock raised
  immediately instead of waiting. Also fixed the `IOerror` typo in
  `python/MAPL/exp.py`, the silent exit on tile input in
  `apps/split_restart.py`, the deprecated `MPI_Type_extent` in `MpiMutex`, and a
  dead assignment in `MpiMutex.release` (GEOS-ESM/MAPL#5465) (#5466).
- Initialized `ExtDataSample%exact` to `.false.` and `time_interpolation` to
  `.true.` in `ExtDataSample.F90`, fixing non-deterministic `MAPL_UNDEF` fill
  values when an ExtData YAML export omits `sample:`. Also fixed on `release/v2`
  in #5575 (#5576).
- Distinguished provider-delegated graph characteristics (`DELEGATED`) from
  deferred characteristics eligible for component defaults (`DEFERRED`), so
  component defaults no longer fill explicit deferred markers for ungridded
  dimensions, vertical stagger, vertical grid and vertical orientation (#5640).
- Fixed `CubedSphereGeomSpec` equality, which compared the Schmidt factors with
  `/=` joined by `.and.`, so different stretched grids could compare equal and
  identical ones unequal. Fixed `get_mapl_geom_from_spec`, which used a vector
  position as the key into the id-keyed `mapl_geoms` map; two lookups for the
  same spec now return the same `MaplGeom` (#5565).
- `FieldBundleGet` (`FieldBundleGet.F90`) now returns the `GeomManager` geom for
  the bundle's grid (new `get_unowned_geom` in
  `infrastructure/geom/UnownedGeom.F90`, with `GeomManager%has_mapl_geom`)
  instead of creating a new `ESMF_Geom` on each call. The new geom never
  compared equal to the cached one, so bundle-to-field couplers such as ExtData
  imports reallocated their output field every step, changing the import's data
  address and leaking a geom per step (#5553).
- The graph freeze check (`GraphBuilder_Freeze_smod.F90`) no longer reports a
  DEFERRED characteristic on an export that no connection pairs with an import,
  such as an ExtData export no component imports; each one printed a "still
  DEFERRED at freeze" FAIL traceback. A new `StateItemNode%has_subscribers()`
  flag records the pairing (#5581).
- netCDF checkpoints written by `RestartHandler%write` now have a written `time`
  variable (value 0); before, it was defined but never written and held the
  netCDF fill value (`9.96921e+36`). The checkpoint regression baselines were
  regenerated (#5549).
- `VirtualConnectionPt%matches` (`VirtualConnectionPt.F90`) now frees the regex
  it compiles. Without `regfree`, every wildcard match (for example the cap's
  Root-to-History `MatchConnection` from `connect_all`) leaked the compiled
  pattern, about 6 GB per PET in a GEOS Moist standalone regression with 281
  History fields. Patterns without regex metacharacters are now compared as
  strings, which took about 1.5-2 s off each GEOS Moist standalone regression
  test (#5497, #5501).
- `get_or_create_outer_meta` (`GenericGridComp.F90`) no longer leaves a spurious
  `esmf_usercompgetinternalstate Failure` error in every `PET*.ESMF_LogFile`; it
  now checks the label list before probing for the outer meta with
  `ESMF_InternalStateGet` (#5476).

- History collection imports now mirror the ungridded dimensions of the exports
  they are connected to, so fields with ungridded dimensions can be written by
  History (#5479).
- Field broadcast (`FieldsAreBroadcastConformable`/`FieldCopy`) now supports
  any number of extra trailing dimensions rather than exactly one (#5479).
- Fixed logging of resource values that contain `%` (e.g. file-name templates
  such as `%y4%m2%d2`): the HConfig value loggers passed the message to
  pFlogger as its format string, which then failed with "not enough position
  arguments". Each `%` in the logged value is now escaped as `%%` (#5456).

- The MAPL3G Component Testing Framework tests that use `dryrun.rc` (which run
  `extdata_dryrun_check.py`) now use `Python3_EXECUTABLE` instead of a bare
  `python3`, and are skipped with a CMake warning when the Python `netCDF4`
  package is not available (#5455).
- Fixed locality of symbols for Python -> Fortran call in MAPLPy (#5365)
- Fixed a bug with ACG caused by validation of vertical stagger (#5446)
- Fixed a bug that prevented regridding methods that require dynamic masking
  from applying the dynamic mask in ExtData. `EsmfRegridderParam%make_info`
  serialized only the routehandle param, so the dynamic mask (type,
  `handleAllElements`, kind, src/dst values) is now round-tripped.
  `RoutehandleParam` serialization also supports `CONSERVE_2ND`, `PATCH` and
  `NEAREST_STOD`, which previously failed. `CONSERVE_2ND` now maps to
  `ESMF_REGRIDMETHOD_CONSERVE_2ND` instead of plain
  `ESMF_REGRIDMETHOD_CONSERVE`, so ExtData outputs for masked regrids and
  `CONSERVE_2ND` may change (#5440).

- Fixed a NAG compile-time error in `EsmfRegridder.F90`, "Redeclaration of
  symbol EQUAL_TO from USEd module MAPL_DYNAMICMASK_MOD", by importing only
  `DynamicMask` and `operator(/=)` from `mapl_DynamicMask_mod` (#5502).
- Fixed a crash in `RestartHandler` when a state's restart-eligible bundle ends
  up empty after filtering, for example a component whose exports are all
  unallocated because nothing is connected downstream and `activate_all_exports`
  is off. `write_bundle_` and `read_bundle_` now return early when the bundle
  holds no fields (#5428).
- Fixed an ifort internal compiler error in `GraphBuilder.F90` by replacing
  self-referencing array-constructor growth (`x = [x, y]`) of the
  `QualifiedExportEntry` array with an explicit allocate/copy/`move_alloc`
  (#5502).
- Fixed `LatLonDecomposition`'s topology constructor to pack out zero-extent
  bins returned by `mapl_GetPartition()` when a LatLon grid is too coarse for
  the requested `nx`/`ny` topology (ESMF's `min_extent=2`), and
  `LatLonGeomFactory`'s `fill_coordinates` to skip PETs that own no DE, using
  `grid_has_de`/`grid_get_interior`. Added `Test_LatLonZeroDE.pf` (#5418).
- Fixed several crashes on ranks with no local decomposition element (DE) for a
  field's grid. `pFIOServerBounds` gained a `has_de` argument so such a rank
  still reports the shared `global_start`/`global_count`; `ExtDataFileReader`
  and `GridPFIO` now make their collective pfio requests on every rank, since
  skipping them desyncs `ClientThread`'s `request_id` counter; and
  `FieldGetCptr`/`assign_fptr` return a zero-size result for a no-DE field,
  which fixes `FieldCopy`, `FieldBLAS`, `FieldUtilities` and
  `FieldCondensedArray` (#5418).
- Added regression tests for the no-local-DE fixes:
  `Test_FieldPointerUtilities.pf`, `Test_pFIOServerBounds.pf`, and no-DE
  variants in `Test_FieldBLAS.pf`, `Test_FieldArithmetic.pf` and
  `Test_FieldCondensedArray_private.pf` (#5418).

- Ensured all libraries created by MAPL are built as shared libraries by adding
  `TYPE SHARED` to `MAPL.raster_to_mesh` and `SHARED` to `MAPL.Apps.tests.acg3`,
  and replaced the stale `MAPL.shared` dependency with `MAPL.utils` and
  `MAPL.enums` (#5429).
- Fix bugs in ACG that generated AddSpec calls without arguments (#5591).

- Updated the bracket `interpolation_weights` in the `ProtoExtDataBracketGridComp` test gridcomp and in `test_bracket_expression_interpolates_before_evaluating` to the `[offset, scale, alpha]` layout introduced by the ExtData time interpolation change, which left `MAPL.generic.components` and `MAPL.generic.scenarios.shard0` to `shard5` failing (#5641).

### Removed

- Removed the stale top-level `udunits2f/` copy; the build uses
  `utils/udunits2f/` (GEOS-ESM/MAPL#5465) (#5466).
- Removed `GeomFactory%supports_spec`, the factory-side `make_geom`/
  `make_file_metadata`/`make_gridded_dims`/`make_variable_attributes`,
  `MaplGeom%get_factory()`, and `VerticalGridManager%find_factory_for_spec`
  (superseded by the spec methods above) (#5564).

- Removed obsolete `BUILD_SHARED_MAPL` CMake option and unused
  `MAPL_LIBRARY_TYPE` variable from root `CMakeLists.txt` and `INSTALL.md`, as
  MAPL3 exclusively builds shared libraries (#5429).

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
