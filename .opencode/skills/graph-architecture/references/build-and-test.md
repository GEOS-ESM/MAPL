# Build and test (graph)

Part of skill `graph-architecture` (`.opencode/skills/graph-architecture/SKILL.md`).
Old `docs/graph/ARCHITECTURE.md` sections: 1.1 (test-file list), 4. Headings keep the old section numbers.

## Graph core test files

Tests are in `graph/tests/` (for example `Test_ForwardNetwork.pf` for the
hierarchy's forward network, `Test_VerticalColumnRegridTransform.pf`
for both vertical Transforms (Field and bundle: one weight build per bundle,
member recreation on a level-count or alignment change, the bundle flip),
`Test_StateItemCharacteristicSubclasses.pf` for
each characteristic's `needs_extension_for`, `build_transform` and
`build_transform_for_item`, `Test_ExtensionResolution.pf` for chain
building (including the vertical-grid step that also covers orientation, the
VECTOR vertical and orientation chains, and that a BRACKET's vertical link is
a Field link),
`Test_HorizontalBundleRegridTransform.pf` for
the bundle-only regrid, `Test_BundleMemberSupport.pf` for the geom created
output members sit on, and `Test_UnitsConverterTransform.pf` and
`Test_TypeKindConverterTransform.pf`, which cover Fields and bundles,
`Test_StateItemNodeWalk.pf` for `for_each_state_item_node` (skipped ids, visit
order, early return on a failing `op`, empty and finalized graphs),
`Test_GraphExport.pf` for both exporters, `Test_PutNetwork.pf` for named-network
pulls and the one-producer rule per network, and
`Test_StateItemCharacteristic.pf` for the status predicates and `filled_in`).
`Test_ExtensionResolution.pf` also covers the target and `put_leg` chains, and
`Test_UnitsConverterTransform.pf` the undefined-cell and incompatible-units cases.

## 4. Build and test

Each shell call is a fresh shell. Use the wrappers (`with-nag` loads
`nag-stack`, `with-gfortran` loads `gfortran-stack`; the module default
is the version MAPL needs, never load another). Send logs to files; show only the tail.

(Build and ctest command lines: repo `AGENTS.md`, "Builds, tests, and delegation".)

`ctest -L ESSENTIAL` passes 72/72 on both NAG and gfortran (Debug). NAG
Debug (`-C=dangling`) is a gate: a gFTL set or map iterated through a
non-`TARGET` local or dummy aborts there, so add `TARGET`. A full unlabeled `ctest` additionally runs
four `apps/tests/Regrid_Util/` regression tests (`ll-ll`, `cs-cs`,
`cs-ll`, `ll-cs`) that need `LOCAL_REGRESSION_DATA_DIR`; they fail
without it and are outside `ESSENTIAL`.

This checkout uses `superstructure/generic/` and `MAPL.generic.*` target
names, not the `generic3g`/`MAPL.generic3g.*` names in the generic
`mapl-build`/`mapl-testing` skills. Graph-relevant ctest targets:

| Target | Covers |
|---|---|
| `MAPL.generic.graph` | `graph/tests/` (core, characteristics, transforms, callbacks, forward network). The executable initializes through `GraphCoreTestInit.F90`: ESMF, udunits and `pfl_initialize()`, because code under test may log warnings (the vertical regrid does) and pflogger aborts if never set up |
| `MAPL.field_bundle.tests` | `infrastructure/field_bundle/tests/`, including `Test_FieldBundleSet.pf` (`vert_alignment` round trip on a memberless bundle; `with_grid` default). `MAPL_FieldBundleSet` stores `vert_alignment` on the bundle itself, so a bundle with no members records its alignment |
| `MAPL.generic.components` | `Test_GraphBuilder*.pf` except the callback ones, propagation, mode tests (`Test_GraphMode.pf`, `Test_GraphModeConfig.pf`, `Test_PerHierarchyGraphMode.pf`; the per-hierarchy lifecycle test is in `MAPL.generic.scenarios`), `Test_GraphStatePassthrough.pf`, spec/parser tests |
| `MAPL.generic.callbacks` | The callback tests: `Test_GraphBuilder_Callback{Wiring,Realization,Execution}.pf`, `Test_Callback{StoragePinning,Compatibility,RegistrationLoader,...}.pf`. Split from `.components` because each `ESMF_TestMethod` case leaks MPI communicators and one executable with all of them hit the MPICH cap (2048) |
| `callback_test_gridcomp.tests` | `gridcomps/callback_test/tests/`: the Invoker/Handler lifecycle tests (`Test_ScaleFieldLifecycle.pf`, `Test_TurbulentMixingLifecycle.pf`, `Test_BridgeProbeLifecycle.pf` for units conversion through the put and forward networks) |
| `MAPL.generic.components.quiet` | Two deliberate negative-path hook tests, run at `--level ERROR` |
| `MAPL.generic.scenarios.shard0` .. `.shard5` | `Test_Scenarios.pf`, equivalence harness, graph-mode demonstration (strict field dictionary). One binary run in 6 processes via `MAPL_SCENARIO_SHARD=k/6`, because `ESMF_TestCase` leaks MPI communicators per test (MPICH limit). `-R MAPL.generic.scenarios.shard` runs all; the plain `MAPL.generic.scenarios` entry is disabled |
| `MAPL.generic.scenarios.pending` (label `PENDING`, not ESSENTIAL) | Scenarios not yet `graph_ready`, under graph/both; expected to fail; see `docs/graph/scenario-parity.md` |
| `MAPL.generic.core`, `.aspects`, `.transforms`, `.vertical` | Legacy layer; see skill `generic-layer-architecture`, `references/build-and-test.md` "The seven ... ctest targets" |

Fast path: `with-nag ctest --test-dir nag -R MAPL.generic.components --output-on-failure`.
