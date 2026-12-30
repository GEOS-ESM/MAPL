# Generic layer: CMake structure and build/test

Part of skill `generic-layer-architecture` (`.opencode/skills/generic-layer-architecture/SKILL.md`).
Old `docs/generic/ARCHITECTURE.md` sections: 3, 4. Headings keep the old section numbers; "§N" in the text is an old number
(the table in `SKILL.md` and the stub `docs/generic/ARCHITECTURE.md` map them to files).

## 3. `CMakeLists.txt` structure (verified, all files read directly)

`superstructure/generic/CMakeLists.txt` defines the `MAPL.generic`
library (`esma_set_this (OVERRIDE MAPL.generic)`) with:
- a top-level `srcs` list (the files in §1.1 in `module-map-core.md`, minus `GraphBuilder_*_smod.F90`'s
  own submodule machinery which is listed in the same `srcs` list
  directly — NAG/gfortran submodule files are ordinary sources here,
  unlike the `esma_add_fortran_submodules` mechanism used for
  `OuterMetaComponent/` and `ComponentSpecParser/`, see below);
- `add_subdirectory()` for `specs` (aliased to build dir
  `generic_specs` — see the file's own long comment explaining a
  Spack/Intel/`ifort`-under-GCC `specs`-file-name collision this
  avoids), `registry`, `connection`, `transforms`, `couplers` (now
  empty), `graph` (out of scope here), `vertical` — each of those
  subdirectories' own `CMakeLists.txt` calls `target_sources(MAPL.generic
  PRIVATE ...)` directly, listed in full in §1.3-§1.8 in `module-map-registry-connections-parser.md` and `module-map-specs-transforms-vertical.md` above;
- two `esma_add_fortran_submodules()` calls — one for
  `OuterMetaComomponent/` (all 64 files, listed verbatim at
  `CMakeLists.txt:99-122`), one for `ComponentSpecParser/` (9 files,
  `CMakeLists.txt:124-130`). This macro
  (`ESMA_cmake/esma_support/esma_add_fortran_submodules.cmake`) exists
  specifically to avoid a same-filename collision across separate
  submodule subdirectories — it copies each source into a
  `${SUBDIRECTORY}_SMOD_${file}`-named build artifact rather than
  compiling it in place, so two different subdirectories may each
  contain a file with the same base name (not currently the case here,
  but this is the mechanism that would make it safe) without clashing
  object-file names.
- library dependencies: `MAPL.enums`, `MAPL.regridder_mgr`, `MAPL.geom`,
  `MAPL.vertical_grid`, `MAPL.GeomIO`, `MAPL.esmf`, `MAPL.field`,
  `MAPL.state`, `MAPL.utils`, `MAPL.vertical`, `MAPL.component`
  (confirms §2.5 in `interfaces-and-graph-seam.md`'s dependency direction), `MAPL.field_bundle`,
  `MAPL.infrastructure`, plus `ESMF::ESMF`, `NetCDF::NetCDF_Fortran`,
  `udunits2f`, `PFLOGGER::pflogger`, `GFTL_SHARED`/`GFTL`.
- `add_subdirectory(tests EXCLUDE_FROM_ALL)` guarded by
  `if (PFUNIT_FOUND)`.

## 4. Verified build and test commands

Same commands as skill `graph-architecture`, `references/build-and-test.md` (re-run 2026-10-21 on
this checkout's `nag`/`gfortran` build trees). The ctest target
names below are the authoritative, non-`graph`-specific suites this
file's subdirectories feed into; skill `graph-architecture`, `references/build-and-test.md`
documents the same commands with `MAPL.generic.components`/
`MAPL.generic.scenarios` emphasis for graph-layer regressions
specifically.

### 4.1 Standard build/test invocation

```bash
module load nag-stack/7.2.41
cmake --build nag --target build-tests -j 8
ctest --test-dir nag -L ESSENTIAL --output-on-failure -j 4   # all 7 MAPL.generic.* suites carry this label

module load gfortran-stack
cmake --build gfortran --target build-tests -j 8
ctest --test-dir gfortran -L ESSENTIAL --output-on-failure -j 4
```

(`nag-stack/7.2.41` is the correct meta-module for this checkout's
configured toolchain — confirmed previously by reading
`nag/CMakeCache.txt`'s `BASEDIR`; a bare `module load nag mpi
baselibs` does not resolve on this host's Lmod setup.)

### 4.2 The eight `superstructure/generic/tests/` ctest targets (verified by reading `tests/CMakeLists.txt` directly)

All carry `LABELS "ESSENTIAL"` and (except `.components.quiet`)
`MAX_PES 4`:

| Target | Test sources (file) | Covers (relative to this doc's directories) |
|---|---|---|
| `MAPL.generic.scenarios` (see note below) | `Test_Scenarios.pf`, `Test_MemoryCheckpoint.pf`, `Test_GraphBuilderEquivalence.pf`, `Test_GraphEquivalenceHarness.pf`, `Test_GraphModeDemonstration.pf`, `Test_PerHierarchyGraphModeLifecycle.pf` | End-to-end YAML-driven scenario fixtures exercising the full init-phase lifecycle (both legacy and graph-native paths, all three `GRAPH_MODE_*` values). Runs under **strict** field-dictionary `ValidationMode` (`EXTRA_INITIALIZE Initialize_strict`) — the only suite here that does. |
| `MAPL.generic.transforms` | `Test_TimeInterpolateTransform.pf`, `Test_ConvertUnitsTransform.pf`, `Test_CopyTransform.pf`, `Test_ExtensionTransform.pf`, `Test_ExtensionTransformUtils.pf`, `Test_2DConservativeRegrid.pf`, `Test_NormalizationTransform.pf`, `Test_3DConservativeMixingRatio.pf`, `Test_IntegratedNormalization.pf`, `Test_RegridTransform.pf` | §1.7 in `module-map-specs-transforms-vertical.md` `transforms/`. |
| `MAPL.generic.vertical` | `Test_VerticalRegridTransform.pf`, `Test_ModelVerticalGrid.pf`, `Test_VerticalLinearMap.pf`, `Test_VerticalConservativeMap.pf` | §1.8 in `module-map-specs-transforms-vertical.md` `vertical/` (plus `infrastructure/vertical/` numerics). |
| `MAPL.generic.aspects` | `Test_BaseAspect.pf`, `Test_AspectMap.pf`, `Test_Aspects.pf`, `Test_TypekindAspect.pf`, `Test_UngriddedDimsAspect.pf`, `Test_BracketClassAspect.pf`, `Test_VectorBracketClassAspect.pf`, `Test_UnitsAspect.pf`, `Test_QuantityTypeAspect.pf`, `Test_GeomAspect.pf`, `Test_ConservationAspect.pf`, `Test_NormalizationAspect.pf`, `Test_ExpressionClassAspect.pf`, `Test_VerticalGridAspect_NoneMatch.pf` | §1.6 in `module-map-specs-transforms-vertical.md` `specs/` aspect family. |
| `MAPL.generic.components` | `Test_GenericGridComp.pf`, `Test_ComponentSpec.pf`, `Test_VariableSpecMembers.pf`, `Test_VariableSpecCallback.pf`, `Test_VariableSpecInout.pf`, `Test_DeferredCharacteristics.pf`, `Test_VariableSpecDeferredMarker.pf`, `Test_ComponentSpecParser.pf`, `Test_WriteYaml.pf`, `Test_ExtensionFamily.pf`, `Test_ComponentHierarchyGraph.pf`, `Test_GraphBuilder*.pf` (the non-callback files), `Test_GraphBuilderMaterializeGate.pf`, `Test_GraphMode.pf`, `Test_GraphModeConfig.pf`, `Test_PerHierarchyGraphMode.pf`, `Test_GraphStatePassthrough.pf`, `Test_OuterMetaComponentDriverResolver.pf`, `Test_GraphBuilderPropagation.pf`, `Test_GridCompDriverPhaseInvoker.pf` | §1.2 in `module-map-core.md` `OuterMetaComponent/`, §1.5 in `module-map-registry-connections-parser.md` `ComponentSpecParser/`, plus every `GraphBuilder*` unit suite (graph-integration-layer tests; detailed in `docs/graph/`). |
| `MAPL.generic.callbacks` | `Test_GraphBuilder_CallbackWiring.pf`, `Test_GraphBuilder_CallbackRealization.pf`, `Test_GraphBuilder_CallbackExecution.pf`, `Test_CallbackStoragePinning.pf`, `Test_CallbackCompatibility.pf`, `Test_CallbackRegistrationLoader.pf`, `Test_CallbackInterfaceMessages.pf`, `Test_CallbackInterfaceRegistryMessages.pf`, `Test_CallbackAttributeAccessMessages.pf`, `Test_CallbackConstants.pf` | The callback tests, split from `.components` because each `ESMF_TestMethod` case leaks MPI communicators and one executable holding all of them hit the MPICH cap of about 2048. |
| `MAPL.generic.components.quiet` | `Test_GraphGeometryHook.pf`, `Test_GraphBuilder_ConvergenceCheck.pf` | Same scope as `.components`, split out because both files deliberately drive a `GraphBuilder` hook down a negative path that logs a `report_if_failed` warning; run with `MAX_PES 1` and `COMMAND_LINE_ARGS --level ERROR` to suppress that expected noise without hiding real warnings elsewhere (pFUnit upstream PR #585 mechanism, manually backported into this tree's installed pFUnit). |
| `MAPL.generic.core` | `Test_VirtualConnectionPt.pf`, `Test_ConnectionPt.pf`, `Test_ConnectionPredicates.pf`, `Test_FieldDictionary.pf`, `Test_FieldDictIntegration.pf`, `Test_StateRegistry.pf`, `Test_Couplers.pf`, `Test_CSR_SparseMatrix.pf`, `Test_timestep_propagation.pf`, `Test_propagate_time_varying.pf`, `Test_ClockGet.pf`, `Test_VariableSpec_private.pf`, `Test_VectorBasisKind.pf`, `Test_QuantityType.pf`, `Test_ConservationType.pf`, `Test_PolymorphicSetMirror.pf` | §1.3 in `module-map-registry-connections-parser.md` `registry/` (`StateRegistry`/`Couplers`), §1.4 in `module-map-registry-connections-parser.md` `connection/` (`ConnectionPt`/`VirtualConnectionPt`), field-dictionary integration. |

`MAPL.generic.scenarios` runs as ctest entries `MAPL.generic.scenarios.shard0`
to `.shard5`: the same binary, each process taking every sixth
`Test_Scenarios.pf` parameter via `MAPL_SCENARIO_SHARD=k/6`. Sharding keeps
each process under the MPI communicator limit, because `ESMF_TestCase` leaks
one VM per test. The unsharded ctest entry is disabled.

All eight depend on `proto_extdata_gc proto_stat_gc` (fixture gridcomps
built from `superstructure/generic/tests/gridcomps/`:
`ProtoExtDataGC.F90`, `ProtoStatGridComp.F90`) and link a shared
`MAPL.generic.test_common` library (`MockUserGridComp.F90`,
`MockAspect.F90`, `GraphBuilderTestSupport.F90`) built once to avoid
parallel-build race conditions across the eight executables.

### 4.3 Correction to the generic `mapl-build`/`mapl-testing` skills

Those skills reference a `generic3g/tests` build subdirectory and
`MAPL.generic3g.*` ctest target names. **This checkout uses
`superstructure/generic/` and `MAPL.generic.*` target names** —
confirmed by reading both `superstructure/generic/CMakeLists.txt` and
`superstructure/generic/tests/CMakeLists.txt` directly, and already
documented from the graph side in skill `graph-architecture`, `references/build-and-test.md`.
Use the eight real target names in §4.2 above, not the skill's
`generic3g` examples, on this branch/repo state.
