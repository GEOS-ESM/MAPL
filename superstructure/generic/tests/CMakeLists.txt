set(MODULE_DIRECTORY "${esma_include}/MAPL.generic/tests")

add_subdirectory(gridcomps)

# Copy scenarios directory to build directory at build time
# Define this early so it can be used as a dependency
# Using COMMAND_EXPAND_LISTS and VERBATIM for robustness
add_custom_target(copy_scenarios ALL
  COMMAND ${CMAKE_COMMAND} -E copy_directory
    ${CMAKE_CURRENT_SOURCE_DIR}/scenarios
    ${CMAKE_CURRENT_BINARY_DIR}/scenarios
  COMMENT "Copying scenarios directory to build directory"
  VERBATIM
)

# Copy graph-scenarios directory to build directory at build time
# (sibling to scenarios/, graph-mode-equivalence fixtures only).
# Mirrors copy_scenarios above.
add_custom_target(copy_graph_scenarios ALL
  COMMAND ${CMAKE_COMMAND} -E copy_directory
    ${CMAKE_CURRENT_SOURCE_DIR}/graph-scenarios
    ${CMAKE_CURRENT_BINARY_DIR}/graph-scenarios
  COMMENT "Copying graph-scenarios directory to build directory"
  VERBATIM
)

# Copy field_dictionary_test.yaml to the binary dir so tests that call
# load_field_dictionary can find it by relative path at runtime.
configure_file(field_dictionary_test.yaml field_dictionary_test.yaml COPYONLY)

# Also copy it under the default path MaplFramework%initialize_field_dictionary
# looks for when no field_dictionary: cap.yaml key is present (which is the
# case for every pFUnit binary here). This activates the fixture above
# for all six of this directory's pFUnit executables (they share this
# WORKING_DIRECTORY), in PERMISSIVE ValidationMode (the default).
configure_file(field_dictionary_test.yaml geos_field_dictionary.yaml COPYONLY)

# Copy callback_interfaces_test.yaml to the binary dir so tests that call
# load_callback_registration_file by this name can find it by relative
# path at runtime (Test_CallbackRegistrationLoader.pf). Not also copied
# under the default "./callback_interfaces.yaml" name: no test in this
# directory depends on the default-name lookup path; slice test
# directories elsewhere stage their own registration file under the
# default name.
configure_file(callback_interfaces_test.yaml callback_interfaces_test.yaml COPYONLY)

# Create a shared library for common test sources to avoid parallel build race conditions.
# Unlike each pFUnit executable below, this library intentionally writes to the
# shared module directory because it publishes modules for every test suite.
add_library(MAPL.generic.test_common SHARED
  MockUserGridComp.F90
  MockAspect.F90
  GraphBuilderTestSupport.F90
  ImplicitColumnDiffusion.F90
  ToyScalingConstants.F90
)
target_link_libraries(MAPL.generic.test_common PUBLIC MAPL.generic MAPL.utils MAPL.pfunit)
set_target_properties(MAPL.generic.test_common PROPERTIES Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
target_include_directories(MAPL.generic.test_common PUBLIC $<BUILD_INTERFACE:${MODULE_DIRECTORY}>)

# Common dependencies for all test suites
set(COMMON_LINK_LIBRARIES MAPL.generic.test_common MAPL.pfunit MAPL.statistics)

# 1. MAPL.generic.scenarios - End-to-end integration test scenarios.
# All scenarios now run under STRICT field-dictionary ValidationMode
# (Initialize_strict, same module as the default Initialize() every other
# pFUnit binary here still uses).
set(scenarios_test_srcs
  Test_Scenarios.pf
  Test_MemoryCheckpoint.pf
  Test_GraphBuilderEquivalence.pf
  Test_GraphEquivalenceHarness.pf
  Test_GraphModeDemonstration.pf
  Test_PerHierarchyGraphModeLifecycle.pf
)

add_pfunit_ctest(
  MAPL.generic.scenarios
  TEST_SOURCES ${scenarios_test_srcs}
  LINK_LIBRARIES ${COMMON_LINK_LIBRARIES}
  EXTRA_INITIALIZE Initialize_strict
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 4
)
# Each pFUnit executable generates a loader module. Keep their module output
# directories distinct so Ninja has only one producer for each .mod file.
set_target_properties(MAPL.generic.scenarios PROPERTIES Fortran_MODULE_DIRECTORY "${MODULE_DIRECTORY}/scenarios")
# The unsharded ctest entry created above is replaced by the
# MAPL.generic.scenarios.shard<k> entries defined after TEST_ENV below.
set_tests_properties(MAPL.generic.scenarios PROPERTIES DISABLED TRUE)
add_dependencies(MAPL.generic.scenarios proto_extdata_gc proto_stat_gc proto_bracket_gc proto_extdata_bracket_gc proto_state_passthrough_gc copy_scenarios copy_graph_scenarios)

# 2. MAPL.generic.transforms - Data transformation tests
set(transforms_test_srcs
  Test_TimeInterpolateTransform.pf
  Test_ConvertUnitsTransform.pf
  Test_CopyTransform.pf
  Test_ExtensionTransform.pf
  Test_ExtensionTransformUtils.pf
  Test_2DConservativeRegrid.pf
  Test_NormalizationTransform.pf
  Test_3DConservativeMixingRatio.pf
  Test_IntegratedNormalization.pf
  Test_RegridTransform.pf
)

add_pfunit_ctest(
  MAPL.generic.transforms
  TEST_SOURCES ${transforms_test_srcs}
  LINK_LIBRARIES ${COMMON_LINK_LIBRARIES}
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 4
)
set_target_properties(MAPL.generic.transforms PROPERTIES Fortran_MODULE_DIRECTORY "${MODULE_DIRECTORY}/transforms")
set_tests_properties(MAPL.generic.transforms PROPERTIES LABELS "ESSENTIAL")
add_dependencies(MAPL.generic.transforms proto_extdata_gc proto_stat_gc)

# 3. MAPL.generic.vertical - Vertical regridding and grid tests
set(vertical_test_srcs
  Test_VerticalRegridTransform.pf
  Test_ModelVerticalGrid.pf
  Test_VerticalLinearMap.pf
  Test_VerticalConservativeMap.pf
  Test_ImplicitColumnDiffusion.pf
)

add_pfunit_ctest(
  MAPL.generic.vertical
  TEST_SOURCES ${vertical_test_srcs}
  LINK_LIBRARIES ${COMMON_LINK_LIBRARIES}
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 4
)
set_target_properties(MAPL.generic.vertical PROPERTIES Fortran_MODULE_DIRECTORY "${MODULE_DIRECTORY}/vertical")
set_tests_properties(MAPL.generic.vertical PROPERTIES LABELS "ESSENTIAL")
add_dependencies(MAPL.generic.vertical proto_extdata_gc proto_stat_gc)

# 4. MAPL.generic.aspects - Aspect system tests
set(aspects_test_srcs
  Test_BaseAspect.pf
  Test_AspectMap.pf
  Test_ServiceClassAspect.pf
  Test_Aspects.pf
  Test_TypekindAspect.pf
  Test_UngriddedDimsAspect.pf
  Test_BracketClassAspect.pf
  Test_VectorBracketClassAspect.pf
  Test_UnitsAspect.pf
  Test_QuantityTypeAspect.pf
  Test_GeomAspect.pf
  Test_ConservationAspect.pf
  Test_NormalizationAspect.pf
  Test_ExpressionClassAspect.pf
  Test_VerticalGridAspect_NoneMatch.pf
)

add_pfunit_ctest(
  MAPL.generic.aspects
  TEST_SOURCES ${aspects_test_srcs}
  LINK_LIBRARIES ${COMMON_LINK_LIBRARIES}
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 4
)
set_target_properties(MAPL.generic.aspects PROPERTIES Fortran_MODULE_DIRECTORY "${MODULE_DIRECTORY}/aspects")
set_tests_properties(MAPL.generic.aspects PROPERTIES LABELS "ESSENTIAL")
add_dependencies(MAPL.generic.aspects proto_extdata_gc proto_stat_gc)

# 5. MAPL.generic.components - Component and specification tests
set(components_test_srcs
  Test_DescriptorMaterialize.pf
  Test_GenericGridComp.pf
  Test_ComponentSpec.pf
  Test_VariableSpecMembers.pf
  Test_VariableSpecCallback.pf
  Test_VariableSpecInout.pf
  Test_VariableSpecCharacteristics.pf
  Test_DeferredCharacteristics.pf
  Test_VariableSpecDeferredMarker.pf
  Test_ComponentSpecParser.pf
  Test_WriteYaml.pf
  Test_ExtensionFamily.pf
  Test_ComponentHierarchyGraph.pf
  Test_GraphTopologyInvariants.pf
  Test_GraphBuilder.pf
  Test_GraphBuilder_Advertising.pf
  Test_GraphBuilder_Freeze.pf
  Test_GraphBuilder_ConnectionResolution.pf
  Test_GraphBuilder_RunPhaseNode.pf
  Test_ForwardNetworkErrors.pf
  Test_GraphBuilderMaterializeGate.pf
  Test_GraphMode.pf
  Test_GraphModeConfig.pf
  Test_PerHierarchyGraphMode.pf
  Test_OuterMetaComponentDriverResolver.pf
  Test_GraphBuilderPropagation.pf
  Test_GridCompDriverPhaseInvoker.pf
  Test_GraphAddressStability.pf
  Test_GraphServicePort.pf
  Test_GraphStatePassthrough.pf
)

add_pfunit_ctest(
  MAPL.generic.components
  TEST_SOURCES ${components_test_srcs}
  LINK_LIBRARIES ${COMMON_LINK_LIBRARIES}
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 4
)
set_target_properties(MAPL.generic.components PROPERTIES Fortran_MODULE_DIRECTORY "${MODULE_DIRECTORY}/components")
set_tests_properties(MAPL.generic.components PROPERTIES LABELS "ESSENTIAL")
add_dependencies(MAPL.generic.components proto_extdata_gc proto_stat_gc proto_bracket_gc proto_extdata_bracket_gc proto_state_passthrough_gc copy_scenarios copy_graph_scenarios)

# 5a. MAPL.generic.callbacks - the callback tests, split from
# MAPL.generic.components. Each ESMF_TestMethod case leaks MPI communicators
# and MPICH allows ~2048 per process, so one executable holding all of them
# aborts with "Too many communicators". Keep the ESMF_TestMethod cases
# divided between the two executables.
set(callbacks_test_srcs
  Test_GraphBuilder_CallbackWiring.pf
  Test_GraphBuilder_CallbackRealization.pf
  Test_GraphBuilder_CallbackExecution.pf
  Test_CallbackStoragePinning.pf
  Test_CallbackCompatibility.pf
  Test_CallbackInterfaceMessages.pf
  Test_CallbackInterfaceRegistryMessages.pf
  Test_CallbackAttributeAccessMessages.pf
  Test_CallbackRegistrationLoader.pf
  Test_CallbackConstants.pf
)

add_pfunit_ctest(
  MAPL.generic.callbacks
  TEST_SOURCES ${callbacks_test_srcs}
  LINK_LIBRARIES ${COMMON_LINK_LIBRARIES}
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 4
)
set_target_properties(MAPL.generic.callbacks PROPERTIES Fortran_MODULE_DIRECTORY "${MODULE_DIRECTORY}/callbacks")
set_tests_properties(MAPL.generic.callbacks PROPERTIES LABELS "ESSENTIAL")
add_dependencies(MAPL.generic.callbacks proto_extdata_gc proto_stat_gc proto_bracket_gc proto_extdata_bracket_gc copy_scenarios copy_graph_scenarios)

# 5b. MAPL.generic.components.quiet - same as MAPL.generic.components above,
# but holds the two .pf files whose tests deliberately drive a GraphBuilder
# hook down a negative path that is expected to log a warning via
# report_if_failed (docs/graph/spec/20-implementation-roadmap.md sec
# 20.4.20: "field dictionary not found"-style noise is source
# (a), out of scope here; this is source (b)). Rather than changing
# report_if_failed's own severity (which would also silence genuinely
# unexpected failures elsewhere), this suite is run with --level ERROR
# (passed through via pFUnit's COMMAND_LINE_ARGS, https://github.com/
# Goddard-Fortran-Ecosystem/pFUnit/pull/585) so the console handler never
# prints WARNING-level messages here, while every other suite keeps the
# default level and still surfaces real warnings. Split out, not just
# filtered, because ValidationMode/logging level are both process-wide
# singletons set once at EXTRA_INITIALIZE time (same constraint documented
# for MAPL.generic.scenarios) - they cannot vary per-test within one
# executable.
#
# MAX_PES 1 (not the usual 4): default_initialize_pflogger
# (mapl/MaplFramework.F90) only honors --level on MPI rank 0 - every other
# rank's console handler is hardcoded to WARNING regardless of --level, so
# with more than one rank the warning would still print on ranks 1-3. Both
# .pf files here only ever declare npes=[0]/npes=[1] tests, so MAX_PES 1
# costs nothing and keeps every rank the (suppressed) root rank.
set(components_quiet_test_srcs
  Test_GraphGeometryHook.pf
  Test_GraphBuilder_ConvergenceCheck.pf
)

add_pfunit_ctest(
  MAPL.generic.components.quiet
  TEST_SOURCES ${components_quiet_test_srcs}
  LINK_LIBRARIES ${COMMON_LINK_LIBRARIES}
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 1
  COMMAND_LINE_ARGS --level ERROR
)
set_target_properties(MAPL.generic.components.quiet PROPERTIES Fortran_MODULE_DIRECTORY "${MODULE_DIRECTORY}/components_quiet")
set_tests_properties(MAPL.generic.components.quiet PROPERTIES LABELS "ESSENTIAL")
add_dependencies(MAPL.generic.components.quiet proto_extdata_gc proto_stat_gc)

# 6. MAPL.generic.core - Core functionality tests
set(core_test_srcs
  Test_VirtualConnectionPt.pf
  Test_ConnectionPt.pf
  Test_ConnectionPredicates.pf
  Test_FieldDictionary.pf
  Test_FieldDictIntegration.pf
  Test_StateRegistry.pf
  Test_CallbackLegacySkip.pf
  Test_Couplers.pf
  Test_CSR_SparseMatrix.pf
  Test_timestep_propagation.pf
  Test_propagate_time_varying.pf
  Test_ClockGet.pf
  Test_VariableSpec_private.pf
  Test_VectorBasisKind.pf
  Test_QuantityType.pf
  Test_ConservationType.pf
  Test_PolymorphicSetMirror.pf
  Test_RestartBootstrap.pf
  Test_ProvenanceInheritance.pf
)

add_pfunit_ctest(
  MAPL.generic.core
  TEST_SOURCES ${core_test_srcs}
  LINK_LIBRARIES ${COMMON_LINK_LIBRARIES}
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 4
)
set_target_properties(MAPL.generic.core PROPERTIES Fortran_MODULE_DIRECTORY "${MODULE_DIRECTORY}/core")
set_tests_properties(MAPL.generic.core PROPERTIES LABELS "ESSENTIAL")
add_dependencies(MAPL.generic.core proto_extdata_gc proto_stat_gc)


if (APPLE)
  set(LD_PATH "DYLD_LIBRARY_PATH")
else()
  set(LD_PATH "LD_LIBRARY_PATH")
endif ()

# All test suites require UDUNITS2_XML_PATH to be set to the location of the udunits2.xml file
# This is found by Findudunits.cmake and stored in the variable udunits_XML_PATH

set(TEST_ENV "${LD_PATH}=${CMAKE_CURRENT_BINARY_DIR}/gridcomps:${CMAKE_BINARY_DIR}/lib:$ENV{${LD_PATH}};UDUNITS2_XML_PATH=${udunits_XML_PATH}")

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  list(APPEND TEST_ENV "I_MPI_OFI_PROVIDER=psm3")
endif()

# ESMF_TestCase leaks one VM (several MPI communicators on rank 0) per test,
# and MPICH allows ~2048 communicators per process. Run the scenarios binary
# in this many separate processes so each one stays well under that limit.
set(MAPL_SCENARIO_SHARDS 6)
set(scenario_mpi_preflags ${MPIEXEC_PREFLAGS})
if (MPIEXEC_EXECUTABLE MATCHES ".*openmpi*")
  list(APPEND scenario_mpi_preflags "--oversubscribe")
endif ()
set(scenario_fail_regex
  "Encountered 1 or more failures/errors during testing")
math(EXPR last_shard "${MAPL_SCENARIO_SHARDS} - 1")
foreach (shard RANGE ${last_shard})
  add_test(
    NAME MAPL.generic.scenarios.shard${shard}
    COMMAND ${MPIEXEC_EXECUTABLE} ${scenario_mpi_preflags}
            ${MPIEXEC_NUMPROC_FLAG} 4
            $<TARGET_FILE:MAPL.generic.scenarios> --verbose
    WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  )
  set_tests_properties(MAPL.generic.scenarios.shard${shard} PROPERTIES
    ENVIRONMENT
      "${TEST_ENV};MAPL_SCENARIO_SHARD=${shard}/${MAPL_SCENARIO_SHARDS}"
    LABELS "ESSENTIAL"
    FAIL_REGULAR_EXPRESSION "${scenario_fail_regex}"
  )
endforeach ()

# Apply environment settings to all test suites
set_tests_properties(MAPL.generic.transforms PROPERTIES ENVIRONMENT "${TEST_ENV}")
set_tests_properties(MAPL.generic.vertical PROPERTIES ENVIRONMENT "${TEST_ENV}")
set_tests_properties(MAPL.generic.aspects PROPERTIES ENVIRONMENT "${TEST_ENV}")
set_tests_properties(MAPL.generic.components PROPERTIES ENVIRONMENT "${TEST_ENV}")
set_tests_properties(MAPL.generic.callbacks PROPERTIES ENVIRONMENT "${TEST_ENV}")
set_tests_properties(MAPL.generic.components.quiet PROPERTIES ENVIRONMENT "${TEST_ENV}")
set_tests_properties(MAPL.generic.core PROPERTIES ENVIRONMENT "${TEST_ENV}")

# Not part of ESSENTIAL: runs only the scenarios whose graph_ready flag is
# still false (Test_Scenarios.pf), under graph and both modes. Expected to
# fail until those scenarios are fixed; see docs/graph/scenario-parity.md.
add_test(
  NAME MAPL.generic.scenarios.pending
  COMMAND ${MPIEXEC_EXECUTABLE} ${scenario_mpi_preflags}
          ${MPIEXEC_NUMPROC_FLAG} 4
          $<TARGET_FILE:MAPL.generic.scenarios> --verbose
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)
set_tests_properties(MAPL.generic.scenarios.pending PROPERTIES
  ENVIRONMENT "${TEST_ENV};MAPL_SCENARIO_PENDING=1"
  LABELS "PENDING"
  FAIL_REGULAR_EXPRESSION "${scenario_fail_regex}"
)

# Add all test suites to build-tests target
add_dependencies(build-tests
  MAPL.generic.scenarios
  MAPL.generic.transforms
  MAPL.generic.vertical
  MAPL.generic.aspects
  MAPL.generic.components
  MAPL.generic.callbacks
  MAPL.generic.components.quiet
  MAPL.generic.core
)
