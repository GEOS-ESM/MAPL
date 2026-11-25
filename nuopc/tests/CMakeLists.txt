set (MODULE_DIRECTORY "${esma_include}/MAPL.nuopc.tests")

set (test_srcs
  Test_NuopcBoundary.pf
  )

# Copy the scenarios to the build directory at build time so the tests can
# reference them by relative path at runtime.
add_custom_target(nuopc_copy_scenarios
  COMMAND ${CMAKE_COMMAND} -E copy_directory
    ${CMAKE_CURRENT_SOURCE_DIR}/scenarios
    ${CMAKE_CURRENT_BINARY_DIR}/scenarios
  COMMENT "Copying NUOPC bridge test scenarios to build directory"
  VERBATIM
)

add_pfunit_ctest(MAPL.nuopc.tests
  TEST_SOURCES ${test_srcs}
  LINK_LIBRARIES MAPL.nuopc configurable_gridcomp MAPL.pfunit
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 1
)
set_target_properties(MAPL.nuopc.tests PROPERTIES Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
set_tests_properties(MAPL.nuopc.tests PROPERTIES LABELS "ESSENTIAL")

add_dependencies(MAPL.nuopc.tests nuopc_copy_scenarios)

if (APPLE)
  set(LD_PATH "DYLD_LIBRARY_PATH")
else()
  set(LD_PATH "LD_LIBRARY_PATH")
endif ()

# libconfigurable_gridcomp is loaded by name from the scenarios' setServices.
set(TEST_ENV "${LD_PATH}=${CMAKE_BINARY_DIR}/lib:$ENV{${LD_PATH}};UDUNITS2_XML_PATH=${udunits_XML_PATH}")

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  list(APPEND TEST_ENV "I_MPI_OFI_PROVIDER=psm3")
endif()

set_property(TEST MAPL.nuopc.tests PROPERTY ENVIRONMENT "${TEST_ENV}")

add_dependencies(build-tests MAPL.nuopc.tests)
