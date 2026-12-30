set(MODULE_DIRECTORY "${esma_include}/MAPL.orbit.tests")

set(test_srcs
  Test_NominalOrbits.pf
  )

add_pfunit_ctest(MAPL.orbit.tests
                TEST_SOURCES ${test_srcs}
                LINK_LIBRARIES MAPL.orbit MAPL.pfunit
                EXTRA_INITIALIZE Initialize
                EXTRA_USE mapl_pFUnit_Initialize_mod
                WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
                MAX_PES 1
                )
set_target_properties(MAPL.orbit.tests PROPERTIES
  Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
set_tests_properties(MAPL.orbit.tests PROPERTIES LABELS "ESSENTIAL")

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  set_tests_properties(MAPL.orbit.tests PROPERTIES
    ENVIRONMENT "I_MPI_OFI_PROVIDER=psm3")
endif()

add_dependencies(build-tests MAPL.orbit.tests)
