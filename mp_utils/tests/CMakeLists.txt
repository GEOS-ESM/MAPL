set(MODULE_DIRECTORY "${esma_include}/MAPL.mp_utils/tests")

set(TEST_SRCS
  Test_SatVapor.pf
  )

add_pfunit_ctest(MAPL.mp_utils.tests
  TEST_SOURCES ${TEST_SRCS}
  LINK_LIBRARIES MAPL.mp_utils MAPL.pfunit
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  MAX_PES 1
)
set_target_properties(MAPL.mp_utils.tests PROPERTIES
  Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
set_tests_properties(MAPL.mp_utils.tests PROPERTIES LABELS "ESSENTIAL")

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  set_tests_properties(MAPL.mp_utils.tests PROPERTIES
    ENVIRONMENT "I_MPI_OFI_PROVIDER=psm3")
endif()

add_dependencies(build-tests MAPL.mp_utils.tests)
