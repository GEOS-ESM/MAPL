set(MODULE_DIRECTORY "${esma_include}/MAPL.esmf.tests")

set (test_srcs
  Test_InfoUtilities.pf
  Test_InfoTypesProbe.pf
  Test_Ungridded.pf
  Test_ESMF_Time_Utilities.pf
  Test_Comms.pf
  Test_TestCaseSubcommunicator.pf
  Test_HConfigMatch.pf
  Test_HorizontalDimsSpec.pf
  Test_FieldPointerUtilities.pf
  )

add_pfunit_ctest(MAPL.esmf.tests
  TEST_SOURCES ${test_srcs}
  LINK_LIBRARIES MAPL.esmf MAPL.pfunit
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 8
  )
set_target_properties(MAPL.esmf.tests PROPERTIES Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
set_tests_properties(MAPL.esmf.tests PROPERTIES LABELS "ESSENTIAL")

if (APPLE)
  set(LD_PATH "DYLD_LIBRARY_PATH")
else()
  set(LD_PATH "LD_LIBRARY_PATH")
endif ()

set(TEST_ENV "${LD_PATH}=${CMAKE_CURRENT_BINARY_DIR}/esmf_utils:$ENV{${LD_PATH}}")

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  list(APPEND TEST_ENV "I_MPI_OFI_PROVIDER=psm3")
endif()

set_property(TEST MAPL.esmf.tests PROPERTY ENVIRONMENT "${TEST_ENV}")

add_dependencies(build-tests MAPL.esmf.tests)
