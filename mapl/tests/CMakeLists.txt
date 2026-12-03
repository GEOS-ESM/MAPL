set(MODULE_DIRECTORY "${esma_include}/MAPL/tests")

add_pfunit_ctest(MAPL.mapl.server_utilities
  TEST_SOURCES Test_MaplServerUtilities.pf
  LINK_LIBRARIES MAPL MAPL.pfunit
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 2
)
set_target_properties(MAPL.mapl.server_utilities PROPERTIES Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
target_include_directories(MAPL.mapl.server_utilities PRIVATE
  ${esma_include}/MAPL ${MAPL_SOURCE_DIR}/include)
set_tests_properties(MAPL.mapl.server_utilities PROPERTIES LABELS "ESSENTIAL")
add_dependencies(build-tests MAPL.mapl.server_utilities)

add_pfunit_ctest(MAPL.mapl.cap_driver
  TEST_SOURCES Test_CapDriver.pf
  LINK_LIBRARIES MAPL MAPL.pfunit
  EXTRA_INITIALIZE Initialize
  EXTRA_USE mapl_pFUnit_Initialize_mod
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
  MAX_PES 1
)
set_target_properties(MAPL.mapl.cap_driver PROPERTIES Fortran_MODULE_DIRECTORY "${MODULE_DIRECTORY}/cap_driver")
target_include_directories(MAPL.mapl.cap_driver PRIVATE
  ${esma_include}/MAPL ${MAPL_SOURCE_DIR}/include)
set_tests_properties(MAPL.mapl.cap_driver PROPERTIES LABELS "ESSENTIAL")
add_dependencies(build-tests MAPL.mapl.cap_driver)

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  list(APPEND TEST_ENV "I_MPI_OFI_PROVIDER=psm3")
endif()
set_property(TEST MAPL.mapl.server_utilities MAPL.mapl.cap_driver PROPERTY ENVIRONMENT "${TEST_ENV}")
