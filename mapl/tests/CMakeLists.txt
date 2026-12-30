set(MODULE_DIRECTORY "${esma_include}/MAPL/tests")

add_pfunit_ctest(MAPL.mapl.server_utilities
  TEST_SOURCES Test_MaplServerUtilities.pf Test_MaplFrameworkGraphMode.pf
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

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  list(APPEND TEST_ENV "I_MPI_OFI_PROVIDER=psm3")
endif()
set_property(TEST MAPL.mapl.server_utilities PROPERTY ENVIRONMENT "${TEST_ENV}")

# Needs the pFlogger default configuration (BUILD_WITH_PFLOGGER).
if(BUILD_WITH_PFLOGGER)
  add_pfunit_ctest(MAPL.mapl.field_dictionary_logger
    TEST_SOURCES Test_MaplFieldDictionaryLogger.pf
    LINK_LIBRARIES MAPL MAPL.pfunit
    EXTRA_INITIALIZE Initialize
    EXTRA_USE mapl_pFUnit_Initialize_mod
    WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
    MAX_PES 4
  )
  set_target_properties(MAPL.mapl.field_dictionary_logger PROPERTIES
    Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY}/field_dictionary_logger)
  target_include_directories(MAPL.mapl.field_dictionary_logger PRIVATE
    ${esma_include}/MAPL ${MAPL_SOURCE_DIR}/include)
  set_tests_properties(MAPL.mapl.field_dictionary_logger
    PROPERTIES LABELS "ESSENTIAL")
  set_property(TEST MAPL.mapl.field_dictionary_logger
    PROPERTY ENVIRONMENT "${TEST_ENV}")
  add_dependencies(build-tests MAPL.mapl.field_dictionary_logger)
endif()

# MaplFramework%initialize reading `mapl: graph_mode:`, in its own process
# per value (see graph_mode_init_check.F90).
add_executable(graph_mode_init_check graph_mode_init_check.F90)
target_link_libraries(graph_mode_init_check PRIVATE MAPL ESMF::ESMF)
set_target_properties(graph_mode_init_check PROPERTIES
  Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY}/graph_mode_init_check)
add_dependencies(build-tests graph_mode_init_check)

if (APPLE)
  set(LD_PATH "DYLD_LIBRARY_PATH")
else ()
  set(LD_PATH "LD_LIBRARY_PATH")
endif ()

# MaplFramework%initialize with the default logging configuration, in its own
# process per level (see default_logging_check.F90).
if (BUILD_WITH_PFLOGGER)
  add_executable(default_logging_check default_logging_check.F90)
  target_link_libraries(default_logging_check PRIVATE MAPL ESMF::ESMF MPI::MPI_Fortran
    PFLOGGER::pflogger)
  set_target_properties(default_logging_check PROPERTIES
    Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY}/default_logging_check)
  add_dependencies(build-tests default_logging_check)
endif ()

foreach (graph_mode_value none both graph)
  add_test(
    NAME MAPL.mapl.graph_mode_init.${graph_mode_value}
    COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 1 ${MPIEXEC_PREFLAGS}
      $<TARGET_FILE:graph_mode_init_check> ${graph_mode_value}
    WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR})
  set_tests_properties(MAPL.mapl.graph_mode_init.${graph_mode_value}
    PROPERTIES LABELS "ESSENTIAL"
    ENVIRONMENT "${LD_PATH}=${CMAKE_BINARY_DIR}/lib:$ENV{${LD_PATH}};UDUNITS2_XML_PATH=${udunits_XML_PATH}")
endforeach ()

if (BUILD_WITH_PFLOGGER)
  foreach (level default DEBUG)
    set(_dir ${CMAKE_CURRENT_BINARY_DIR}/default_logging_${level})
    file(MAKE_DIRECTORY ${_dir})
    add_test(
      NAME MAPL.mapl.default_logging.${level}
      COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 2 ${MPIEXEC_PREFLAGS}
        $<TARGET_FILE:default_logging_check>
        ${MAPL_SOURCE_DIR}/mapl/default_logging.yaml ${level}
      WORKING_DIRECTORY ${_dir})
    set_tests_properties(MAPL.mapl.default_logging.${level}
      PROPERTIES LABELS "ESSENTIAL"
      ENVIRONMENT "${LD_PATH}=${CMAKE_BINARY_DIR}/lib:$ENV{${LD_PATH}};UDUNITS2_XML_PATH=${udunits_XML_PATH}")
  endforeach ()
endif ()
