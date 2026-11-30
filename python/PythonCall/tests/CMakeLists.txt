set(MODULE_DIRECTORY "${esma_include}/MAPL.python_call/tests")

add_pfunit_ctest(MAPL.python_call.tests
  TEST_SOURCES Test_PythonCall.pf
  LINK_LIBRARIES MAPL.python_call
  MAX_PES 2
)
set_target_properties(MAPL.python_call.tests PROPERTIES Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
target_include_directories(MAPL.python_call.tests PRIVATE ${esma_include}/MAPL.python_call)
set_tests_properties(MAPL.python_call.tests PROPERTIES LABELS "ESSENTIAL")
add_dependencies(build-tests MAPL.python_call.tests)

# MAPL_PythonCall (the package) from the source tree, and the test functions.
set(test_pythonpath "${CMAKE_CURRENT_SOURCE_DIR}/..:${CMAKE_CURRENT_SOURCE_DIR}")
set_property(TEST MAPL.python_call.tests APPEND PROPERTY
  ENVIRONMENT "PYTHONPATH=${test_pythonpath}:$ENV{PYTHONPATH}")

add_test(NAME MAPL.python_call.pytest
  COMMAND ${Python3_EXECUTABLE} -m pytest -q ${CMAKE_CURRENT_SOURCE_DIR}/test_signature.py
          ${CMAKE_CURRENT_SOURCE_DIR}/test_device.py
  WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
)
set_tests_properties(MAPL.python_call.pytest PROPERTIES
  LABELS "ESSENTIAL"
  ENVIRONMENT "PYTHONPATH=${test_pythonpath}:$ENV{PYTHONPATH}")

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  set_property(TEST MAPL.python_call.tests APPEND PROPERTY ENVIRONMENT "I_MPI_OFI_PROVIDER=psm3")
endif()
