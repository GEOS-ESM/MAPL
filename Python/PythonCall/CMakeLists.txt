esma_set_this(OVERRIDE MAPL.python_call)

# Added from python/CMakeLists.txt only when MAPL_ENABLE_PYTHON is ON.
message(STATUS "Building MAPL_PythonCall with an embedded Python interpreter")

find_package(Python3 COMPONENTS Interpreter REQUIRED)

set(cffi_name mapl_python_call_cffi)
set(cffi_dir ${CMAKE_CURRENT_BINARY_DIR}/cffi)
set(cffi_library ${cffi_dir}/lib${cffi_name}${CMAKE_SHARED_LIBRARY_SUFFIX})
set(cffi_header ${CMAKE_CURRENT_SOURCE_DIR}/mapl_python_call.h)
set(cffi_script ${CMAKE_CURRENT_SOURCE_DIR}/mapl_python_call_build.py)

add_custom_command(
  OUTPUT ${cffi_library}
  COMMAND ${CMAKE_COMMAND} -E make_directory ${cffi_dir}
  COMMAND ${Python3_EXECUTABLE} ${cffi_script} ${cffi_header} ${cffi_dir}
  DEPENDS ${cffi_script} ${cffi_header}
  COMMENT "Building the cffi library for MAPL_PythonCall"
  VERBATIM
)
add_custom_target(${this}.cffi DEPENDS ${cffi_library})

esma_add_library(${this}
  SRCS PythonCall.F90 API.F90
  DEPENDENCIES MAPL.shared
  TYPE SHARED
)
target_include_directories(${this} PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
add_dependencies(${this} ${this}.cffi)

# Linked by name (the library has a soname), so the build path is not recorded.
target_link_directories(${this} PRIVATE ${cffi_dir})
target_link_libraries(${this} PRIVATE ${cffi_name})
set_property(TARGET ${this} APPEND PROPERTY BUILD_RPATH ${cffi_dir})

install(FILES ${cffi_library} DESTINATION lib)
install(
  DIRECTORY MAPL_PythonCall
  DESTINATION lib/Python
  USE_SOURCE_PERMISSIONS
  PATTERN "__pycache__" EXCLUDE
)

if (PFUNIT_FOUND)
  add_subdirectory(tests EXCLUDE_FROM_ALL)
endif ()
