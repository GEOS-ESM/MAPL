esma_set_this(OVERRIDE MAPL)

# The default logging configuration is compiled into the library, so no file
# is looked up at run time. A quote is doubled and each line becomes one
# continued Fortran literal.
set (default_logging_yaml ${CMAKE_CURRENT_SOURCE_DIR}/default_logging.yaml)
set_property (DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS ${default_logging_yaml})
file (READ ${default_logging_yaml} MAPL_DEFAULT_LOGGING_YAML)
string (REPLACE "'" "''" MAPL_DEFAULT_LOGGING_YAML "${MAPL_DEFAULT_LOGGING_YAML}")
string (REPLACE "\n" "'//new_line('a')//&\n      '"
  MAPL_DEFAULT_LOGGING_YAML "${MAPL_DEFAULT_LOGGING_YAML}")
configure_file (MaplDefaultLogging.F90.in MaplDefaultLogging.F90 @ONLY)
install (FILES ${default_logging_yaml} DESTINATION etc)

set (srcs
  MAPL.F90
  ${CMAKE_CURRENT_BINARY_DIR}/MaplDefaultLogging.F90
  MaplServerUtilities.F90
  MaplFramework.F90
  PfioServerGridComp.F90
  CapDriver.F90
  )

set (dependencies MAPL.superstructure MAPL.infrastructure MAPL.pfio MAPL.field MAPL.state MAPL.python_bridge MAPL.base MAPL.regridder_mgr MAPL.esmf MAPL.mp_utils MAPL.GeomIO ${EXTDATA_TARGET}
                  ESMF::ESMF NetCDF::NetCDF_Fortran MPI::MPI_Fortran PFLOGGER::pflogger)
if (MAPL_ENABLE_PYTHON)
  list (APPEND dependencies MAPL.python_call)
endif ()

esma_add_library (${this}
  SRCS ${srcs}
  DEPENDENCIES ${dependencies}
  TYPE SHARED
  )

target_compile_definitions (${this} PRIVATE $<$<BOOL:${USE_EXTDATA2G}>:BUILD_WITH_EXTDATA2G>)

target_include_directories (${this} PUBLIC
          $<BUILD_INTERFACE:${MAPL_SOURCE_DIR}/include>)

ecbuild_add_executable(TARGET GEOS.x SOURCES GEOS.F90 DEPENDS MAPL MAPL.cap ESMF::ESMF)
target_link_libraries(GEOS.x PRIVATE ${this})

# GEOS.x is needed for 'make tests'
add_dependencies(build-tests GEOS.x)

add_subdirectory(tests EXCLUDE_FROM_ALL)

