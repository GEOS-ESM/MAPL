set(MODULE_DIRECTORY "${esma_include}/MAPL.pfio/tests")

add_definitions(-DUSE_MPI)
set (TEST_SRCS
    Test_UnlimitedEntity.pf
    Test_LocalMemReference.pf
    Test_Attribute.pf
    Test_Variable.pf
    Test_CoordinateVariable.pf
    Test_PrefetchDataMessage.pf
    Test_FileMetadata.pf
    Test_NetCDF4_FileFormatter.pf
    Test_NetCDF4_FileFormatter_par.pf
    Test_pFIO_Utilities.pf
    Test_SimpleSocket.pf
    Test_MpiSocket.pf
    Test_ServerThread.pf
    Test_Client.pf
    Test_ProtocolParser.pf
    Test_DirectoryService.pf
    Test_MpiMutex.pf
  )

# SRCS are mostly mocks to facilitate tests
set (SRCS
  MockServerThread.F90
  MockClientThread.F90
  MockClient.F90
  MockServer.F90
  MockSocket.F90
  )

# This file needs to be in a library because CMake cannot detect the
# dependency of the pFUnit driver on it.  This is due to the use of
# preprocesor in the driver for specifying the include file.
#add_library (pfio_extras
#  pFIO_Initialize.F90
#  )
#target_link_libraries (pfio_extras PUBLIC MAPL.pfunit MAPL.utils)

add_pfunit_ctest(MAPL.pfio.tests
                TEST_SOURCES ${TEST_SRCS}
                OTHER_SOURCES ${SRCS}
                LINK_LIBRARIES MAPL.pfio MAPL.pfunit
                EXTRA_INITIALIZE Initialize
                EXTRA_USE mapl_pFUnit_Initialize_mod
                MAX_PES 8
                )
set_target_properties(MAPL.pfio.tests PROPERTIES Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
target_include_directories(MAPL.pfio.tests PRIVATE
  ${esma_include}/MAPL.pfunit
  ${esma_include}/MAPL.pfio)
set_tests_properties(MAPL.pfio.tests PROPERTIES LABELS "ESSENTIAL")
set_tests_properties(MAPL.pfio.tests PROPERTIES PROCESSORS 8)

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  set_tests_properties(MAPL.pfio.tests PROPERTIES ENVIRONMENT "I_MPI_OFI_PROVIDER=psm3")
endif()

include_directories(
   ${CMAKE_CURRENT_SOURCE_DIR}
)

include_directories(${CMAKE_CURRENT_SOURCE_DIR}/..)
include_directories(${CMAKE_CURRENT_BINARY_DIR}/..)
include_directories(${include_MAPL.pfio})
include_directories(${MAPL_SOURCE_DIR}/include)


set(TESTO pfio_ctest_io.x)
ecbuild_add_executable (
  TARGET ${TESTO}
  NOINSTALL
  SOURCES pfio_ctest_io.F90
  LIBS MAPL.pfio NetCDF::NetCDF_Fortran MPI::MPI_Fortran
  DEFINITIONS USE_MPI)
target_link_libraries(${TESTO} OpenMP::OpenMP_Fortran)
target_include_directories(${TESTO} PRIVATE ${esma_include}/MAPL.utils ${esma_include}/MAPL.pfio)
set_target_properties(${TESTO} PROPERTIES Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
if (adios2_FOUND)
  target_link_libraries(${TESTO} adios2::fortran_mpi)
  target_compile_definitions(${TESTO} PRIVATE PFIO_HAS_ADIOS2)
  set_target_properties(${TESTO} PROPERTIES LINKER_LANGUAGE Fortran)
endif ()

# Detect if we are using Open MPI and add oversubscribe
string(REPLACE " " ";" MPI_Fortran_LIBRARY_VERSION_LIST ${MPI_Fortran_LIBRARY_VERSION_STRING})
list(GET MPI_Fortran_LIBRARY_VERSION_LIST 0 MPI_Fortran_LIBRARY_VERSION_FIRSTWORD)
if(MPI_Fortran_LIBRARY_VERSION_FIRSTWORD MATCHES "Open")
   list(APPEND MPIEXEC_PREFLAGS "-oversubscribe")
endif()

set(TESTO_FLAGS
  -nc 6 -nsi 6 -nso 6 -ngo 1 -ngi 1 -v T,U )
add_test(NAME pFIO_tests_mpi
  COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 18 ${MPIEXEC_PREFLAGS} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO} ${TESTO_FLAGS} -s mpi
  )
add_test(NAME pFIO_tests_simple
  COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 24 ${MPIEXEC_PREFLAGS} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO} ${TESTO_FLAGS} -s simple
  )
add_test(NAME pFIO_tests_hybrid
  COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 12 ${MPIEXEC_PREFLAGS} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO} ${TESTO_FLAGS} -s hybrid
  )

add_test(NAME pFIO_tests_mpi_2comm
  COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 18 ${MPIEXEC_PREFLAGS} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO} ${TESTO_FLAGS} -s multicomm -nw 3
  )

add_test(NAME pFIO_tests_mpi_2layer
  COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 18 ${MPIEXEC_PREFLAGS} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO} ${TESTO_FLAGS} -s multilayer -nw 3
  )

set (pfio_tests
  pFIO_tests_mpi
  pFIO_tests_simple
  pFIO_tests_hybrid
  pFIO_tests_mpi_2comm
  pFIO_tests_mpi_2layer
  )

# Every collection is written by a writer group (-ps 0). The oserver acts as 2 nodes
# (-nvn 2) with 3 writers per node (-nw 3).
#   _par:  10 server ranks, 4 front ends, 1 group (-npw 1) of 2 members, each fed by
#          2 front ends serving 1 or 2 of the 6 clients, so zero-count padding is used.
#   _par2: 7 server ranks, 1 front end on node 0, 2 groups (-npw 2) write both
#          collections at once; the member on node 1 gets no data and only pads.
if (NETCDF_HAS_PARALLEL4)
  add_test(NAME pFIO_tests_mpi_2layer_par
    COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 22 ${MPIEXEC_PREFLAGS} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO} ${TESTO_FLAGS} -nso 10 -s multilayer -nw 3 -npw 1 -nvn 2 -ps 0
    )
  add_test(NAME pFIO_tests_mpi_2layer_par2
    COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 19 ${MPIEXEC_PREFLAGS} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO} ${TESTO_FLAGS} -nso 7 -s multilayer -nw 3 -npw 2 -nvn 2 -ps 0
    )
  list (APPEND pfio_tests pFIO_tests_mpi_2layer_par pFIO_tests_mpi_2layer_par2)
  set_tests_properties(pFIO_tests_mpi_2layer_par PROPERTIES PROCESSORS 22 RESOURCE_LOCK pfio_ctest_io)
  set_tests_properties(pFIO_tests_mpi_2layer_par2 PROPERTIES PROCESSORS 19 RESOURCE_LOCK pfio_ctest_io)
endif ()

# The same layouts with ADIOS2 BP5 writer groups (-pw adios2).
if (adios2_FOUND)
  add_test(NAME pFIO_tests_mpi_2layer_par_adios2
    COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 22 ${MPIEXEC_PREFLAGS} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO} ${TESTO_FLAGS} -nso 10 -s multilayer -nw 3 -npw 1 -nvn 2 -ps 0 -pw adios2
    )
  add_test(NAME pFIO_tests_mpi_2layer_par2_adios2
    COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 19 ${MPIEXEC_PREFLAGS} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO} ${TESTO_FLAGS} -nso 7 -s multilayer -nw 3 -npw 2 -nvn 2 -ps 0 -pw adios2
    )
  list (APPEND pfio_tests pFIO_tests_mpi_2layer_par_adios2 pFIO_tests_mpi_2layer_par2_adios2)
  set_tests_properties(pFIO_tests_mpi_2layer_par_adios2 PROPERTIES PROCESSORS 22 RESOURCE_LOCK pfio_ctest_io)
  set_tests_properties(pFIO_tests_mpi_2layer_par2_adios2 PROPERTIES PROCESSORS 19 RESOURCE_LOCK pfio_ctest_io)
endif ()

if (NETCDF_HAS_PARALLEL4)

  # Two real nodes; skipped outside a Slurm allocation of at least 2 nodes. The oserver has
  # the same number of ranks on each node, and every front end needs a client (the test
  # program takes 6*M^2 clients).
  #   _2node:      24 clients, 16 server ranks: 10 front ends, 1 group (-npw 1).
  #   _2node_par2: 6 clients, 8 server ranks: 2 front ends, 2 groups (-npw 2).
  set (TESTO_2NODE ${CMAKE_CURRENT_SOURCE_DIR}/run_pfio_ctest_io_2node.sh ${MPIEXEC_EXECUTABLE} ${CMAKE_CURRENT_BINARY_DIR}/${TESTO})
  add_test(NAME pFIO_tests_mpi_2layer_2node
    COMMAND ${TESTO_2NODE} 24 6 16 -ngo 1 -ngi 1 -v T,U -s multilayer -nw 3 -npw 1 -ps 0
    )
  add_test(NAME pFIO_tests_mpi_2layer_2node_par2
    COMMAND ${TESTO_2NODE} 6 6 8 -ngo 1 -ngi 1 -v T,U -s multilayer -nw 3 -npw 2 -ps 0
    )
  set (pfio_2node_tests pFIO_tests_mpi_2layer_2node pFIO_tests_mpi_2layer_2node_par2)
  set_tests_properties(${pfio_2node_tests} PROPERTIES LABELS "PERFORMANCE;MULTINODE" SKIP_RETURN_CODE 77 RESOURCE_LOCK pfio_ctest_io)
  set_tests_properties(pFIO_tests_mpi_2layer_2node PROPERTIES PROCESSORS 46)
  set_tests_properties(pFIO_tests_mpi_2layer_2node_par2 PROPERTIES PROCESSORS 20)
  if (adios2_FOUND)
    add_test(NAME pFIO_tests_mpi_2layer_2node_adios2
      COMMAND ${TESTO_2NODE} 24 6 16 -ngo 1 -ngi 1 -v T,U -s multilayer -nw 3 -npw 1 -ps 0 -pw adios2
      )
    set_tests_properties(pFIO_tests_mpi_2layer_2node_adios2 PROPERTIES LABELS "PERFORMANCE;MULTINODE"
      SKIP_RETURN_CODE 77 RESOURCE_LOCK pfio_ctest_io PROCESSORS 46)
  endif ()
endif ()

foreach (test ${pfio_tests})
  set_tests_properties (${test} PROPERTIES LABELS "PERFORMANCE")
endforeach ()

set_tests_properties(pFIO_tests_mpi PROPERTIES PROCESSORS 18 RESOURCE_LOCK pfio_ctest_io)
set_tests_properties(pFIO_tests_simple PROPERTIES PROCESSORS 24 RESOURCE_LOCK pfio_ctest_io)
set_tests_properties(pFIO_tests_hybrid PROPERTIES PROCESSORS 12 RESOURCE_LOCK pfio_ctest_io)
set_tests_properties(pFIO_tests_mpi_2comm PROPERTIES PROCESSORS 18 RESOURCE_LOCK pfio_ctest_io)
set_tests_properties(pFIO_tests_mpi_2layer PROPERTIES PROCESSORS 18 RESOURCE_LOCK pfio_ctest_io)

add_dependencies(build-tests MAPL.pfio.tests)
add_dependencies(build-tests ${TESTO})

