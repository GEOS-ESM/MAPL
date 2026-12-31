set(MODULE_DIRECTORY "${esma_include}/callback_test_gridcomp.tests")

set (test_srcs
  Test_ConfigurableCallbackHandler.pf
  Test_MockTracerOwners.pf
  Test_BridgeProbeLifecycle.pf
  Test_ScaleFieldLifecycle.pf
  Test_TurbulentMixingLifecycle.pf
  Test_TurbulentMixingRegistration.pf
  Test_TurbulentMixingStep.pf
  )

# Stage the test copy of the GEOS registration file so the tests here
# can register the turbulent_mixing interface by relative path at
# runtime, the same copy-by-CMake convention
# superstructure/generic/tests/CMakeLists.txt uses.
configure_file(
  ${CMAKE_CURRENT_SOURCE_DIR}/../callback_interfaces_geos.yaml
  callback_interfaces_geos.yaml COPYONLY
)

configure_file(
  ${CMAKE_CURRENT_SOURCE_DIR}/../callback_interfaces_bridge_probe.yaml
  callback_interfaces_bridge_probe.yaml COPYONLY
)

# The scale_field example contract is test-only and is not part of the
# GEOS test copy above.
configure_file(
  ${CMAKE_CURRENT_SOURCE_DIR}/../callback_interfaces_scale_field.yaml
  callback_interfaces_scale_field.yaml COPYONLY
)

# The lifecycle test builds whole Cap-less GCMs from these YAML files by
# relative path (MockTracerOwner and TurbulentMixingTestInvoker in the
# callback_test_gridcomp library, found through the library path below).
set(lifecycle_files
  bridge_owner.yaml
  bridge_owner_any.yaml
  bridge_owner_kgkg.yaml
  bridge_owner_bad.yaml
  bridge_owner_plain.yaml
  bridge_owner_undef.yaml
  bridge_owner_coarse.yaml
  bridge_invoker_bad.yaml
  bridge_invoker_milli.yaml
  bridge_invoker_plain.yaml
  bridge_invoker_units.yaml
  bridge_invoker_grid.yaml
  bridge_invoker_grid_fine.yaml
  cap_bridge_bad.yaml
  cap_bridge_kgkg.yaml
  cap_bridge_plain.yaml
  cap_bridge_same2.yaml
  cap_bridge_two.yaml
  cap_bridge_undef.yaml
  cap_bridge_units.yaml
  cap_bridge_grid.yaml
  cap_bridge_grid_two.yaml
  cap_one_owner.yaml
  cap_one_owner_two_invokers.yaml
  cap_one_owner_unattached.yaml
  cap_one_owner_noop_put.yaml
  cap_bad_owner_value.yaml
  cap_bad_owner_missing.yaml
  cap_two_owners.yaml
  cap_robin_owner.yaml
  cap_renamed_owner.yaml
  cap_yaml_import.yaml
  cap_reexport_group.yaml
  group.yaml
  invoker_yaml_import.yaml
  owner_d.yaml
  owner_a.yaml
  owner_a_unattached.yaml
  owner_a_noop_put.yaml
  owner_a_bad_value.yaml
  owner_a_missing_attribute.yaml
  owner_b.yaml
  owner_c.yaml
  invoker.yaml
  cap_four_modes.yaml
  cap_nonuniform_mass.yaml
  cap_robin_zero.yaml
  cap_no_air_mass.yaml
  cap_robin_no_ddv.yaml
  cap_extra_key.yaml
  cap_nh_with_ddv.yaml
  cap_ddv_3d.yaml
  cap_coarse_owner.yaml
  cap_fine_owner.yaml
  owner_nh.yaml
  owner_neumann.yaml
  owner_robin.yaml
  owner_dirichlet.yaml
  owner_e.yaml
  owner_robin_zero.yaml
  owner_no_air_mass.yaml
  owner_robin_no_ddv.yaml
  owner_extra_key.yaml
  owner_nh_with_ddv.yaml
  owner_ddv_3d.yaml
  owner_coarse.yaml
  owner_fine.yaml
  cap_scale.yaml
  cap_scale_factor.yaml
  cap_scale_unattached.yaml
  scale_owner.yaml
  scale_owner_factor.yaml
  scale_owner_unattached.yaml
  scale_invoker.yaml
  )
foreach (lifecycle_file ${lifecycle_files})
  configure_file(
    ${CMAKE_CURRENT_SOURCE_DIR}/lifecycle/${lifecycle_file}
    lifecycle/${lifecycle_file} COPYONLY
  )
endforeach ()

add_pfunit_ctest(callback_test_gridcomp.tests
                TEST_SOURCES ${test_srcs}
                LINK_LIBRARIES callback_test_gridcomp MAPL.pfunit
                EXTRA_INITIALIZE Initialize
                EXTRA_USE mapl_pFUnit_Initialize_mod
                WORKING_DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}
                MAX_PES 1
                )
set_target_properties(callback_test_gridcomp.tests PROPERTIES Fortran_MODULE_DIRECTORY ${MODULE_DIRECTORY})
set_tests_properties(callback_test_gridcomp.tests PROPERTIES LABELS "ESSENTIAL")

if (APPLE)
  set(LD_PATH "DYLD_LIBRARY_PATH")
else()
  set(LD_PATH "LD_LIBRARY_PATH")
endif ()

# The lifecycle test dlopens libconfigurable_gridcomp (the root of its
# GCMs) and libcallback_test_gridcomp by name; units parsing needs udunits.
set(TEST_ENV "${LD_PATH}=${CMAKE_CURRENT_BINARY_DIR}/gridcomps:$<TARGET_FILE_DIR:configurable_gridcomp>:$<TARGET_FILE_DIR:callback_test_gridcomp>:${CMAKE_BINARY_DIR}/lib:$ENV{${LD_PATH}};UDUNITS2_XML_PATH=${udunits_XML_PATH}")

if(${GEOS_SITE} STREQUAL "NCCS" AND ${MPI_STACK} STREQUAL "intelmpi")
  list(APPEND TEST_ENV "I_MPI_OFI_PROVIDER=psm3")
endif()

set_property(TEST callback_test_gridcomp.tests PROPERTY ENVIRONMENT "${TEST_ENV}")

add_dependencies(callback_test_gridcomp.tests configurable_gridcomp)
add_dependencies(build-tests callback_test_gridcomp.tests)
