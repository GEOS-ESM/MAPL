# Decides whether to build the NUOPC bridge in nuopc/ and sets MAPL_BUILD_NUOPC.
#
# The bridge is an add-on: nothing else in MAPL depends on it. BUILD_WITH_NUOPC is
#   AUTO (default): build it if the compiler can use the NUOPC modules it needs
#   ON:             build it; stop with an error if those modules are not usable
#   OFF:            do not build it
set (BUILD_WITH_NUOPC AUTO CACHE STRING "Build the NUOPC bridge in nuopc/ (AUTO, ON or OFF)")
set_property (CACHE BUILD_WITH_NUOPC PROPERTY STRINGS AUTO ON OFF)

string (TOUPPER "${BUILD_WITH_NUOPC}" _mapl_nuopc_mode)
if (NOT _mapl_nuopc_mode MATCHES "^(AUTO|ON|OFF)$")
  message (FATAL_ERROR "BUILD_WITH_NUOPC must be AUTO, ON or OFF, not '${BUILD_WITH_NUOPC}'")
endif ()

set (MAPL_BUILD_NUOPC FALSE)
if (NOT _mapl_nuopc_mode STREQUAL "OFF")
  try_compile (MAPL_NUOPC_MODULES_USABLE ${CMAKE_BINARY_DIR}
    SOURCES ${CMAKE_CURRENT_LIST_DIR}/support_for_nuopc.F90
    LINK_LIBRARIES ESMF::ESMF
  )
  if (MAPL_NUOPC_MODULES_USABLE)
    set (MAPL_BUILD_NUOPC TRUE)
  elseif (_mapl_nuopc_mode STREQUAL "ON")
    message (FATAL_ERROR
      "BUILD_WITH_NUOPC=ON, but the compiler cannot use the NUOPC modules the bridge needs "
      "(see cmake/support_for_nuopc.F90). Use an ESMF with NUOPC, or set BUILD_WITH_NUOPC=OFF.")
  endif ()
endif ()

message (STATUS "NUOPC bridge (nuopc/): ${MAPL_BUILD_NUOPC} (BUILD_WITH_NUOPC=${BUILD_WITH_NUOPC})")
