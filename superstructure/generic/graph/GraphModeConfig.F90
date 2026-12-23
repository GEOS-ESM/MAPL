#include "MAPL.h"

! The one production way to select graph mode: the framework configuration
! key `mapl: graph_mode: registry|both|graph`. The mode, graph ownership of
! the user States and extension materialization are three settings that only
! make sense in the combinations below. The key sets the default for every
! hierarchy created afterwards; each hierarchy stores the triple derived
! from its mode (a hierarchy's root hconfig may name its own mode).
! Configuring also clears any live test overrides.
!
!   registry  mode registry, graph does not own user States, no extension
!             materialization (the default)
!   both      mode both, graph does not own user States, extension
!             materialization on
!   graph     mode graph, graph owns user States, extension
!             materialization on
!
! Graph mode without owning the user States is a comparison setup for the
! scenario tests and has no value here.
module mapl_GraphModeConfig_mod
   use mapl_GraphMode_mod, only: set_default_graph_mode, &
        clear_graph_mode_override, &
        GRAPH_MODE_REGISTRY, GRAPH_MODE_GRAPH, GRAPH_MODE_BOTH
   use mapl_GraphOwnsUserStates_mod, only: &
        clear_graph_owns_user_states_override
   use mapl_ExtensionResolution_mod, only: &
        clear_materialize_extensions_override
   use mapl_ErrorHandling_mod
   use esmf, only: ESMF_HConfig, ESMF_HConfigIsDefined, ESMF_HConfigAsString
   implicit none(type, external)
   private

   public :: GRAPH_MODE_KEY
   public :: graph_mode_from_hconfig
   public :: configure_graph_mode
   public :: component_graph_mode_from_hconfig

   character(*), parameter :: GRAPH_MODE_KEY = 'graph_mode'

contains

   ! mapl_hconfig is the `mapl:` section (an empty map when the program has
   ! no configuration). An absent key selects registry; any value other than
   ! the three names is an error that names the key.
   function graph_mode_from_hconfig(mapl_hconfig, rc) result(mode)
      character(:), allocatable :: mode
      type(ESMF_HConfig), intent(in) :: mapl_hconfig
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: has_key, is_valid_mode
      character(:), allocatable :: value, msg

      mode = GRAPH_MODE_REGISTRY

      has_key = ESMF_HConfigIsDefined(mapl_hconfig, &
           keystring=GRAPH_MODE_KEY, _RC)
      _RETURN_UNLESS(has_key)

      value = ESMF_HConfigAsString(mapl_hconfig, &
           keystring=GRAPH_MODE_KEY, _RC)
      is_valid_mode = any([value == GRAPH_MODE_REGISTRY, &
           value == GRAPH_MODE_GRAPH, value == GRAPH_MODE_BOTH])
      msg = 'mapl: ' // GRAPH_MODE_KEY // ' is <' // value // &
           '> - must be one of "' // GRAPH_MODE_REGISTRY // '", "' // &
           GRAPH_MODE_BOTH // '", "' // GRAPH_MODE_GRAPH // '"'
      _ASSERT(is_valid_mode, msg)

      mode = value

      _RETURN(_SUCCESS)
   end function graph_mode_from_hconfig

   ! A component's own hconfig may name a graph mode at its top level.
   ! mode is left unallocated when the key is absent; an invalid value is
   ! an error that names the key.
   subroutine component_graph_mode_from_hconfig(hconfig, mode, rc)
      type(ESMF_HConfig), intent(in) :: hconfig
      character(:), allocatable, intent(out) :: mode
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: has_key, is_valid_mode
      character(:), allocatable :: value, msg

      has_key = ESMF_HConfigIsDefined(hconfig, keystring=GRAPH_MODE_KEY, _RC)
      _RETURN_UNLESS(has_key)

      value = ESMF_HConfigAsString(hconfig, keystring=GRAPH_MODE_KEY, _RC)
      is_valid_mode = any([value == GRAPH_MODE_REGISTRY, &
           value == GRAPH_MODE_GRAPH, value == GRAPH_MODE_BOTH])
      msg = 'component ' // GRAPH_MODE_KEY // ' is <' // value // &
           '> - must be one of "' // GRAPH_MODE_REGISTRY // '", "' // &
           GRAPH_MODE_BOTH // '", "' // GRAPH_MODE_GRAPH // '"'
      _ASSERT(is_valid_mode, msg)

      mode = value

      _RETURN(_SUCCESS)
   end subroutine component_graph_mode_from_hconfig

   ! An invalid mode leaves everything as it was.
   subroutine configure_graph_mode(mode, rc)
      character(*), intent(in) :: mode
      integer, optional, intent(out) :: rc

      integer :: status

      call set_default_graph_mode(mode, _RC)
      call clear_graph_mode_override()
      call clear_graph_owns_user_states_override()
      call clear_materialize_extensions_override()

      _RETURN(_SUCCESS)
   end subroutine configure_graph_mode

end module mapl_GraphModeConfig_mod
