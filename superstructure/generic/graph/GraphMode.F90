#include "MAPL.h"

!------------------------------------------------------------------------------
! mapl_GraphMode_mod: selector deciding which producer
! populates a component's real `ESMF_State` entries: the legacy
! StateRegistry-based imperative coupler, the graph-native
! ComponentGraph/GraphBuilder machinery, or both side by side with no
! shared-state collision. The three values:
!
!   - GRAPH_MODE_REGISTRY (default): only the legacy coupler populates a
!     component's real `ESMF_State`; no graph-native materialization or
!     state population occurs.
!   - GRAPH_MODE_BOTH: graph-native materialization runs alongside the
!     legacy coupler but never inserts into the shared `ESMF_State` the
!     legacy coupler populates; a graph-materialized item's value is
!     readable only out of band, from its owning node's payload. This lets
!     graph-native behavior be compared against legacy with no
!     duplicate-insertion conflict.
!   - GRAPH_MODE_GRAPH: graph-native state population is the sole producer
!     of a component's `ESMF_State` entries; the legacy coupler's
!     population step is skipped for that component.
!
! Represented as a plain character value so call-site comparisons
! (`mode == GRAPH_MODE_GRAPH`) use the same words as the scenario
! vocabulary ("registry"/"graph"/"both"), with no to-string mapping to keep
! in sync.
!
! Each hierarchy stores its own mode (mapl_HierarchyResources_mod). This
! module holds the two process-wide inputs to that choice:
!   - the framework default, given to every new hierarchy that does not
!     name a mode of its own (set_default_graph_mode, reached through
!     mapl_GraphModeConfig_mod from `mapl: graph_mode:`);
!   - a live test override (set_graph_mode): while active it wins over
!     every hierarchy's own mode. Setting registry, the value of an unset
!     run, clears the override, so a test that restores registry in its
!     teardown leaves no override behind. It therefore cannot force
!     registry onto a hierarchy that is not in registry; a test that wants
!     that uses set_hierarchy_graph_mode or the root hconfig key.
! resolve_graph_mode applies that precedence to a hierarchy's mode.
! Without any of these, every run is in registry mode.
module mapl_GraphMode_mod
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: set_graph_mode
   public :: graph_mode
   public :: set_default_graph_mode
   public :: default_graph_mode
   public :: clear_graph_mode_override
   public :: resolve_graph_mode
   public :: is_valid_graph_mode

   public :: GRAPH_MODE_REGISTRY
   public :: GRAPH_MODE_GRAPH
   public :: GRAPH_MODE_BOTH

   character(*), parameter :: GRAPH_MODE_REGISTRY = 'registry'
   character(*), parameter :: GRAPH_MODE_GRAPH = 'graph'
   character(*), parameter :: GRAPH_MODE_BOTH = 'both'

   ! Allocated only while a non-registry test override is active.
   character(:), allocatable, save :: override_mode
   character(:), allocatable, save :: framework_default_mode

contains

   logical function is_valid_graph_mode(mode) result(valid)
      character(*), intent(in) :: mode

      valid = any([mode == GRAPH_MODE_REGISTRY, mode == GRAPH_MODE_GRAPH, &
           mode == GRAPH_MODE_BOTH])
   end function is_valid_graph_mode

   ! Only the three named values above are accepted; anything else is a
   ! caller defect, reported rather than normalized to a default.
   subroutine check_mode(mode, rc)
      character(*), intent(in) :: mode
      integer, optional, intent(out) :: rc

      logical :: is_valid_mode
      character(:), allocatable :: msg

      is_valid_mode = is_valid_graph_mode(mode)
      msg = 'mapl_GraphMode_mod: invalid graph mode <'//mode//'> - must be one of "'// &
           GRAPH_MODE_REGISTRY//'", "'//GRAPH_MODE_GRAPH//'", "'//GRAPH_MODE_BOTH//'"'
      _ASSERT(is_valid_mode, msg)

      _RETURN(_SUCCESS)
   end subroutine check_mode

   ! Live process-wide test override; registry clears it.
   subroutine set_graph_mode(mode, rc)
      character(*), intent(in) :: mode
      integer, optional, intent(out) :: rc

      integer :: status

      call check_mode(mode, _RC)
      if (mode == GRAPH_MODE_REGISTRY) then
         call clear_graph_mode_override()
      else
         override_mode = mode
      end if

      _RETURN(_SUCCESS)
   end subroutine set_graph_mode

   subroutine clear_graph_mode_override()
      if (allocated(override_mode)) deallocate(override_mode)
   end subroutine clear_graph_mode_override

   ! The mode given to new hierarchies that do not name their own.
   subroutine set_default_graph_mode(mode, rc)
      character(*), intent(in) :: mode
      integer, optional, intent(out) :: rc

      integer :: status

      call check_mode(mode, _RC)
      framework_default_mode = mode

      _RETURN(_SUCCESS)
   end subroutine set_default_graph_mode

   function default_graph_mode() result(mode)
      character(:), allocatable :: mode

      if (allocated(framework_default_mode)) then
         mode = framework_default_mode
      else
         mode = GRAPH_MODE_REGISTRY
      end if
   end function default_graph_mode

   ! The mode in force for a hierarchy whose own mode is hierarchy_mode.
   function resolve_graph_mode(hierarchy_mode) result(mode)
      character(:), allocatable :: mode
      character(*), intent(in) :: hierarchy_mode

      if (allocated(override_mode)) then
         mode = override_mode
      else
         mode = hierarchy_mode
      end if
   end function resolve_graph_mode

   ! Process-wide view with no hierarchy: override, else the default.
   function graph_mode() result(mode)
      character(:), allocatable :: mode

      mode = resolve_graph_mode(default_graph_mode())
   end function graph_mode

end module mapl_GraphMode_mod
