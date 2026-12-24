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
! module holds the framework default, given to every new hierarchy that
! does not name a mode of its own (set_default_graph_mode, reached through
! mapl_GraphModeConfig_mod from `mapl: graph_mode:`). A hierarchy's root
! hconfig may name its own mode, which wins over the default. Without
! either, every hierarchy is in registry mode.
module mapl_GraphMode_mod
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: set_default_graph_mode
   public :: default_graph_mode
   public :: is_valid_graph_mode

   public :: GRAPH_MODE_REGISTRY
   public :: GRAPH_MODE_GRAPH
   public :: GRAPH_MODE_BOTH

   character(*), parameter :: GRAPH_MODE_REGISTRY = 'registry'
   character(*), parameter :: GRAPH_MODE_GRAPH = 'graph'
   character(*), parameter :: GRAPH_MODE_BOTH = 'both'
   character(len=8), parameter :: MODES(3) = &
        [character(len=8) :: GRAPH_MODE_REGISTRY, GRAPH_MODE_GRAPH, &
        GRAPH_MODE_BOTH]

   character(:), allocatable, save :: framework_default_mode

contains

   logical function is_valid_graph_mode(mode) result(valid)
      character(*), intent(in) :: mode

      valid = any(mode == MODES)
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

end module mapl_GraphMode_mod
