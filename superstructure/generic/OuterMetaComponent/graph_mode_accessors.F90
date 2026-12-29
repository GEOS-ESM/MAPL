#include "MAPL.h"

! Each call looks the hierarchy up afresh: the resources pointer must not
! outlive the routine.
submodule (mapl_OuterMetaComponent_mod) graph_mode_accessors_smod
   use mapl_HierarchyRegistry_mod, only: get_hierarchy_resources
   use mapl_HierarchyId_mod, only: HierarchyId
   use mapl_HierarchyResources_mod, only: HierarchyResources
   use mapl_GraphMode_mod, only: GRAPH_MODE_GRAPH
   implicit none(type,external)

contains

   module function outer_get_hierarchy_id(this) result(id)
      type(HierarchyId) :: id
      class(OuterMetaComponent), intent(in) :: this

      id = this%hierarchy_id
   end function outer_get_hierarchy_id

   module function outer_graph_mode(this) result(mode)
      character(:), allocatable :: mode
      class(OuterMetaComponent), intent(in) :: this

      type(HierarchyResources), pointer :: resources

      resources => get_hierarchy_resources(this%hierarchy_id)
      mode = resources%graph_mode
   end function outer_graph_mode

   module function outer_graph_populates_user_states(this) result(populates)
      logical :: populates
      class(OuterMetaComponent), intent(in) :: this

      type(HierarchyResources), pointer :: resources

      resources => get_hierarchy_resources(this%hierarchy_id)
      populates = resources%owns_user_states .and. &
           resources%graph_mode == GRAPH_MODE_GRAPH
   end function outer_graph_populates_user_states

   module function outer_materialize_extensions_enabled(this) result(enabled)
      logical :: enabled
      class(OuterMetaComponent), intent(in) :: this

      type(HierarchyResources), pointer :: resources

      resources => get_hierarchy_resources(this%hierarchy_id)
      enabled = resources%materialize_extensions
   end function outer_materialize_extensions_enabled

end submodule graph_mode_accessors_smod
