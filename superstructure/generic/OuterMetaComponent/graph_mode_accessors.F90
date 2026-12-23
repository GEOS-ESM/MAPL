#include "MAPL.h"

! Each call looks the hierarchy up afresh: the resources pointer must not
! outlive the routine.
submodule (mapl_OuterMetaComponent_mod) graph_mode_accessors_smod
   use mapl_HierarchyRegistry_mod, only: get_hierarchy_resources
   use mapl_HierarchyResources_mod, only: HierarchyResources
   use mapl_GraphMode_mod, only: resolve_graph_mode
   use mapl_GraphOwnsUserStates_mod, only: &
        resolve_graph_populates_user_states
   use mapl_ExtensionResolution_mod, only: resolve_materialize_extensions
   implicit none(type,external)

contains

   module function outer_graph_mode(this) result(mode)
      character(:), allocatable :: mode
      class(OuterMetaComponent), intent(in) :: this

      type(HierarchyResources), pointer :: resources

      resources => get_hierarchy_resources(this%hierarchy_id)
      mode = resolve_graph_mode(resources%graph_mode)
   end function outer_graph_mode

   module function outer_graph_populates_user_states(this) result(populates)
      logical :: populates
      class(OuterMetaComponent), intent(in) :: this

      type(HierarchyResources), pointer :: resources

      resources => get_hierarchy_resources(this%hierarchy_id)
      populates = resolve_graph_populates_user_states( &
           resources%graph_mode, resources%owns_user_states)
   end function outer_graph_populates_user_states

   module function outer_materialize_extensions_enabled(this) result(enabled)
      logical :: enabled
      class(OuterMetaComponent), intent(in) :: this

      type(HierarchyResources), pointer :: resources

      resources => get_hierarchy_resources(this%hierarchy_id)
      enabled = resolve_materialize_extensions( &
           resources%materialize_extensions)
   end function outer_materialize_extensions_enabled

end submodule graph_mode_accessors_smod
