#include "MAPL.h"

submodule (mapl_OuterMetaComponent_mod) get_hierarchy_graph_smod
   use mapl_HierarchyRegistry_mod, only: get_hierarchy_resources
   use mapl_HierarchyResources_mod, only: HierarchyResources
   implicit none(type,external)

contains

   module function get_hierarchy_graph(this) result(hierarchy_graph)
      type(HierarchyGraph), pointer :: hierarchy_graph
      class(OuterMetaComponent), intent(in) :: this

      type(HierarchyResources), pointer :: resources

      resources => get_hierarchy_resources(this%hierarchy_id)
      hierarchy_graph => resources%graph
   end function get_hierarchy_graph

end submodule get_hierarchy_graph_smod
