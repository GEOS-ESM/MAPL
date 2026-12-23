#include "MAPL.h"

submodule (mapl_OuterMetaComponent_mod) init_meta_smod
   use mapl_ErrorHandling_mod
   use mapl_HierarchyRegistry_mod, only: request_new_hierarchy, get_hierarchy_resources
   use mapl_HierarchyResources_mod, only: HierarchyResources
   use mapl_GraphModeConfig_mod, only: component_graph_mode_from_hconfig
   use mapl_Provenance_mod, only: resolve_component_provenance
   use pFlogger, only: logging
   implicit none(type,external)

contains

   ! NOTE: _Not_ an ESMF phase - this is initializing the object itself.
   ! Constructor (new_outer_meta) only copies basic parameters.  All
   ! other initialization is in this procedure.

   module subroutine init_meta(this, hierarchy_id, rc)
      class(OuterMetaComponent), intent(inout) :: this
      type(HierarchyId), optional, intent(in) :: hierarchy_id
      integer, optional, intent(out) :: rc

      integer :: status
      character(:), allocatable :: user_gc_name
      type(HierarchyResources), pointer :: resources
      character(:), allocatable :: root_graph_mode

      user_gc_name = this%user_gc_driver%get_name(_RC)
      this%registry = StateRegistry(user_gc_name)

      ! Root component requests fresh hierarchy; descendant joins parent's.
      if (present(hierarchy_id)) then
         this%hierarchy_id = hierarchy_id
      else
         ! A graph_mode in the root's hconfig overrides the framework
         ! default for this hierarchy only.
         call component_graph_mode_from_hconfig(this%hconfig, &
              root_graph_mode, _RC)
         if (allocated(root_graph_mode)) then
            this%hierarchy_id = request_new_hierarchy( &
                 graph_mode=root_graph_mode, rc=status)
         else
            this%hierarchy_id = request_new_hierarchy(rc=status)
         end if
         _VERIFY(status)
         ! True hierarchy root: only root registers its own name in hierarchy registry.
         this%is_hierarchy_root = .true.
         ! graph/component-hierarchy delta spec "Component names are
         ! unique across the entire hierarchy": this component is the
         ! hierarchy's own root - no add_child_by_spec call ever runs
         ! for it, so nothing else ever records ITS OWN name into the
         ! hierarchy-wide registry. Done only here, and only in this
         ! branch (a non-root descendant's name is instead recorded by
         ! add_child_by_spec itself, once construction has fully
         ! succeeded) - never both, avoiding a double-insert for the
         ! same component. user_gc_name (not this%get_name(), which
         ! returns the bracketed OUTER wrapper gridcomp's own name,
         ! "[name]") matches the plain, unbracketed name
         ! add_child_by_spec inserts for every other component.
         resources => get_hierarchy_resources(this%hierarchy_id)
         call resources%component_names%insert(user_gc_name)
         ! Descendants get their provenance resolved in add_child_by_spec.
         call resolve_component_provenance(this%hconfig, _RC)
      end if

      ! docs/graph/spec/02-component-hierarchy.md: every
      ! OuterComponent owns exactly one local ComponentGraph. Constructed
      ! here (not in new_outer_meta) to match the registry's construction
      ! pattern above - ComponentGraph() is non-trivial (seeds the default
      ! network id) so it must be called explicitly, not left to
      ! component-wise default initialization.
      this%local_graph = ComponentGraph(this%hierarchy_id)

      this%lgr => logging%get_logger(user_gc_name)

      _RETURN(_SUCCESS)

   end subroutine init_meta

end submodule init_meta_smod
