! Whether the graph, not legacy, populates the real user import, internal
! and export ESMF_States. Off by default: legacy fills them and the graph
! only creates, completes and aliases Fields. On (GRAPH mode): legacy
! skips its user-state population and graph population fills all three.
! The outer (parent-visible) import and export states follow the same
! switch: legacy fills them when it is off, the graph fills them at
! realize_accepted when it is on.
!
! Each hierarchy stores its own value (mapl_HierarchyResources_mod). The
! setter here is a live process-wide test override: while active it wins over
! every hierarchy's value, and setting false clears it.
module mapl_GraphOwnsUserStates_mod
   use mapl_GraphMode_mod, only: default_graph_mode, resolve_graph_mode, &
        GRAPH_MODE_GRAPH
   implicit none
   private

   public :: set_graph_owns_user_states
   public :: graph_owns_user_states
   public :: graph_populates_user_states
   public :: clear_graph_owns_user_states_override
   public :: resolve_graph_owns_user_states
   public :: resolve_graph_populates_user_states

   logical, save :: override_active = .false.

contains

   subroutine set_graph_owns_user_states(enabled)
      logical, intent(in) :: enabled

      override_active = enabled
   end subroutine set_graph_owns_user_states

   subroutine clear_graph_owns_user_states_override()
      override_active = .false.
   end subroutine clear_graph_owns_user_states_override

   logical function resolve_graph_owns_user_states(hierarchy_owns) &
        result(enabled)
      logical, intent(in) :: hierarchy_owns

      enabled = override_active .or. hierarchy_owns
   end function resolve_graph_owns_user_states

   ! The switch only takes effect in GRAPH mode; every gate that skips legacy
   ! or fills the user states asks this, never the bare switch.
   logical function resolve_graph_populates_user_states(hierarchy_mode, &
        hierarchy_owns) result(populates)
      character(*), intent(in) :: hierarchy_mode
      logical, intent(in) :: hierarchy_owns

      populates = resolve_graph_owns_user_states(hierarchy_owns) .and. &
           resolve_graph_mode(hierarchy_mode) == GRAPH_MODE_GRAPH
   end function resolve_graph_populates_user_states

   ! Process-wide view with no hierarchy: override, else the default.
   logical function graph_owns_user_states() result(enabled)
      enabled = resolve_graph_owns_user_states( &
           default_graph_mode() == GRAPH_MODE_GRAPH)
   end function graph_owns_user_states

   logical function graph_populates_user_states() result(populates)
      populates = resolve_graph_populates_user_states( &
           default_graph_mode(), default_graph_mode() == GRAPH_MODE_GRAPH)
   end function graph_populates_user_states

end module mapl_GraphOwnsUserStates_mod
