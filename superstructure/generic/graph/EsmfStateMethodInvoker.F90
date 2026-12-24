#include "MAPL.h"

!------------------------------------------------------------------------------
! EsmfStateMethodInvoker: the ESMF_MethodExecute-backed StateMethodInvoker
! (MethodInvocationAdapter.F90). Resolves state_node_id to the real
! ESMF_State already attached to its StateItemNode (filled by the time any
! method can run) and calls ESMF_MethodExecute directly.
! arguments/bindings are accepted (the StateMethodInvoker interface) but
! unused: the ESMF attached-method signature (I_CallBackMethod,
! infrastructure/esmf/ESMF_Interfaces.F90) takes only the State and an rc,
! the same reason StateMethodInvocation%invoke() already ignores its own
! clock argument for this adapter kind.
!
! Holds a ComponentGraph pointer directly rather than an injected resolver
! like GridCompDriverPhaseInvoker's DriverResolver: ComponentGraph is
! already graph-neutral (docs/graph/CONVENTIONS.md section 2), so no
! cross-layering abstraction is needed to reach it from a StateMethodInvoker
! that lives in the same graph-neutral tree.
!
! A method nothing attached always fails, naming the State, the method
! and the methods that are attached. A Handler with no work to do in a
! method attaches MAPL_NOOP_METHOD; the call is still made.
!------------------------------------------------------------------------------
module mapl_EsmfStateMethodInvoker_mod
   use ESMF, only: ESMF_State, ESMF_MethodExecute, ESMF_StateGet, ESMF_MAXSTR
   use mapl_CallbackStateConformance_mod, only: attached_method_names, no_method_attached_text
   use gFTL2_StringVector, only: StringVector
   use mapl_ArgumentSpecMap_mod, only: ArgumentSpecMap
   use mapl_StateItemMemberMap_mod, only: StateItemMemberMap
   use mapl_ComponentGraph_mod, only: ComponentGraph
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_StateItemNode_mod, only: StateItemNode
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_MethodInvocationAdapter_mod, only: StateMethodInvoker
   use mapl_NodeId_mod, only: NodeId
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: EsmfStateMethodInvoker

   type, extends(StateMethodInvoker) :: EsmfStateMethodInvoker
      private
      type(ComponentGraph), pointer :: graph => null()
   contains
      procedure :: invoke_method => esmf_invoke_method
   end type EsmfStateMethodInvoker

   interface EsmfStateMethodInvoker
      module procedure new_EsmfStateMethodInvoker
   end interface EsmfStateMethodInvoker

contains

   ! graph MUST be a pointer to the persistent ComponentGraph a real
   ! component owns (OuterMetaComponent%get_component_graph()), not a
   ! throwaway value copy: invoke_method runs at RUN phase, long after the
   ! graph that built this invoker was constructed, and ComponentGraph's own
   ! lifecycle_status/own_node_ids are tracked per instance, not through the
   ! shared hierarchy storage its node/network lookups otherwise read from.
   function new_EsmfStateMethodInvoker(graph) result(invoker)
      type(ComponentGraph), pointer, intent(in) :: graph
      type(EsmfStateMethodInvoker) :: invoker

      invoker%graph => graph
   end function new_EsmfStateMethodInvoker

   subroutine esmf_invoke_method(this, state_node_id, method_name, arguments, bindings, rc)
      class(EsmfStateMethodInvoker), intent(inout) :: this
      type(NodeId), intent(in) :: state_node_id
      character(*), intent(in) :: method_name
      type(ArgumentSpecMap), intent(in) :: arguments
      type(StateItemMemberMap), intent(in) :: bindings
      integer, optional, intent(out) :: rc

      integer :: status, userRc
      logical :: exists
      class(GraphNode), pointer :: generic_node
      type(GraphStateItem), pointer :: payload
      type(ESMF_State) :: state
      character(:), allocatable :: msg
      character(len=ESMF_MAXSTR) :: state_name
      character(:), allocatable :: configured_name
      type(StringVector) :: attached

      _ASSERT(associated(this%graph), 'EsmfStateMethodInvoker: invoke_method - no ComponentGraph attached')

      generic_node => this%graph%get_node(state_node_id)
      msg = 'EsmfStateMethodInvoker: invoke_method - callback State NodeId not found for method: ' // method_name
      _ASSERT(associated(generic_node), msg)
      select type (generic_node)
      class is (StateItemNode)
         payload => generic_node%get_payload_ptr()
         configured_name = generic_node%get_short_name()
      class default
         _FAIL('EsmfStateMethodInvoker: invoke_method - callback State NodeId is not a StateItemNode: ' // method_name)
      end select

      state = payload%get_state(_RC)

      userRc = 0
      call ESMF_MethodExecute(state, label=method_name, existflag=exists, userRc=userRc, rc=status)
      _VERIFY(status)
      ! Nothing attached: ESMF ran nothing and left userRc alone.
      if (exists) then
         _VERIFY(userRc)
      else
         ! The ESMF name of a materialized State is auto-generated; the
         ! node's short name is the configured one.
         if (len(configured_name) == 0) then
            call ESMF_StateGet(state, name=state_name, rc=status)
            _VERIFY(status)
            configured_name = trim(state_name)
         end if
         attached = attached_method_names(state, _RC)
         msg = "callback State '" // configured_name // "' " // &
              no_method_attached_text(method_name, attached)
         _FAIL(msg)
      end if

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(arguments)
      _UNUSED_DUMMY(bindings)
   end subroutine esmf_invoke_method

end module mapl_EsmfStateMethodInvoker_mod
