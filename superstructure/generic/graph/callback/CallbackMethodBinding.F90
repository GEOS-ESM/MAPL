#include "MAPL.h"

!------------------------------------------------------------------------------
! CallbackMethodBinding: the method-level binding record connecting one
! callback method's invocation to the graph structure it operates on
! (spec/15-callbacks.md). It is one of the metadata
! concepts of 15-callbacks.md sec 15.2; the other, CallbackMethodAttachment,
! reuses StateMethodInvocation instead of adding a new type.
!
! Stores only the invoked MethodGraphNode's own NodeId (the caller is
! responsible for having registered that node, with a
! StateMethodInvocation adapter attached, in the destination component's
! own ComponentGraph). Nothing of the Invoker's is wired into a member,
! so there are no get/put endpoints or put network to record: the method
! runs on the server's own State.
!------------------------------------------------------------------------------
module mapl_CallbackMethodBinding_mod
   use mapl_NodeId_mod, only: NodeId
   use mapl_CallbackMemberBridge_mod, only: CallbackMemberBridge
   implicit none(type, external)
   private

   public :: CallbackMethodBinding

   type :: CallbackMethodBinding
      private
      ! The member's copy bridge (shared by every method of that member) and,
      ! per bridged argument this method touches, whether the copy goes back
      ! to the owner before the call and whether the owner goes to the copy
      ! after it. Unassociated when the member is used in place.
      type(CallbackMemberBridge), pointer, public :: bridge => null()
      integer, allocatable, public :: step_index(:)
      logical, allocatable, public :: step_back(:)
      logical, allocatable, public :: step_forward(:)
      type(NodeId) :: method_node_id
   contains
      procedure :: get_method_node_id => binding_get_method_node_id
      procedure :: set_bridge => binding_set_bridge
      procedure :: add_step => binding_add_step
   end type CallbackMethodBinding

   interface CallbackMethodBinding
      module procedure new_CallbackMethodBinding
   end interface CallbackMethodBinding

contains

   function new_CallbackMethodBinding(method_node_id) result(binding)
      type(NodeId), intent(in) :: method_node_id
      type(CallbackMethodBinding) :: binding

      binding%method_node_id = method_node_id
   end function new_CallbackMethodBinding

   function binding_get_method_node_id(this) result(method_node_id)
      class(CallbackMethodBinding), intent(in) :: this
      type(NodeId) :: method_node_id

      method_node_id = this%method_node_id
   end function binding_get_method_node_id

   subroutine binding_set_bridge(this, bridge)
      class(CallbackMethodBinding), intent(inout) :: this
      type(CallbackMemberBridge), pointer, intent(in) :: bridge

      this%bridge => bridge
      if (allocated(this%step_index)) deallocate(this%step_index)
      if (allocated(this%step_back)) deallocate(this%step_back)
      if (allocated(this%step_forward)) deallocate(this%step_forward)
      allocate(this%step_index(0), this%step_back(0), this%step_forward(0))
   end subroutine binding_set_bridge

   subroutine binding_add_step(this, index, back_first, forward_after)
      class(CallbackMethodBinding), intent(inout) :: this
      integer, intent(in) :: index
      logical, intent(in) :: back_first
      logical, intent(in) :: forward_after

      this%step_index = [this%step_index, index]
      this%step_back = [this%step_back, back_first]
      this%step_forward = [this%step_forward, forward_after]
   end subroutine binding_add_step

end module mapl_CallbackMethodBinding_mod
