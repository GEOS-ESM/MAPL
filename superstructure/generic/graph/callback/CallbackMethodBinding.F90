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
   implicit none(type, external)
   private

   public :: CallbackMethodBinding

   type :: CallbackMethodBinding
      private
      type(NodeId) :: method_node_id
   contains
      procedure :: get_method_node_id => binding_get_method_node_id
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

end module mapl_CallbackMethodBinding_mod
