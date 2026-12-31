#include "MAPL.h"

!------------------------------------------------------------------------------
! CallbackMethodBinding: the method-level binding record connecting one
! callback method's invocation to the graph structure it operates on
! (spec/15-callbacks.md). It is one of the metadata
! concepts of 15-callbacks.md sec 15.2; the other, CallbackMethodAttachment,
! reuses StateMethodInvocation instead of adding a new type.
!
! Stores the invoked MethodGraphNode's own NodeId (the caller is
! responsible for having registered that node, with a
! StateMethodInvocation adapter attached, in the destination component's
! own ComponentGraph). A member the Invoker uses in place records nothing
! else. For a member converted for the Invoker it also records, per
! converted argument this method touches, the owner's item and the
! Invoker's copy: `puts` are sent back through the put network before the
! Handler's procedure (access in/inout), `gets` are pulled through the
! forward network after it (access out/inout). The put network is shared by
! every method of the member. An argument whose return is a delta (a
! regridded one) and that is sent back also has a snapshot item: the
! Invoker's copy as it was last handed over, which the put subtracts so only
! the Invoker's change reaches the owner.
!------------------------------------------------------------------------------
module mapl_CallbackMethodBinding_mod
   use mapl_NodeId_mod, only: NodeId
   use mapl_DependencyNetworkId_mod, only: DependencyNetworkId
   implicit none(type, external)
   private

   public :: CallbackMethodBinding
   public :: CallbackConvertedArgument

   type :: CallbackConvertedArgument
      character(:), allocatable :: name
      type(NodeId) :: owner_item_id
      type(NodeId) :: invoker_item_id
      ! Valid only for an argument with a delta return that is sent back.
      type(NodeId) :: snapshot_item_id
      logical :: delta_return = .false.
   end type CallbackConvertedArgument

   type :: CallbackMethodBinding
      private
      type(NodeId) :: method_node_id
      type(DependencyNetworkId) :: put_network_id
      type(CallbackConvertedArgument), allocatable :: puts(:)
      type(CallbackConvertedArgument), allocatable :: gets(:)
   contains
      procedure :: get_method_node_id => binding_get_method_node_id
      procedure :: set_put_network_id => binding_set_put_network_id
      procedure :: get_put_network_id => binding_get_put_network_id
      procedure :: add_put => binding_add_put
      procedure :: add_get => binding_add_get
      procedure :: num_puts => binding_num_puts
      procedure :: num_gets => binding_num_gets
      procedure :: get_put => binding_get_put
      procedure :: get_get => binding_get_get
   end type CallbackMethodBinding

   interface CallbackMethodBinding
      module procedure new_CallbackMethodBinding
   end interface CallbackMethodBinding

contains

   function new_CallbackMethodBinding(method_node_id) result(binding)
      type(NodeId), intent(in) :: method_node_id
      type(CallbackMethodBinding) :: binding

      binding%method_node_id = method_node_id
      allocate(binding%puts(0), binding%gets(0))
   end function new_CallbackMethodBinding

   function binding_get_method_node_id(this) result(method_node_id)
      class(CallbackMethodBinding), intent(in) :: this
      type(NodeId) :: method_node_id

      method_node_id = this%method_node_id
   end function binding_get_method_node_id

   subroutine binding_set_put_network_id(this, network_id)
      class(CallbackMethodBinding), intent(inout) :: this
      type(DependencyNetworkId), intent(in) :: network_id

      this%put_network_id = network_id
   end subroutine binding_set_put_network_id

   ! Invalid when no argument of the member is sent back.
   function binding_get_put_network_id(this) result(network_id)
      class(CallbackMethodBinding), intent(in) :: this
      type(DependencyNetworkId) :: network_id

      network_id = this%put_network_id
   end function binding_get_put_network_id

   subroutine binding_add_put(this, argument)
      class(CallbackMethodBinding), intent(inout) :: this
      type(CallbackConvertedArgument), intent(in) :: argument

      call append(this%puts, argument)
   end subroutine binding_add_put

   subroutine binding_add_get(this, argument)
      class(CallbackMethodBinding), intent(inout) :: this
      type(CallbackConvertedArgument), intent(in) :: argument

      call append(this%gets, argument)
   end subroutine binding_add_get

   integer function binding_num_puts(this) result(n)
      class(CallbackMethodBinding), intent(in) :: this

      n = 0
      if (allocated(this%puts)) n = size(this%puts)
   end function binding_num_puts

   integer function binding_num_gets(this) result(n)
      class(CallbackMethodBinding), intent(in) :: this

      n = 0
      if (allocated(this%gets)) n = size(this%gets)
   end function binding_num_gets

   function binding_get_put(this, i) result(argument)
      class(CallbackMethodBinding), intent(in) :: this
      integer, intent(in) :: i
      type(CallbackConvertedArgument) :: argument

      argument = this%puts(i)
   end function binding_get_put

   function binding_get_get(this, i) result(argument)
      class(CallbackMethodBinding), intent(in) :: this
      integer, intent(in) :: i
      type(CallbackConvertedArgument) :: argument

      argument = this%gets(i)
   end function binding_get_get

   ! Element by element: no array constructor on a type with an allocatable
   ! component (classic ifort).
   subroutine append(arguments, argument)
      type(CallbackConvertedArgument), allocatable, &
           intent(inout) :: arguments(:)
      type(CallbackConvertedArgument), intent(in) :: argument

      type(CallbackConvertedArgument), allocatable :: grown(:)
      integer :: k, n

      n = 0
      if (allocated(arguments)) n = size(arguments)
      allocate(grown(n + 1))
      do k = 1, n
         grown(k) = arguments(k)
      end do
      grown(n + 1) = argument
      call move_alloc(grown, arguments)
   end subroutine append

end module mapl_CallbackMethodBinding_mod
