#include "MAPL.h"

!------------------------------------------------------------------------------
! AuxiliaryInputResolver: turns an AuxiliaryInputRequest of a chain step into
! the NodeId of the item to bind to the step's port. Abstract so the graph
! core never sees components; the implementation lives in GraphBuilder.
!------------------------------------------------------------------------------
module mapl_AuxiliaryInputResolver_mod
   use mapl_StateItemCharacteristic_mod, only: AuxiliaryInputRequest
   use mapl_NodeId_mod, only: NodeId
   implicit none(type, external)
   private

   public :: AuxiliaryInputResolver

   type, abstract :: AuxiliaryInputResolver
   contains
      procedure(I_resolve), deferred :: resolve
   end type AuxiliaryInputResolver

   abstract interface

      ! reason is '' when node_id names the item to bind. Otherwise it says
      ! why the request cannot be met and node_id is meaningless; that is an
      ! expected outcome, so rc stays _SUCCESS. A nonzero rc is an error.
      subroutine I_resolve(this, request, node_id, reason, rc)
         import AuxiliaryInputResolver, AuxiliaryInputRequest, NodeId
         class(AuxiliaryInputResolver), intent(inout) :: this
         type(AuxiliaryInputRequest), intent(in) :: request
         type(NodeId), intent(out) :: node_id
         character(:), allocatable, intent(out) :: reason
         integer, optional, intent(out) :: rc
      end subroutine I_resolve

   end interface

end module mapl_AuxiliaryInputResolver_mod
