#include "MAPL.h"

! The NUOPC boundary of a MAPL component run under NUOPC.
!
! The MAPL hierarchy below the top-level MAPL component is opaque to NUOPC:
! the boundary is declared, not inferred. It is the component's own declared
! Field imports and exports and the child exports it re-exports. MAPL finds
! it, and gives its Fields, through the external-boundary interface of
! mapl_generic_api (MAPL_External*); this module adds only what is specific
! to NUOPC: advertising and realizing those Fields in NUOPC states. It uses no
! generic-layer internals.
!
! Used when the graph mode is GRAPH; NuopcRegistryBoundary.F90 is the path
! for the legacy registry.
module mapl_NuopcBoundary_mod
   use esmf
   use NUOPC, only: NUOPC_Advertise, NUOPC_Realize, NUOPC_GetStateMemberLists
   use mapl_generic_api, only: MAPL_ExternalGetFieldNames, MAPL_ExternalGetFieldMetadata
   use mapl_generic_api, only: MAPL_ExternalGetField
   use gFTL2_StringVector, only: StringVector
   use mapl_ErrorHandling_mod
   implicit none(type,external)
   private

   public :: advertise_boundary_fields
   public :: realize_boundary_fields

contains

   ! Advertises the boundary Fields of one state intent of the MAPL component
   ! (its outer GridComp) in nuopc_state, with their standard names and
   ! units. Fails for an import that a descendant needs, that nothing inside
   ! provides, and that the component did not declare.
   subroutine advertise_boundary_fields(gridcomp, nuopc_state, state_intent, rc)
      type(ESMF_GridComp), intent(inout) :: gridcomp
      type(ESMF_State), intent(inout) :: nuopc_state
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      type(StringVector) :: names
      character(len=:), allocatable :: standard_name, units

      call MAPL_ExternalGetFieldNames(gridcomp, state_intent, names, _RC)
      do i = 1, names%size()
         call MAPL_ExternalGetFieldMetadata(gridcomp, state_intent, names%of(i), standard_name, units, _RC)
         call NUOPC_Advertise(nuopc_state, StandardName=standard_name, Units=units, &
              name=names%of(i), _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine advertise_boundary_fields

   ! Realizes every item advertised in nuopc_state with the MAPL component's
   ! Field of the same name. The memory is MAPL's, so connectors read and
   ! write MAPL's data directly.
   subroutine realize_boundary_fields(gridcomp, nuopc_state, state_intent, rc)
      type(ESMF_GridComp), intent(inout) :: gridcomp
      type(ESMF_State), intent(inout) :: nuopc_state
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      character(len=ESMF_MAXSTR), pointer :: item_names(:)
      type(ESMF_Field) :: field

      item_names => null()
      call NUOPC_GetStateMemberLists(nuopc_state, itemNameList=item_names, _RC)
      ! NUOPC leaves the list unassociated for an empty state.
      _RETURN_UNLESS(associated(item_names))

      do i = 1, size(item_names)
         call MAPL_ExternalGetField(gridcomp, state_intent, trim(item_names(i)), field, _RC)
         call NUOPC_Realize(nuopc_state, field, _RC)
      end do

      deallocate(item_names)
      _RETURN(_SUCCESS)
   end subroutine realize_boundary_fields

end module mapl_NuopcBoundary_mod
