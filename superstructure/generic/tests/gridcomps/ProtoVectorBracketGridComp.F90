#include "MAPL.h"
! See external setservices() procedure at end of file

! A user gridcomp with one VECTORBRACKET export of four members, ordered
! (u0, v0, u1, v1). YAML cannot declare a vector bracket, so it is declared
! here with MAPL_GridCompAddSpec. Member i holds the constant i, so a
! time-interpolated component c reads members (c, c+2) and yields
! (c + (c+2))/2: u = 2, v = 3 with weights [0, 1, 0.5].
module ProtoVectorBracketGridComp
   use mapl_Generic_mod
   use mapl_VerticalStaggerLoc_mod
   use mapl_ErrorHandling_mod
   use mapl_Generic_api, only: mapl_GridCompAddSpec
   use mapl_StateItem_mod, only: MAPL_STATEITEM_VECTORBRACKET
   use mapl_field_bundle_api, only: MAPL_FieldBundleGet, MAPL_FieldBundleSet
   use mapl_FieldPointerUtilities_mod, only: assign_fptr
   use esmf
   implicit none(type,external)
   private

   public :: setservices

contains

   subroutine setservices(gc, rc)
      use mapl_Generic_api, only: MAPL_GridCompSetEntryPoint
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_RUN, run, phase_name="run", _RC)

      call mapl_GridCompAddSpec(gc, short_name='uv', &
           state_intent=ESMF_STATEINTENT_EXPORT, &
           itemtype=MAPL_STATEITEM_VECTORBRACKET, &
           bracket_size=4, &
           dims='xy', &
           vertical_stagger=VERTICAL_STAGGER_NONE, &
           standard_name='(eastward,northward) horizontal velocity', &
           units='m s-1', _RC)

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices

   subroutine run(gc, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gc
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      integer :: status
      integer :: i
      type(ESMF_FieldBundle) :: bundle
      type(ESMF_Field), allocatable :: members(:)
      type(ESMF_TypeKind_Flag) :: typekind
      real(ESMF_KIND_R4), pointer :: fptr_r4(:)
      real(ESMF_KIND_R8), pointer :: fptr_r8(:)

      call ESMF_StateGet(exportState, itemName='uv', fieldBundle=bundle, _RC)

      call MAPL_FieldBundleGet(bundle, fieldList=members, typekind=typekind, _RC)
      do i = 1, size(members)
         if (typekind == ESMF_TYPEKIND_R4) then
            call assign_fptr(members(i), fptr_r4, _RC)
            fptr_r4 = real(i, kind=ESMF_KIND_R4)
         else if (typekind == ESMF_TYPEKIND_R8) then
            call assign_fptr(members(i), fptr_r8, _RC)
            fptr_r8 = real(i, kind=ESMF_KIND_R8)
         else
            _FAIL('unsupported vector bracket typekind')
         end if
      end do

      call MAPL_FieldBundleSet(bundle, interpolation_weights=[0., 1., 0.5], &
           bracket_updated=.true., _RC)

      _RETURN(ESMF_SUCCESS)
      _UNUSED_DUMMY(gc)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
      _UNUSED_DUMMY(clock)
   end subroutine run

end module ProtoVectorBracketGridComp

subroutine setServices(gc, rc)
   use esmf, only: ESMF_GridComp
   use esmf, only: ESMF_SUCCESS
   use mapl_ErrorHandling_mod
   use ProtoVectorBracketGridComp, only: inner_setservices => setServices
   type(ESMF_GridComp) :: gc
   integer, intent(out) :: rc

   integer :: status

   call inner_setservices(gc, _RC)

   _RETURN(ESMF_SUCCESS)
end subroutine setServices
