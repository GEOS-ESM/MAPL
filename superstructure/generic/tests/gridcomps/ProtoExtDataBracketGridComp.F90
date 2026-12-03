#include "MAPL.h"
! See external setservices() procedure at end of file

! A provider shaped like ExtData: one BRACKET export declared with no
! geometry, and no geometry on the component. The export's geom, units,
! typekind, stagger and regrid method are recorded on the bundle in its own
! INIT_REALIZE_PROVIDED phase, as a file reader would once it has opened the
! file (the case with no vertical coordinate: no ungridded dims, no vgrid).
! Each run clears bracket_updated; only a step that "reads the file" fills
! the members and sets the weights and the flag.
module ProtoExtDataBracketGridComp
   use mapl_Generic_mod
   use mapl_VerticalStaggerLoc_mod, only: VERTICAL_STAGGER_NONE
   use mapl_ErrorHandling_mod
   use mapl_Generic_api, only: mapl_GridCompAddSpec, mapl_GridCompSetEntryPoint
   use mapl_StateItem_mod, only: MAPL_STATEITEM_BRACKET
   use mapl_field_bundle_api, only: MAPL_FieldBundleGet, MAPL_FieldBundleSet
   use mapl_geom_api, only: mapl_get_geom_manager, mapl_GeomManager, mapl_MaplGeom
   use mapl_regridder_mgr_api, only: mapl_generate_esmf_regrid_param, &
        mapl_regrid_method_string_to_int, mapl_EsmfRegridderParam
   use mapl_FieldPointerUtilities_mod, only: assign_fptr
   use esmf
   implicit none(type,external)
   private

   public :: setservices

   ! Distinct finite values: the default member fill is a signalling NaN,
   ! which a debug build traps when the regrid reads it.
   real, parameter :: MEMBER_VALUE = 3.

   ! Runs since setservices; the bracket is updated on the odd ones.
   integer, save :: run_count = 0

contains

   subroutine setservices(gc, rc)
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      run_count = 0
      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_INITIALIZE, init_realize_provided, &
           phase_name='GENERIC::INIT_REALIZE_PROVIDED', _RC)
      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_RUN, run, phase_name="run", _RC)

      call mapl_GridCompAddSpec(gc, short_name='E_ED', &
           state_intent=ESMF_STATEINTENT_EXPORT, &
           itemtype=MAPL_STATEITEM_BRACKET, &
           bracket_size=2, fill_value=0.0, _RC)

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices

   subroutine init_realize_provided(gc, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gc
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      integer :: status
      type(ESMF_FieldBundle) :: bundle
      type(ESMF_Geom) :: geom
      type(mapl_GeomManager), pointer :: geom_mgr
      type(mapl_MaplGeom), pointer :: mapl_geom
      type(ESMF_HConfig) :: hconfig
      type(mapl_EsmfRegridderParam) :: regridder_param
      type(ESMF_Info) :: regridder_param_info

      hconfig = ESMF_HConfigCreate(content='{class: latlon, im_world: 12, jm_world: 13, ' // &
           'pole: PC, dateline: DC}', _RC)
      geom_mgr => mapl_get_geom_manager()
      mapl_geom => geom_mgr%get_mapl_geom(hconfig, _RC)
      geom = mapl_geom%get_geom()
      call ESMF_HConfigDestroy(hconfig, _RC)

      regridder_param = mapl_generate_esmf_regrid_param( &
           mapl_regrid_method_string_to_int('CONSERVE'), ESMF_TYPEKIND_R4, _RC)
      regridder_param_info = regridder_param%make_info(_RC)

      call ESMF_StateGet(exportState, itemName='E_ED', fieldBundle=bundle, _RC)
      call MAPL_FieldBundleSet(bundle, geom=geom, units='<unknown>', &
           typekind=ESMF_TYPEKIND_R4, vert_staggerloc=VERTICAL_STAGGER_NONE, &
           regridder_param_info=regridder_param_info, _RC)

      _RETURN(ESMF_SUCCESS)
      _UNUSED_DUMMY(gc)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(clock)
   end subroutine init_realize_provided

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
      real(ESMF_KIND_R4), pointer :: fptr(:)

      call ESMF_StateGet(exportState, itemName='E_ED', fieldBundle=bundle, _RC)

      run_count = run_count + 1
      call MAPL_FieldBundleSet(bundle, bracket_updated=.false., _RC)
      if (mod(run_count, 2) == 1) then
         call MAPL_FieldBundleGet(bundle, fieldList=members, _RC)
         do i = 1, size(members)
            call assign_fptr(members(i), fptr, _RC)
            fptr = MEMBER_VALUE
         end do
         call MAPL_FieldBundleSet(bundle, interpolation_weights=[0., 0.5, 0.5], &
              bracket_updated=.true., _RC)
      end if

      _RETURN(ESMF_SUCCESS)
      _UNUSED_DUMMY(gc)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(clock)
   end subroutine run

end module ProtoExtDataBracketGridComp

subroutine setServices(gc, rc)
   use esmf, only: ESMF_GridComp
   use esmf, only: ESMF_SUCCESS
   use mapl_ErrorHandling_mod
   use ProtoExtDataBracketGridComp, only: inner_setservices => setServices
   type(ESMF_GridComp) :: gc
   integer, intent(out) :: rc

   integer :: status

   call inner_setservices(gc, _RC)

   _RETURN(ESMF_SUCCESS)
end subroutine setServices
