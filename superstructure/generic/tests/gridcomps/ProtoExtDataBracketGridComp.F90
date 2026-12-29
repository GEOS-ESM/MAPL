#include "MAPL.h"
! See external setservices() procedure at end of file

! A provider shaped like ExtData: one BRACKET export declared with no
! geometry, and no geometry on the component. The export's geom, units,
! typekind, stagger and regrid method are recorded on the bundle in its own
! INIT_REALIZE_PROVIDED phase, as a file reader would once it has opened the
! file. By default that is the case with no vertical coordinate (no ungridded
! dims, no vgrid). setservices_3d is a 3-D file variable: it also records a
! Basic vertical grid with its level count and a centered stagger, as the
! SIMPLE_COORD branch of ExtData does. setservices_ungridded is a 2-D
! variable with one more file dimension, recorded as ungridded dims. (Both
! at once would be a rank-4 field, which the regridder's dynamic-mask path
! does not slice.) Every variant marks the dims and the stagger deferred and
! records them, as ExtData does; setservices_3d also marks the vertical grid
! and orientation deferred. setservices_derived declares two such 2-D
! brackets, E1_ED and E2_ED (constants 1 and 2), and an EXPRESSION export
! E3_ED = E1_ED+E2_ED declared as ExtData declares its Derived rules (units
! '<unknown>').
! Each run clears bracket_updated; only a step that "reads the file" fills
! the members and sets the weights and the flag.
module ProtoExtDataBracketGridComp
   use mapl_Generic_mod
   use mapl_VerticalStaggerLoc_mod, only: VERTICAL_STAGGER_NONE, VERTICAL_STAGGER_CENTER
   use mapl_ErrorHandling_mod
   use mapl_Generic_api, only: mapl_GridCompAddSpec, mapl_GridCompSetEntryPoint, &
        mapl_DeferredCharacteristics, mapl_DEFERRED_UNGRIDDED_DIMS, mapl_DEFERRED_VERTICAL_GRID, &
        mapl_DEFERRED_VERTICAL_STAGGER, mapl_DEFERRED_VERTICAL_ALIGNMENT
   use mapl_StateItem_mod, only: MAPL_STATEITEM_BRACKET, MAPL_STATEITEM_EXPRESSION
   use mapl_field_bundle_api, only: MAPL_FieldBundleGet, MAPL_FieldBundleSet
   use mapl_geom_api, only: mapl_get_geom_manager, mapl_GeomManager, mapl_MaplGeom
   use mapl_regridder_mgr_api, only: mapl_generate_esmf_regrid_param, &
        mapl_regrid_method_string_to_int, mapl_EsmfRegridderParam
   use mapl_FieldPointerUtilities_mod, only: assign_fptr
   use mapl_esmf_api, only: mapl_UngriddedDims
   use mapl_vertical_grid_api, only: mapl_VerticalGrid, mapl_VerticalGridManager, &
        mapl_get_vertical_grid_manager, mapl_BasicVerticalGridSpec
   use esmf
   implicit none(type,external)
   private

   public :: setservices
   public :: setservices_3d
   public :: setservices_ungridded
   public :: setservices_derived

   integer, parameter :: NUM_LEVELS = 3
   integer, parameter :: UNGRIDDED_EXTENT = 2

   integer, parameter :: VARIANT_PLAIN = 0
   integer, parameter :: VARIANT_3D = 1
   integer, parameter :: VARIANT_UNGRIDDED = 2
   integer, parameter :: VARIANT_DERIVED = 3
   ! One component instance per process: a second instance with another
   ! variant would overwrite this.
   integer, save :: variant = VARIANT_PLAIN

   ! Distinct finite values: the default member fill is a signalling NaN,
   ! which a debug build traps when the regrid reads it.
   real, parameter :: MEMBER_VALUE = 3.
   real, parameter :: E1_VALUE = 1.
   real, parameter :: E2_VALUE = 2.

   ! Runs since setservices; the bracket is updated on the odd ones.
   integer, save :: run_count = 0

contains

   subroutine setservices(gc, rc)
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      run_count = 0
      variant = VARIANT_PLAIN
      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_INITIALIZE, init_realize_provided, &
           phase_name='GENERIC::INIT_REALIZE_PROVIDED', _RC)
      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_RUN, run, phase_name="run", _RC)

      call mapl_GridCompAddSpec(gc, short_name='E_ED', &
           state_intent=ESMF_STATEINTENT_EXPORT, &
           itemtype=MAPL_STATEITEM_BRACKET, &
           bracket_size=2, fill_value=0.0, &
           deferred=MAPL_DeferredCharacteristics([MAPL_DEFERRED_UNGRIDDED_DIMS, MAPL_DEFERRED_VERTICAL_STAGGER]), &
           _RC)

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices

   subroutine setservices_3d(gc, rc)
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      run_count = 0
      variant = VARIANT_3D
      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_INITIALIZE, &
           init_realize_provided, &
           phase_name='GENERIC::INIT_REALIZE_PROVIDED', _RC)
      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_RUN, run, &
           phase_name="run", _RC)

      call mapl_GridCompAddSpec(gc, short_name='E_ED', &
           state_intent=ESMF_STATEINTENT_EXPORT, &
           itemtype=MAPL_STATEITEM_BRACKET, &
           bracket_size=2, fill_value=0.0, &
           deferred= &
           MAPL_DeferredCharacteristics([ &
                MAPL_DEFERRED_UNGRIDDED_DIMS, MAPL_DEFERRED_VERTICAL_STAGGER, &
                MAPL_DEFERRED_VERTICAL_GRID, MAPL_DEFERRED_VERTICAL_ALIGNMENT]), &
           _RC)

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices_3d

   subroutine setservices_ungridded(gc, rc)
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      call setservices(gc, _RC)
      variant = VARIANT_UNGRIDDED

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices_ungridded

   subroutine setservices_derived(gc, rc)
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      run_count = 0
      variant = VARIANT_DERIVED
      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_INITIALIZE, init_realize_provided, &
           phase_name='GENERIC::INIT_REALIZE_PROVIDED', _RC)
      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_RUN, run, phase_name="run", _RC)

      call mapl_GridCompAddSpec(gc, short_name='E1_ED', &
           state_intent=ESMF_STATEINTENT_EXPORT, &
           itemtype=MAPL_STATEITEM_BRACKET, &
           bracket_size=2, fill_value=0.0, &
           deferred=MAPL_DeferredCharacteristics([MAPL_DEFERRED_UNGRIDDED_DIMS, MAPL_DEFERRED_VERTICAL_STAGGER]), &
           _RC)
      call mapl_GridCompAddSpec(gc, short_name='E2_ED', &
           state_intent=ESMF_STATEINTENT_EXPORT, &
           itemtype=MAPL_STATEITEM_BRACKET, &
           bracket_size=2, fill_value=0.0, &
           deferred=MAPL_DeferredCharacteristics([MAPL_DEFERRED_UNGRIDDED_DIMS, MAPL_DEFERRED_VERTICAL_STAGGER]), &
           _RC)
      call mapl_GridCompAddSpec(gc, short_name='E3_ED', &
           state_intent=ESMF_STATEINTENT_EXPORT, &
           itemtype=MAPL_STATEITEM_EXPRESSION, &
           expression='E1_ED+E2_ED', units='<unknown>', _RC)

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices_derived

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
      class(mapl_VerticalGrid), pointer :: vertical_grid
      type(mapl_VerticalGridManager), pointer :: vgrid_manager

      hconfig = ESMF_HConfigCreate(content='{class: latlon, im_world: 12, jm_world: 13, ' // &
           'pole: PC, dateline: DC}', _RC)
      geom_mgr => mapl_get_geom_manager()
      mapl_geom => geom_mgr%get_mapl_geom(hconfig, _RC)
      geom = mapl_geom%get_geom()
      call ESMF_HConfigDestroy(hconfig, _RC)

      regridder_param = mapl_generate_esmf_regrid_param( &
           mapl_regrid_method_string_to_int('CONSERVE'), ESMF_TYPEKIND_R4, _RC)
      regridder_param_info = regridder_param%make_info(_RC)

      if (variant == VARIANT_DERIVED) then
         call ESMF_StateGet(exportState, itemName='E1_ED', fieldBundle=bundle, _RC)
         call MAPL_FieldBundleSet(bundle, geom=geom, units='<unknown>', &
              ungridded_dims=mapl_UngriddedDims(), &
              typekind=ESMF_TYPEKIND_R4, vert_staggerloc=VERTICAL_STAGGER_NONE, &
              regridder_param_info=regridder_param_info, _RC)
         call ESMF_StateGet(exportState, itemName='E2_ED', fieldBundle=bundle, _RC)
         call MAPL_FieldBundleSet(bundle, geom=geom, units='<unknown>', &
              ungridded_dims=mapl_UngriddedDims(), &
              typekind=ESMF_TYPEKIND_R4, vert_staggerloc=VERTICAL_STAGGER_NONE, &
              regridder_param_info=regridder_param_info, _RC)
         _RETURN(ESMF_SUCCESS)
      end if

      call ESMF_StateGet(exportState, itemName='E_ED', fieldBundle=bundle, _RC)
      if (variant == VARIANT_3D) then
         vgrid_manager => mapl_get_vertical_grid_manager()
         vertical_grid => vgrid_manager%create_grid(mapl_BasicVerticalGridSpec(num_levels=NUM_LEVELS), _RC)
         call MAPL_FieldBundleSet(bundle, geom=geom, units='<unknown>', &
              ungridded_dims=mapl_UngriddedDims(), &
              typekind=ESMF_TYPEKIND_R4, vgrid=vertical_grid, &
              vert_staggerloc=VERTICAL_STAGGER_CENTER, &
              regridder_param_info=regridder_param_info, _RC)
      else if (variant == VARIANT_UNGRIDDED) then
         call MAPL_FieldBundleSet(bundle, geom=geom, units='<unknown>', &
              ungridded_dims=mapl_UngriddedDims([UNGRIDDED_EXTENT]), &
              typekind=ESMF_TYPEKIND_R4, vert_staggerloc=VERTICAL_STAGGER_NONE, &
              regridder_param_info=regridder_param_info, _RC)
      else
         call MAPL_FieldBundleSet(bundle, geom=geom, units='<unknown>', &
              ungridded_dims=mapl_UngriddedDims(), &
              typekind=ESMF_TYPEKIND_R4, vert_staggerloc=VERTICAL_STAGGER_NONE, &
              regridder_param_info=regridder_param_info, _RC)
      end if

      _RETURN(ESMF_SUCCESS)
      _UNUSED_DUMMY(gc)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(clock)
   end subroutine init_realize_provided

   subroutine update_bracket(exportState, name, value, rc)
      type(ESMF_State) :: exportState
      character(len=*), intent(in) :: name
      real, intent(in) :: value
      integer, intent(out) :: rc

      integer :: status
      integer :: i
      type(ESMF_FieldBundle) :: bundle
      type(ESMF_Field), allocatable :: members(:)
      real(ESMF_KIND_R4), pointer :: fptr(:)

      call ESMF_StateGet(exportState, itemName=name, fieldBundle=bundle, _RC)
      call MAPL_FieldBundleSet(bundle, bracket_updated=.false., _RC)
      if (mod(run_count, 2) == 1) then
         call MAPL_FieldBundleGet(bundle, fieldList=members, _RC)
         do i = 1, size(members)
            call assign_fptr(members(i), fptr, _RC)
            fptr = value
         end do
         call MAPL_FieldBundleSet(bundle, interpolation_weights=[0., 1., 0.5], &
              bracket_updated=.true., _RC)
      end if

      _RETURN(ESMF_SUCCESS)
   end subroutine update_bracket

   subroutine run(gc, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gc
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      integer :: status

      run_count = run_count + 1
      if (variant == VARIANT_DERIVED) then
         call update_bracket(exportState, 'E1_ED', E1_VALUE, _RC)
         call update_bracket(exportState, 'E2_ED', E2_VALUE, _RC)
      else
         call update_bracket(exportState, 'E_ED', MEMBER_VALUE, _RC)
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

subroutine setServices_3d(gc, rc)
   use esmf, only: ESMF_GridComp
   use esmf, only: ESMF_SUCCESS
   use mapl_ErrorHandling_mod
   use ProtoExtDataBracketGridComp, only: inner_setservices_3d => setservices_3d
   type(ESMF_GridComp) :: gc
   integer, intent(out) :: rc

   integer :: status

   call inner_setservices_3d(gc, _RC)

   _RETURN(ESMF_SUCCESS)
end subroutine setServices_3d

subroutine setServices_ungridded(gc, rc)
   use esmf, only: ESMF_GridComp
   use esmf, only: ESMF_SUCCESS
   use mapl_ErrorHandling_mod
   use ProtoExtDataBracketGridComp, only: inner_setservices_ungridded => setservices_ungridded
   type(ESMF_GridComp) :: gc
   integer, intent(out) :: rc

   integer :: status

   call inner_setservices_ungridded(gc, _RC)

   _RETURN(ESMF_SUCCESS)
end subroutine setServices_ungridded

subroutine setServices_derived(gc, rc)
   use esmf, only: ESMF_GridComp
   use esmf, only: ESMF_SUCCESS
   use mapl_ErrorHandling_mod
   use ProtoExtDataBracketGridComp, only: inner_setservices_derived => setservices_derived
   type(ESMF_GridComp) :: gc
   integer, intent(out) :: rc

   integer :: status

   call inner_setservices_derived(gc, _RC)

   _RETURN(ESMF_SUCCESS)
end subroutine setServices_derived
