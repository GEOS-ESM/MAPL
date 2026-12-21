#include "MAPL.h"

module mapl_TimeInterpolateTransform_mod
   use mapl_TransformId_mod
   use mapl_ExtensionTransform_mod
   use mapl_regridder_mgr
   use mapl_field_bundle_api
   use mapl_InfoUtilities_mod
   use mapl_StateItem_mod
   use mapl_FieldUtils
   use MAPL_Constants, only: MAPL_UNDEFINED_REAL, MAPL_UNDEFINED_REAL64
   use mapl_ErrorHandling_mod
   use esmf

   implicit none(type,external)
   private

   public :: TimeInterpolateTransform

   type, extends(ExtensionTransform) :: TimeInterpolateTransform
   contains
      procedure :: initialize
      procedure :: update
      procedure :: get_transformId
   end type TimeInterpolateTransform

contains

   subroutine initialize(this, importState, exportState, clock, rc)
      class(TimeInterpolateTransform), intent(inout) :: this
      type(ESMF_State)      :: importState
      type(ESMF_State)      :: exportState
      type(ESMF_Clock)      :: clock      
      integer, optional, intent(out) :: rc

      ! noop

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(this)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
      _UNUSED_DUMMY(clock)
   end subroutine initialize

   subroutine update(this, importState, exportState, clock, rc)
      class(TimeInterpolateTransform), intent(inout) :: this
      type(ESMF_State)      :: importState
      type(ESMF_State)      :: exportState
      type(ESMF_Clock)      :: clock      
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_StateItem_Flag) :: itemType
      type(ESMF_FieldBundle) :: bundle_in
      type(ESMF_Field) :: field_out
      type(ESMF_FieldBundle) :: bundle_out
      type(ESMF_TypeKind_Flag) :: typekind
      type(ESMF_Field), allocatable :: field_list(:)

      call ESMF_StateGet(importState, COUPLER_IMPORT_NAME, itemType=itemType, _RC)
      _ASSERT(itemType == ESMF_STATEITEM_FIELDBUNDLE, 'Expected FieldBundle in importState.')

      call ESMF_StateGet(exportState, COUPLER_EXPORT_NAME, itemType=itemType, _RC)
      _ASSERT(itemType == ESMF_STATEITEM_FIELD .or. itemType == MAPL_STATEITEM_FIELDBUNDLE, 'Expected Field or Vector in exportState.')

      call ESMF_StateGet(importState, itemName=COUPLER_IMPORT_NAME, fieldbundle=bundle_in, _RC)
      if (itemType == ESMF_STATEITEM_FIELD) then
         call ESMF_StateGet(exportState, itemName=COUPLER_EXPORT_NAME, field=field_out, _RC)
         call ESMF_FieldGet(field_out, typekind=typekind, _RC)
      else if (itemType == ESMF_STATEITEM_FIELDBUNDLE) then
         call ESMF_StateGet(exportState, itemName=COUPLER_EXPORT_NAME,fieldbundle=bundle_out, _RC)
         call MAPL_FieldBundleGet(bundle_out, fieldList=field_list, _RC)
         call ESMF_FieldGet(field_list(1), typekind=typekind, _RC)
      end if

      if (itemType ==ESMF_STATEITEM_FIELD) then
         if (typekind == ESMF_TYPEKIND_R4) then
            call run_r4(bundle_in, field_out, _RC)
            _RETURN(_SUCCESS)
         end if

         if (typekind == ESMF_TYPEKIND_R8) then
            call run_r8(bundle_in, field_out, _RC)
            _RETURN(_SUCCESS)
         end if
      else if (itemType == ESMF_STATEITEM_FIELDBUNDLE) then
         if (typekind == ESMF_TYPEKIND_R4) then
            call run_r4_vector(bundle_in, bundle_out, _RC)
            _RETURN(_SUCCESS)
         end if

         if (typekind == ESMF_TYPEKIND_R8) then
            call run_r8_vector(bundle_in, bundle_out, _RC)
            _RETURN(_SUCCESS)
         end if
      end if
      
      _FAIL('unexpected typekind')

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(this)
      _UNUSED_DUMMY(clock)
   end subroutine update

   ! interpolation_weights are [offset, scale, alpha]. Scalar brackets hold
   ! [left, right]; vector brackets hold [u_left, v_left, u_right, v_right].
   subroutine run_r4(bundle_in, field_out, rc)
      type(ESMF_FieldBundle), intent(in) :: bundle_in
      type(ESMF_Field), intent(inout) :: field_out
      integer, optional, intent(out) :: rc

      integer :: status
      real(kind=ESMF_KIND_R4), pointer :: y(:), xl(:), xr(:)
      real(kind=ESMF_KIND_R4), allocatable :: weights(:)
      type(ESMF_Field), allocatable :: fieldList(:)

      call MAPL_FieldBundleGet(bundle_in, fieldList=fieldList, interpolation_weights=weights, _RC)
      _ASSERT(size(weights) == 3, 'expected weights [offset, scale, alpha]')
      _ASSERT(size(fieldList) == 2, 'expected 2 bracket fields')
      call assign_fptr(field_out, y, _RC)
      call assign_fptr(fieldList(1), xl, _RC)
      call assign_fptr(fieldList(2), xr, _RC)
      call interp_r4(y, xl, xr, weights)

      _RETURN(_SUCCESS)
   end subroutine run_r4

   subroutine run_r8(bundle_in, field_out, rc)
      type(ESMF_FieldBundle), intent(in) :: bundle_in
      type(ESMF_Field), intent(inout) :: field_out
      integer, optional, intent(out) :: rc

      integer :: status
      real(kind=ESMF_KIND_R8), pointer :: y(:), xl(:), xr(:)
      real(kind=ESMF_KIND_R4), allocatable :: weights(:)
      type(ESMF_Field), allocatable :: fieldList(:)

      call MAPL_FieldBundleGet(bundle_in, fieldList=fieldList, interpolation_weights=weights, _RC)
      _ASSERT(size(weights) == 3, 'expected weights [offset, scale, alpha]')
      _ASSERT(size(fieldList) == 2, 'expected 2 bracket fields')
      call assign_fptr(field_out, y, _RC)
      call assign_fptr(fieldList(1), xl, _RC)
      call assign_fptr(fieldList(2), xr, _RC)
      call interp_r8(y, xl, xr, weights)

      _RETURN(_SUCCESS)
   end subroutine run_r8

   ! Vector bracket field order: [u_left, v_left, u_right, v_right]
   subroutine run_r4_vector(bundle_in, bundle_out, rc)
      type(ESMF_FieldBundle), intent(in) :: bundle_in
      type(ESMF_FieldBundle), intent(inout) :: bundle_out
      integer, optional, intent(out) :: rc

      integer :: status, c
      real(kind=ESMF_KIND_R4), pointer :: y(:), xl(:), xr(:)
      real(kind=ESMF_KIND_R4), allocatable :: weights(:)
      type(ESMF_Field), allocatable :: fieldList_in(:), fieldList_out(:)

      call MAPL_FieldBundleGet(bundle_in, fieldList=fieldList_in, interpolation_weights=weights, _RC)
      call MAPL_FieldBundleGet(bundle_out, fieldList=fieldList_out, _RC)
      _ASSERT(size(weights) == 3, 'expected weights [offset, scale, alpha]')
      _ASSERT(size(fieldList_in) == 4, 'expected 4 vector bracket fields')
      do c = 1, 2
         call assign_fptr(fieldList_out(c), y, _RC)
         call assign_fptr(fieldList_in(c), xl, _RC)
         call assign_fptr(fieldList_in(c+2), xr, _RC)
         call interp_r4(y, xl, xr, weights)
      end do

      _RETURN(_SUCCESS)
   end subroutine run_r4_vector

   subroutine run_r8_vector(bundle_in, bundle_out, rc)
      type(ESMF_FieldBundle), intent(in) :: bundle_in
      type(ESMF_FieldBundle), intent(inout) :: bundle_out
      integer, optional, intent(out) :: rc

      integer :: status, c
      real(kind=ESMF_KIND_R8), pointer :: y(:), xl(:), xr(:)
      real(kind=ESMF_KIND_R4), allocatable :: weights(:)
      type(ESMF_Field), allocatable :: fieldList_in(:), fieldList_out(:)

      call MAPL_FieldBundleGet(bundle_in, fieldList=fieldList_in, interpolation_weights=weights, _RC)
      call MAPL_FieldBundleGet(bundle_out, fieldList=fieldList_out, _RC)
      _ASSERT(size(weights) == 3, 'expected weights [offset, scale, alpha]')
      _ASSERT(size(fieldList_in) == 4, 'expected 4 vector bracket fields')
      do c = 1, 2
         call assign_fptr(fieldList_out(c), y, _RC)
         call assign_fptr(fieldList_in(c), xl, _RC)
         call assign_fptr(fieldList_in(c+2), xr, _RC)
         call interp_r8(y, xl, xr, weights)
      end do

      _RETURN(_SUCCESS)
   end subroutine run_r8_vector

   ! y = (xl + alpha*(xr - xl))*scale + offset, same order of operations as
   ! MAPL2 ExtDataBracket%interpolate_to_time:
   !  - alpha == 0: copy the left bracket only. The right bracket is not
   !    read, so an unfilled or undefined right bracket cannot affect the
   !    result (nointerp sampling, or exactly at the left bracket time).
   !  - alpha == 1: copy the right bracket only.
   !  - otherwise: interpolate, giving MAPL_UNDEF wherever either bracket
   !    is undefined.
   ! The linear transformation is applied after interpolation and only to
   ! defined values, and is skipped entirely when it is the identity
   ! (offset 0, scale 1).
   subroutine interp_r4(y, xl, xr, weights)
      real(kind=ESMF_KIND_R4), intent(inout) :: y(:)
      real(kind=ESMF_KIND_R4), intent(in) :: xl(:), xr(:)
      real(kind=ESMF_KIND_R4), intent(in) :: weights(:)

      real(kind=ESMF_KIND_R4) :: offset, scale, alpha
      real(kind=ESMF_KIND_R4), parameter :: undef = MAPL_UNDEFINED_REAL

      offset = weights(1); scale = weights(2); alpha = weights(3)
      if (alpha == 0.0) then
         y = xl
      else if (alpha == 1.0) then
         y = xr
      else
         where (xl /= undef .and. xr /= undef)
            y = xl + alpha*(xr - xl)
         elsewhere
            y = undef
         end where
      end if
      if (offset == 0.0) then
         if (scale /= 1.0) then
            where (y /= undef) y = y*scale
         end if
      else
         where (y /= undef) y = y*scale + offset
      end if
   end subroutine interp_r4

   ! R8 version of interp_r4, using MAPL_UNDEFINED_REAL64.
   subroutine interp_r8(y, xl, xr, weights)
      real(kind=ESMF_KIND_R8), intent(inout) :: y(:)
      real(kind=ESMF_KIND_R8), intent(in) :: xl(:), xr(:)
      real(kind=ESMF_KIND_R4), intent(in) :: weights(:)

      real(kind=ESMF_KIND_R8) :: offset, scale, alpha
      real(kind=ESMF_KIND_R8), parameter :: undef = MAPL_UNDEFINED_REAL64

      offset = weights(1); scale = weights(2); alpha = weights(3)
      if (alpha == 0.0d0) then
         y = xl
      else if (alpha == 1.0d0) then
         y = xr
      else
         where (xl /= undef .and. xr /= undef)
            y = xl + alpha*(xr - xl)
         elsewhere
            y = undef
         end where
      end if
      if (offset == 0.0d0) then
         if (scale /= 1.0d0) then
            where (y /= undef) y = y*scale
         end if
      else
         where (y /= undef) y = y*scale + offset
      end if
   end subroutine interp_r8

   function get_transformId(this) result(id)
      type(TransformId) :: id
      class(TimeInterpolateTransform), intent(in) :: this

      id = TIME_INTERP_TRANSFORM_ID
      _UNUSED_DUMMY(this)
   end function get_transformId

end module mapl_TimeInterpolateTransform_mod
