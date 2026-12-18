#include "MAPL.h"

!------------------------------------------------------------------------------
! VectorBracketTimeInterpolationTransform: the real Transform (mapl_Transform_mod)
! built by ItemShapeCharacteristic%build_transform for the VECTORBRACKET->VECTOR
! pairing. Time-interpolates each component of a vector bracket into the
! matching component of the VECTOR. The bracket members are ordered
! (u0, v0, u1, v1), as legacy assumes: component c is interpolated from
! members (c, c+2) with weights [offset, scale, alpha], the same arithmetic as
! BracketTimeInterpolationTransform. Same-grid only; a grid difference is
! regridded before this step.
!------------------------------------------------------------------------------
module mapl_VectorBracketTimeInterpolationTransform_mod
   use mapl_Transform_mod, only: Transform
   use mapl_PortNameGraphStateItemMap_mod, only: PortNameGraphStateItemMap
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_FieldPointerUtilities_mod, only: assign_fptr
   use mapl_field_bundle_api, only: MAPL_FieldBundleGet
   use mapl_BundleMemberSupport_mod, only: ensure_pair_output_members
   use MAPL_Constants, only: MAPL_UNDEFINED_REAL, MAPL_UNDEFINED_REAL64
   use ESMF, only: ESMF_Field, ESMF_FieldBundle, ESMF_FieldGet
   use ESMF, only: ESMF_TypeKind_Flag, ESMF_TYPEKIND_R4, ESMF_TYPEKIND_R8
   use ESMF, only: ESMF_KIND_R4, ESMF_KIND_R8
   use ESMF, only: operator(==)
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: VectorBracketTimeInterpolationTransform

   type, extends(Transform) :: VectorBracketTimeInterpolationTransform
   contains
      procedure :: compute => vector_bracket_time_interpolation_compute
   end type VectorBracketTimeInterpolationTransform

   interface VectorBracketTimeInterpolationTransform
      module procedure new_VectorBracketTimeInterpolationTransform
   end interface VectorBracketTimeInterpolationTransform

   character(*), parameter :: INPUT_PORT_NAME = 'source_field'
   character(*), parameter :: OUTPUT_PORT_NAME = 'destination_field'

contains

   function new_VectorBracketTimeInterpolationTransform() result(transform)
      type(VectorBracketTimeInterpolationTransform) :: transform

      integer :: status

      call transform%declare_input_port(INPUT_PORT_NAME, rc=status)
      call transform%declare_output_port(OUTPUT_PORT_NAME, rc=status)
   end function new_VectorBracketTimeInterpolationTransform

   subroutine vector_bracket_time_interpolation_compute(this, inputs, outputs, rc)
      class(VectorBracketTimeInterpolationTransform), intent(inout) :: this
      type(PortNameGraphStateItemMap), intent(in) :: inputs
      type(PortNameGraphStateItemMap), intent(in) :: outputs
      integer, intent(out) :: rc

      integer :: status
      type(GraphStateItem), pointer :: input_item, output_item
      type(ESMF_FieldBundle) :: input_bundle, output_bundle
      type(ESMF_Field), allocatable :: in_list(:), out_list(:)
      type(ESMF_TypeKind_Flag) :: typekind

      input_item => inputs%at(INPUT_PORT_NAME)
      _ASSERT(associated(input_item), 'VectorBracketTimeInterpolationTransform: input port not found in inputs')
      output_item => outputs%at(OUTPUT_PORT_NAME)
      _ASSERT(associated(output_item), 'VectorBracketTimeInterpolationTransform: output port not found in outputs')

      input_bundle = input_item%get_field_bundle(_RC)
      output_bundle = output_item%get_field_bundle(_RC)

      call MAPL_FieldBundleGet(input_bundle, fieldList=in_list, _RC)
      call ensure_pair_output_members(input_bundle, output_bundle, _RC)
      call MAPL_FieldBundleGet(output_bundle, fieldList=out_list, _RC)
      _ASSERT(size(in_list) == 4, 'VectorBracketTimeInterpolationTransform: expected 4 bracket fields')
      _ASSERT(size(out_list) == 2, 'VectorBracketTimeInterpolationTransform: expected 2 vector fields')
      call ESMF_FieldGet(in_list(1), typekind=typekind, _RC)

      if (typekind == ESMF_TYPEKIND_R4) then
         call interpolate_r4(input_bundle, in_list, out_list, _RC)
      else if (typekind == ESMF_TYPEKIND_R8) then
         call interpolate_r8(input_bundle, in_list, out_list, _RC)
      else
         _FAIL('VectorBracketTimeInterpolationTransform: unsupported typekind')
      end if

      _RETURN(_SUCCESS)
   end subroutine vector_bracket_time_interpolation_compute

   subroutine interpolate_r4(bundle_in, in_list, out_list, rc)
      type(ESMF_FieldBundle), intent(in) :: bundle_in
      type(ESMF_Field), intent(inout) :: in_list(:)
      type(ESMF_Field), intent(inout) :: out_list(:)
      integer, optional, intent(out) :: rc

      integer :: status, c
      real(kind=ESMF_KIND_R4), pointer :: y(:), xl(:), xr(:)
      real(kind=ESMF_KIND_R4), allocatable :: weights(:)
      real(kind=ESMF_KIND_R4) :: offset, scale, alpha
      real(kind=ESMF_KIND_R4), parameter :: undef = MAPL_UNDEFINED_REAL

      call MAPL_FieldBundleGet(bundle_in, interpolation_weights=weights, _RC)
      _ASSERT(size(weights) == 3, 'expected weights [offset, scale, alpha]')
      offset = weights(1); scale = weights(2); alpha = weights(3)

      do c = 1, 2
         call assign_fptr(out_list(c), y, _RC)
         call assign_fptr(in_list(c), xl, _RC)
         call assign_fptr(in_list(c + 2), xr, _RC)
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
      end do

      _RETURN(_SUCCESS)
   end subroutine interpolate_r4

   subroutine interpolate_r8(bundle_in, in_list, out_list, rc)
      type(ESMF_FieldBundle), intent(in) :: bundle_in
      type(ESMF_Field), intent(inout) :: in_list(:)
      type(ESMF_Field), intent(inout) :: out_list(:)
      integer, optional, intent(out) :: rc

      integer :: status, c
      real(kind=ESMF_KIND_R8), pointer :: y(:), xl(:), xr(:)
      real(kind=ESMF_KIND_R4), allocatable :: weights(:)
      real(kind=ESMF_KIND_R8) :: offset, scale, alpha
      real(kind=ESMF_KIND_R8), parameter :: undef = MAPL_UNDEFINED_REAL64

      call MAPL_FieldBundleGet(bundle_in, interpolation_weights=weights, _RC)
      _ASSERT(size(weights) == 3, 'expected weights [offset, scale, alpha]')
      offset = weights(1); scale = weights(2); alpha = weights(3)

      do c = 1, 2
         call assign_fptr(out_list(c), y, _RC)
         call assign_fptr(in_list(c), xl, _RC)
         call assign_fptr(in_list(c + 2), xr, _RC)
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
      end do

      _RETURN(_SUCCESS)
   end subroutine interpolate_r8

end module mapl_VectorBracketTimeInterpolationTransform_mod
