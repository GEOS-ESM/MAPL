#include "MAPL.h"

!------------------------------------------------------------------------------
! VerticalColumnRegridTransform: regrids a field from the input field's
! vertical grid to the output field's, column by column. A Field, or a
! VECTOR bundle whose members are regridded one by one; linear only. Both
! fields have the same typekind, R4 or R8. A VerticalRegridParam sets the
! coordinate function and the out-of-range treatment.
!
! Each field carries its vertical grid, stagger, and alignment (read with
! FieldGet at compute). The weights are built at the first compute and again
! whenever one of those changes. One weight matrix serves every column,
! since only grids whose levels are the same in every column are supported.
! The members of a bundle share one grid pair, so the weights are built for
! the first member and reused for the rest. The level values are R4, so
! they are widened before any arithmetic; the weights are R8.
!
! Each side's level values are put in that field's own storage order
! (reversed when its alignment is opposite to its grid's direction), so the
! weights map stored data to stored data and no data is flipped.
!
! Cases:
! - same grid, or grids that match (a basic grid matches any grid with the
!   same level count): copy, reversed if the two orientations differ and
!   both grids have a direction (a basic grid has none, so it never
!   reverses). The staggers must agree.
! - otherwise both grids must supply level values
!   (VerticalGrid%get_column_coordinate) in a shared physical dimension;
!   the export levels are converted to the import's units if needed. Both
!   fields must be at level centers. The unset parts of the parameter take
!   their defaults (log in pressure, undefined out of range). Import levels
!   outside the export range are undefined, or with nearest take the end
!   value and log one warning per weight build.
!
! Independent of the legacy layer: must not use the legacy Aspects (specs/),
! registry/, or the legacy transforms/.
!------------------------------------------------------------------------------
module mapl_VerticalColumnRegridTransform_mod
   use mapl_Transform_mod, only: Transform
   use mapl_PortNameGraphStateItemMap_mod, only: PortNameGraphStateItemMap
   use mapl_VerticalFlipTransform_mod, only: copy_vertical_column
   use mapl_VerticalFlipTransform_mod, only: get_vertical_port_field
   use mapl_VerticalFlipTransform_mod, only: port_is_bundle
   use mapl_VerticalFlipTransform_mod, only: get_vertical_port_bundle
   use mapl_BundleMemberSupport_mod, only: ensure_vertical_output_members
   use mapl_BundleMemberSupport_mod, only: copy_bundle_attributes
   use mapl_field_bundle_api, only: MAPL_FieldBundleGet
   use mapl_field_api, only: MAPL_FieldGet
   use mapl_FieldCondensedArray_mod, only: assign_fptr_condensed_array
   use mapl_VerticalGrid_mod, only: VerticalGrid
   use mapl_VerticalStaggerLoc_mod, only: VerticalStaggerLoc
   use mapl_VerticalStaggerLoc_mod, only: VERTICAL_STAGGER_CENTER
   use mapl_VerticalStaggerLoc_mod, only: operator(==), operator(/=)
   use mapl_VerticalAlignment_mod, only: VerticalAlignment
   use mapl_VerticalAlignment_mod, only: operator(==), operator(/=)
   use mapl_VerticalCoordinateDirection_mod, only: VerticalCoordinateDirection
   use mapl_VerticalCoordinateDirection_mod, only: VCOORD_DIRECTION_UP
   use mapl_VerticalCoordinateDirection_mod, only: VCOORD_DIRECTION_DOWN
   use mapl_VerticalCoordinateDirection_mod, only: VCOORD_DIRECTION_INVALID
   use mapl_VerticalCoordinateDirection_mod, only: operator(==)
   use mapl_VerticalRegridParam_mod, only: VerticalRegridParam
   use mapl_VerticalRegridParam_mod, only: VERTICAL_METHOD_LINEAR
   use mapl_VerticalRegridParam_mod, only: VERTICAL_COORDINATE_LOG
   use mapl_VerticalRegridParam_mod, only: VERTICAL_EXTRAPOLATION_NEAREST
   use mapl_VerticalColumnKernels_mod, only: compute_linear_weights
   use mapl_VerticalColumnKernels_mod, only: apply_linear_weights
   use mapl_VerticalColumnKernels_mod, only: vertical_kernel_message
   use mapl_VerticalColumnKernels_mod, only: VERTICAL_KERNEL_SUCCESS
   use udunits2f, only: UDUNITS_Converter => Converter
   use udunits2f, only: UDUNITS_GetConverter => get_converter
   use gftl2_StringVector, only: StringVector
   use pflogger, only: logging, Logger
   use ESMF, only: ESMF_Field, ESMF_FieldGet, ESMF_TypeKind_Flag
   use ESMF, only: ESMF_FieldBundle
   use ESMF, only: ESMF_TYPEKIND_R4, ESMF_KIND_R4, ESMF_MAXSTR
   use ESMF, only: ESMF_TYPEKIND_R8, ESMF_KIND_R8
   use, intrinsic :: iso_fortran_env, only: REAL64
   use ESMF, only: operator(==), operator(/=)
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: VerticalColumnRegridTransform

   type, extends(Transform) :: VerticalColumnRegridTransform
      private
      type(VerticalRegridParam) :: param
      logical :: ready = .false.
      ! What the current weights were built for.
      integer :: vgrid_id_in = -1
      integer :: vgrid_id_out = -1
      type(VerticalStaggerLoc) :: stagger_in
      type(VerticalStaggerLoc) :: stagger_out
      type(VerticalAlignment) :: alignment_in
      type(VerticalAlignment) :: alignment_out
      type(ESMF_TypeKind_Flag) :: typekind
      ! Copy (flip or not) instead of weights.
      logical :: copy_only = .false.
      logical :: flip = .false.
      ! Destination level j = sum over i of w(i,j) * source(idx(i,j)).
      integer, allocatable :: idx(:,:)
      real(REAL64), allocatable :: w(:,:)
      integer :: num_source_levels = 0
      integer :: num_out_of_range = 0
      integer :: num_builds = 0
   contains
      procedure :: compute => vregrid_compute
      procedure :: get_num_out_of_range
      procedure :: get_num_builds
      procedure, private :: update_weights_for
      procedure, private :: regrid_field
   end type VerticalColumnRegridTransform

   interface VerticalColumnRegridTransform
      module procedure new_VerticalColumnRegridTransform
   end interface VerticalColumnRegridTransform

   character(*), parameter :: INPUT_PORT_NAME = 'source_field'
   character(*), parameter :: OUTPUT_PORT_NAME = 'destination_field'
   character(*), parameter :: WHO = 'VerticalColumnRegridTransform'

contains

   function new_VerticalColumnRegridTransform(param) result(transform)
      type(VerticalRegridParam), optional, intent(in) :: param
      type(VerticalColumnRegridTransform) :: transform

      integer :: status

      if (present(param)) transform%param = param
      call transform%declare_input_port(INPUT_PORT_NAME, rc=status)
      call transform%declare_output_port(OUTPUT_PORT_NAME, rc=status)
   end function new_VerticalColumnRegridTransform

   function msg(name, text) result(m)
      character(*), intent(in) :: name, text
      character(:), allocatable :: m

      m = 'vertical regrid of ' // name // ': ' // text
   end function msg

   subroutine vregrid_compute(this, inputs, outputs, rc)
      class(VerticalColumnRegridTransform), intent(inout) :: this
      type(PortNameGraphStateItemMap), intent(in) :: inputs
      type(PortNameGraphStateItemMap), intent(in) :: outputs
      integer, intent(out) :: rc

      integer :: status
      integer :: i
      logical :: is_bundle
      type(ESMF_Field) :: f_in, f_out
      type(ESMF_FieldBundle) :: fb_in, fb_out
      type(ESMF_Field), allocatable :: members_in(:), members_out(:)

      call port_is_bundle(inputs, INPUT_PORT_NAME, is_bundle, _RC)
      if (is_bundle) then
         call get_vertical_port_bundle(inputs, INPUT_PORT_NAME, WHO, fb_in, _RC)
         call get_vertical_port_bundle(outputs, OUTPUT_PORT_NAME, WHO, &
              fb_out, _RC)
         call ensure_vertical_output_members(fb_in, fb_out, _RC)
         call copy_bundle_attributes(fb_in, fb_out, _RC)
         call MAPL_FieldBundleGet(fb_in, fieldList=members_in, _RC)
         call MAPL_FieldBundleGet(fb_out, fieldList=members_out, _RC)
         do i = 1, size(members_in)
            call this%regrid_field(members_in(i), members_out(i), _RC)
         end do
         _RETURN(_SUCCESS)
      end if

      call get_vertical_port_field(inputs, INPUT_PORT_NAME, WHO, f_in, _RC)
      call get_vertical_port_field(outputs, OUTPUT_PORT_NAME, WHO, f_out, _RC)
      call this%regrid_field(f_in, f_out, _RC)

      _RETURN(_SUCCESS)
   end subroutine vregrid_compute

   ! The weights are rebuilt only when the grids, staggers, alignments or
   ! typekind of the two fields differ from the last call, so the members of
   ! a bundle share one build.
   subroutine regrid_field(this, f_in, f_out, rc)
      class(VerticalColumnRegridTransform), intent(inout) :: this
      type(ESMF_Field), intent(inout) :: f_in, f_out
      integer, optional, intent(out) :: rc

      integer :: status
      character(:), allocatable :: name
      type(ESMF_TypeKind_Flag) :: tk_in, tk_out

      call get_field_name(f_out, name, _RC)
      call ESMF_FieldGet(f_in, typekind=tk_in, _RC)
      call ESMF_FieldGet(f_out, typekind=tk_out, _RC)
      _ASSERT(tk_in == tk_out, msg(name, 'typekinds differ'))
      if (tk_in /= ESMF_TYPEKIND_R4 .and. tk_in /= ESMF_TYPEKIND_R8) then
         _FAIL(msg(name, 'only R4 and R8 regrid'))
      end if

      call this%update_weights_for(f_in, f_out, tk_in, name, _RC)
      if (this%copy_only) then
         call copy_vertical_column(f_in, f_out, this%flip, _RC)
      else if (tk_in == ESMF_TYPEKIND_R8) then
         call apply_weights_r8(this%idx, this%w, this%num_source_levels, &
              f_in, f_out, name, _RC)
      else
         call apply_weights_r4(this%idx, this%w, this%num_source_levels, &
              f_in, f_out, name, _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine regrid_field

   subroutine update_weights_for(this, f_in, f_out, typekind, name, rc)
      class(VerticalColumnRegridTransform), intent(inout) :: this
      type(ESMF_Field), intent(inout) :: f_in, f_out
      type(ESMF_TypeKind_Flag), intent(in) :: typekind
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: status
      class(VerticalGrid), pointer :: vgrid_in, vgrid_out
      type(VerticalStaggerLoc) :: stagger_in, stagger_out
      type(VerticalAlignment) :: alignment_in, alignment_out
      type(VerticalCoordinateDirection) :: dir_in, dir_out
      logical :: changed, same_grid

      call MAPL_FieldGet(f_in, vgrid=vgrid_in, vert_staggerloc=stagger_in, &
           vert_alignment=alignment_in, _RC)
      call MAPL_FieldGet(f_out, vgrid=vgrid_out, vert_staggerloc=stagger_out, &
           vert_alignment=alignment_out, _RC)
      _ASSERT(associated(vgrid_in), msg(name, 'source has no vgrid'))
      _ASSERT(associated(vgrid_out), msg(name, 'destination has no vgrid'))

      changed = .not. this%ready
      if (.not. changed) then
         changed = vgrid_in%get_id() /= this%vgrid_id_in &
              .or. vgrid_out%get_id() /= this%vgrid_id_out &
              .or. stagger_in /= this%stagger_in &
              .or. stagger_out /= this%stagger_out &
              .or. alignment_in /= this%alignment_in &
              .or. alignment_out /= this%alignment_out &
              .or. typekind /= this%typekind
      end if
      _RETURN_UNLESS(changed)

      ! Cache nothing until the build succeeds, so a failure cannot leave
      ! old weights paired with the new grids.
      this%ready = .false.

      dir_in = alignment_in%resolve(vgrid_in%get_coordinate_direction())
      dir_out = alignment_out%resolve(vgrid_out%get_coordinate_direction())
      if (dir_in == VCOORD_DIRECTION_INVALID) then
         _FAIL(msg(name, 'source has an invalid vertical alignment'))
      end if
      if (dir_out == VCOORD_DIRECTION_INVALID) then
         _FAIL(msg(name, 'destination has an invalid vertical alignment'))
      end if

      same_grid = vgrid_in%get_id() == vgrid_out%get_id()
      if (same_grid .or. vgrid_in%matches(vgrid_out)) then
         if (stagger_in /= stagger_out) then
            _FAIL(msg(name, 'stagger differs on the same vertical grid'))
         end if
         this%copy_only = .true.
         this%flip = opposite(dir_in, dir_out) .and. &
              vgrid_in%carries_direction() .and. vgrid_out%carries_direction()
         this%num_out_of_range = 0
      else
         ! A copy or flip needs no method, so only a real regrid checks it.
         call build_weights(vgrid_in, stagger_in, dir_in, vgrid_out, &
              stagger_out, dir_out, this%param, name, this%idx, this%w, &
              this%num_source_levels, this%num_out_of_range, _RC)
         this%copy_only = .false.
         this%flip = .false.
      end if

      this%vgrid_id_in = vgrid_in%get_id()
      this%vgrid_id_out = vgrid_out%get_id()
      this%stagger_in = stagger_in
      this%stagger_out = stagger_out
      this%alignment_in = alignment_in
      this%alignment_out = alignment_out
      this%typekind = typekind
      this%num_builds = this%num_builds + 1
      this%ready = .true.

      _RETURN(_SUCCESS)
   end subroutine update_weights_for

   ! A single level has no direction, so it never needs reversing.
   logical function opposite(a, b)
      type(VerticalCoordinateDirection), intent(in) :: a, b

      opposite = (a == VCOORD_DIRECTION_UP .and. b == VCOORD_DIRECTION_DOWN) &
           .or. (a == VCOORD_DIRECTION_DOWN .and. b == VCOORD_DIRECTION_UP)
   end function opposite

   subroutine build_weights(vgrid_in, stagger_in, dir_in, vgrid_out, &
        stagger_out, dir_out, param, name, idx, w, num_source_levels, &
        num_out_of_range, rc)
      class(VerticalGrid), intent(in) :: vgrid_in, vgrid_out
      type(VerticalStaggerLoc), intent(in) :: stagger_in, stagger_out
      type(VerticalCoordinateDirection), intent(in) :: dir_in, dir_out
      type(VerticalRegridParam), intent(in) :: param
      character(*), intent(in) :: name
      integer, allocatable, intent(inout) :: idx(:,:)
      real(REAL64), allocatable, intent(inout) :: w(:,:)
      integer, intent(out) :: num_source_levels
      integer, intent(out) :: num_out_of_range
      integer, optional, intent(out) :: rc

      integer :: status
      character(:), allocatable :: dimension, units_in, units_out, grids
      character(:), allocatable :: text
      real(REAL64), allocatable :: levels_in(:), levels_out(:)
      type(UDUNITS_Converter) :: converter
      type(VerticalRegridParam) :: resolved
      class(Logger), pointer :: lgr
      character(16) :: buf
      logical :: nearest

      num_out_of_range = 0
      num_source_levels = 0
      write(buf, '(i0," and ",i0)') vgrid_in%get_id(), vgrid_out%get_id()
      grids = 'vertical grids ' // trim(buf)

      if (stagger_in /= VERTICAL_STAGGER_CENTER .or. &
           stagger_out /= VERTICAL_STAGGER_CENTER) then
         _FAIL(msg(name, 'only level centers regrid between different grids'))
      end if

      call find_common_dimension(vgrid_in, vgrid_out, dimension)
      if (.not. allocated(dimension)) then
         _FAIL(msg(name, grids // ' share no physical dimension'))
      end if

      resolved = param%resolve(dimension)
      if (.not. resolved%is_valid()) then
         _FAIL(msg(name, 'invalid ' // resolved%to_string()))
      end if
      if (resolved%get_method() /= VERTICAL_METHOD_LINEAR) then
         _FAIL(msg(name, 'only linear is supported between fixed levels'))
      end if
      nearest = resolved%get_extrapolation() == VERTICAL_EXTRAPOLATION_NEAREST

      call get_levels(vgrid_in, vgrid_out, 'source', dimension, name, &
           levels_in, _RC)
      call get_levels(vgrid_out, vgrid_in, 'destination', dimension, name, &
           levels_out, _RC)

      units_in = vgrid_in%get_units(dimension, _RC)
      units_out = vgrid_out%get_units(dimension, _RC)
      if (units_in /= units_out) then
         call UDUNITS_GetConverter(converter, from=units_in, to=units_out, &
              rc=status)
         if (status /= 0) then
            text = 'cannot convert levels from ' // units_in // ' to ' // &
                 units_out
            _FAIL(msg(name, text))
         end if
         levels_in = converter%convert(levels_in)
         call converter%free()
      end if

      ! Put each side's levels in its field's storage order.
      if (opposite(vgrid_in%get_coordinate_direction(), dir_in)) then
         levels_in = levels_in(size(levels_in):1:-1)
      end if
      if (opposite(vgrid_out%get_coordinate_direction(), dir_out)) then
         levels_out = levels_out(size(levels_out):1:-1)
      end if

      num_source_levels = size(levels_in)
      if (allocated(idx)) deallocate(idx)
      if (allocated(w)) deallocate(w)
      allocate(idx(2, size(levels_out)), w(2, size(levels_out)))
      call compute_linear_weights(levels_in, levels_out, &
           resolved%get_coordinate() == VERTICAL_COORDINATE_LOG, nearest, &
           idx, w, num_out_of_range, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) then
         _FAIL(msg(name, grids // ': ' // vertical_kernel_message(status)))
      end if

      if (nearest .and. num_out_of_range > 0) then
         write(buf, '(i0)') num_out_of_range
         lgr => logging%get_logger('mapl.generic')
         text = grids // ': ' // trim(buf) // ' destination levels' // &
              ' outside the source range take the end value'
         call lgr%warning(msg(name, text))
      end if

      _RETURN(_SUCCESS)
   end subroutine build_weights

   ! Grids that do not match need level values on both sides. The grid
   ! supplies R4 values; they are returned widened.
   subroutine get_levels(vgrid, other, side, dimension, name, levels, rc)
      class(VerticalGrid), intent(in) :: vgrid, other
      character(*), intent(in) :: side, dimension, name
      real(REAL64), allocatable, intent(out) :: levels(:)
      integer, optional, intent(out) :: rc

      integer :: status
      character(64) :: buf
      character(:), allocatable :: text
      real, allocatable :: levels_r4(:)

      call vgrid%get_column_coordinate(dimension, levels_r4, rc=status)
      if (status /= 0) then
         write(buf, '(i0," and ",i0)') vgrid%get_num_layers(), &
              other%get_num_layers()
         text = side // ' grid has no level values, and the grids do' // &
              ' not match (' // trim(buf) // ' levels)'
         _FAIL(msg(name, text))
      end if
      levels = real(levels_r4, REAL64)

      _RETURN(_SUCCESS)
   end subroutine get_levels

   ! Leaves dimension unallocated if the grids share none.
   subroutine find_common_dimension(vgrid_in, vgrid_out, dimension)
      class(VerticalGrid), intent(in) :: vgrid_in, vgrid_out
      character(:), allocatable, intent(out) :: dimension

      type(StringVector) :: dims_in, dims_out
      integer :: i, j

      dims_in = vgrid_in%get_supported_physical_dimensions()
      dims_out = vgrid_out%get_supported_physical_dimensions()
      do i = 1, dims_in%size()
         do j = 1, dims_out%size()
            if (dims_in%of(i) == dims_out%of(j)) then
               dimension = dims_in%of(i)
               return
            end if
         end do
      end do
   end subroutine find_common_dimension

   subroutine apply_weights_r4(idx, w, n_src, f_in, f_out, name, rc)
      integer, intent(in) :: idx(:,:)
      real(REAL64), intent(in) :: w(:,:)
      integer, intent(in) :: n_src
      type(ESMF_Field), intent(inout) :: f_in, f_out
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: status, horz, ungrd
      real(kind=ESMF_KIND_R4), pointer :: x_in(:,:,:), x_out(:,:,:)
      integer :: s_in(3), s_out(3)

      call assign_fptr_condensed_array(f_in, x_in, _RC)
      call assign_fptr_condensed_array(f_out, x_out, _RC)
      s_in = shape(x_in)
      s_out = shape(x_out)
      call check_shapes(s_in, s_out, n_src, size(idx, 2), name, _RC)

      do concurrent (horz=1:s_in(1), ungrd=1:s_in(3))
         call apply_linear_weights(idx, w, x_in(horz, :, ungrd), &
              x_out(horz, :, ungrd))
      end do

      _RETURN(_SUCCESS)
   end subroutine apply_weights_r4

   subroutine apply_weights_r8(idx, w, n_src, f_in, f_out, name, rc)
      integer, intent(in) :: idx(:,:)
      real(REAL64), intent(in) :: w(:,:)
      integer, intent(in) :: n_src
      type(ESMF_Field), intent(inout) :: f_in, f_out
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: status, horz, ungrd
      real(kind=ESMF_KIND_R8), pointer :: x_in(:,:,:), x_out(:,:,:)
      integer :: s_in(3), s_out(3)

      call assign_fptr_condensed_array(f_in, x_in, _RC)
      call assign_fptr_condensed_array(f_out, x_out, _RC)
      s_in = shape(x_in)
      s_out = shape(x_out)
      call check_shapes(s_in, s_out, n_src, size(idx, 2), name, _RC)

      do concurrent (horz=1:s_in(1), ungrd=1:s_in(3))
         call apply_linear_weights(idx, w, x_in(horz, :, ungrd), &
              x_out(horz, :, ungrd))
      end do

      _RETURN(_SUCCESS)
   end subroutine apply_weights_r8

   subroutine check_shapes(s_in, s_out, n_src, n_dst, name, rc)
      integer, intent(in) :: s_in(3), s_out(3)
      integer, intent(in) :: n_src, n_dst
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      character(:), allocatable :: text

      _ASSERT(s_in(1) == s_out(1), msg(name, 'horizontal sizes differ'))
      _ASSERT(s_in(3) == s_out(3), msg(name, 'ungridded sizes differ'))
      _ASSERT(s_in(2) == n_src, msg(name, 'source levels do not fit grid'))
      text = msg(name, 'destination levels do not fit grid')
      _ASSERT(s_out(2) == n_dst, text)

      _RETURN(_SUCCESS)
   end subroutine check_shapes

   subroutine get_field_name(field, name, rc)
      type(ESMF_Field), intent(in) :: field
      character(:), allocatable, intent(out) :: name
      integer, optional, intent(out) :: rc

      integer :: status
      character(ESMF_MAXSTR) :: buf

      call ESMF_FieldGet(field, name=buf, _RC)
      name = trim(buf)

      _RETURN(_SUCCESS)
   end subroutine get_field_name

   integer function get_num_out_of_range(this) result(n)
      class(VerticalColumnRegridTransform), intent(in) :: this

      n = this%num_out_of_range
   end function get_num_out_of_range

   integer function get_num_builds(this) result(n)
      class(VerticalColumnRegridTransform), intent(in) :: this

      n = this%num_builds
   end function get_num_builds

end module mapl_VerticalColumnRegridTransform_mod
