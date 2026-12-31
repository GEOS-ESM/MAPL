#include "MAPL.h"

!------------------------------------------------------------------------------
! VerticalLiveRegridTransform: regrids a field between two vertical grids
! column by column, with weights rebuilt from the current coordinates at
! every compute. A Field, or a VECTOR bundle whose members are regridded one
! by one with the same coordinates. R4 or R8 data; R4 or R8 coordinates,
! widened to R8.
!
! A side whose grid is a model grid has its coordinate bound as an input
! (port source_coordinate or destination_coordinate, declared only when the
! constructor is told that side has one). The coordinate field is on the
! same horizontal geometry as the data, at layer edges (num_layers + 1
! levels) or at level centers (num_layers levels). A side without a bound
! coordinate uses its grid's level values (fixed levels: centers only).
!
! Linear: level centers, the mean of the two edges when edges are given,
! then the coordinate function (value or log), MAPL2's interpolation in
! log(0.5*(p(k)+p(k+1))). Out-of-range targets are undefined, or with
! nearest take the end value, with one warning per compute.
! Conservative: layer edges on both sides; a side with centers only fails.
!
! Each coordinate is put in its data field's storage order (reversed when
! the two resolve to opposite directions); destination coordinates are
! converted to the source coordinate's units when both are known and
! differ. The same grid on both sides (or grids that match) is a copy, or
! a flip when the orientations differ.
!
! Independent of the legacy layer: must not use the legacy Aspects (specs/),
! registry/, or the legacy transforms/.
!------------------------------------------------------------------------------
module mapl_VerticalLiveRegridTransform_mod
   use mapl_Transform_mod, only: Transform
   use mapl_PortNameGraphStateItemMap_mod, only: PortNameGraphStateItemMap
   use mapl_PortSpec_mod, only: PortSpec
   use mapl_PortSpecMap_mod, only: PortSpecMap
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
   use mapl_VerticalStaggerLoc_mod, only: operator(/=)
   use mapl_VerticalAlignment_mod, only: VerticalAlignment
   use mapl_VerticalCoordinateDirection_mod, only: VerticalCoordinateDirection
   use mapl_VerticalCoordinateDirection_mod, only: VCOORD_DIRECTION_UP
   use mapl_VerticalCoordinateDirection_mod, only: VCOORD_DIRECTION_DOWN
   use mapl_VerticalCoordinateDirection_mod, only: VCOORD_DIRECTION_INVALID
   use mapl_VerticalCoordinateDirection_mod, only: operator(==)
   use mapl_VerticalRegridParam_mod, only: VerticalRegridParam
   use mapl_VerticalRegridParam_mod, only: VERTICAL_METHOD_CONSERVATIVE
   use mapl_VerticalRegridParam_mod, only: VERTICAL_COORDINATE_LOG
   use mapl_VerticalRegridParam_mod, only: VERTICAL_EXTRAPOLATION_NEAREST
   use mapl_VerticalColumnKernels_mod, only: compute_linear_weights
   use mapl_VerticalColumnKernels_mod, only: apply_linear_weights
   use mapl_VerticalColumnKernels_mod, only: conservative_column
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

   public :: VerticalLiveRegridTransform
   public :: SOURCE_COORDINATE_PORT
   public :: DESTINATION_COORDINATE_PORT

   character(*), parameter :: SOURCE_COORDINATE_PORT = 'source_coordinate'
   character(*), parameter :: DESTINATION_COORDINATE_PORT = &
        'destination_coordinate'

   type, extends(Transform) :: VerticalLiveRegridTransform
      private
      type(VerticalRegridParam) :: param
      logical :: has_source_coordinate = .false.
      logical :: has_destination_coordinate = .false.
      ! Totals of the last compute.
      integer :: num_out_of_range = 0
      integer :: num_builds = 0
   contains
      procedure :: compute => live_compute
      procedure :: is_input_port => live_is_input_port
      procedure :: get_input_port => live_get_input_port
      procedure :: get_input_ports => live_get_input_ports
      procedure, private :: input_port_names
      procedure :: get_num_out_of_range
      procedure :: get_num_builds
      procedure, private :: regrid_field
   end type VerticalLiveRegridTransform

   interface VerticalLiveRegridTransform
      module procedure new_VerticalLiveRegridTransform
   end interface VerticalLiveRegridTransform

   ! One side's coordinate for every column, in its data's storage order.
   type :: SideCoordinate
      real(REAL64), allocatable :: values(:,:) ! (column, level)
      logical :: edges = .false.
      character(:), allocatable :: units
   end type SideCoordinate

   character(*), parameter :: INPUT_PORT_NAME = 'source_field'
   character(*), parameter :: OUTPUT_PORT_NAME = 'destination_field'
   character(*), parameter :: WHO = 'VerticalLiveRegridTransform'
   integer, parameter :: MAX_PORT_NAME_LEN = len(DESTINATION_COORDINATE_PORT)

contains

   function new_VerticalLiveRegridTransform(source_coordinate, &
        destination_coordinate, param) result(transform)
      logical, intent(in) :: source_coordinate
      logical, intent(in) :: destination_coordinate
      type(VerticalRegridParam), optional, intent(in) :: param
      type(VerticalLiveRegridTransform) :: transform

      integer :: status

      if (present(param)) transform%param = param
      transform%has_source_coordinate = source_coordinate
      transform%has_destination_coordinate = destination_coordinate
      ! Input ports come from the flags, not the base port map: gfortran's
      ! polymorphic copy of a TransformGraphNode corrupts a multi-entry map.
      call transform%declare_output_port(OUTPUT_PORT_NAME, rc=status)
   end function new_VerticalLiveRegridTransform

   function input_port_names(this) result(names)
      class(VerticalLiveRegridTransform), intent(in) :: this
      character(len=MAX_PORT_NAME_LEN), allocatable :: names(:)

      names = [character(len=MAX_PORT_NAME_LEN) :: INPUT_PORT_NAME]
      if (this%has_source_coordinate) then
         names = [character(len=MAX_PORT_NAME_LEN) :: names, &
              SOURCE_COORDINATE_PORT]
      end if
      if (this%has_destination_coordinate) then
         names = [character(len=MAX_PORT_NAME_LEN) :: names, &
              DESTINATION_COORDINATE_PORT]
      end if
   end function input_port_names

   logical function live_is_input_port(this, name) result(is_port)
      class(VerticalLiveRegridTransform), intent(in) :: this
      character(*), intent(in) :: name

      is_port = any(this%input_port_names() == name)
   end function live_is_input_port

   function live_get_input_port(this, name, rc) result(spec)
      class(VerticalLiveRegridTransform), target, intent(in) :: this
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc
      type(PortSpec) :: spec

      spec = PortSpec(name)
      _ASSERT(this%is_input_port(name), WHO // ': input port not declared')
      _RETURN(_SUCCESS)
   end function live_get_input_port

   function live_get_input_ports(this) result(ports)
      class(VerticalLiveRegridTransform), intent(in) :: this
      type(PortSpecMap) :: ports

      character(len=MAX_PORT_NAME_LEN), allocatable :: names(:)
      integer :: i

      names = this%input_port_names()
      do i = 1, size(names)
         call ports%insert(trim(names(i)), PortSpec(trim(names(i))))
      end do
   end function live_get_input_ports

   function msg(name, text) result(m)
      character(*), intent(in) :: name, text
      character(:), allocatable :: m

      m = 'vertical regrid of ' // name // ': ' // text
   end function msg

   subroutine live_compute(this, inputs, outputs, rc)
      class(VerticalLiveRegridTransform), intent(inout) :: this
      type(PortNameGraphStateItemMap), intent(in) :: inputs
      type(PortNameGraphStateItemMap), intent(in) :: outputs
      integer, intent(out) :: rc

      integer :: status
      integer :: i
      logical :: is_bundle
      type(ESMF_Field) :: f_in, f_out, c_in, c_out
      type(ESMF_FieldBundle) :: fb_in, fb_out
      type(ESMF_Field), allocatable :: members_in(:), members_out(:)
      character(:), allocatable :: name

      this%num_out_of_range = 0
      if (this%has_source_coordinate) then
         call get_vertical_port_field(inputs, SOURCE_COORDINATE_PORT, WHO, &
              c_in, _RC)
      end if
      if (this%has_destination_coordinate) then
         call get_vertical_port_field(inputs, DESTINATION_COORDINATE_PORT, &
              WHO, c_out, _RC)
      end if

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
            call this%regrid_field(members_in(i), members_out(i), c_in, &
                 c_out, _RC)
         end do
         if (size(members_out) > 0) then
            call get_field_name(members_out(1), name, _RC)
         end if
      else
         call get_vertical_port_field(inputs, INPUT_PORT_NAME, WHO, f_in, _RC)
         call get_vertical_port_field(outputs, OUTPUT_PORT_NAME, WHO, f_out, &
              _RC)
         call this%regrid_field(f_in, f_out, c_in, c_out, _RC)
         call get_field_name(f_out, name, _RC)
      end if
      this%num_builds = this%num_builds + 1
      if (allocated(name)) call warn_out_of_range(this, name)

      _RETURN(_SUCCESS)
   end subroutine live_compute

   subroutine warn_out_of_range(this, name)
      class(VerticalLiveRegridTransform), intent(in) :: this
      character(*), intent(in) :: name

      class(Logger), pointer :: lgr
      character(16) :: buf
      character(:), allocatable :: text

      if (this%num_out_of_range == 0) return
      if (this%param%get_extrapolation() /= VERTICAL_EXTRAPOLATION_NEAREST) &
           return
      write(buf, '(i0)') this%num_out_of_range
      lgr => logging%get_logger('mapl.generic')
      text = trim(buf) // ' destination levels outside the source column' // &
           ' take the end value'
      call lgr%warning(msg(name, text))
   end subroutine warn_out_of_range

   subroutine regrid_field(this, f_in, f_out, c_in, c_out, rc)
      class(VerticalLiveRegridTransform), intent(inout) :: this
      type(ESMF_Field), intent(inout) :: f_in, f_out
      type(ESMF_Field), intent(inout) :: c_in, c_out
      integer, optional, intent(out) :: rc

      integer :: status, n_out
      character(:), allocatable :: name, dimension
      type(ESMF_TypeKind_Flag) :: tk_in, tk_out
      class(VerticalGrid), pointer :: vgrid_in, vgrid_out
      type(VerticalStaggerLoc) :: stagger_in, stagger_out
      type(VerticalAlignment) :: alignment_in, alignment_out
      type(VerticalCoordinateDirection) :: dir_in, dir_out
      type(VerticalRegridParam) :: resolved
      type(SideCoordinate) :: cs, cd
      logical :: conservative, use_log, nearest
      character(:), allocatable :: text

      call get_field_name(f_out, name, _RC)
      call ESMF_FieldGet(f_in, typekind=tk_in, _RC)
      call ESMF_FieldGet(f_out, typekind=tk_out, _RC)
      _ASSERT(tk_in == tk_out, msg(name, 'typekinds differ'))
      if (tk_in /= ESMF_TYPEKIND_R4 .and. tk_in /= ESMF_TYPEKIND_R8) then
         _FAIL(msg(name, 'only R4 and R8 regrid'))
      end if

      call MAPL_FieldGet(f_in, vgrid=vgrid_in, vert_staggerloc=stagger_in, &
           vert_alignment=alignment_in, _RC)
      call MAPL_FieldGet(f_out, vgrid=vgrid_out, vert_staggerloc=stagger_out, &
           vert_alignment=alignment_out, _RC)
      _ASSERT(associated(vgrid_in), msg(name, 'source has no vgrid'))
      _ASSERT(associated(vgrid_out), msg(name, 'destination has no vgrid'))
      dir_in = alignment_in%resolve(vgrid_in%get_coordinate_direction())
      dir_out = alignment_out%resolve(vgrid_out%get_coordinate_direction())
      if (dir_in == VCOORD_DIRECTION_INVALID) then
         _FAIL(msg(name, 'source has an invalid vertical alignment'))
      end if
      if (dir_out == VCOORD_DIRECTION_INVALID) then
         _FAIL(msg(name, 'destination has an invalid vertical alignment'))
      end if

      if (vgrid_in%get_id() == vgrid_out%get_id() .or. &
           vgrid_in%matches(vgrid_out)) then
         if (stagger_in /= stagger_out) then
            _FAIL(msg(name, 'stagger differs on the same vertical grid'))
         end if
         call copy_vertical_column(f_in, f_out, opposite(dir_in, dir_out) &
              .and. vgrid_in%carries_direction() &
              .and. vgrid_out%carries_direction(), _RC)
         _RETURN(_SUCCESS)
      end if

      if (stagger_in /= VERTICAL_STAGGER_CENTER .or. &
           stagger_out /= VERTICAL_STAGGER_CENTER) then
         _FAIL(msg(name, 'only level centers regrid between different grids'))
      end if
      call find_common_dimension(vgrid_in, vgrid_out, dimension)
      if (.not. allocated(dimension)) then
         _FAIL(msg(name, 'the vertical grids share no physical dimension'))
      end if
      resolved = this%param%resolve(dimension)
      if (.not. resolved%is_valid()) then
         _FAIL(msg(name, 'invalid ' // resolved%to_string()))
      end if
      conservative = resolved%get_method() == VERTICAL_METHOD_CONSERVATIVE
      use_log = resolved%get_coordinate() == VERTICAL_COORDINATE_LOG
      nearest = resolved%get_extrapolation() == VERTICAL_EXTRAPOLATION_NEAREST

      call get_side_coordinate(f_in, vgrid_in, dir_in, &
           this%has_source_coordinate, c_in, dimension, 'source', name, cs, &
           _RC)
      call get_side_coordinate(f_out, vgrid_out, dir_out, &
           this%has_destination_coordinate, c_out, dimension, &
           'destination', name, cd, _RC)
      call convert_units(cd, cs, name, _RC)

      if (conservative) then
         text = 'conservative regrid needs layer edges on the '
         if (.not. cs%edges) then
            _FAIL(msg(name, text // 'source side'))
         end if
         if (.not. cd%edges) then
            _FAIL(msg(name, text // 'destination side'))
         end if
      else
         call to_centers(cs)
         call to_centers(cd)
      end if

      if (tk_in == ESMF_TYPEKIND_R8) then
         call regrid_r8(f_in, f_out, cs, cd, conservative, use_log, nearest, &
              name, n_out, _RC)
      else
         call regrid_r4(f_in, f_out, cs, cd, conservative, use_log, nearest, &
              name, n_out, _RC)
      end if
      this%num_out_of_range = this%num_out_of_range + n_out

      _RETURN(_SUCCESS)
   end subroutine regrid_field

   ! A bound coordinate field gives per-column values; otherwise the grid's
   ! level values serve every column. n_cols comes from the data field.
   subroutine get_side_coordinate(f_data, vgrid, dir, has_coord, c_field, &
        dimension, side, name, coord, rc)
      type(ESMF_Field), intent(inout) :: f_data
      class(VerticalGrid), intent(in) :: vgrid
      type(VerticalCoordinateDirection), intent(in) :: dir
      logical, intent(in) :: has_coord
      type(ESMF_Field), intent(inout) :: c_field
      character(*), intent(in) :: dimension, side, name
      type(SideCoordinate), intent(out) :: coord
      integer, optional, intent(out) :: rc

      integer :: status, n_cols, n_layers, n_c, i
      integer :: s_data(3)
      real(kind=ESMF_KIND_R4), pointer :: d4(:,:,:), c4(:,:,:)
      real(kind=ESMF_KIND_R8), pointer :: d8(:,:,:), c8(:,:,:)
      type(ESMF_TypeKind_Flag) :: tk_data, tk_c
      real, allocatable :: levels_r4(:)
      class(VerticalGrid), pointer :: vgrid_c
      type(VerticalAlignment) :: alignment_c
      type(VerticalCoordinateDirection) :: dir_c
      character(:), allocatable :: text

      call ESMF_FieldGet(f_data, typekind=tk_data, _RC)
      if (tk_data == ESMF_TYPEKIND_R8) then
         call assign_fptr_condensed_array(f_data, d8, _RC)
         s_data = shape(d8)
      else
         call assign_fptr_condensed_array(f_data, d4, _RC)
         s_data = shape(d4)
      end if
      n_cols = s_data(1)
      n_layers = s_data(2)

      if (.not. has_coord) then
         call vgrid%get_column_coordinate(dimension, levels_r4, rc=status)
         if (status /= 0) then
            text = side // ' grid has no level values and no coordinate' // &
                 ' is bound'
            _FAIL(msg(name, text))
         end if
         text = msg(name, side // ' levels do not fit grid')
         _ASSERT(size(levels_r4) == n_layers, text)
         if (opposite(vgrid%get_coordinate_direction(), dir)) then
            levels_r4 = levels_r4(size(levels_r4):1:-1)
         end if
         allocate(coord%values(n_cols, n_layers))
         do i = 1, n_cols
            coord%values(i, :) = real(levels_r4, REAL64)
         end do
         coord%edges = .false.
         coord%units = vgrid%get_units(dimension, _RC)
         _RETURN(_SUCCESS)
      end if

      call ESMF_FieldGet(c_field, typekind=tk_c, _RC)
      text = msg(name, side // ' coordinate has ungridded dims')
      if (tk_c == ESMF_TYPEKIND_R8) then
         call assign_fptr_condensed_array(c_field, c8, _RC)
         _ASSERT(size(c8, 3) == 1, text)
         coord%values = c8(:, :, 1)
      else if (tk_c == ESMF_TYPEKIND_R4) then
         call assign_fptr_condensed_array(c_field, c4, _RC)
         _ASSERT(size(c4, 3) == 1, text)
         coord%values = real(c4(:, :, 1), REAL64)
      else
         _FAIL(msg(name, side // ' coordinate is not R4 or R8'))
      end if
      text = msg(name, side // ' coordinate horizontal size differs')
      _ASSERT(size(coord%values, 1) == n_cols, text)
      n_c = size(coord%values, 2)
      if (n_c == n_layers + 1) then
         coord%edges = .true.
      else if (n_c == n_layers) then
         coord%edges = .false.
      else
         text = side // ' coordinate level count fits neither edges nor' // &
              ' centers'
         _FAIL(msg(name, text))
      end if

      call MAPL_FieldGet(c_field, vgrid=vgrid_c, vert_alignment=alignment_c, &
           units=coord%units, _RC)
      if (associated(vgrid_c)) then
         dir_c = alignment_c%resolve(vgrid_c%get_coordinate_direction())
         if (opposite(dir_c, dir)) then
            coord%values = coord%values(:, n_c:1:-1)
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine get_side_coordinate

   ! Destination values into the source units, when both are known.
   subroutine convert_units(cd, cs, name, rc)
      type(SideCoordinate), intent(inout) :: cd
      type(SideCoordinate), intent(in) :: cs
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: status
      type(UDUNITS_Converter) :: converter
      character(:), allocatable :: text

      _RETURN_UNLESS(known_units(cd) .and. known_units(cs))
      _RETURN_IF(cd%units == cs%units)

      call UDUNITS_GetConverter(converter, from=cd%units, to=cs%units, &
           rc=status)
      if (status /= 0) then
         text = 'cannot convert coordinate from ' // cd%units // ' to ' // &
              cs%units
         _FAIL(msg(name, text))
      end if
      cd%values = converter%convert(cd%values)
      call converter%free()
      cd%units = cs%units

      _RETURN(_SUCCESS)
   end subroutine convert_units

   ! FieldGet reports unset units as 'unknown' or '<unknown>'.
   logical function known_units(coord)
      type(SideCoordinate), intent(in) :: coord

      known_units = allocated(coord%units)
      if (.not. known_units) return
      known_units = len_trim(coord%units) > 0 .and. &
           coord%units /= 'unknown' .and. coord%units /= '<unknown>'
   end function known_units

   subroutine to_centers(coord)
      type(SideCoordinate), intent(inout) :: coord

      integer :: n

      if (.not. coord%edges) return
      n = size(coord%values, 2)
      coord%values = 0.5d0 * (coord%values(:, 1:n-1) + coord%values(:, 2:n))
      coord%edges = .false.
   end subroutine to_centers

   subroutine regrid_r4(f_in, f_out, cs, cd, conservative, use_log, nearest, &
        name, n_out, rc)
      type(ESMF_Field), intent(inout) :: f_in, f_out
      type(SideCoordinate), intent(in) :: cs, cd
      logical, intent(in) :: conservative, use_log, nearest
      character(*), intent(in) :: name
      integer, intent(out) :: n_out
      integer, optional, intent(out) :: rc

      integer :: status, kstatus, horz, ungrd, n_col
      real(kind=ESMF_KIND_R4), pointer :: x_in(:,:,:), x_out(:,:,:)
      integer, allocatable :: idx(:,:)
      real(REAL64), allocatable :: w(:,:)

      n_out = 0
      call assign_fptr_condensed_array(f_in, x_in, _RC)
      call assign_fptr_condensed_array(f_out, x_out, _RC)
      call check_shapes(shape(x_in), shape(x_out), cs, cd, conservative, &
           name, _RC)
      allocate(idx(2, size(x_out, 2)), w(2, size(x_out, 2)))

      do horz = 1, size(x_in, 1)
         if (conservative) then
            do ungrd = 1, size(x_in, 3)
               call conservative_column(cs%values(horz, :), &
                    x_in(horz, :, ungrd), cd%values(horz, :), &
                    x_out(horz, :, ungrd), kstatus)
               call check_kernel(kstatus, horz, name, _RC)
            end do
            cycle
         end if
         call compute_linear_weights(cs%values(horz, :), cd%values(horz, :), &
              use_log, nearest, idx, w, n_col, kstatus)
         call check_kernel(kstatus, horz, name, _RC)
         n_out = n_out + n_col
         do ungrd = 1, size(x_in, 3)
            call apply_linear_weights(idx, w, x_in(horz, :, ungrd), &
                 x_out(horz, :, ungrd))
         end do
      end do

      _RETURN(_SUCCESS)
   end subroutine regrid_r4

   subroutine regrid_r8(f_in, f_out, cs, cd, conservative, use_log, nearest, &
        name, n_out, rc)
      type(ESMF_Field), intent(inout) :: f_in, f_out
      type(SideCoordinate), intent(in) :: cs, cd
      logical, intent(in) :: conservative, use_log, nearest
      character(*), intent(in) :: name
      integer, intent(out) :: n_out
      integer, optional, intent(out) :: rc

      integer :: status, kstatus, horz, ungrd, n_col
      real(kind=ESMF_KIND_R8), pointer :: x_in(:,:,:), x_out(:,:,:)
      integer, allocatable :: idx(:,:)
      real(REAL64), allocatable :: w(:,:)

      n_out = 0
      call assign_fptr_condensed_array(f_in, x_in, _RC)
      call assign_fptr_condensed_array(f_out, x_out, _RC)
      call check_shapes(shape(x_in), shape(x_out), cs, cd, conservative, &
           name, _RC)
      allocate(idx(2, size(x_out, 2)), w(2, size(x_out, 2)))

      do horz = 1, size(x_in, 1)
         if (conservative) then
            do ungrd = 1, size(x_in, 3)
               call conservative_column(cs%values(horz, :), &
                    x_in(horz, :, ungrd), cd%values(horz, :), &
                    x_out(horz, :, ungrd), kstatus)
               call check_kernel(kstatus, horz, name, _RC)
            end do
            cycle
         end if
         call compute_linear_weights(cs%values(horz, :), cd%values(horz, :), &
              use_log, nearest, idx, w, n_col, kstatus)
         call check_kernel(kstatus, horz, name, _RC)
         n_out = n_out + n_col
         do ungrd = 1, size(x_in, 3)
            call apply_linear_weights(idx, w, x_in(horz, :, ungrd), &
                 x_out(horz, :, ungrd))
         end do
      end do

      _RETURN(_SUCCESS)
   end subroutine regrid_r8

   subroutine check_shapes(s_in, s_out, cs, cd, conservative, name, rc)
      integer, intent(in) :: s_in(3), s_out(3)
      type(SideCoordinate), intent(in) :: cs, cd
      logical, intent(in) :: conservative
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: shift
      character(:), allocatable :: text

      shift = merge(1, 0, conservative)
      _ASSERT(s_in(1) == s_out(1), msg(name, 'horizontal sizes differ'))
      _ASSERT(s_in(3) == s_out(3), msg(name, 'ungridded sizes differ'))
      text = msg(name, 'source levels do not fit coordinate')
      _ASSERT(size(cs%values, 2) == s_in(2) + shift, text)
      text = msg(name, 'destination levels do not fit coordinate')
      _ASSERT(size(cd%values, 2) == s_out(2) + shift, text)

      _RETURN(_SUCCESS)
   end subroutine check_shapes

   subroutine check_kernel(kstatus, column, name, rc)
      integer, intent(in) :: kstatus, column
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      character(16) :: buf
      character(:), allocatable :: text

      if (kstatus /= VERTICAL_KERNEL_SUCCESS) then
         write(buf, '(i0)') column
         text = 'column ' // trim(buf) // ': ' // &
              vertical_kernel_message(kstatus)
         _FAIL(msg(name, text))
      end if

      _RETURN(_SUCCESS)
   end subroutine check_kernel

   ! A single level has no direction, so it never needs reversing.
   logical function opposite(a, b)
      type(VerticalCoordinateDirection), intent(in) :: a, b

      opposite = (a == VCOORD_DIRECTION_UP .and. b == VCOORD_DIRECTION_DOWN) &
           .or. (a == VCOORD_DIRECTION_DOWN .and. b == VCOORD_DIRECTION_UP)
   end function opposite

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
      class(VerticalLiveRegridTransform), intent(in) :: this

      n = this%num_out_of_range
   end function get_num_out_of_range

   integer function get_num_builds(this) result(n)
      class(VerticalLiveRegridTransform), intent(in) :: this

      n = this%num_builds
   end function get_num_builds

end module mapl_VerticalLiveRegridTransform_mod
