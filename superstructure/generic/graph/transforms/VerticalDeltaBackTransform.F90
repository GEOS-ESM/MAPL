#include "MAPL.h"

!------------------------------------------------------------------------------
! VerticalDeltaBackTransform: returns the change an Invoker made to a
! callback argument on its levels to the owner field X on the owner's
! levels, on one horizontal geometry, so that every column budget closes.
!
! Input ports:
!   value          c,  Invoker levels: the Invoker's result
!   snapshot       c0, Invoker levels: the value the Invoker was given
!   weight_invoker mT, Invoker levels: the weight the Invoker was given
!   weight_owner   mO, owner levels: the owner's own weight
!   owner_in       X,  owner levels: the owner field before the put
! Output port:
!   owner_out      X + dX, owner levels
!
! The change is remapped in cumulative weight from the top of each column,
! with the Invoker's column total scaled to the owner's, so that in every
! column sum_j mO dX = sum_k mT (c - c0) within round-off. A relative
! column-total mismatch above SCALING_WARNING_THRESHOLD is logged.
!
! Each field's top is found from its own vertical alignment and grid. An
! undefined c or c0 contributes nothing; an undefined owner cell stays
! undefined. Invalid weights and different horizontal geometries are
! errors, found before anything is written, so the owner is then left
! unchanged. owner_in and owner_out may be the same Field.
!
! All port fields share one typekind (R4 or R8). Column arithmetic is R8.
!
! Independent of the legacy layer: must not use the legacy Aspects (specs/),
! registry/, or the legacy transforms/.
!------------------------------------------------------------------------------
module mapl_VerticalDeltaBackTransform_mod
   use mapl_Transform_mod, only: Transform
   use mapl_PortNameGraphStateItemMap_mod, only: PortNameGraphStateItemMap
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_PortSpec_mod, only: PortSpec
   use mapl_PortSpecMap_mod, only: PortSpecMap
   use mapl_FieldCondensedArray_mod, only: assign_fptr_condensed_array
   use mapl_field_api, only: MAPL_FieldGet
   use mapl_VerticalGrid_mod, only: VerticalGrid
   use mapl_VerticalAlignment_mod, only: VerticalAlignment
   use mapl_VerticalCoordinateDirection_mod, only: VerticalCoordinateDirection
   use mapl_VerticalCoordinateDirection_mod, only: VCOORD_DIRECTION_UP
   use mapl_VerticalCoordinateDirection_mod, only: VCOORD_DIRECTION_DOWN
   use mapl_VerticalCoordinateDirection_mod, only: VCOORD_DIRECTION_INVALID
   use mapl_VerticalCoordinateDirection_mod, only: operator(==)
   use mapl_geom_api, only: mapl_SameGeom, mapl_GeomGetId
   use mapl_GeomId_mod, only: GeomId
   use MAPL_Constants, only: MAPL_UNDEFINED_REAL, MAPL_UNDEFINED_REAL64
   use pflogger, only: logging, Logger
   use ESMF, only: ESMF_Field, ESMF_FieldGet, ESMF_Geom
   use ESMF, only: ESMF_TypeKind_Flag, ESMF_TYPEKIND_R4, ESMF_TYPEKIND_R8
   use ESMF, only: ESMF_KIND_R4, ESMF_KIND_R8, ESMF_MAXSTR
   use ESMF, only: ESMF_StateItem_Flag, ESMF_STATEITEM_FIELD
   use ESMF, only: ESMF_VM, ESMF_VMGetCurrent, ESMF_VMGet
   use ESMF, only: operator(==), operator(/=)
   use mapl_ErrorHandling_mod
   use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
   use, intrinsic :: iso_fortran_env, only: INT32, INT64
   implicit none(type, external)
   private

   public :: VerticalDeltaBackTransform
   public :: SCALING_WARNING_THRESHOLD

   integer, parameter :: R8 = ESMF_KIND_R8

   ! Relative column-total mismatch between the two weights above which
   ! the scaling is reported; it may hide a surface-pressure mismatch.
   real(kind=R8), parameter :: SCALING_WARNING_THRESHOLD = 1.0e-2_R8

   type, extends(Transform) :: VerticalDeltaBackTransform
      private
      real(kind=R8) :: max_relative_scaling = 0
   contains
      procedure :: compute => vdelta_compute
      procedure :: is_input_port => vdelta_is_input_port
      procedure :: get_input_port => vdelta_get_input_port
      procedure :: get_input_ports => vdelta_get_input_ports
      procedure :: get_max_relative_scaling
   end type VerticalDeltaBackTransform

   interface VerticalDeltaBackTransform
      module procedure new_VerticalDeltaBackTransform
   end interface VerticalDeltaBackTransform

   character(*), parameter :: WHO = 'VerticalDeltaBackTransform'
   integer, parameter :: INVOKER_SIDE = 1, OWNER_SIDE = 2
   character(*), parameter :: VALUE_PORT = 'value'
   character(*), parameter :: SNAPSHOT_PORT = 'snapshot'
   character(*), parameter :: WEIGHT_INVOKER_PORT = 'weight_invoker'
   character(*), parameter :: WEIGHT_OWNER_PORT = 'weight_owner'
   character(*), parameter :: OWNER_IN_PORT = 'owner_in'
   character(*), parameter :: OWNER_OUT_PORT = 'owner_out'
   integer, parameter :: MAX_PORT_NAME_LEN = len(WEIGHT_INVOKER_PORT)

   ! One column per (horizontal, ungridded) index of the condensed view,
   ! stored top first.
   type :: ColumnData
      real(kind=R8), allocatable :: x(:,:,:)
      logical, allocatable :: defined(:,:,:)
   end type ColumnData

contains

   function new_VerticalDeltaBackTransform() result(transform)
      type(VerticalDeltaBackTransform) :: transform

      integer :: status

      ! Input ports are answered from a fixed name list, not declared in the
      ! base port map: gfortran's polymorphic copy of a TransformGraphNode
      ! leaves a multi-entry gFTL map with dangling internal pointers.
      call transform%declare_output_port(OWNER_OUT_PORT, rc=status)
   end function new_VerticalDeltaBackTransform

   ! Largest relative column-total mismatch seen by the last compute.
   function get_max_relative_scaling(this) result(scaling)
      class(VerticalDeltaBackTransform), intent(in) :: this
      real(kind=R8) :: scaling

      scaling = this%max_relative_scaling
   end function get_max_relative_scaling

   function input_port_names() result(names)
      character(len=MAX_PORT_NAME_LEN), allocatable :: names(:)

      names = [character(len=MAX_PORT_NAME_LEN) :: VALUE_PORT, &
           SNAPSHOT_PORT, WEIGHT_INVOKER_PORT, WEIGHT_OWNER_PORT, &
           OWNER_IN_PORT]
   end function input_port_names

   logical function vdelta_is_input_port(this, name) result(is_port)
      class(VerticalDeltaBackTransform), intent(in) :: this
      character(*), intent(in) :: name

      is_port = any(input_port_names() == name)
      _UNUSED_DUMMY(this)
   end function vdelta_is_input_port

   function vdelta_get_input_port(this, name, rc) result(spec)
      class(VerticalDeltaBackTransform), target, intent(in) :: this
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc
      type(PortSpec) :: spec

      spec = PortSpec(name)
      _ASSERT(this%is_input_port(name), WHO // ': input port not declared')
      _RETURN(_SUCCESS)
   end function vdelta_get_input_port

   function vdelta_get_input_ports(this) result(ports)
      class(VerticalDeltaBackTransform), intent(in) :: this
      type(PortSpecMap) :: ports

      character(len=MAX_PORT_NAME_LEN), allocatable :: names(:)
      integer :: i

      names = input_port_names()
      do i = 1, size(names)
         call ports%insert(trim(names(i)), PortSpec(trim(names(i))))
      end do
      _UNUSED_DUMMY(this)
   end function vdelta_get_input_ports

   subroutine vdelta_compute(this, inputs, outputs, rc)
      class(VerticalDeltaBackTransform), intent(inout) :: this
      type(PortNameGraphStateItemMap), intent(in) :: inputs
      type(PortNameGraphStateItemMap), intent(in) :: outputs
      integer, intent(out) :: rc

      integer :: status
      type(ESMF_Field) :: f_value, f_snapshot, f_weight_invoker
      type(ESMF_Field) :: f_weight_owner, f_owner_in, f_owner_out
      type(ESMF_Geom) :: geom_t, geom_o
      type(ESMF_TypeKind_Flag) :: typekind
      integer :: shape_t(3), shape_o(3)
      character(len=ESMF_MAXSTR) :: owner_name
      character(:), allocatable :: msg
      type(ColumnData) :: c, c0, m_t, m_o, x
      real(kind=R8), allocatable :: x_new(:,:,:)
      logical :: supported, same_columns

      call get_port_field(inputs, VALUE_PORT, f_value, _RC)
      call get_port_field(inputs, SNAPSHOT_PORT, f_snapshot, _RC)
      call get_port_field(inputs, WEIGHT_INVOKER_PORT, f_weight_invoker, _RC)
      call get_port_field(inputs, WEIGHT_OWNER_PORT, f_weight_owner, _RC)
      call get_port_field(inputs, OWNER_IN_PORT, f_owner_in, _RC)
      call get_port_field(outputs, OWNER_OUT_PORT, f_owner_out, _RC)

      call ESMF_FieldGet(f_value, geom=geom_t, typekind=typekind, _RC)
      call ESMF_FieldGet(f_owner_in, geom=geom_o, name=owner_name, _RC)
      supported = typekind == ESMF_TYPEKIND_R4 .or. &
           typekind == ESMF_TYPEKIND_R8
      _ASSERT(supported, WHO // ': unsupported typekind')

      ! Every check that can fail runs before the owner is written.
      shape_t = condensed_shape(f_value, _RC)
      shape_o = condensed_shape(f_owner_in, _RC)
      call check_port(f_value, VALUE_PORT, geom_t, typekind, shape_t, _RC)
      call check_port(f_snapshot, SNAPSHOT_PORT, geom_t, typekind, &
           shape_t, _RC)
      call check_port(f_weight_invoker, WEIGHT_INVOKER_PORT, geom_t, &
           typekind, shape_t, _RC)
      call check_port(f_owner_in, OWNER_IN_PORT, geom_o, typekind, &
           shape_o, _RC)
      call check_port(f_owner_out, OWNER_OUT_PORT, geom_o, typekind, &
           shape_o, _RC)
      call check_port(f_weight_owner, WEIGHT_OWNER_PORT, geom_o, typekind, &
           shape_o, _RC)
      msg = WHO // ': the Invoker and owner are on different horizontal' // &
           ' geometries; a combined horizontal and vertical delta-back' // &
           ' is not supported'
      _ASSERT(mapl_SameGeom(geom_t, geom_o), msg)
      same_columns = shape_t(1) == shape_o(1) .and. shape_t(3) == shape_o(3)
      msg = WHO // ': value and owner differ in horizontal or ungridded size'
      _ASSERT(same_columns, msg)

      call read_top_first(f_value, VALUE_PORT, typekind, c, _RC)
      call read_top_first(f_snapshot, SNAPSHOT_PORT, typekind, c0, _RC)
      call read_top_first(f_weight_invoker, WEIGHT_INVOKER_PORT, typekind, &
           m_t, _RC)
      call read_top_first(f_weight_owner, WEIGHT_OWNER_PORT, typekind, &
           m_o, _RC)
      call read_top_first(f_owner_in, OWNER_IN_PORT, typekind, x, _RC)

      call remap_columns(c, c0, m_t, m_o, x, trim(owner_name), x_new, &
           this%max_relative_scaling, _RC)
      call report_scaling(this%max_relative_scaling, trim(owner_name))
      call write_top_first(f_owner_out, OWNER_OUT_PORT, typekind, x_new, _RC)

      _RETURN(_SUCCESS)
   end subroutine vdelta_compute

   ! Computes the new owner values, top first, for every column. All
   ! columns are checked before the result is returned.
   subroutine remap_columns(c, c0, m_t, m_o, x, owner_name, x_new, &
        max_relative_scaling, rc)
      type(ColumnData), intent(in) :: c, c0, m_t, m_o, x
      character(*), intent(in) :: owner_name
      real(kind=R8), allocatable, intent(out) :: x_new(:,:,:)
      real(kind=R8), intent(out) :: max_relative_scaling
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: h, u, n_h, n_t, n_o, n_u, invalid_side
      real(kind=R8), allocatable :: delta_mass(:), owner_mass(:)
      real(kind=R8) :: relative_scaling
      character(:), allocatable :: label

      n_h = size(x%x, 1)
      n_t = size(c%x, 2)
      n_o = size(x%x, 2)
      n_u = size(x%x, 3)
      x_new = x%x
      max_relative_scaling = 0
      allocate(delta_mass(n_t), owner_mass(n_o))

      do u = 1, n_u
         do h = 1, n_h
            if (.not. valid_weights(m_t, h, u)) then
               label = column_label(owner_name, h, u, n_u, _RC)
               _FAIL(WHO // ': invalid Invoker weight in ' // label)
            end if
            if (.not. valid_weights(m_o, h, u)) then
               label = column_label(owner_name, h, u, n_u, _RC)
               _FAIL(WHO // ': invalid owner weight in ' // label)
            end if

            where (c%defined(h, :, u) .and. c0%defined(h, :, u))
               delta_mass = m_t%x(h, :, u) * (c%x(h, :, u) - c0%x(h, :, u))
            elsewhere
               delta_mass = 0
            end where
            call spread_column(m_t%x(h, :, u), m_o%x(h, :, u), delta_mass, &
                 owner_mass, relative_scaling, invalid_side)
            if (invalid_side == INVOKER_SIDE) then
               label = column_label(owner_name, h, u, n_u, _RC)
               _FAIL(WHO // ': Invoker weight total not positive in ' // label)
            end if
            if (invalid_side == OWNER_SIDE) then
               label = column_label(owner_name, h, u, n_u, _RC)
               _FAIL(WHO // ': owner weight total not positive in ' // label)
            end if
            max_relative_scaling = max(max_relative_scaling, relative_scaling)

            where (x%defined(h, :, u) .and. m_o%x(h, :, u) > 0)
               x_new(h, :, u) = x%x(h, :, u) + owner_mass / m_o%x(h, :, u)
            end where
         end do
      end do

      _RETURN(_SUCCESS)
   end subroutine remap_columns

   ! A layer weight that is negative, undefined or not finite would make the
   ! running sums non-monotonic, so the overlaps would not partition the
   ! column. The column total is checked by spread_column.
   logical function valid_weights(m, h, u) result(valid)
      type(ColumnData), intent(in) :: m
      integer, intent(in) :: h, u

      valid = all(m%defined(h, :, u))
      if (.not. valid) return
      ! Checked before any comparison: an ordered comparison with NaN may
      ! trap under -ieee=stop.
      valid = all(ieee_is_finite(m%x(h, :, u)))
      if (.not. valid) return
      valid = all(m%x(h, :, u) >= 0)
   end function valid_weights

   ! Spreads each Invoker layer's delta mass over the owner layers it
   ! overlaps in cumulative weight; both weights are top first. A column
   ! total that is not positive and finite (finite weights can overflow
   ! when summed) sets invalid_side and leaves owner_mass zero.
   subroutine spread_column(m_t, m_o, delta_mass, owner_mass, &
        relative_scaling, invalid_side)
      real(kind=R8), intent(in) :: m_t(:), m_o(:), delta_mass(:)
      real(kind=R8), intent(out) :: owner_mass(:)
      real(kind=R8), intent(out) :: relative_scaling
      integer, intent(out) :: invalid_side

      real(kind=R8) :: edge_t(0:size(m_t)), edge_o(0:size(m_o))
      real(kind=R8) :: top, bottom, thickness, overlap
      integer :: k, j, jj, n_t, n_o

      n_t = size(m_t)
      n_o = size(m_o)
      owner_mass = 0
      relative_scaling = 0
      invalid_side = 0
      call running_sum(m_t, edge_t)
      call running_sum(m_o, edge_o)
      if (.not. positive_total(edge_t(n_t))) invalid_side = INVOKER_SIDE
      if (.not. positive_total(edge_o(n_o))) invalid_side = OWNER_SIDE
      if (invalid_side /= 0) return
      relative_scaling = abs(edge_o(n_o) / edge_t(n_t) - 1)
      edge_t = edge_t * (edge_o(n_o) / edge_t(n_t))
      ! Exact bottom, so the Invoker layers cover the owner column exactly.
      edge_t(n_t) = edge_o(n_o)

      j = 1
      do k = 1, n_t
         top = edge_t(k - 1)
         bottom = edge_t(k)
         thickness = bottom - top
         if (.not. (thickness > 0)) cycle
         do while (j < n_o .and. edge_o(j) <= top)
            j = j + 1
         end do
         if (delta_mass(k) == 0) cycle
         do jj = j, n_o
            overlap = min(bottom, edge_o(jj)) - max(top, edge_o(jj - 1))
            if (overlap > 0) then
               owner_mass(jj) = owner_mass(jj) + &
                    delta_mass(k) * (overlap / thickness)
            end if
            if (edge_o(jj) >= bottom) exit
         end do
      end do
   end subroutine spread_column

   ! Finiteness first: an ordered comparison with NaN may trap.
   logical function positive_total(total)
      real(kind=R8), intent(in) :: total

      positive_total = ieee_is_finite(total)
      if (positive_total) positive_total = total > 0.0_R8
   end function positive_total

   subroutine running_sum(m, edge)
      real(kind=R8), intent(in) :: m(:)
      real(kind=R8), intent(out) :: edge(0:)

      integer :: k

      edge(0) = 0
      do k = 1, size(m)
         edge(k) = edge(k - 1) + m(k)
      end do
   end subroutine running_sum

   subroutine report_scaling(max_relative_scaling, owner_name)
      real(kind=R8), intent(in) :: max_relative_scaling
      character(*), intent(in) :: owner_name

      class(Logger), pointer :: lgr
      character(16) :: buf
      character(:), allocatable :: text

      if (.not. (max_relative_scaling > SCALING_WARNING_THRESHOLD)) return
      write(buf, '(es10.3)') max_relative_scaling
      text = WHO // ": field '" // owner_name // "': Invoker and owner" // &
           ' column weight totals differ by up to ' // trim(adjustl(buf)) // &
           ' (relative); the Invoker weights were scaled to the owner totals'
      lgr => logging%get_logger('mapl.generic')
      call lgr%warning(text)
   end subroutine report_scaling

   ! Reads a port field into R8, top first, with its defined mask. An R8
   ! field may carry either the R8 or the widened R4 undefined value.
   subroutine read_top_first(field, port_name, typekind, col, rc)
      type(ESMF_Field), intent(inout) :: field
      character(*), intent(in) :: port_name
      type(ESMF_TypeKind_Flag), intent(in) :: typekind
      type(ColumnData), intent(out) :: col
      integer, optional, intent(out) :: rc

      integer :: status, n
      logical :: top_first
      real(kind=ESMF_KIND_R4), pointer :: x4(:,:,:)
      real(kind=ESMF_KIND_R8), pointer :: x8(:,:,:)

      call field_is_top_first(field, port_name, top_first, _RC)
      if (typekind == ESMF_TYPEKIND_R4) then
         call assign_fptr_condensed_array(field, x4, _RC)
         col%x = real(x4, R8)
         col%defined = is_defined_r4(x4)
      else
         call assign_fptr_condensed_array(field, x8, _RC)
         col%x = x8
         col%defined = is_defined_r8(x8)
      end if
      if (.not. top_first) then
         n = size(col%x, 2)
         col%x = col%x(:, n:1:-1, :)
         col%defined = col%defined(:, n:1:-1, :)
      end if

      _RETURN(_SUCCESS)
   end subroutine read_top_first

   ! Compared bit for bit: a floating compare with NaN traps under ifx
   ! -fpe0. A NaN counts as defined, so a NaN weight is rejected as not
   ! finite.
   elemental logical function is_defined_r4(x) result(defined)
      real(kind=ESMF_KIND_R4), intent(in) :: x

      defined = transfer(x, 0_INT32) /= transfer(MAPL_UNDEFINED_REAL, 0_INT32)
   end function is_defined_r4

   elemental logical function is_defined_r8(x) result(defined)
      real(kind=ESMF_KIND_R8), intent(in) :: x

      integer(kind=INT64) :: bits

      bits = transfer(x, 0_INT64)
      defined = bits /= transfer(MAPL_UNDEFINED_REAL64, 0_INT64) .and. &
           bits /= transfer(real(MAPL_UNDEFINED_REAL, R8), 0_INT64)
   end function is_defined_r8

   ! owner_in and owner_out may be the same Field: x is a separate copy.
   subroutine write_top_first(field, port_name, typekind, x, rc)
      type(ESMF_Field), intent(inout) :: field
      character(*), intent(in) :: port_name
      type(ESMF_TypeKind_Flag), intent(in) :: typekind
      real(kind=R8), intent(in) :: x(:,:,:)
      integer, optional, intent(out) :: rc

      integer :: status, n
      logical :: top_first
      real(kind=ESMF_KIND_R4), pointer :: x4(:,:,:)
      real(kind=ESMF_KIND_R8), pointer :: x8(:,:,:)

      call field_is_top_first(field, port_name, top_first, _RC)
      n = size(x, 2)
      if (typekind == ESMF_TYPEKIND_R4) then
         call assign_fptr_condensed_array(field, x4, _RC)
         if (top_first) then
            x4 = real(x, ESMF_KIND_R4)
         else
            x4 = real(x(:, n:1:-1, :), ESMF_KIND_R4)
         end if
      else
         call assign_fptr_condensed_array(field, x8, _RC)
         if (top_first) then
            x8 = x
         else
            x8 = x(:, n:1:-1, :)
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine write_top_first

   ! DOWN storage puts the top of the column first. The field's alignment
   ! is resolved against its grid's direction; with no grid, or a grid
   ! with no direction, the alignment alone decides, and top first if none.
   subroutine field_is_top_first(field, port_name, top_first, rc)
      type(ESMF_Field), intent(inout) :: field
      character(*), intent(in) :: port_name
      logical, intent(out) :: top_first
      integer, optional, intent(out) :: rc

      integer :: status
      class(VerticalGrid), pointer :: vgrid
      type(VerticalAlignment) :: alignment
      type(VerticalCoordinateDirection) :: grid_direction, direction
      character(:), allocatable :: msg

      top_first = .true.
      call MAPL_FieldGet(field, vgrid=vgrid, vert_alignment=alignment, _RC)
      grid_direction = VCOORD_DIRECTION_DOWN
      if (associated(vgrid)) then
         if (vgrid%carries_direction()) then
            grid_direction = vgrid%get_coordinate_direction()
         end if
      end if
      direction = alignment%resolve(grid_direction)
      msg = WHO // ': invalid vertical alignment on port: ' // port_name
      _ASSERT(.not. (direction == VCOORD_DIRECTION_INVALID), msg)
      top_first = .not. (direction == VCOORD_DIRECTION_UP)

      _RETURN(_SUCCESS)
   end subroutine field_is_top_first

   ! Names a column by the owner field name, the PET, its PET-local
   ! horizontal index in the condensed view, and its ungridded index.
   function column_label(field_name, h, u, num_ungridded, rc) result(label)
      character(*), intent(in) :: field_name
      integer, intent(in) :: h, u, num_ungridded
      integer, optional, intent(out) :: rc
      character(:), allocatable :: label

      integer :: status, pet
      type(ESMF_VM) :: vm
      character(32) :: buf

      label = ''
      call ESMF_VMGetCurrent(vm, _RC)
      call ESMF_VMGet(vm, localPet=pet, _RC)
      write(buf, '(i0)') pet
      label = "field '" // field_name // "' on PET " // trim(buf)
      write(buf, '(i0)') h
      label = label // ' local column ' // trim(buf)
      if (num_ungridded > 1) then
         write(buf, '(i0)') u
         label = label // ' ungridded index ' // trim(buf)
      end if

      _RETURN(_SUCCESS)
   end function column_label

   ! Condensed (horizontal, vertical, ungridded) shape of an R4 or R8
   ! field, read with the field's own typekind.
   function condensed_shape(field, rc) result(fshape)
      type(ESMF_Field), intent(inout) :: field
      integer, optional, intent(out) :: rc
      integer :: fshape(3)

      integer :: status
      type(ESMF_TypeKind_Flag) :: typekind
      real(kind=ESMF_KIND_R4), pointer :: x4(:,:,:)
      real(kind=ESMF_KIND_R8), pointer :: x8(:,:,:)

      fshape = 0
      call ESMF_FieldGet(field, typekind=typekind, _RC)
      if (typekind == ESMF_TYPEKIND_R4) then
         call assign_fptr_condensed_array(field, x4, _RC)
         fshape = shape(x4)
      else if (typekind == ESMF_TYPEKIND_R8) then
         call assign_fptr_condensed_array(field, x8, _RC)
         fshape = shape(x8)
      else
         _FAIL(WHO // ': unsupported typekind')
      end if

      _RETURN(_SUCCESS)
   end function condensed_shape

   subroutine get_port_field(items, port_name, field, rc)
      type(PortNameGraphStateItemMap), intent(in) :: items
      character(*), intent(in) :: port_name
      type(ESMF_Field), intent(out) :: field
      integer, optional, intent(out) :: rc

      integer :: status
      type(GraphStateItem), pointer :: item
      type(ESMF_StateItem_Flag) :: item_type
      character(:), allocatable :: msg

      item => items%at(port_name)
      msg = WHO // ': port not bound: ' // port_name
      _ASSERT(associated(item), msg)
      item_type = item%itemType(_RC)
      msg = WHO // ': port is not a field: ' // port_name
      _ASSERT(item_type == ESMF_STATEITEM_FIELD, msg)
      field = item%get_field(_RC)

      _RETURN(_SUCCESS)
   end subroutine get_port_field

   ! Checks that a port field is on `geom` (by MAPL geom id), has
   ! `typekind`, and has condensed shape `expected_shape`.
   subroutine check_port(field, port_name, geom, typekind, expected_shape, &
        rc)
      type(ESMF_Field), intent(inout) :: field
      character(*), intent(in) :: port_name
      type(ESMF_Geom), intent(in) :: geom
      type(ESMF_TypeKind_Flag), intent(in) :: typekind
      integer, intent(in) :: expected_shape(3)
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_Geom) :: field_geom
      type(ESMF_TypeKind_Flag) :: field_typekind
      type(GeomId) :: id
      logical :: has_id
      integer :: field_shape(3)
      character(:), allocatable :: msg

      call ESMF_FieldGet(field, geom=field_geom, typekind=field_typekind, &
           _RC)
      id = mapl_GeomGetId(field_geom, isPresent=has_id, _RC)
      msg = WHO // ': geom has no MAPL geom id on port: ' // port_name
      _ASSERT(has_id, msg)
      msg = WHO // ': port is on the wrong geom: ' // port_name
      _ASSERT(mapl_SameGeom(field_geom, geom), msg)
      msg = WHO // ': typekind differs from value on port: ' // port_name
      _ASSERT(field_typekind == typekind, msg)
      field_shape = condensed_shape(field, _RC)
      msg = WHO // ': shape differs on port: ' // port_name
      _ASSERT(all(field_shape == expected_shape), msg)

      _RETURN(_SUCCESS)
   end subroutine check_port

end module mapl_VerticalDeltaBackTransform_mod
