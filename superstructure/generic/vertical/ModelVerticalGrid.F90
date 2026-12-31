#include "MAPL.h"

module mapl_ModelVerticalGrid_mod

   use mapl_ErrorHandling_mod
   use mapl_KeywordEnforcer_mod
   use mapl_vertical_grid_api
   use mapl_field_api
   use mapl_StateRegistry_mod
   use mapl_VirtualConnectionPt_mod
   use mapl_StateItemSpec_mod
   use mapl_StateItemSpec_mod
   use mapl_UngriddedDims_mod
   use mapl_StateItemSpec_mod
   use mapl_ExtensionFamily_mod
   use mapl_ComponentDriver_mod
   use mapl_VerticalStaggerLoc_mod
   use mapl_AspectId_mod
   use mapl_StateItemAspect_mod
   use mapl_ClassAspect_mod
   use mapl_FieldClassAspect_mod
   use mapl_GeomAspect_mod
   use mapl_UnitsAspect_mod
   use mapl_UngriddedDimsAspect_mod
   use mapl_AttributesAspect_mod
   use mapl_TypekindAspect_mod
   use mapl_QuantityTypeAspect_mod
   use mapl_NormalizationAspect_mod
   use mapl_VerticalGridAspect_mod
   use mapl_VerticalCoordinateDirection_mod
   use pfio
   use esmf
   use gftl2_StringVector, only: StringVector

   implicit none(type,external)
   private

   public :: ModelVerticalGridSpec
   public :: ModelVerticalGrid
   public :: ModelVerticalGridFactory

   type, extends(mapl_VerticalGridSpec) :: ModelVerticalGridSpec
      private
      type(StringVector) :: names
      type(StringVector) :: physical_dimensions
      integer :: num_levels = -1
      type(VerticalCoordinateDirection) :: coordinate_direction = VCOORD_DIRECTION_DOWN
   contains
      procedure :: make_grid
   end type ModelVerticalGridSpec

    type, extends(mapl_VerticalGrid) :: ModelVerticalGrid
       private
       type(ModelVerticalGridSpec) :: spec
       type(StateRegistry), pointer :: registry => null()
       ! The component that declared the grid and exports its coordinate
       ! fields; lets the graph name them without the registry.
       character(:), allocatable :: component_name
    contains
       procedure :: initialize
       procedure :: get_num_layers
       procedure :: get_units
       procedure :: get_coordinate_field
       procedure :: get_coordinate_field_with_coupler
!#      procedure :: is_identical_to
       procedure :: write_formatted
       procedure :: get_supported_physical_dimensions
       procedure :: matches

       ! subclass-specific methods
       procedure :: add_field
       procedure :: set_registry
       procedure :: get_registry
       procedure :: set_component_name
       procedure :: get_component_name
    end type ModelVerticalGrid

   ! Factory type
   type, extends(mapl_VerticalGridFactory) :: ModelVerticalGridFactory
   contains
      procedure :: get_name
      procedure :: supports_file_metadata
      procedure :: supports_config
      procedure :: create_spec_from_config
      procedure :: create_spec_from_file_metadata
   end type ModelVerticalGridFactory

   interface ModelVerticalGridSpec
      procedure new_ModelVerticalGridSpec
   end interface ModelVerticalGridSpec

   interface ModelVerticalGrid
      procedure new_ModelVerticalGrid_basic
   end interface ModelVerticalGrid

!#   interface operator(==)
!#      module procedure equal_ModelVerticalGrid
!#   end interface operator(==)

!#   interface operator(/=)
!#      module procedure not_equal_ModelVerticalGrid
!#   end interface operator(/=)

   ! TODO:
   ! - Ensure that there really is a vertical dimension

contains

   function new_ModelVerticalGridSpec(names, physical_dimensions, num_levels, coordinate_direction) result(spec)
      type(ModelVerticalGridSpec) :: spec
      type(StringVector), intent(in) :: names
      type(StringVector), intent(in) :: physical_dimensions
      integer, intent(in) ::  num_levels
      type(VerticalCoordinateDirection), optional, intent(in) :: coordinate_direction

      spec%names = names
      spec%physical_dimensions = physical_dimensions
      spec%num_levels = num_levels
      if (present(coordinate_direction)) spec%coordinate_direction = coordinate_direction

   end function new_ModelVerticalGridSpec

   function new_ModelVerticalGrid_basic(physical_dimension, short_name, num_levels) result(vgrid)
      type(ModelVerticalGrid) :: vgrid
      character(*), intent(in) :: physical_dimension
      character(*), intent(in) :: short_name
      integer, intent(in) :: num_levels

      vgrid%spec%num_levels = num_levels
      call vgrid%spec%names%push_back(short_name)
      call vgrid%spec%physical_dimensions%push_back(physical_dimension)
      ! Default coordinate direction is already set to VCOORD_DIRECTION_DOWN in VerticalGrid
   end function new_ModelVerticalGrid_basic


   integer function get_num_layers(this) result(num_layers)
      class(ModelVerticalGrid), intent(in) :: this
      num_layers = this%spec%num_levels
   end function get_num_layers

   function get_units(this, physical_dimension, rc) result(units)
      character(:), allocatable :: units
      class(ModelVerticalGrid), intent(in) :: this
      character(*), intent(in) :: physical_dimension
      integer, optional, intent(out) :: rc
      
      character(:), allocatable :: short_name
      type(VirtualConnectionPt) :: v_pt
      type(StateItemSpec), pointer :: primary
      type(StateItemSpec), pointer :: spec
      class(StateItemAspect), pointer :: class_aspect
      type(esmf_Field), allocatable :: field
      integer :: i, n
      integer :: status

      units = '<invalid>'

      n = this%spec%physical_dimensions%size()
      do i = 1, n
         if (this%spec%physical_dimensions%of(i) == physical_dimension) then
            short_name = this%spec%names%of(i)
            exit
         end if
      end do
      _ASSERT(i <= n, 'Physical dimension not found.')

      v_pt = VirtualConnectionPt(state_intent="export", short_name=short_name)
      primary => this%registry%get_primary_spec(v_pt, _RC)
      spec => primary

      class_aspect => spec%get_aspect(CLASS_ASPECT_ID, _RC)
      select type (class_aspect)
      type is (FieldClassAspect)
         call class_aspect%get_payload(field=field, _RC)
         call mapl_FieldGet(field, units=units, _RC)
      class default
         _FAIL("unsupported aspect type; must be FieldClassAspect")
      end select

      _RETURN(_SUCCESS)
   end function get_units


   subroutine add_field(this, short_name, physical_dimension)
      class(ModelVerticalGrid), intent(inout) :: this
      character(len=*), intent(in) :: short_name
      character(len=*), intent(in) :: physical_dimension

      call this%spec%names%push_back(short_name)
      call this%spec%physical_dimensions%push_back(physical_dimension)
   end subroutine add_field


   subroutine set_registry(this, registry)
      class(ModelVerticalGrid), intent(inout) :: this
      type(StateRegistry), target, intent(in) :: registry

      this%registry => registry
   end subroutine set_registry


   function get_registry(this) result(registry)
      class(ModelVerticalGrid), intent(in) :: this
      type(StateRegistry), pointer :: registry
      registry => this%registry
   end function get_registry

   subroutine set_component_name(this, component_name)
      class(ModelVerticalGrid), intent(inout) :: this
      character(*), intent(in) :: component_name

      this%component_name = component_name
   end subroutine set_component_name

   ! '' when no component declared the grid (built directly, not parsed).
   function get_component_name(this) result(component_name)
      class(ModelVerticalGrid), intent(in) :: this
      character(:), allocatable :: component_name

      component_name = ''
      if (allocated(this%component_name)) then
         component_name = this%component_name
      end if
   end function get_component_name

   function get_coordinate_field(this, physical_dimension, aspects, rc) result(field)
      type(ESMF_Field) :: field
      class(ModelVerticalGrid), intent(in) :: this
      character(*), intent(in) :: physical_dimension
      class(*), intent(in) :: aspects
      integer, optional, intent(out) :: rc

      class(ComponentDriver), pointer :: coupler
      integer :: status

      field = this%get_coordinate_field_with_coupler(physical_dimension, aspects, coupler=coupler, _RC)
      _RETURN(_SUCCESS)
   end function get_coordinate_field

   function get_coordinate_field_with_coupler(this, physical_dimension, aspects, coupler, rc) result(field)
      type(ESMF_Field) :: field
      class(ModelVerticalGrid), intent(in) :: this
      character(*), intent(in) :: physical_dimension
      class(*), intent(in) :: aspects
      class(ComponentDriver), pointer, intent(out) :: coupler
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i, n
      character(:), allocatable :: short_name
      type(VirtualConnectionPt) :: v_pt
      type(StateItemSpec), pointer :: new_extension
      type(StateItemSpec), pointer :: new_spec
      type(StateItemSpec), target :: goal_spec
      type(AspectMap), pointer :: goal_aspects
      class(StateItemAspect), pointer :: class_aspect
      class(StateItemAspect), allocatable :: aspect
      type(esmf_Field), allocatable :: field_

      n = this%spec%physical_dimensions%size()
      do i = 1, n
         if (this%spec%physical_dimensions%of(i) == physical_dimension) then
            short_name = this%spec%names%of(i)
            exit
         end if
      end do
      _ASSERT(i <= n, 'Physical dimension not found.')

      v_pt = VirtualConnectionPt(state_intent="export", short_name=short_name)

      ! Copy all provided aspects to goal_spec
      goal_aspects => goal_spec%get_aspects()
      select type (aspects)
      type is (AspectMap)
         goal_aspects = aspects
      class default
         _FAIL('aspects must be of type AspectMap')
      end select
      
      ! Add VerticalGridAspect (cannot be in input aspects due to aliasing)
      call goal_aspects%insert(VERTICAL_GRID_ASPECT_ID, VerticalGridAspect(vertical_grid=this, vertical_stagger=VERTICAL_STAGGER_EDGE))
      
      ! Add mirror aspects for coordinate field - these will inherit from source vertical grid
      ! No transform needed for these aspects on coordinate fields
      allocate(aspect, source=QuantityTypeAspect())
      call aspect%set_mirror(.true.)
      call goal_aspects%insert(QUANTITY_TYPE_ASPECT_ID, aspect)
      
      deallocate(aspect)
      allocate(aspect, source=NormalizationAspect())
      call aspect%set_mirror(.true.)
      call goal_aspects%insert(NORMALIZATION_ASPECT_ID, aspect)

      call goal_spec%create(_RC)

      new_extension => this%registry%extend(v_pt, goal_spec, _RC)
      coupler => new_extension%get_producer()
      new_spec => new_extension

      class_aspect => new_spec%get_aspect(CLASS_ASPECT_ID, _RC)
      select type (class_aspect)
      type is (FieldClassAspect)
         call class_aspect%get_payload(field=field_, _RC)
         _ASSERT(allocated(field_), 'expected payload to have a field')
         field = field_
      class default
         _FAIL("unsupported aspect type; must be FieldClassAspect")
      end select

      _RETURN(_SUCCESS)
   end function get_coordinate_field_with_coupler

   subroutine write_formatted(this, unit, iotype, v_list, iostat, iomsg)
      class(ModelVerticalGrid), intent(in) :: this
      integer, intent(in) :: unit
      character(*), intent(in) :: iotype
      integer, intent(in) :: v_list(:)
      integer, intent(out) :: iostat
      character(*), intent(inout) :: iomsg

!#      write(unit, "(a)", iostat=iostat, iomsg=iomsg) "ModelVerticalGrid("
!#      if (allocated(this%physical_dimension)) then
!#         write(unit, "(a, 3x, a, a)", iostat=iostat, iomsg=iomsg) new_line("a"), "physical_dimension: ", this%physical_dimension
!#      end if
!#      write(unit, "(a, 3x, a, g0)", iostat=iostat, iomsg=iomsg) new_line("a"), "num_levels: ", this%num_levels
!#      if (allocated(this%short_name)) then
!#         write(unit, "(a, 3x, a, a)", iostat=iostat, iomsg=iomsg) new_line("a"), "field: ", this%short_name
!#      end if
!#      write(unit, "(a)") ")"

      _UNUSED_DUMMY(this)
      _UNUSED_DUMMY(unit)
      _UNUSED_DUMMY(iotype)
      _UNUSED_DUMMY(v_list)
      _UNUSED_DUMMY(iostat)
      _UNUSED_DUMMY(iomsg)
   end subroutine write_formatted


   function get_supported_physical_dimensions(this) result(dimensions)
      type(StringVector) :: dimensions
      class(ModelVerticalGrid), target, intent(in) :: this

      dimensions = this%spec%physical_dimensions
   end function get_supported_physical_dimensions

   ! Factory methods
   subroutine initialize(this, spec)
      class(ModelVerticalGrid), intent(inout) :: this
      type(ModelVerticalGridSpec), intent(in) :: spec

      this%spec = spec
      call this%set_coordinate_direction(spec%coordinate_direction)
   end subroutine initialize

   function make_grid(this, rc) result(grid)
      class(mapl_VerticalGrid), allocatable :: grid
      class(ModelVerticalGridSpec), intent(in) :: this
      integer, optional, intent(out) :: rc

      type(ModelVerticalGrid) :: local_grid

      call local_grid%initialize(this)
      allocate(grid, source=local_grid)

      _RETURN(_SUCCESS)
   end function make_grid

   logical function matches(this, other)
      class(ModelVerticalGrid), intent(in) :: this
      class(mapl_VerticalGrid), intent(in) :: other

      matches = this%get_num_layers() == other%get_num_layers()
      if (.not. matches) return

      select type (other)
      type is (mapl_BasicVerticalGrid)
         matches = .true.
         return
      class default
         matches = .false.
      end select
   end function matches

   function get_name(this) result(name)
      character(len=:), allocatable :: name
      class(ModelVerticalGridFactory), intent(in) :: this
      
      name = "ModelVerticalGrid"

      _UNUSED_DUMMY(this)
   end function get_name

   function supports_file_metadata(this, file_metadata, rc) result(is_supported)
      logical :: is_supported
      class(ModelVerticalGridFactory), intent(in) :: this
      type(FileMetadata), intent(in), target :: file_metadata
      integer, optional, intent(out) :: rc
      
      ! Implementation would check if file_metadata contains required information
      is_supported = .false.  ! Placeholder

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(this)
      _UNUSED_DUMMY(file_metadata)
   end function supports_file_metadata

   function supports_config(this, config, rc) result(is_supported)
      logical :: is_supported
      class(ModelVerticalGridFactory), intent(in) :: this
      type(esmf_HConfig), intent(in) :: config
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: has_grid_type
      logical :: has_fields
      logical :: has_num_levels
      character(len=:), allocatable :: grid_type

      is_supported = .false.

      has_grid_type = esmf_HConfigIsDefined(config, keyString="grid_type", _RC)
      _RETURN_UNLESS(has_grid_type)

      grid_type = esmf_HConfigAsString(config, keyString="grid_type", _RC)
      _RETURN_UNLESS(grid_type == 'model')

      has_fields = esmf_HConfigIsDefined(config, keyString="fields", _RC)
      _RETURN_UNLESS(has_fields)

      ! We need num_levels to bootstrap, as field gets num levels from grid
      has_num_levels = esmf_HConfigIsDefined(config, keyString="num_levels", _RC)
      _RETURN_UNLESS(has_num_levels)
      
      is_supported = .true.

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(this)
   end function supports_config

   function create_spec_from_config(this, config, rc) result(spec)
      class(mapl_VerticalGridSpec), allocatable :: spec
      class(ModelVerticalGridFactory), intent(in) :: this
      type(esmf_HConfig), intent(in), target :: config
      integer, intent(out), optional :: rc

      integer :: status
      type(ESMF_HConfig) :: fields_cfg
      type(ESMF_HConfigIter) :: iter, b, e
      character(len=:), allocatable :: physical_dimension
      character(len=:), allocatable :: field_name
      character(len=:), allocatable :: direction_str
      logical :: has_direction

      allocate(ModelVerticalGridSpec :: spec)

      select type (spec)
      type is (ModelVerticalGridSpec)
         
         spec%num_levels = esmf_HConfigAsI4(config, keyString="num_levels", _RC)

         ! Optional: native ordering of this model's vertical coordinate
         ! arrays. DOWN means coordinate values increase with index (e.g.
         ! pressure edges listed top-of-atmosphere first, the GEOS
         ! convention); UP means values decrease with index. Defaults to
         ! DOWN if not specified.
         has_direction = esmf_HConfigIsDefined(config, keyString="direction", _RC)
         if (has_direction) then
            direction_str = esmf_HConfigAsString(config, keyString="direction", _RC)
            spec%coordinate_direction = VerticalCoordinateDirection(direction_str)
            _ASSERT(spec%coordinate_direction /= VCOORD_DIRECTION_INVALID, "invalid 'direction' for model vertical_grid: "//direction_str)
         end if

         fields_cfg = esmf_HConfigCreateAt(config, keyString="fields", _RC)
         
         b = esmf_HConfigIterBegin(fields_cfg)
         e = ESMF_HConfigIterEnd(fields_cfg)
         iter = b
         do while (ESMF_HConfigIterLoop(iter, b, e))
            physical_dimension = ESMF_HConfigAsStringMapKey(iter, _RC)
            field_name = ESMF_HConfigAsStringMapVal(iter, _RC)
            call spec%names%push_back(field_name)
            call spec%physical_dimensions%push_back(physical_dimension)
         end do
         call esmf_HConfigDestroy(fields_cfg, _RC)
      end select

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(this)
   end function create_spec_from_config

   function create_spec_from_file_metadata(this, file_metadata, rc) result(spec)
      class(mapl_VerticalGridSpec), allocatable :: spec
      class(ModelVerticalGridFactory), intent(in) :: this
      type(FileMetadata), intent(in), target :: file_metadata
      integer, intent(out), optional :: rc
      
      ! Placeholder implementation - not yet implemented
      ! Return empty spec to satisfy Fortran requirement for defined result
      spec = ModelVerticalGridSpec(names=StringVector(), physical_dimensions=StringVector(), num_levels=0)
      
      _UNUSED_DUMMY(this)
      _UNUSED_DUMMY(file_metadata)
      _RETURN(_FAILURE)
   end function create_spec_from_file_metadata

   ! Helper function to get default units for a physical dimension
   function get_default_units(physical_dimension) result(units)
      character(len=:), allocatable :: units
      character(len=*), intent(in) :: physical_dimension
      
      select case (physical_dimension)
         case ('pressure')
            units = 'Pa'
         case ('height', 'altitude')
            units = 'm'
         case ('depth')
            units = 'm'
         case ('layer')
            units = '1'
         case default
            units = '<unknown>'
      end select
   end function get_default_units
   
end module mapl_ModelVerticalGrid_mod
