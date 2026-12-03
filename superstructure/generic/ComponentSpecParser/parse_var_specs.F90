#include "MAPL.h"

submodule (mapl_ComponentSpecParser_mod) parse_var_specs_smod
   use mapl_VerticalGrid_mod
   use mapl_HorizontalDimsSpec_mod
   use mapl_QuantityType_mod, only: QuantityType, QUANTITY_UNKNOWN, operator(/=)
   implicit none(type,external)

   character(*), parameter :: KEY_DIMS = 'dims'
   character(*), parameter :: KEY_QUANTITY_TYPE = 'quantity_type'
   ! Item-level key; the component-level vertical_grid section is separate.
   character(*), parameter :: KEY_ITEM_VERTICAL_GRID = 'vertical_grid'
   character(*), parameter :: VALUE_DEFERRED = 'deferred'

contains

   ! A component is not required to have var_specs.   E.g, in theory GCM gridcomp will not
   ! have var specs in MAPL3, as it does not really have a preferred geom on which to declare
   ! imports and exports.
   module function parse_var_specs(hconfig, registry, component_name, rc) result(var_specs)
      type(VariableSpecVector) :: var_specs
      type(ESMF_HConfig), intent(in) :: hconfig
      type(StateRegistry), target, intent(in) :: registry
      character(*), intent(in) :: component_name
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: has_states_section
      type(ESMF_HConfig) :: subcfg

      has_states_section = ESMF_HConfigIsDefined(hconfig,keyString=COMPONENT_STATES_SECTION, _RC)
      _RETURN_UNLESS(has_states_section)

      subcfg = ESMF_HConfigCreateAt(hconfig,keyString=COMPONENT_STATES_SECTION, _RC)

      call parse_state_specs(var_specs, subcfg, COMPONENT_INTERNAL_STATE_SECTION, component_name, _RC)
      call parse_state_specs(var_specs, subcfg, COMPONENT_EXPORT_STATE_SECTION, component_name, _RC)
      call parse_state_specs(var_specs, subcfg, COMPONENT_IMPORT_STATE_SECTION, component_name, _RC)

      call ESMF_HConfigDestroy(subcfg, _RC)

      _RETURN(_SUCCESS)
   contains

      subroutine parse_state_specs(var_specs, hconfig, state_intent, component_name, rc)
         type(VariableSpecVector), intent(inout) :: var_specs
         type(ESMF_HConfig), target, intent(in) :: hconfig
         character(*), intent(in) :: state_intent
         character(*), intent(in) :: component_name
         integer, optional, intent(out) :: rc

         type(VariableSpec) :: var_spec
         type(ESMF_HConfigIter) :: iter,e,b
         character(:), allocatable :: name
         character(:), allocatable :: short_name
         type(ESMF_HConfig) :: attributes
         type(ESMF_TypeKind_Flag) :: typekind
         real, allocatable :: fill_value
         type(VerticalStaggerLoc) :: vertical_stagger
         character(:), allocatable :: vertical_alignment
         logical :: has_vertical_alignment
         type(UngriddedDims) :: ungridded_dims
         logical :: ungridded_dims_deferred, vertical_grid_deferred
         logical :: vertical_stagger_deferred, vertical_alignment_deferred
         character(:), allocatable :: standard_name
         character(:), allocatable :: long_name
         character(:), allocatable :: units
         character(:), allocatable :: expression
         type(ESMF_StateItem_Flag) :: itemtype
         type(ESMF_StateIntent_Flag) :: esmf_state_intent

         type(StringVector) :: service_items
         integer :: status
         logical :: has_state
         logical :: has_standard_name
         logical :: has_long_name
         logical :: has_units
         logical :: has_expression
         logical :: has_dims
         type(QuantityType) :: quantity_type
         logical :: mirror_geom, has_mirror_geom
         logical :: mirror_vgrid, has_mirror_vgrid
         character(:), allocatable :: dims_str
         type(HorizontalDimsSpec) :: horizontal_dims_spec
         type(ESMF_HConfig) :: subcfg
         type(StringVector) :: dependencies

         type(GeometrySpec) :: geometry_spec
         type(mapl_GeomId) :: geom_id
         type(mapl_MaplGeom), pointer :: mapl_geom
         type(mapl_GeomManager), pointer :: geom_mgr
         type(ESMF_Geom), allocatable :: geom
         class(VerticalGrid), allocatable :: vertical_grid

         has_state = ESMF_HConfigIsDefined(hconfig,keyString=state_intent, _RC)
         _RETURN_UNLESS(has_state)

         subcfg = ESMF_HConfigCreateAt(hconfig,keyString=state_intent, _RC)

         b = ESMF_HConfigIterBegin(subcfg, _RC)
         e = ESMF_HConfigIterEnd(subcfg, _RC)
         iter = b
         do while (ESMF_HConfigIterLoop(iter,b,e))
            name = ESMF_HConfigAsStringMapKey(iter, _RC)
            attributes = ESMF_HConfigCreateAtMapVal(iter,_RC)

            short_name = name

            geom_id = mapl_new_GeomId()
            if (allocated(geom)) deallocate(geom)
            if (allocated(vertical_grid)) deallocate(vertical_grid)

            typekind = to_typekind(attributes, _RC)
            call val_to_float(fill_value, attributes, KEY_FILL_VALUE, _RC)
            vertical_stagger = to_VerticalStaggerLoc(attributes, short_name, &
                 vertical_stagger_deferred, _RC)
            ungridded_dims_deferred = &
                 is_deferred_ungridded_dims(attributes, short_name, _RC)
            ungridded_dims = UngriddedDims()
            if (.not. ungridded_dims_deferred) then
               ungridded_dims = to_UngriddedDims(attributes, _RC)
            end if
            vertical_grid_deferred = &
                 is_deferred_vertical_grid(attributes, short_name, _RC)

            horizontal_dims_spec = HORIZONTAL_DIMS_GEOM
            has_dims = ESMF_HConfigIsDefined(attributes, keyString=KEY_DIMS, _RC)
            if (has_dims) then
               dims_str = ESMF_HConfigAsString(attributes, keyString=KEY_DIMS, _RC)
               select case (ESMF_UtilStringLowerCase(dims_str))
               case ('z')
                  horizontal_dims_spec = HORIZONTAL_DIMS_NONE
               case ('mirror')
                  horizontal_dims_spec = HORIZONTAL_DIMS_MIRROR
               end select
            end if

            call to_quantity_type(quantity_type, attributes, _RC)

            mirror_geom = .false.
            has_mirror_geom = ESMF_HConfigIsDefined(attributes, keyString=KEY_GEOMETRY_MIRROR, _RC)
            if (has_mirror_geom) then
               mirror_geom = ESMF_HConfigAsLogical(attributes, keyString=KEY_GEOMETRY_MIRROR, _RC)
            end if

            if (allocated(vertical_alignment)) deallocate(vertical_alignment)
            vertical_alignment_deferred = .false.
            has_vertical_alignment = ESMF_HConfigIsDefined(attributes, keyString=KEY_VERTICAL_ALIGNMENT, _RC)
            if (has_vertical_alignment) then
               vertical_alignment = ESMF_HConfigAsString(attributes, keyString=KEY_VERTICAL_ALIGNMENT, _RC)
               if (is_deferred_value(vertical_alignment)) then
                  vertical_alignment_deferred = .true.
                  deallocate(vertical_alignment)
               end if
            end if

            mirror_vgrid = .false.
            has_mirror_vgrid = ESMF_HConfigIsDefined(attributes, keyString=KEY_VERTICAL_GRID_MIRROR, _RC)
            if (has_mirror_vgrid) then
               mirror_vgrid = ESMF_HConfigAsLogical(attributes, keyString=KEY_VERTICAL_GRID_MIRROR, _RC)
            end if

            has_standard_name = ESMF_HConfigIsDefined(attributes,keyString='standard_name', _RC)
            if (has_standard_name) then
               standard_name = ESMF_HConfigAsString(attributes,keyString='standard_name', _RC)
            end if

            has_long_name = ESMF_HConfigIsDefined(attributes,keyString='long_name', _RC)
            if (has_long_name) then
               long_name = ESMF_HConfigAsString(attributes,keyString='long_name', _RC)
            end if

            has_units = ESMF_HConfigIsDefined(attributes,keyString='units', _RC)
            if (has_units) then
               units = ESMF_HConfigAsString(attributes,keyString='units', _RC)
            end if

            has_expression = ESMF_HConfigIsDefined(attributes,keyString='expression', _RC)
            if (has_expression) then
               expression = ESMF_HConfigAsString(attributes,keyString='expression', _RC)
            end if

            itemtype = to_itemtype(attributes, _RC)
            call to_service_items(service_items, attributes, _RC)

            dependencies = to_dependencies(attributes, _RC)

             geometry_spec = parse_geometry_spec(attributes, registry, component_name//"::"//short_name, _RC)
             geom_id = geometry_spec%geom_id
             if (allocated(geometry_spec%geom_spec)) then
                geom_mgr => mapl_get_geom_manager()
                mapl_geom => geom_mgr%get_mapl_geom(geometry_spec%geom_spec, _RC)
               geom = mapl_geom%get_geom()
            end if
            if (allocated(geometry_spec%vertical_grid)) then
               vertical_grid = geometry_spec%vertical_grid
            end if


            esmf_state_intent = to_esmf_state_intent(state_intent)
            var_spec = make_VariableSpec(esmf_state_intent, short_name=short_name, &
                 units=units, &
                 itemtype=itemtype, &
                 typekind=typekind, &
                 vertical_stagger=vertical_stagger, &
                 vertical_alignment=vertical_alignment, &
                 ungridded_dims=ungridded_dims, &
                 fill_value=fill_value, &
                 service_items=service_items, &
                 standard_name=standard_name, &
                 long_name=long_name, &
                 dependencies=dependencies, &
                  expression=expression, &
                  geom_id=geom_id, &
                  geom=geom, &
                 vertical_grid=vertical_grid, &
                 horizontal_dims_spec=horizontal_dims_spec, &
                 quantity_type=quantity_type, &
                 mirror_geom=mirror_geom, &
                 mirror_vgrid=mirror_vgrid, &
                 ungridded_dims_deferred=ungridded_dims_deferred, &
                 vertical_grid_deferred=vertical_grid_deferred, &
                 vertical_stagger_deferred=vertical_stagger_deferred, &
                 vertical_alignment_deferred=vertical_alignment_deferred, _RC)

            if (allocated(units)) deallocate(units)
            if (allocated(standard_name)) deallocate(standard_name)
            if (allocated(long_name)) deallocate(long_name)
            call var_specs%push_back(var_spec)

            call ESMF_HConfigDestroy(attributes, _RC)

         end do

         call ESMF_HConfigDestroy(subcfg, _RC)

         _RETURN(_SUCCESS)
      end subroutine parse_state_specs

      subroutine val_to_float(x, attributes, key, rc)
         real, allocatable, intent(out) :: x
         type(ESMF_HConfig), intent(in) :: attributes
         character(*), intent(in) :: key
         integer, optional, intent(out) :: rc

         integer :: status
         logical :: has_fill_value

         has_fill_value = ESMF_HConfigIsDefined(attributes, keyString=key, _RC)
         _RETURN_UNLESS(has_fill_value)

         allocate(x)
         x = ESMF_HConfigAsR4(attributes, keyString=KEY_FILL_VALUE, _RC)

         _RETURN(_SUCCESS)
      end subroutine val_to_float

      ! The value is a full QuantityType name, case-folded. QuantityType(name)
      ! maps an unknown string to QUANTITY_UNKNOWN, so the check is here.
      subroutine to_quantity_type(quantity_type, attributes, rc)
         type(QuantityType), intent(out) :: quantity_type
         type(ESMF_HConfig), intent(in) :: attributes
         integer, optional, intent(out) :: rc

         integer :: status
         logical :: has_quantity_type
         character(:), allocatable :: written, name, msg

         quantity_type = QUANTITY_UNKNOWN
         has_quantity_type = ESMF_HConfigIsDefined(attributes, keyString=KEY_QUANTITY_TYPE, _RC)
         _RETURN_UNLESS(has_quantity_type)

         written = ESMF_HConfigAsString(attributes, keyString=KEY_QUANTITY_TYPE, _RC)
         name = ESMF_UtilStringUpperCase(written)
         quantity_type = QuantityType(name)
         msg = 'Unsupported quantity_type: <' // written // '>'
         _ASSERT(quantity_type /= QUANTITY_UNKNOWN .or. name == 'QUANTITY_UNKNOWN', msg)

         _RETURN(_SUCCESS)
      end subroutine to_quantity_type

      function to_typekind(attributes, rc) result(typekind)
         use :: mapl_typekind_mod, only: MAPL_TYPEKIND_MIRROR
         type(ESMF_TypeKind_Flag) :: typekind
         type(ESMF_HConfig), intent(in) :: attributes
         integer, optional, intent(out) :: rc

         integer :: status
         logical :: typekind_is_specified
         character(:), allocatable :: typekind_str

         typekind = ESMF_TYPEKIND_R4 ! GEOS defaults

         typekind_is_specified = ESMF_HConfigIsDefined(attributes, keyString='typekind', _RC)
         _RETURN_UNLESS(typekind_is_specified)

         typekind_str= ESMF_HConfigAsString(attributes,keyString='typekind',_RC)
         select case (ESMF_UtilStringLowerCase(typekind_str))
         case ('r4')
            typekind = ESMF_TYPEKIND_R4
         case ('r8')
            typekind = ESMF_TYPEKIND_R8
         case ('i4')
            typekind = ESMF_TYPEKIND_I4
         case ('i8')
            typekind = ESMF_TYPEKIND_I8
         case ('mirror')
            typekind = MAPL_TYPEKIND_MIRROR
         case default
            _FAIL('Unsupported typekind: <'//typekind_str//'>')
         end select

         _RETURN(_SUCCESS)
      end function to_typekind

      ! vertical_dim_spec: deferred leaves the stagger INVALID, as an omitted
      ! key does, and reports the marker separately.
      function to_VerticalStaggerLoc(attributes, short_name, deferred, rc) &
           result(vertical_stagger)
         type(VerticalStaggerLoc) :: vertical_stagger
         type(ESMF_HConfig), intent(in) :: attributes
         character(*), intent(in) :: short_name
         logical, intent(out) :: deferred
         integer, optional, intent(out) :: rc

         integer :: status
         character(:), allocatable :: vertical_str, msg
         logical :: has_vertical_stagger

         deferred = .false.
         vertical_stagger = VERTICAL_STAGGER_INVALID
         has_vertical_stagger = ESMF_HConfigIsDefined(attributes,keyString=KEY_VERTICAL_STAGGER, _RC)
         _RETURN_UNLESS(has_vertical_stagger)

         vertical_str = ESMF_HConfigAsString(attributes,keyString=KEY_VERTICAL_STAGGER,_RC)

         select case (ESMF_UtilStringLowerCase(vertical_str))
         case ('vertical_dim_none', 'n', 'none')
            vertical_stagger = VERTICAL_STAGGER_NONE
         case ('vertical_dim_center', 'c', 'center')
            vertical_stagger = VERTICAL_STAGGER_CENTER
         case ('vertical_dim_edge', 'e', 'edge')
            vertical_stagger = VERTICAL_STAGGER_EDGE
         case ('vertical_dim_mirror', 'm', 'mirror')
            vertical_stagger = VERTICAL_STAGGER_MIRROR
         case (VALUE_DEFERRED)
            deferred = .true.
         case default
            msg = 'Unsupported vertical_dim_spec <' // vertical_str // '>: '
            _FAIL(msg // short_name)
         end select

         _RETURN(_SUCCESS)
      end function to_VerticalStaggerLoc

      logical function is_deferred_value(value)
         character(*), intent(in) :: value

         is_deferred_value = ESMF_UtilStringLowerCase(value) == VALUE_DEFERRED
      end function is_deferred_value

      ! ungridded_dims is normally a sequence; the scalar deferred is the
      ! marker. Any other scalar is an error rather than an empty list.
      function is_deferred_ungridded_dims(attributes, short_name, rc) &
           result(deferred)
         logical :: deferred
         type(ESMF_HConfig), intent(in) :: attributes
         character(*), intent(in) :: short_name
         integer, optional, intent(out) :: rc

         integer :: status
         logical :: is_defined, is_scalar
         character(:), allocatable :: value, msg
         character(*), parameter :: KEY = KEY_UNGRIDDED_DIMS

         deferred = .false.
         is_defined = ESMF_HConfigIsDefined(attributes, keyString=KEY, _RC)
         _RETURN_UNLESS(is_defined)

         is_scalar = ESMF_HConfigIsScalar(attributes, keyString=KEY, _RC)
         _RETURN_UNLESS(is_scalar)

         value = ESMF_HConfigAsString(attributes, keyString=KEY, _RC)
         msg = 'ungridded_dims must be a sequence or deferred, not <' // &
              value // '>: ' // short_name
         _ASSERT(is_deferred_value(value), msg)
         deferred = .true.

         _RETURN(_SUCCESS)
      end function is_deferred_ungridded_dims

      ! An item-level vertical_grid key exists only for the deferred marker;
      ! a concrete item grid is declared under the item's geometry section.
      function is_deferred_vertical_grid(attributes, short_name, rc) &
           result(deferred)
         logical :: deferred
         type(ESMF_HConfig), intent(in) :: attributes
         character(*), intent(in) :: short_name
         integer, optional, intent(out) :: rc

         integer :: status
         logical :: is_defined, is_scalar
         character(:), allocatable :: value, msg
         character(*), parameter :: KEY = KEY_ITEM_VERTICAL_GRID

         deferred = .false.
         is_defined = ESMF_HConfigIsDefined(attributes, keyString=KEY, _RC)
         _RETURN_UNLESS(is_defined)

         is_scalar = ESMF_HConfigIsScalar(attributes, keyString=KEY, _RC)
         msg = 'vertical_grid on an item must be the scalar deferred: ' // &
              short_name
         _ASSERT(is_scalar, msg)
         value = ESMF_HConfigAsString(attributes, keyString=KEY, _RC)
         msg = 'vertical_grid on an item must be deferred, not <' // &
              value // '>: ' // short_name
         _ASSERT(is_deferred_value(value), msg)
         deferred = .true.

         _RETURN(_SUCCESS)
      end function is_deferred_vertical_grid

      function to_UngriddedDims(attributes,rc) result(ungridded_dims)
         type(UngriddedDims) :: ungridded_dims
         type(ESMF_HConfig), intent(in) :: attributes
         integer, optional, intent(out) :: rc

         integer :: status
         type(ESMF_HConfig) :: dim_specs, dim_spec
         character(len=:), allocatable :: dim_name, dim_units
         real, allocatable :: coordinates(:)
         integer :: dim_size,i
         type(UngriddedDim) :: temp_dim

         logical :: has_ungridded_dims, has_name, has_units, has_extent, has_coordinates
         integer :: n_specs

         has_ungridded_dims = ESMF_HConfigIsDefined(attributes, keyString=KEY_UNGRIDDED_DIMS, _RC)
         _RETURN_UNLESS(has_ungridded_dims)

         dim_specs = ESMF_HConfigCreateAt(attributes, keyString=KEY_UNGRIDDED_DIMS, _RC)

         n_specs = ESMF_HConfigGetSize(dim_specs, _RC)
         do i = 1, n_specs
            dim_spec = ESMF_HConfigCreateAt(dim_specs, index=i, _RC)
            has_name = ESMF_HConfigIsDefined(dim_spec,keyString=KEY_UNGRIDDED_DIM_NAME)
            has_units = ESMF_HConfigIsDefined(dim_spec,keyString=KEY_UNGRIDDED_DIM_UNITS)
            has_extent = ESMF_HConfigIsDefined(dim_spec,keyString=KEY_UNGRIDDED_DIM_EXTENT)
            has_coordinates = ESMF_HConfigIsDefined(dim_spec,keyString=KEY_UNGRIDDED_DIM_COORDINATES)
            _ASSERT(.not.(has_extent .and. has_coordinates), "Both extent and coordinates specified")
            if (has_name) then
               dim_name = ESMF_HConfigAsString(dim_spec, keyString=KEY_UNGRIDDED_DIM_NAME, _RC)
            end if
            if (has_units) then
               dim_units = ESMF_HConfigAsString(dim_spec, keyString=KEY_UNGRIDDED_DIM_UNITS, _RC)
            end if
            if (has_extent) then
               dim_size = ESMF_HConfigAsI4(dim_spec, keyString=KEY_UNGRIDDED_DIM_EXTENT, _RC)
               temp_dim = UngriddedDim(dim_size, name=dim_name, units=dim_units)
            end if
            if (has_coordinates) then
               coordinates = ESMF_HConfigAsR4Seq(dim_spec, keyString=KEY_UNGRIDDED_DIM_COORDINATES, _RC)
               temp_dim = UngriddedDim(coordinates, name=dim_name, units=dim_units)
            end if
            call ungridded_dims%add_dim(temp_dim, _RC)
            call ESMF_HConfigDestroy(dim_spec, _RC)
         end do

         call ESMF_HConfigDestroy(dim_specs, _RC)

         _RETURN(_SUCCESS)
      end function to_UngriddedDims


     subroutine to_service_items(service_items, attributes, rc)
         type(StringVector), intent(out) :: service_items
         type(ESMF_HConfig), target, intent(in) :: attributes
         integer, optional, intent(out) :: rc

         integer :: status
         type(ESMF_HConfig) :: seq
         integer :: num_items, i
         character(:), allocatable :: item_name
         logical :: has_service_items

         has_service_items = ESMF_HConfigIsDefined(attributes,keyString='items',_RC)
         _RETURN_UNLESS(has_service_items)

         seq = ESMF_HConfigCreateAt(attributes,keyString='items',_RC)
         _ASSERT(ESMF_HConfigIsSequence(seq),"items must be a sequence")
         num_items = ESMF_HConfigGetSize(seq,_RC)
         do i = 1,num_items
            item_name = ESMF_HConfigAsString(seq,index = i, _RC)
            call service_items%push_back(item_name)
         end do

         _RETURN(_SUCCESS)
      end subroutine to_service_items

      function to_dependencies(attributes, rc) result(dependencies)
         type(StringVector) :: dependencies
         type(ESMF_HConfig), intent(in) :: attributes
         integer, optional, intent(out) :: rc

         integer :: status
         logical :: has_dependencies
         type(ESMF_HConfig) :: dependencies_hconfig
         integer :: i, n_dependencies
         character(:), allocatable :: name

         dependencies = StringVector()
         has_dependencies = ESMF_HConfigIsDefined(attributes, keyString='dependencies', _RC)
         _RETURN_UNLESS(has_dependencies)

         dependencies_hconfig = ESMF_HConfigCreateAt(attributes, keyString='dependencies', _RC)
         _ASSERT(ESMF_HConfigIsSequence(dependencies_hconfig), 'expected sequence for attribute <dependencies>')
         n_dependencies = ESMF_HConfigGetSize(dependencies_hconfig, _RC)

         do i = 1, n_dependencies
            name = ESMF_HConfigAsString(dependencies_hconfig, index=i, _RC)
            call dependencies%push_back(name)
         end do

         _RETURN(_SUCCESS)
      end function to_dependencies

   end function parse_var_specs

end submodule parse_var_specs_smod
