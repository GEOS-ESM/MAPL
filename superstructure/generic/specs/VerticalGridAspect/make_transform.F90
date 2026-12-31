#include "MAPL.h"

submodule (mapl_VerticalGridAspect_mod) make_transform_smod

   use mapl_ModelVerticalGrid_mod, only: ModelVerticalGrid
   use mapl_ComponentDriver_mod
   use mapl_StandardNameAspect_mod, only: StandardNameAspect
   use mapl_FieldClassAspect_mod, only: fieldClassAspect
   ! ifort sees more than one find here (error #6405).
   use gftl2_StringVector, only: string_vector_find => find

   implicit none(type,external)

contains

   module function make_transform(src, dst, other_aspects, rc) result(transform)
      class(ExtensionTransform), allocatable :: transform
      class(VerticalGridAspect), intent(in) :: src
      class(StateItemAspect), intent(in) :: dst
      type(AspectMap), target, intent(in) :: other_aspects
      integer, optional, intent(out) :: rc

      class(ComponentDriver), pointer :: v_in_coupler
      class(ComponentDriver), pointer :: v_out_coupler
      type(ESMF_Field) :: v_in_field, v_out_field
      type(VerticalGridAspect) :: dst_
      type(NormalizationAspect) :: norm_aspect
      type(MAPL_NormalizationType) :: norm_type
      type(AspectMap) :: coord_aspects
      character(:), allocatable :: units
      character(:), allocatable :: physical_dimension
      type(VerticalCoordinateDirection) :: src_alignment, dst_alignment
      logical :: grids_match
      logical :: needs_normalization
      type(VerticalRegridParam) :: regrid_param
      integer :: status

      if (src%is_mirror()) then
         allocate(transform, source=ExtendTransform())
         _RETURN(_SUCCESS)
      end if

      allocate(transform, source=NullTransform()) ! just in case
      dst_ = to_VerticalGridAspect(dst, _RC)

      ! Query NormalizationAspect to determine if normalization is needed
      ! for conservative vertical regridding. If NormalizationAspect is not present,
      ! default to no normalization (status will be non-zero).
      needs_normalization = .false.
      if (dst_%regrid_method == VERTICAL_REGRID_CONSERVATIVE) then
         norm_aspect = to_NormalizationAspect(other_aspects, rc=status)
         if (status == _SUCCESS) then
            norm_type = norm_aspect%get_normalization_type(_RC)
            needs_normalization = (norm_type /= MAPL_NORMALIZE_NONE)
         end if
      end if

      physical_dimension = find_common_physical_dimension(src, dst_, _RC)
      units = dst_%vertical_grid%get_units(physical_dimension, _RC)

      ! Build aspect map for coordinate field creation. The coordinate field
      ! (e.g. PLE/ZLE) is a different physical quantity than the payload
      ! field being regridded, so the payload's own UnitsAspect and
      ! StandardNameAspect (inherited wholesale via `other_aspects`, which
      ! belongs to the payload connection) must not be imposed as match
      ! requirements on it - only UnitsAspect was previously overridden;
      ! StandardNameAspect was not, causing a spurious standard_name
      ! convention violation (in STRICT mode) whenever the payload's
      ! standard_name differs from the coordinate field's own (the normal
      ! case - e.g. payload "air_temperature" vs coordinate "air_pressure").
      ! Likewise, the payload's CLASS aspect (e.g. a VectorBracketClassAspect
      ! for a "[U,V]"-style bracketed/vector variable) must not be imposed on
      ! the coordinate field, which is always a plain scalar field; use a
      ! WildcardClassAspect so it matches whatever concrete FieldClassAspect
      ! the coordinate field export actually has.
      coord_aspects = other_aspects
      call coord_aspects%insert(UNITS_ASPECT_ID, UnitsAspect(units))
      call coord_aspects%insert(STANDARD_NAME_ASPECT_ID, StandardNameAspect())
      call coord_aspects%insert(CLASS_ASPECT_ID, FieldClassAspect())

      select type (vg => src%vertical_grid)
      type is (ModelVerticalGrid)
         v_in_field = vg%get_coordinate_field_with_coupler(physical_dimension, &
              coord_aspects, coupler=v_in_coupler, _RC)
      class default
         v_in_field = src%vertical_grid%get_coordinate_field( &
              physical_dimension, coord_aspects, _RC)
         v_in_coupler => null()
      end select

      select type (vg => dst_%vertical_grid)
      type is (ModelVerticalGrid)
         v_out_field = vg%get_coordinate_field_with_coupler(physical_dimension, &
              coord_aspects, coupler=v_out_coupler, _RC)
      class default
         v_out_field = dst_%vertical_grid%get_coordinate_field( &
              physical_dimension, coord_aspects, _RC)
         v_out_coupler => null()
      end select

      ! Get resolved alignments
      src_alignment = src%get_resolved_alignment()
      dst_alignment = dst_%get_resolved_alignment()

      ! Check if grids are the same (degenerate case)
      grids_match = dst_%vertical_grid%get_id() == src%vertical_grid%get_id()
      if (.not. grids_match) then
         grids_match = src%vertical_grid%matches(dst_%vertical_grid)
      end if

      ! If grids match AND alignments match, no transform needed
      if (grids_match .and. (src_alignment == dst_alignment)) then
         deallocate(transform)
         allocate(transform, source=NullTransform())
         _RETURN(_SUCCESS)
      end if

      ! Build regrid parameters
      regrid_param%stagger_in = src%vertical_stagger
      regrid_param%stagger_out = dst_%vertical_stagger
      regrid_param%method = dst_%regrid_method
      regrid_param%src_alignment = src_alignment
      regrid_param%dst_alignment = dst_alignment
      regrid_param%is_degenerate_case = grids_match
      regrid_param%needs_normalization = needs_normalization

      deallocate(transform)
      transform = VerticalRegridTransform(v_in_field, v_in_coupler, v_out_field, v_out_coupler, regrid_param)

      _RETURN(_SUCCESS)
   end function make_transform

   module function find_common_physical_dimension(src, dst, rc) result(physical_dimension)
      character(:), allocatable :: physical_dimension
      class(VerticalGridAspect), intent(in) :: src
      class(VerticalGridAspect), intent(in) :: dst
      integer, optional, intent(out) :: rc

      type(StringVector) :: vec_in
      type(StringVector) :: vec_out
      integer :: i
      integer :: status

      physical_dimension = 'not found'
      vec_in = src%vertical_grid%get_supported_physical_dimensions()
      vec_out = dst%vertical_grid%get_supported_physical_dimensions()

      do i = 1, vec_in%size()
         if (string_vector_find(vec_out%begin(), vec_out%end(), vec_in%of(i)) /= vec_out%end()) then
            physical_dimension = vec_in%of(i)
            _RETURN(_SUCCESS)
         end if
      end do

      _FAIL('No common physical dimension found between source and destination VerticalGridAspect')
   end function find_common_physical_dimension

end submodule make_transform_smod
