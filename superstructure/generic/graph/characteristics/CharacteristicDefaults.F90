#include "MAPL.h"

!------------------------------------------------------------------------------
! CharacteristicDefaults: the values a component supplies after ADVERTISE
! (at GEOM_B) to the item characteristics that were DEFERRED. Each
! characteristic takes what it needs through
! StateItemCharacteristic%resolve_deferred; callers never name a kind.
!
! Graph layer only: holds plain values, no OuterMetaComponent. A new kind
! with a component-supplied value adds its component here.
!
! component_scope marks the GEOM_B defaults, where an absent vertical grid
! means the component has none. A set holding only what one realized field
! showed (harvest) is not component scope: an absent grid there is unknown.
! harvest_scope marks such a set; only there does a stagger say what the
! provider recorded, so only there may an entry waiting for its provider be
! dropped. The vertical direction is only ever a recorded one.
!------------------------------------------------------------------------------
module mapl_CharacteristicDefaults_mod
   use ESMF, only: ESMF_Geom, ESMF_TypeKind_Flag
   use mapl_EsmfRegridder_mod, only: EsmfRegridderParam
   use mapl_GeomId_mod, only: GeomId
   use mapl_VerticalGrid_mod, only: VerticalGrid
   use mapl_VerticalStaggerLoc_mod, only: VerticalStaggerLoc
   use mapl_VerticalCoordinateDirection_mod, only: VerticalCoordinateDirection
   use mapl_QuantityType_mod, only: QuantityType, MixingRatioBasis
   use mapl_UngriddedDims_mod, only: UngriddedDims, operator(/=)
   implicit none(type, external)
   private

   public :: CharacteristicDefaults

   type :: CharacteristicDefaults
      private
      logical :: has_geom_value = .false.
      type(ESMF_Geom) :: geom_value
      type(GeomId) :: geom_id_value
      ! Held by value until a vertical grid registry lets nodes share one.
      class(VerticalGrid), allocatable :: vgrid_value
      logical :: component_scope_value = .false.
      logical :: harvest_scope_value = .false.
      type(VerticalStaggerLoc), allocatable :: vert_stagger_value
      type(VerticalCoordinateDirection), allocatable :: vert_direction_value
      logical :: vert_directionless_value = .false.
      type(QuantityType), allocatable :: quantity_type_value
      type(MixingRatioBasis), allocatable :: basis_value
      type(EsmfRegridderParam), allocatable :: regridder_param_value
      type(UngriddedDims), allocatable :: ungridded_dims_value
      type(ESMF_TypeKind_Flag), allocatable :: type_kind_value
   contains
      procedure :: has_geom => defaults_has_geom
      procedure :: get_geom => defaults_get_geom
      procedure :: get_geom_id => defaults_get_geom_id
      procedure :: has_vgrid => defaults_has_vgrid
      procedure :: get_vgrid => defaults_get_vgrid
      procedure :: set_vgrid => defaults_set_vgrid
      procedure :: is_component_scope => defaults_is_component_scope
      procedure :: set_component_scope => defaults_set_component_scope
      procedure :: is_harvest_scope => defaults_is_harvest_scope
      procedure :: set_harvest_scope => defaults_set_harvest_scope
      procedure :: has_vert_stagger => defaults_has_vert_stagger
      procedure :: get_vert_stagger => defaults_get_vert_stagger
      procedure :: set_vert_stagger => defaults_set_vert_stagger
      procedure :: has_vert_direction => defaults_has_vert_direction
      procedure :: get_vert_direction => defaults_get_vert_direction
      procedure :: set_vert_direction => defaults_set_vert_direction
      procedure :: has_quantity_type => defaults_has_quantity_type
      procedure :: get_quantity_type => defaults_get_quantity_type
      procedure :: get_basis => defaults_get_basis
      procedure :: set_quantity_type => defaults_set_quantity_type
      procedure :: has_regridder_param => defaults_has_regridder_param
      procedure :: get_regridder_param => defaults_get_regridder_param
      procedure :: set_regridder_param => defaults_set_regridder_param
      procedure :: has_ungridded_dims => defaults_has_ungridded_dims
      procedure :: get_ungridded_dims => defaults_get_ungridded_dims
      procedure :: ungridded_dims_differ => defaults_ungridded_dims_differ
      procedure :: set_ungridded_dims => defaults_set_ungridded_dims
      procedure :: has_type_kind => defaults_has_type_kind
      procedure :: get_type_kind => defaults_get_type_kind
      procedure :: set_type_kind => defaults_set_type_kind
   end type CharacteristicDefaults

   interface CharacteristicDefaults
      module procedure new_CharacteristicDefaults
   end interface CharacteristicDefaults

contains

   function new_CharacteristicDefaults(geom, geom_id, vgrid) result(defaults)
      type(ESMF_Geom), optional, intent(in) :: geom
      type(GeomId), optional, intent(in) :: geom_id
      class(VerticalGrid), optional, intent(in) :: vgrid
      type(CharacteristicDefaults) :: defaults

      if (present(geom)) then
         defaults%geom_value = geom
         defaults%has_geom_value = .true.
      end if
      if (present(geom_id)) defaults%geom_id_value = geom_id
      if (present(vgrid)) allocate(defaults%vgrid_value, source=vgrid)
   end function new_CharacteristicDefaults

   logical function defaults_has_geom(this) result(has)
      class(CharacteristicDefaults), intent(in) :: this

      has = this%has_geom_value
   end function defaults_has_geom

   function defaults_get_geom(this) result(geom)
      class(CharacteristicDefaults), intent(in) :: this
      type(ESMF_Geom) :: geom

      geom = this%geom_value
   end function defaults_get_geom

   function defaults_get_geom_id(this) result(geom_id)
      class(CharacteristicDefaults), intent(in) :: this
      type(GeomId) :: geom_id

      geom_id = this%geom_id_value
   end function defaults_get_geom_id

   logical function defaults_has_vgrid(this) result(has)
      class(CharacteristicDefaults), intent(in) :: this

      has = allocated(this%vgrid_value)
   end function defaults_has_vgrid

   subroutine defaults_get_vgrid(this, vgrid)
      class(CharacteristicDefaults), intent(in) :: this
      class(VerticalGrid), allocatable, intent(out) :: vgrid

      if (allocated(this%vgrid_value)) allocate(vgrid, source=this%vgrid_value)
   end subroutine defaults_get_vgrid

   subroutine defaults_set_vgrid(this, vgrid)
      class(CharacteristicDefaults), intent(inout) :: this
      class(VerticalGrid), intent(in) :: vgrid

      if (allocated(this%vgrid_value)) deallocate(this%vgrid_value)
      allocate(this%vgrid_value, source=vgrid)
   end subroutine defaults_set_vgrid

   logical function defaults_is_component_scope(this) result(is_scope)
      class(CharacteristicDefaults), intent(in) :: this

      is_scope = this%component_scope_value
   end function defaults_is_component_scope

   subroutine defaults_set_component_scope(this)
      class(CharacteristicDefaults), intent(inout) :: this

      this%component_scope_value = .true.
   end subroutine defaults_set_component_scope

   logical function defaults_is_harvest_scope(this) result(is_scope)
      class(CharacteristicDefaults), intent(in) :: this

      is_scope = this%harvest_scope_value
   end function defaults_is_harvest_scope

   subroutine defaults_set_harvest_scope(this)
      class(CharacteristicDefaults), intent(inout) :: this

      this%harvest_scope_value = .true.
   end subroutine defaults_set_harvest_scope

   logical function defaults_has_vert_stagger(this) result(has)
      class(CharacteristicDefaults), intent(in) :: this

      has = allocated(this%vert_stagger_value)
   end function defaults_has_vert_stagger

   function defaults_get_vert_stagger(this) result(vert_stagger)
      class(CharacteristicDefaults), intent(in) :: this
      type(VerticalStaggerLoc) :: vert_stagger

      if (allocated(this%vert_stagger_value)) vert_stagger = this%vert_stagger_value
   end function defaults_get_vert_stagger

   subroutine defaults_set_vert_stagger(this, vert_stagger)
      class(CharacteristicDefaults), intent(inout) :: this
      type(VerticalStaggerLoc), intent(in) :: vert_stagger

      if (allocated(this%vert_stagger_value)) deallocate(this%vert_stagger_value)
      allocate(this%vert_stagger_value, source=vert_stagger)
   end subroutine defaults_set_vert_stagger

   logical function defaults_has_vert_direction(this) result(has)
      class(CharacteristicDefaults), intent(in) :: this

      has = allocated(this%vert_direction_value)
   end function defaults_has_vert_direction

   ! directionless: the recorded grid is one that orders no data (Basic).
   subroutine defaults_get_vert_direction(this, direction, directionless)
      class(CharacteristicDefaults), intent(in) :: this
      type(VerticalCoordinateDirection), intent(out) :: direction
      logical, intent(out) :: directionless

      if (allocated(this%vert_direction_value)) then
         direction = this%vert_direction_value
      end if
      directionless = this%vert_directionless_value
   end subroutine defaults_get_vert_direction

   subroutine defaults_set_vert_direction(this, direction, directionless)
      class(CharacteristicDefaults), intent(inout) :: this
      type(VerticalCoordinateDirection), intent(in) :: direction
      logical, intent(in) :: directionless

      if (allocated(this%vert_direction_value)) then
         deallocate(this%vert_direction_value)
      end if
      allocate(this%vert_direction_value, source=direction)
      this%vert_directionless_value = directionless
   end subroutine defaults_set_vert_direction

   logical function defaults_has_quantity_type(this) result(has)
      class(CharacteristicDefaults), intent(in) :: this

      has = allocated(this%quantity_type_value)
   end function defaults_has_quantity_type

   function defaults_get_quantity_type(this) result(quantity_type_)
      class(CharacteristicDefaults), intent(in) :: this
      type(QuantityType) :: quantity_type_

      if (allocated(this%quantity_type_value)) quantity_type_ = this%quantity_type_value
   end function defaults_get_quantity_type

   function defaults_get_basis(this) result(basis)
      class(CharacteristicDefaults), intent(in) :: this
      type(MixingRatioBasis) :: basis

      if (allocated(this%basis_value)) basis = this%basis_value
   end function defaults_get_basis

   subroutine defaults_set_quantity_type(this, quantity_type_, basis)
      class(CharacteristicDefaults), intent(inout) :: this
      type(QuantityType), intent(in) :: quantity_type_
      type(MixingRatioBasis), intent(in) :: basis

      if (allocated(this%quantity_type_value)) deallocate(this%quantity_type_value)
      if (allocated(this%basis_value)) deallocate(this%basis_value)
      allocate(this%quantity_type_value, source=quantity_type_)
      allocate(this%basis_value, source=basis)
   end subroutine defaults_set_quantity_type

   logical function defaults_has_regridder_param(this) result(has)
      class(CharacteristicDefaults), intent(in) :: this

      has = allocated(this%regridder_param_value)
   end function defaults_has_regridder_param

   function defaults_get_regridder_param(this) result(regridder_param)
      class(CharacteristicDefaults), intent(in) :: this
      type(EsmfRegridderParam) :: regridder_param

      if (allocated(this%regridder_param_value)) regridder_param = this%regridder_param_value
   end function defaults_get_regridder_param

   subroutine defaults_set_regridder_param(this, regridder_param)
      class(CharacteristicDefaults), intent(inout) :: this
      type(EsmfRegridderParam), intent(in) :: regridder_param

      if (allocated(this%regridder_param_value)) deallocate(this%regridder_param_value)
      allocate(this%regridder_param_value, source=regridder_param)
   end subroutine defaults_set_regridder_param

   logical function defaults_has_ungridded_dims(this) result(has)
      class(CharacteristicDefaults), intent(in) :: this

      has = allocated(this%ungridded_dims_value)
   end function defaults_has_ungridded_dims

   function defaults_get_ungridded_dims(this) result(ungridded_dims)
      class(CharacteristicDefaults), intent(in) :: this
      type(UngriddedDims) :: ungridded_dims

      if (allocated(this%ungridded_dims_value)) ungridded_dims = this%ungridded_dims_value
   end function defaults_get_ungridded_dims

   ! Compares in place: a gFTL-holding value is not copied just to be tested.
   logical function defaults_ungridded_dims_differ(this, ungridded_dims) &
        result(differ)
      class(CharacteristicDefaults), intent(in) :: this
      type(UngriddedDims), intent(in) :: ungridded_dims

      differ = .false.
      if (allocated(this%ungridded_dims_value)) then
         differ = this%ungridded_dims_value /= ungridded_dims
      end if
   end function defaults_ungridded_dims_differ

   subroutine defaults_set_ungridded_dims(this, ungridded_dims)
      class(CharacteristicDefaults), intent(inout) :: this
      type(UngriddedDims), intent(in) :: ungridded_dims

      if (allocated(this%ungridded_dims_value)) deallocate(this%ungridded_dims_value)
      allocate(this%ungridded_dims_value, source=ungridded_dims)
   end subroutine defaults_set_ungridded_dims

   logical function defaults_has_type_kind(this) result(has)
      class(CharacteristicDefaults), intent(in) :: this

      has = allocated(this%type_kind_value)
   end function defaults_has_type_kind

   function defaults_get_type_kind(this) result(type_kind)
      class(CharacteristicDefaults), intent(in) :: this
      type(ESMF_TypeKind_Flag) :: type_kind

      if (allocated(this%type_kind_value)) type_kind = this%type_kind_value
   end function defaults_get_type_kind

   subroutine defaults_set_type_kind(this, type_kind)
      class(CharacteristicDefaults), intent(inout) :: this
      type(ESMF_TypeKind_Flag), intent(in) :: type_kind

      if (allocated(this%type_kind_value)) deallocate(this%type_kind_value)
      allocate(this%type_kind_value, source=type_kind)
   end subroutine defaults_set_type_kind

end module mapl_CharacteristicDefaults_mod
