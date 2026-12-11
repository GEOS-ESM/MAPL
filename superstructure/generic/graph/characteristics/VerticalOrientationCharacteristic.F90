#include "MAPL.h"

!------------------------------------------------------------------------------
! VerticalOrientationCharacteristic: the "vertical orientation" StateItemCharacteristic
! (UP or DOWN: the order of the vertical index relative to physical up/down).
! A ValueCharacteristic wrapping VerticalCoordinateDirection. Legacy calls
! this "alignment"; with_grid is not a value here, it is resolved.
!
! Status: SPECIFIED when constructed with a value. An item that follows its
! grid ("with_grid", the default) gets the grid's direction as that value:
! from the item's own grid at construction, or from the component's grid
! through resolve_deferred (DEFERRED until then). A grid with no direction
! (a single level) leaves the entry SPECIFIED holding UNSPECIFIED, and
! write_info writes nothing for it. Comparison reads only the two
! orientation values, never a VerticalGrid. MIRRORED means the import
! adopts the export's orientation.
!
! A Basic vertical grid knows only its level count, so it has no direction.
! An entry on a Basic grid is "directionless": it holds UNSPECIFIED, or an
! explicit alignment that is stored and written but never reorders data.
! Any pair with a directionless side needs no step. If the two values are
! opposite (UP and DOWN), match_warning says the data are copied in the
! export's level order. The entry records whether its grid came from the
! item itself (grid_known), so the component's grid cannot replace it.
! A marked entry ignores the component and takes the provider's record
! once; a directionless side orders no data, so it never conflicts.
!
! An orientation-only difference on a Field or a VECTOR is a
! VerticalFlipTransform step; other item shapes (a BRACKET becomes a Field
! before this step) report unsupported. When the vertical grids also differ,
! the vertical-grid step covers the orientation.
!------------------------------------------------------------------------------
module mapl_VerticalOrientationCharacteristic_mod
   use mapl_StateItemCharacteristic_mod, only: StateItemCharacteristic, ValueCharacteristic
   use mapl_StateItemCharacteristic_mod, only: SYNC_PHASE_STRUCTURAL, report_build_transform_unsupported
   use mapl_StateItemCharacteristic_mod, only: StateItemCharacteristicMap
   use mapl_CharacteristicStatus_mod, only: operator(==), operator(/=), &
        CHARACTERISTIC_STATUS_SPECIFIED, CHARACTERISTIC_STATUS_DEFERRED
   use mapl_CharacteristicDefaults_mod, only: CharacteristicDefaults
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_StateItemCharacteristicKind_mod, only: StateItemCharacteristicKind, VERTICAL_ORIENTATION_CHARACTERISTIC_KIND
   use mapl_StateItemCharacteristicKind_mod, only: &
        ITEM_SHAPE_CHARACTERISTIC_KIND
   use mapl_ItemShapeCharacteristic_mod, only: ItemShapeCharacteristic
   use mapl_StateItem_mod, only: MAPL_STATEITEM_FIELD, MAPL_STATEITEM_VECTOR
   use mapl_VerticalFlipTransform_mod, only: VerticalFlipTransform
   use mapl_VerticalCoordinateDirection_mod, only: VerticalCoordinateDirection, VCOORD_DIRECTION_UP, VCOORD_DIRECTION_DOWN, VCOORD_DIRECTION_UNSPECIFIED, operator(==), operator(/=)
   use mapl_VerticalAlignment_mod, only: VerticalAlignment, VALIGN_UP, &
        VALIGN_DOWN, operator(==)
   use mapl_VerticalGrid_mod, only: VerticalGrid
   use mapl_MirrorVerticalGrid_mod, only: MirrorVerticalGrid
   use mapl_VerticalGridCharacteristic_mod, only: get_recorded_vgrid, &
        recorded_no_vertical_dim
   use mapl_VerticalStaggerCharacteristic_mod, only: harvest_recorded_stagger
   use mapl_TransformBase_mod, only: TransformBase
   use mapl_field_api, only: MAPL_FieldSet, MAPL_FieldGet
   use mapl_field_bundle_api, only: MAPL_FieldBundleSet, MAPL_FieldBundleGet
   use ESMF, only: ESMF_Field, ESMF_FieldBundle, ESMF_StateItem_Flag, &
        ESMF_STATEITEM_FIELD, ESMF_STATEITEM_FIELDBUNDLE
   use ESMF, only: ESMF_FieldBundleGet, ESMF_ITEMORDER_ADDORDER
   use ESMF, only: operator(==)
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: VerticalOrientationCharacteristic

   type, extends(ValueCharacteristic) :: VerticalOrientationCharacteristic
      private
      type(VerticalCoordinateDirection) :: direction
      ! A Basic vertical grid is involved, so this entry never orders data.
      logical :: directionless = .false.
      ! Built from the item's own grid; the component's grid is not consulted.
      logical :: grid_known = .false.
      logical :: waits_for_provider = .false.
      logical :: from_component_default = .false.
      character(:), allocatable :: recorded_conflict
   contains
      procedure, nopass :: get_kind => orientation_get_kind
      procedure :: needs_extension_for => orientation_needs_extension_for
      procedure :: match_warning => orientation_match_warning
      procedure :: build_transform => orientation_build_transform
      procedure :: build_transform_for_item => &
           orientation_build_transform_for_item
      procedure :: get_signature => orientation_get_signature
      procedure :: write_info => orientation_write_info
      procedure :: is_structural => orientation_is_structural
      procedure :: resolve_deferred => orientation_resolve_deferred
      procedure :: drop_if_unsupplied => orientation_drop_if_unsupplied
      procedure :: harvest => orientation_harvest
      procedure :: wants_harvest => orientation_wants_harvest
      procedure :: resolution_conflict => orientation_resolution_conflict
      procedure :: set_waits_for_provider
      procedure :: get_direction
      procedure :: is_directionless
   end type VerticalOrientationCharacteristic

   interface VerticalOrientationCharacteristic
      module procedure new_VerticalOrientationCharacteristic
   end interface VerticalOrientationCharacteristic

contains

   function new_VerticalOrientationCharacteristic(direction, directionless, &
        grid_known) result(characteristic)
      type(VerticalCoordinateDirection), intent(in) :: direction
      logical, optional, intent(in) :: directionless
      logical, optional, intent(in) :: grid_known
      type(VerticalOrientationCharacteristic) :: characteristic

      characteristic%direction = direction
      if (present(directionless)) characteristic%directionless = directionless
      if (present(grid_known)) characteristic%grid_known = grid_known
      call characteristic%set_status(CHARACTERISTIC_STATUS_SPECIFIED)
   end function new_VerticalOrientationCharacteristic

   function orientation_get_kind() result(kind)
      type(StateItemCharacteristicKind) :: kind

      kind = VERTICAL_ORIENTATION_CHARACTERISTIC_KIND
   end function orientation_get_kind

   ! A valueless instance holds the type's default direction.
   function get_direction(this) result(direction)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      type(VerticalCoordinateDirection) :: direction

      direction = this%direction
   end function get_direction

   logical function is_directionless(this) result(directionless)
      class(VerticalOrientationCharacteristic), intent(in) :: this

      directionless = this%directionless
   end function is_directionless

   logical function orientation_needs_extension_for(this, goal) result(needs_extension)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal

      select type (goal)
      class is (VerticalOrientationCharacteristic)
         needs_extension = (this%direction /= goal%direction) .and. &
              .not. (this%directionless .or. goal%directionless)
      class default
         error stop 'VerticalOrientationCharacteristic: needs_extension_for called with a non-VerticalOrientationCharacteristic goal - should be checked by calling procedure'
      end select
   end function orientation_needs_extension_for

   ! Only a Basic side that states a direction opposite to its partner is
   ! worth a warning: with no stated direction nothing was contradicted.
   function orientation_match_warning(this, goal) result(msg)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal
      character(:), allocatable :: msg

      msg = ''
      select type (goal)
      class is (VerticalOrientationCharacteristic)
         if (.not. (this%directionless .or. goal%directionless)) return
         if (.not. (is_up_or_down(this%direction) .and. &
              is_up_or_down(goal%direction))) return
         if (this%direction == goal%direction) return
         msg = 'vertical orientation: a Basic vertical grid carries no ' // &
              'direction; export ' // this%direction%to_string() // &
              ' and import ' // goal%direction%to_string() // &
              ' differ, so the data are copied in the export''s level ' // &
              'order, with no flip.'
      end select
   end function orientation_match_warning

   logical function is_up_or_down(direction) result(is_ud)
      type(VerticalCoordinateDirection), intent(in) :: direction

      is_ud = direction == VCOORD_DIRECTION_UP .or. &
           direction == VCOORD_DIRECTION_DOWN
   end function is_up_or_down

   subroutine orientation_build_transform(this, goal, transformer, rc)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal
      class(TransformBase), allocatable, intent(out) :: transformer
      integer, optional, intent(out) :: rc

      select type (goal)
      class is (VerticalOrientationCharacteristic)
         allocate(transformer, source=VerticalFlipTransform())
      class default
         _FAIL('VerticalOrientationCharacteristic: goal is not an orientation')
      end select

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(this)
   end subroutine orientation_build_transform

   ! Only a Field or a VECTOR has a flip. A tip with no shape entry is not restricted.
   subroutine orientation_build_transform_for_item(this, goal, tip, &
        transformer, rc)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal
      type(StateItemCharacteristicMap), target, intent(in) :: tip
      class(TransformBase), allocatable, intent(out) :: transformer
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemCharacteristic), pointer :: item_shape

      if (tip%count(ITEM_SHAPE_CHARACTERISTIC_KIND) > 0) then
         item_shape => tip%at(ITEM_SHAPE_CHARACTERISTIC_KIND, _RC)
         select type (item_shape)
         type is (ItemShapeCharacteristic)
            if (.not. (item_shape%get_item_class() == MAPL_STATEITEM_FIELD &
                 .or. item_shape%get_item_class() == MAPL_STATEITEM_VECTOR)) then
               call report_build_transform_unsupported(rc)
               return
            end if
         class default
            _FAIL('VerticalOrientationCharacteristic: bad ITEM_SHAPE entry')
         end select
      end if

      call this%build_transform(goal, transformer, rc)
   end subroutine orientation_build_transform_for_item

   function orientation_get_signature(this) result(signature)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      character(:), allocatable :: signature

      signature = 'vertical_orientation=' // this%direction%to_string()
   end function orientation_get_signature

   ! vert_alignment= is a creation input like the stagger, so it is written
   ! only in the STRUCTURAL phase. The resolved direction is written rather
   ! than with_grid: readers resolve either against the same grid, and the
   ! resolved value stays correct if the field's grid is later replaced.
   ! An UNSPECIFIED direction is not written.
   subroutine orientation_write_info(this, handle, phase, rc)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      type(GraphStateItem), intent(inout) :: handle
      integer, intent(in) :: phase
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_StateItem_Flag) :: item_type
      type(ESMF_Field) :: field
      type(ESMF_FieldBundle) :: bundle
      type(VerticalAlignment) :: alignment

      _RETURN_UNLESS(phase == SYNC_PHASE_STRUCTURAL)
      _RETURN_UNLESS(this%get_status() == CHARACTERISTIC_STATUS_SPECIFIED)
      ! Legacy reads an unwritten alignment as with_grid, which is right here.
      _RETURN_IF(this%direction == VCOORD_DIRECTION_UNSPECIFIED)

      if (this%direction == VCOORD_DIRECTION_UP) then
         alignment = VALIGN_UP
      else if (this%direction == VCOORD_DIRECTION_DOWN) then
         alignment = VALIGN_DOWN
      else
         _FAIL('VerticalOrientationCharacteristic: SPECIFIED entry has no up or down direction')
      end if

      item_type = handle%itemType(_RC)
      if (item_type == ESMF_STATEITEM_FIELD) then
         field = handle%get_field(_RC)
         call MAPL_FieldSet(field, vert_alignment=alignment, _RC)
      else if (item_type == ESMF_STATEITEM_FIELDBUNDLE) then
         bundle = handle%get_field_bundle(_RC)
         call MAPL_FieldBundleSet(bundle, vert_alignment=alignment, _RC)
      else
         _FAIL('VerticalOrientationCharacteristic: write_info needs a Field or FieldBundle handle')
      end if

      _RETURN(_SUCCESS)
   end subroutine orientation_write_info

   logical function orientation_is_structural(this) result(structural)
      class(VerticalOrientationCharacteristic), intent(in) :: this

      structural = .true.
      _UNUSED_DUMMY(this)
   end function orientation_is_structural

   subroutine set_waits_for_provider(this)
      class(VerticalOrientationCharacteristic), intent(inout) :: this

      this%waits_for_provider = .true.
   end subroutine set_waits_for_provider

   ! A marked DEFERRED entry, and a declared SPECIFIED one to check it
   ! against the record. What a marked entry took is the provider's.
   logical function orientation_wants_harvest(this) result(wants)
      class(VerticalOrientationCharacteristic), intent(in) :: this

      wants = (this%get_status() == CHARACTERISTIC_STATUS_DEFERRED .and. &
           this%waits_for_provider) .or. &
           (this%get_status() == CHARACTERISTIC_STATUS_SPECIFIED .and. &
           .not. this%from_component_default .and. &
           .not. this%waits_for_provider)
   end function orientation_wants_harvest

   ! An explicit alignment keeps its value and only learns from the
   ! component grid whether it is directionless (a Basic grid has no order).
   subroutine orientation_resolve_deferred(this, defaults, rc)
      class(VerticalOrientationCharacteristic), intent(inout) :: this
      type(CharacteristicDefaults), intent(in) :: defaults
      integer, optional, intent(out) :: rc

      class(VerticalGrid), allocatable :: vgrid

      if (defaults%has_vert_direction()) then
         call take_recorded(this, defaults)
         _RETURN(_SUCCESS)
      end if

      _RETURN_IF(defaults%is_harvest_scope())
      _RETURN_IF(this%waits_for_provider)
      _RETURN_UNLESS(defaults%has_vgrid())

      if (this%get_status() == CHARACTERISTIC_STATUS_DEFERRED) then
         call defaults%get_vgrid(vgrid)
         if (vgrid%carries_direction()) then
            this%direction = vgrid%get_coordinate_direction()
         else
            this%direction = VCOORD_DIRECTION_UNSPECIFIED
            this%directionless = .true.
         end if
         this%grid_known = .true.
         this%from_component_default = .true.
         call this%set_status(CHARACTERISTIC_STATUS_SPECIFIED)
      else if (this%get_status() == CHARACTERISTIC_STATUS_SPECIFIED) then
         _RETURN_IF(this%grid_known)
         call defaults%get_vgrid(vgrid)
         if (.not. vgrid%carries_direction()) this%directionless = .true.
         this%grid_known = .true.
      end if

      _RETURN(_SUCCESS)
   end subroutine orientation_resolve_deferred

   subroutine take_recorded(this, defaults)
      class(VerticalOrientationCharacteristic), intent(inout) :: this
      type(CharacteristicDefaults), intent(in) :: defaults

      type(VerticalCoordinateDirection) :: recorded
      logical :: recorded_directionless

      call defaults%get_vert_direction(recorded, recorded_directionless)

      if (this%get_status() == CHARACTERISTIC_STATUS_DEFERRED) then
         if (.not. this%waits_for_provider) return
         this%direction = recorded
         this%directionless = recorded_directionless
         this%grid_known = .true.
         call this%set_status(CHARACTERISTIC_STATUS_SPECIFIED)
      else if (this%get_status() == CHARACTERISTIC_STATUS_SPECIFIED) then
         if (this%from_component_default .or. this%waits_for_provider) return
         if (this%directionless .or. recorded_directionless) return
         if (.not. (is_up_or_down(this%direction) .and. &
              is_up_or_down(recorded))) return
         if (this%direction == recorded) return
         this%recorded_conflict = this%direction%to_string() // &
              ' but its provider recorded ' // recorded%to_string()
      end if
   end subroutine take_recorded

   ! Harvest-scope defaults lack the component's grid, so only a marked
   ! entry, on a recorded NONE, may be dropped there.
   logical function orientation_drop_if_unsupplied(this, defaults) result(drop)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      type(CharacteristicDefaults), intent(in) :: defaults

      drop = .false.
      if (this%get_status() /= CHARACTERISTIC_STATUS_DEFERRED) return
      if (this%waits_for_provider) then
         drop = recorded_no_vertical_dim(defaults)
      else
         drop = .not. defaults%is_harvest_scope() .and. &
              .not. defaults%has_vgrid()
      end if
   end function orientation_drop_if_unsupplied

   function orientation_resolution_conflict(this, item_name) result(msg)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      character(*), intent(in) :: item_name
      character(:), allocatable :: msg

      msg = ''
      if (.not. allocated(this%recorded_conflict)) return

      msg = 'vertical orientation: item ' // item_name // ' declares ' // &
           this%recorded_conflict // &
           "; declare 'vertical_alignment: deferred' to take the provider's"
   end function orientation_resolution_conflict

   ! A recorded alignment overrides the grid's direction, as legacy
   ! resolves it; the stagger is read so a recorded NONE can drop the entry.
   subroutine orientation_harvest(this, handle, defaults, rc)
      class(VerticalOrientationCharacteristic), intent(in) :: this
      type(GraphStateItem), intent(in) :: handle
      type(CharacteristicDefaults), intent(inout) :: defaults
      integer, optional, intent(out) :: rc

      integer :: status
      class(VerticalGrid), pointer :: vgrid
      type(VerticalAlignment) :: alignment
      logical :: has_grid, directionless

      _RETURN_UNLESS(this%wants_harvest())

      if (this%waits_for_provider) then
         call harvest_recorded_stagger(handle, defaults, _RC)
      end if
      call get_recorded_vgrid(handle, vgrid, _RC)
      has_grid = associated(vgrid)
      if (has_grid) then
         select type (vgrid)
         type is (MirrorVerticalGrid)
            has_grid = .false.
         end select
      end if
      directionless = .false.
      if (has_grid) directionless = .not. vgrid%carries_direction()

      call get_recorded_alignment(handle, alignment, _RC)
      if (alignment == VALIGN_UP) then
         call defaults%set_vert_direction(VCOORD_DIRECTION_UP, directionless)
      else if (alignment == VALIGN_DOWN) then
         call defaults%set_vert_direction(VCOORD_DIRECTION_DOWN, directionless)
      else if (has_grid) then
         if (directionless) then
            call defaults%set_vert_direction(VCOORD_DIRECTION_UNSPECIFIED, &
                 directionless)
         else
            call defaults%set_vert_direction( &
                 vgrid%get_coordinate_direction(), directionless)
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine orientation_harvest

   ! Read where the vertical grid is read (VerticalGridCharacteristic).
   subroutine get_recorded_alignment(handle, alignment, rc)
      type(GraphStateItem), intent(in) :: handle
      type(VerticalAlignment), intent(out) :: alignment
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_StateItem_Flag) :: item_type
      type(ESMF_Field) :: field
      type(ESMF_Field), allocatable :: members(:)
      type(ESMF_FieldBundle) :: bundle
      integer :: n_members

      item_type = handle%itemType(_RC)
      if (item_type == ESMF_STATEITEM_FIELD) then
         field = handle%get_field(_RC)
         call MAPL_FieldGet(field, vert_alignment=alignment, _RC)
      else if (item_type == ESMF_STATEITEM_FIELDBUNDLE) then
         bundle = handle%get_field_bundle(_RC)
         call ESMF_FieldBundleGet(bundle, fieldCount=n_members, _RC)
         if (n_members > 0) then
            allocate(members(n_members))
            call ESMF_FieldBundleGet(bundle, fieldList=members, &
                 itemOrderflag=ESMF_ITEMORDER_ADDORDER, _RC)
            call MAPL_FieldGet(members(1), vert_alignment=alignment, _RC)
         else
            call MAPL_FieldBundleGet(bundle, vert_alignment=alignment, _RC)
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine get_recorded_alignment

end module mapl_VerticalOrientationCharacteristic_mod
