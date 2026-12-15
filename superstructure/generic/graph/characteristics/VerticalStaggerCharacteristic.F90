#include "MAPL.h"

!------------------------------------------------------------------------------
! VerticalStaggerCharacteristic: the "vertical stagger" StateItemCharacteristic
! (CENTER, EDGE or NONE: where the levels sit relative to the layers, or no
! vertical dimension at all). A ValueCharacteristic wrapping the existing
! VerticalStaggerLoc enum.
!
! Status: SPECIFIED when constructed with a value. VERTICAL_STAGGER_MIRROR is
! not a value to compare: the VariableSpec factory turns it into MIRRORED
! status. DEFERRED means the component fills it later: from what a provider
! recorded on its Field or FieldBundle (harvest), or as NONE when the
! component has no vertical grid (resolve_deferred). An entry marked as
! waiting for its provider never takes that NONE, and keeps the first stagger
! it took.
!
! A SPECIFIED entry that was declared and differs from the stagger its
! provider recorded latches a conflict, raised at freeze because the
! connect-time harvest only logs. The NONE a component without a vertical
! grid gives an undeclared entry is a default, not a declaration, and never
! conflicts. Nothing recorded (INVALID) means nothing to compare.
!
! needs_extension_for compares the two values exactly. VerticalStaggerLoc's
! own operator(==) treats MIRROR as a wildcard, which never applies here
! because a MIRRORED instance holds no value and is never compared.
! build_transform reports unsupported: no Transform moves data between level
! centers and edges, and the vertical regrid between grids needs centers.
!------------------------------------------------------------------------------
module mapl_VerticalStaggerCharacteristic_mod
   use mapl_StateItemCharacteristic_mod, only: StateItemCharacteristic, ValueCharacteristic
   use mapl_StateItemCharacteristic_mod, only: SYNC_PHASE_STRUCTURAL, report_build_transform_unsupported
   use mapl_CharacteristicStatus_mod, only: operator(==), CHARACTERISTIC_STATUS_SPECIFIED, CHARACTERISTIC_STATUS_DEFERRED
   use mapl_CharacteristicDefaults_mod, only: CharacteristicDefaults
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_StateItemCharacteristicKind_mod, only: StateItemCharacteristicKind, VERTICAL_STAGGER_CHARACTERISTIC_KIND
   use mapl_VerticalStaggerLoc_mod, only: VerticalStaggerLoc, &
        VERTICAL_STAGGER_NONE, VERTICAL_STAGGER_INVALID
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

   public :: VerticalStaggerCharacteristic
   public :: harvest_recorded_stagger

   type, extends(ValueCharacteristic) :: VerticalStaggerCharacteristic
      private
      type(VerticalStaggerLoc) :: vertical_stagger
      logical :: waits_for_provider = .false.
      logical :: from_component_default = .false.
      character(:), allocatable :: recorded_conflict
   contains
      procedure, nopass :: get_kind => stagger_get_kind
      procedure :: needs_extension_for => stagger_needs_extension_for
      procedure :: build_transform => stagger_build_transform
      procedure :: get_signature => stagger_get_signature
      procedure :: write_info => stagger_write_info
      procedure :: is_structural => stagger_is_structural
      procedure :: resolve_deferred => stagger_resolve_deferred
      procedure :: harvest => stagger_harvest
      procedure :: wants_harvest => stagger_wants_harvest
      procedure :: resolution_conflict => stagger_resolution_conflict
      procedure :: set_waits_for_provider
      procedure :: get_vertical_stagger
   end type VerticalStaggerCharacteristic

   interface VerticalStaggerCharacteristic
      module procedure new_VerticalStaggerCharacteristic
   end interface VerticalStaggerCharacteristic

contains

   function new_VerticalStaggerCharacteristic(vertical_stagger) result(characteristic)
      type(VerticalStaggerLoc), intent(in) :: vertical_stagger
      type(VerticalStaggerCharacteristic) :: characteristic

      characteristic%vertical_stagger = vertical_stagger
      call characteristic%set_status(CHARACTERISTIC_STATUS_SPECIFIED)
   end function new_VerticalStaggerCharacteristic

   function stagger_get_kind() result(kind)
      type(StateItemCharacteristicKind) :: kind

      kind = VERTICAL_STAGGER_CHARACTERISTIC_KIND
   end function stagger_get_kind

   ! A valueless instance holds the default (INVALID) stagger.
   function get_vertical_stagger(this) result(vertical_stagger)
      class(VerticalStaggerCharacteristic), intent(in) :: this
      type(VerticalStaggerLoc) :: vertical_stagger

      vertical_stagger = this%vertical_stagger
   end function get_vertical_stagger

   logical function stagger_needs_extension_for(this, goal) result(needs_extension)
      class(VerticalStaggerCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal

      select type (goal)
      class is (VerticalStaggerCharacteristic)
         needs_extension = (this%vertical_stagger%to_string() /= goal%vertical_stagger%to_string())
      class default
         error stop 'VerticalStaggerCharacteristic: needs_extension_for called with a non-VerticalStaggerCharacteristic goal - should be checked by calling procedure'
      end select
   end function stagger_needs_extension_for

   subroutine stagger_build_transform(this, goal, transformer, rc)
      class(VerticalStaggerCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal
      class(TransformBase), allocatable, intent(out) :: transformer
      integer, optional, intent(out) :: rc

      _UNUSED_DUMMY(this)
      _UNUSED_DUMMY(goal)

      call report_build_transform_unsupported(rc)
   end subroutine stagger_build_transform

   function stagger_get_signature(this) result(signature)
      class(VerticalStaggerCharacteristic), intent(in) :: this
      character(:), allocatable :: signature

      signature = 'vertical_stagger=' // this%vertical_stagger%to_string()
   end function stagger_get_signature

   ! vert_staggerloc= decides the level count at creation, so it is written
   ! only in the STRUCTURAL phase. UNCHECKED is not a stagger state.
   subroutine stagger_write_info(this, handle, phase, rc)
      class(VerticalStaggerCharacteristic), intent(in) :: this
      type(GraphStateItem), intent(inout) :: handle
      integer, intent(in) :: phase
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_StateItem_Flag) :: item_type
      type(ESMF_Field) :: field
      type(ESMF_FieldBundle) :: bundle

      _RETURN_UNLESS(phase == SYNC_PHASE_STRUCTURAL)
      _RETURN_UNLESS(this%get_status() == CHARACTERISTIC_STATUS_SPECIFIED)

      item_type = handle%itemType(_RC)
      if (item_type == ESMF_STATEITEM_FIELD) then
         field = handle%get_field(_RC)
         call MAPL_FieldSet(field, vert_staggerloc=this%vertical_stagger, _RC)
      else if (item_type == ESMF_STATEITEM_FIELDBUNDLE) then
         bundle = handle%get_field_bundle(_RC)
         call MAPL_FieldBundleSet(bundle, vert_staggerloc=this%vertical_stagger, _RC)
      else
         _FAIL('VerticalStaggerCharacteristic: write_info needs a Field or FieldBundle handle')
      end if

      _RETURN(_SUCCESS)
   end subroutine stagger_write_info

   logical function stagger_is_structural(this) result(structural)
      class(VerticalStaggerCharacteristic), intent(in) :: this

      structural = .true.
      _UNUSED_DUMMY(this)
   end function stagger_is_structural

   subroutine set_waits_for_provider(this)
      class(VerticalStaggerCharacteristic), intent(inout) :: this

      this%waits_for_provider = .true.
   end subroutine set_waits_for_provider

   ! Declared SPECIFIED entries are read too, to check them against the
   ! record. A marked entry is filled once: what it took is the provider's
   ! value, not a declaration to check a later record against.
   logical function stagger_wants_harvest(this) result(wants)
      class(VerticalStaggerCharacteristic), intent(in) :: this

      wants = this%get_status() == CHARACTERISTIC_STATUS_DEFERRED .or. &
           (this%get_status() == CHARACTERISTIC_STATUS_SPECIFIED .and. &
           .not. this%from_component_default .and. &
           .not. this%waits_for_provider)
   end function stagger_wants_harvest

   ! A DEFERRED entry takes what the provider recorded. Otherwise, at
   ! component scope, a component with no vertical grid has no vertical
   ! dimension, so NONE; a marked entry waits for its provider instead. A
   ! declared SPECIFIED entry keeps its value and latches a conflict when the
   ! provider recorded another.
   subroutine stagger_resolve_deferred(this, defaults, rc)
      class(VerticalStaggerCharacteristic), intent(inout) :: this
      type(CharacteristicDefaults), intent(in) :: defaults
      integer, optional, intent(out) :: rc

      type(VerticalStaggerLoc) :: recorded

      if (this%get_status() == CHARACTERISTIC_STATUS_SPECIFIED) then
         if (defaults%has_vert_stagger() .and. &
              .not. this%from_component_default .and. &
              .not. this%waits_for_provider) then
            recorded = defaults%get_vert_stagger()
            if (recorded%to_string() /= this%vertical_stagger%to_string()) then
               this%recorded_conflict = this%vertical_stagger%to_string() // &
                    ' but its provider recorded ' // recorded%to_string()
            end if
         end if
         _RETURN(_SUCCESS)
      end if

      _RETURN_UNLESS(this%get_status() == CHARACTERISTIC_STATUS_DEFERRED)

      if (defaults%has_vert_stagger()) then
         this%vertical_stagger = defaults%get_vert_stagger()
         call this%set_status(CHARACTERISTIC_STATUS_SPECIFIED)
      else if (.not. this%waits_for_provider .and. &
           defaults%is_component_scope() .and. .not. defaults%has_vgrid()) then
         this%vertical_stagger = VERTICAL_STAGGER_NONE
         this%from_component_default = .true.
         call this%set_status(CHARACTERISTIC_STATUS_SPECIFIED)
      end if

      _RETURN(_SUCCESS)
   end subroutine stagger_resolve_deferred

   function stagger_resolution_conflict(this, item_name) result(msg)
      class(VerticalStaggerCharacteristic), intent(in) :: this
      character(*), intent(in) :: item_name
      character(:), allocatable :: msg

      msg = ''
      if (.not. allocated(this%recorded_conflict)) return

      msg = 'vertical stagger: item ' // item_name // ' declares ' // &
           this%recorded_conflict // &
           "; declare 'vertical_dim_spec: deferred' to take the provider's"
   end function stagger_resolution_conflict

   subroutine stagger_harvest(this, handle, defaults, rc)
      class(VerticalStaggerCharacteristic), intent(in) :: this
      type(GraphStateItem), intent(in) :: handle
      type(CharacteristicDefaults), intent(inout) :: defaults
      integer, optional, intent(out) :: rc

      integer :: status

      _RETURN_UNLESS(this%wants_harvest())
      call harvest_recorded_stagger(handle, defaults, _RC)

      _RETURN(_SUCCESS)
   end subroutine stagger_harvest

   ! A populated bundle's own Info may hold only the graph's declared
   ! value, so its first member is read; a memberless one has only Info.
   subroutine harvest_recorded_stagger(handle, defaults, rc)
      type(GraphStateItem), intent(in) :: handle
      type(CharacteristicDefaults), intent(inout) :: defaults
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_StateItem_Flag) :: item_type
      type(ESMF_Field) :: field
      type(ESMF_Field), allocatable :: members(:)
      type(ESMF_FieldBundle) :: bundle
      integer :: n_members
      type(VerticalStaggerLoc) :: stagger

      item_type = handle%itemType(_RC)
      if (item_type == ESMF_STATEITEM_FIELD) then
         field = handle%get_field(_RC)
         call MAPL_FieldGet(field, vert_staggerloc=stagger, _RC)
      else if (item_type == ESMF_STATEITEM_FIELDBUNDLE) then
         bundle = handle%get_field_bundle(_RC)
         call ESMF_FieldBundleGet(bundle, fieldCount=n_members, _RC)
         if (n_members > 0) then
            allocate(members(n_members))
            call ESMF_FieldBundleGet(bundle, fieldList=members, &
                 itemOrderflag=ESMF_ITEMORDER_ADDORDER, _RC)
            call MAPL_FieldGet(members(1), vert_staggerloc=stagger, _RC)
         else
            call MAPL_FieldBundleGet(bundle, vert_staggerloc=stagger, _RC)
         end if
      else
         _RETURN(_SUCCESS)
      end if

      _RETURN_IF(is_unrecorded(stagger))
      call defaults%set_vert_stagger(stagger)

      _RETURN(_SUCCESS)
   end subroutine harvest_recorded_stagger

   logical function is_unrecorded(stagger) result(unrecorded)
      type(VerticalStaggerLoc), intent(in) :: stagger

      unrecorded = stagger%to_string() == VERTICAL_STAGGER_INVALID%to_string()
   end function is_unrecorded

end module mapl_VerticalStaggerCharacteristic_mod
