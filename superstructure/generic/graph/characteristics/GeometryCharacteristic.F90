#include "MAPL.h"

!------------------------------------------------------------------------------
! GeometryCharacteristic: the "geometry" StateItemCharacteristic
! (docs/graph/characteristics.md) - a ReferenceCharacteristic: holds a
! NodeId referencing a shared graph node, not a value of its own.
!
! Named GeometryCharacteristic, NOT GeomCharacteristic, to avoid a clash
! with the legacy mapl_GeomCharacteristic_mod/GeomCharacteristic names
! (Fortran module/type names share one global namespace). Same
! discipline as UnitsConverterTransform vs. legacy ConvertUnitsTransform.
!
! Carries an opaque geom_id string-token identity and a get_signature,
! in addition to its NodeId-sharing role - same HYBRID
! needs_extension_for pattern as VerticalGridCharacteristic.F90
! (see that module's own header comment for the full rationale): a real
! referenced_node_id set on both sides (the GraphStateItem-sharing use
! case) is authoritative; otherwise (the GraphBuilder-production-
! call-site case, which supplies only an opaque geom_id string token via
! GeomId%get_value() rendered to text, never a NodeId) falls back to a
! comparison of the opaque identity tokens.
!
! An item-level instance may also hold the ESMF_Geom itself, plus the
! regridder param the item declares. Only the geometry identity is
! compared (like legacy GeomAspect%matches). The regridder param is written
! to Info and chooses the regrid method (select_regridder_param). A
! Field mismatch between two held geoms is resolved by a
! HorizontalRegridTransform, a VECTOR or BRACKET one by a
! HorizontalBundleRegridTransform; one where both sides declare a regridder
! param is incompatible. Other item shapes report unsupported.
!
! The regrid method a provider recorded on its export (ExtData does, per
! rule) is read back when the entry declares none: the provider's note wins,
! as in the legacy coupler. It is taken at harvest, before any transform is
! built.
!
! Status: SPECIFIED when constructed with a value. DEFERRED means the
! owning component supplies the geometry later (resolve_deferred, GEOM_B).
! MIRRORED only when the factory sets it.
!
! An item with no horizontal dimensions (HorizontalDimsSpec NONE) is not
! compared, but field creation still needs a geom. Such an instance is
! built with compared=.false.: it is UNCHECKED instead of SPECIFIED or
! DEFERRED, and is written to Info only when it holds a geom.
!------------------------------------------------------------------------------
module mapl_GeometryCharacteristic_mod
   use mapl_BuildTransformOutcome_mod, only: BuildTransformOutcome, &
        BUILD_TRANSFORM_OK, BUILD_TRANSFORM_INCOMPATIBLE, &
        BUILD_TRANSFORM_UNSUPPORTED
   use mapl_StateItemCharacteristic_mod, only: StateItemCharacteristic, ReferenceCharacteristic
   use mapl_StateItemCharacteristic_mod, only: SYNC_PHASE_STRUCTURAL, StateItemCharacteristicMap
   use mapl_CharacteristicStatus_mod, only: CharacteristicStatus, operator(==), CHARACTERISTIC_STATUS_SPECIFIED, CHARACTERISTIC_STATUS_DEFERRED, &
        CHARACTERISTIC_STATUS_MIRRORED, CHARACTERISTIC_STATUS_UNCHECKED
   use mapl_CharacteristicDefaults_mod, only: CharacteristicDefaults
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_StateItemCharacteristicKind_mod, only: StateItemCharacteristicKind, GEOMETRY_CHARACTERISTIC_KIND
   use mapl_StateItemCharacteristicKind_mod, only: &
        ITEM_SHAPE_CHARACTERISTIC_KIND
   use mapl_ItemShapeCharacteristic_mod, only: ItemShapeCharacteristic
   use mapl_StateItem_mod, only: MAPL_STATEITEM_FIELD, &
        MAPL_STATEITEM_VECTOR, MAPL_STATEITEM_BRACKET
   use mapl_NodeId_mod, only: NodeId, operator(==), operator(/=)
   use mapl_TransformBase_mod, only: TransformBase
   use mapl_EsmfRegridder_mod, only: EsmfRegridderParam, make_EsmfRegridderParam
   use mapl_HorizontalRegridTransform_mod, only: HorizontalRegridTransform
   use mapl_HorizontalBundleRegridTransform_mod, only: &
        HorizontalBundleRegridTransform
   use mapl_WeightedDeltaBackTransform_mod, only: WeightedDeltaBackTransform
   use mapl_GeomId_mod, only: GeomId
   use mapl_geom_api, only: mapl_SameGeom, mapl_GeomGetId
   use mapl_field_api, only: MAPL_FieldSet, MAPL_FieldGet
   use mapl_field_bundle_api, only: MAPL_FieldBundleSet, MAPL_FieldBundleGet
   use ESMF, only: ESMF_Geom, ESMF_Field, ESMF_FieldBundle, ESMF_Info, ESMF_InfoDestroy
   use ESMF, only: ESMF_StateItem_Flag, ESMF_STATEITEM_FIELD, ESMF_STATEITEM_FIELDBUNDLE
   use ESMF, only: operator(==), ESMF_REGRIDMETHOD_CONSERVE
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: GeometryCharacteristic
   public :: insert_geom_id_characteristic

   type, extends(ReferenceCharacteristic) :: GeometryCharacteristic
      private
      ! Opaque identity token carried alongside the inherited
      ! referenced_node_id, as in VerticalGridCharacteristic.
      character(:), allocatable :: geom_id
      type(ESMF_Geom), allocatable :: geom
      type(EsmfRegridderParam), allocatable :: regridder_param
      logical :: compared = .true.
   contains
      procedure, nopass :: get_kind => geometry_get_kind
      procedure :: needs_extension_for => geometry_needs_extension_for
      procedure :: build_transform => geometry_build_transform
      procedure :: build_transform_for_item => geometry_build_transform_for_item
      procedure :: build_return_transform => geometry_build_return_transform
      procedure :: returns_delta => geometry_returns_delta
      procedure :: callback_copy_goal => geometry_callback_copy_goal
      procedure :: get_signature => geometry_get_signature
      procedure :: write_info => geometry_write_info
      procedure :: is_structural => geometry_is_structural
      procedure :: resolve_deferred => geometry_resolve_deferred
      procedure :: harvest => geometry_harvest
      procedure :: wants_harvest => geometry_wants_harvest
      procedure :: is_complete => geometry_is_complete
      procedure :: get_geom_id
      procedure :: get_geom
      procedure :: has_geom
      procedure :: get_regridder_param
      procedure :: has_regridder_param
      procedure :: select_regridder_param
      procedure, private :: build_regrid_transform
      procedure, private :: take_harvested_param
   end type GeometryCharacteristic

   interface GeometryCharacteristic
      module procedure new_GeometryCharacteristic
   end interface GeometryCharacteristic

contains

   function new_GeometryCharacteristic(referenced_node_id, geom_id, geom, regridder_param, compared) &
        result(characteristic)
      type(NodeId), optional, intent(in) :: referenced_node_id
      character(*), optional, intent(in) :: geom_id
      type(ESMF_Geom), optional, intent(in) :: geom
      type(EsmfRegridderParam), optional, intent(in) :: regridder_param
      logical, optional, intent(in) :: compared
      type(GeometryCharacteristic) :: characteristic

      if (present(referenced_node_id)) call characteristic%set_referenced_node_id(referenced_node_id)
      if (present(geom_id)) characteristic%geom_id = geom_id
      if (present(geom)) allocate(characteristic%geom, source=geom)
      if (present(regridder_param)) allocate(characteristic%regridder_param, source=regridder_param)
      if (present(compared)) characteristic%compared = compared
      if (present(referenced_node_id) .or. present(geom_id) .or. present(geom)) then
         call characteristic%set_status(settled_status(characteristic%compared))
      end if
   end function new_GeometryCharacteristic

   ! Inserts a SPECIFIED geometry entry identified only by `geom_id`, the
   ! form the component-level geometry wiring compares.
   subroutine insert_geom_id_characteristic(characteristics, geom_id)
      type(StateItemCharacteristicMap), intent(inout) :: characteristics
      type(GeomId), intent(in) :: geom_id

      character(20) :: id_buffer

      write(id_buffer, '(I0)') geom_id%get_value()
      call characteristics%insert(GEOMETRY_CHARACTERISTIC_KIND, GeometryCharacteristic(geom_id=trim(id_buffer)))
   end subroutine insert_geom_id_characteristic

   function geometry_get_kind() result(kind)
      type(StateItemCharacteristicKind) :: kind

      kind = GEOMETRY_CHARACTERISTIC_KIND
   end function geometry_get_kind

   logical function geometry_needs_extension_for(this, goal) result(needs_extension)
      class(GeometryCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal

      type(NodeId) :: this_node_id, goal_node_id

      select type (goal)
      class is (GeometryCharacteristic)
         this_node_id = this%get_referenced_node_id()
         goal_node_id = goal%get_referenced_node_id()
         if (this_node_id%is_valid() .and. goal_node_id%is_valid()) then
            needs_extension = (this_node_id /= goal_node_id)
         else if (allocated(this%geom) .and. allocated(goal%geom)) then
            needs_extension = .not. mapl_SameGeom(this%geom, goal%geom)
         else if (allocated(this%geom_id) .and. allocated(goal%geom_id)) then
            needs_extension = (this%geom_id /= goal%geom_id)
         else
            needs_extension = .true.
         end if
      class default
         error stop 'GeometryCharacteristic: needs_extension_for called with a non-GeometryCharacteristic goal - should be checked by calling procedure'
      end select
   end function geometry_needs_extension_for

   ! A regrid needs the geoms themselves; an id-only pair (the component-level
   ! geometry wiring) has nothing to regrid between and stays unsupported.
   ! Only one side may choose the regrid method, so a pair that both declare
   ! a regridder param can never connect. That is checked first: such a pair
   ! is incompatible whatever its geoms.
   subroutine geometry_build_transform(this, goal, transformer, outcome, rc)
      class(GeometryCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal
      class(TransformBase), allocatable, intent(out) :: transformer
      type(BuildTransformOutcome), intent(out) :: outcome
      integer, optional, intent(out) :: rc

      call this%build_regrid_transform(goal, .false., transformer, outcome, rc)
   end subroutine geometry_build_transform

   ! The Field regrid, or with `bundle` the bundle regrid, of the pair; the
   ! rules for which pairs can connect do not depend on the item shape.
   subroutine build_regrid_transform(this, goal, bundle, transformer, &
        outcome, rc)
      class(GeometryCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal
      logical, intent(in) :: bundle
      class(TransformBase), allocatable, intent(out) :: transformer
      type(BuildTransformOutcome), intent(out) :: outcome
      integer, optional, intent(out) :: rc

      integer :: status
      type(EsmfRegridderParam) :: regridder_param

      select type (goal)
      class is (GeometryCharacteristic)
         if (allocated(this%regridder_param) .and. &
              allocated(goal%regridder_param)) then
            outcome = BUILD_TRANSFORM_INCOMPATIBLE
            _RETURN(_SUCCESS)
         end if
         if (.not. (allocated(this%geom) .and. allocated(goal%geom))) then
            outcome = BUILD_TRANSFORM_UNSUPPORTED
            _RETURN(_SUCCESS)
         end if
         call this%select_regridder_param(goal, regridder_param, _RC)
         if (bundle) then
            allocate(transformer, &
                 source=HorizontalBundleRegridTransform(regridder_param))
         else
            allocate(transformer, &
                 source=HorizontalRegridTransform(regridder_param))
         end if
         outcome = BUILD_TRANSFORM_OK
      class default
         _FAIL('GeometryCharacteristic: build_transform needs a geometry goal')
      end select

      _RETURN(_SUCCESS)
   end subroutine build_regrid_transform

   ! A Field is regridded by HorizontalRegridTransform; a VECTOR or BRACKET
   ! bundle by HorizontalBundleRegridTransform. Every other item shape has no
   ! regrid yet and reports unsupported. A tip with no shape entry
   ! (component-level wiring) is not restricted.
   subroutine geometry_build_transform_for_item(this, goal, tip, &
        transformer, outcome, rc)
      class(GeometryCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal
      type(StateItemCharacteristicMap), target, intent(in) :: tip
      class(TransformBase), allocatable, intent(out) :: transformer
      type(BuildTransformOutcome), intent(out) :: outcome
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemCharacteristic), pointer :: item_shape
      type(ESMF_StateItem_Flag) :: item_class

      if (tip%count(ITEM_SHAPE_CHARACTERISTIC_KIND) == 0) then
         call this%build_transform(goal, transformer, outcome, _RC)
         _RETURN(_SUCCESS)
      end if

      item_shape => tip%at(ITEM_SHAPE_CHARACTERISTIC_KIND, _RC)
      select type (item_shape)
      type is (ItemShapeCharacteristic)
         item_class = item_shape%get_item_class()
      class default
         _FAIL('GeometryCharacteristic: ITEM_SHAPE entry has the wrong type')
      end select

      if (item_class == MAPL_STATEITEM_FIELD) then
         call this%build_transform(goal, transformer, outcome, _RC)
      else if (item_class == MAPL_STATEITEM_VECTOR .or. &
           item_class == MAPL_STATEITEM_BRACKET) then
         call this%build_regrid_transform(goal, .true., transformer, &
              outcome, _RC)
      else
         outcome = BUILD_TRANSFORM_UNSUPPORTED
      end if

      _RETURN(_SUCCESS)
   end subroutine geometry_build_transform_for_item

   ! The return of a regridded callback argument is the Invoker's change, not
   ! its value: a regrid back would not close the owner's budget. The
   ! transform is the unweighted delta-back (first-order conservative); the
   ! callback wiring chooses the weighted form and binds its ports itself.
   ! Only a Field on two held geoms can be returned.
   subroutine geometry_build_return_transform(this, goal, tip, transformer, &
        outcome, rc)
      class(GeometryCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal
      type(StateItemCharacteristicMap), target, intent(in) :: tip
      class(TransformBase), allocatable, intent(out) :: transformer
      type(BuildTransformOutcome), intent(out) :: outcome
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemCharacteristic), pointer :: item_shape

      outcome = BUILD_TRANSFORM_UNSUPPORTED
      if (tip%count(ITEM_SHAPE_CHARACTERISTIC_KIND) > 0) then
         item_shape => tip%at(ITEM_SHAPE_CHARACTERISTIC_KIND, _RC)
         select type (item_shape)
         type is (ItemShapeCharacteristic)
            _RETURN_UNLESS(item_shape%get_item_class() == MAPL_STATEITEM_FIELD)
         class default
            _FAIL('GeometryCharacteristic: ITEM_SHAPE entry has the wrong type')
         end select
      end if

      select type (goal)
      class is (GeometryCharacteristic)
         if (allocated(this%regridder_param) .and. &
              allocated(goal%regridder_param)) then
            outcome = BUILD_TRANSFORM_INCOMPATIBLE
            _RETURN(_SUCCESS)
         end if
         _RETURN_UNLESS(allocated(this%geom) .and. allocated(goal%geom))
         allocate(transformer, &
              source=WeightedDeltaBackTransform(weighted=.false.))
         outcome = BUILD_TRANSFORM_OK
      class default
         _FAIL('GeometryCharacteristic: a return needs a geometry goal')
      end select

      _RETURN(_SUCCESS)
   end subroutine geometry_build_return_transform

   logical function geometry_returns_delta(this) result(returns)
      class(GeometryCharacteristic), intent(in) :: this

      returns = .true.
      _UNUSED_DUMMY(this)
   end function geometry_returns_delta

   ! A callback copy on another grid is regridded first-order conservatively
   ! unless either side names a method, so the copy keeps the owner budget.
   subroutine geometry_callback_copy_goal(this, goal, copy_goal)
      class(GeometryCharacteristic), intent(in) :: this
      class(StateItemCharacteristic), intent(in) :: goal
      class(StateItemCharacteristic), allocatable, intent(out) :: copy_goal

      allocate(copy_goal, source=goal)
      if (allocated(this%regridder_param)) return
      select type (copy_goal)
      type is (GeometryCharacteristic)
         if (.not. allocated(copy_goal%regridder_param)) then
            allocate(copy_goal%regridder_param, source=EsmfRegridderParam( &
                 regridmethod=ESMF_REGRIDMETHOD_CONSERVE))
         end if
      end select
   end subroutine geometry_callback_copy_goal

   ! The regridder param is part of the signature so that imports asking for
   ! different regrid methods do not share one extension chain.
   function geometry_get_signature(this) result(signature)
      class(GeometryCharacteristic), intent(in) :: this
      character(:), allocatable :: signature

      type(NodeId) :: this_node_id
      type(GeomId) :: id
      logical :: has_id
      integer :: status
      character(20) :: id_buffer
      character(:), allocatable :: param_text

      ! A held geom without a geom_id is named by its MAPL geom id, the
      ! identity needs_extension_for compares, so distinct geoms differ.
      has_id = .false.
      if (.not. allocated(this%geom_id) .and. allocated(this%geom)) then
         id = mapl_GeomGetId(this%geom, isPresent=has_id, rc=status)
         has_id = has_id .and. status == 0
      end if

      if (allocated(this%geom_id)) then
         signature = 'geom=' // this%geom_id
      else if (has_id) then
         write(id_buffer, '(I0)') id%get_value()
         signature = 'geom=' // trim(id_buffer)
      else
         this_node_id = this%get_referenced_node_id()
         signature = 'geom_node=' // this_node_id%to_string()
      end if
      if (allocated(this%regridder_param)) then
         param_text = this%regridder_param%to_string(rc=status)
         ! get_signature has no rc; a param that cannot be rendered would
         ! make chain keys ambiguous, so stop rather than guess.
         if (status /= 0) error stop &
              'GeometryCharacteristic: regridder param to_string failed'
         signature = signature // ', regridder_param=' // param_text
      end if
   end function geometry_get_signature

   ! Writes geom= (when held) and the regridder param. UNCHECKED is written
   ! only when it holds a geom, since it is then an uncompared geometry (not
   ! a valueless wildcard). Shapes with no Field or FieldBundle payload
   ! (service, expression) have nothing to write.
   subroutine geometry_write_info(this, handle, phase, rc)
      class(GeometryCharacteristic), intent(in) :: this
      type(GraphStateItem), intent(inout) :: handle
      integer, intent(in) :: phase
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_StateItem_Flag) :: item_type
      type(ESMF_Field) :: field
      type(ESMF_FieldBundle) :: bundle
      type(ESMF_Info), allocatable :: regridder_param_info

      _RETURN_UNLESS(phase == SYNC_PHASE_STRUCTURAL)
      if (this%get_status() == CHARACTERISTIC_STATUS_UNCHECKED) then
         _RETURN_UNLESS(allocated(this%geom))
      else
         _RETURN_UNLESS(this%get_status() == CHARACTERISTIC_STATUS_SPECIFIED)
      end if

      item_type = handle%itemType(_RC)
      if (allocated(this%regridder_param)) then
         regridder_param_info = this%regridder_param%make_info(_RC)
      end if

      if (item_type == ESMF_STATEITEM_FIELD) then
         field = handle%get_field(_RC)
         if (allocated(this%geom)) then
            call MAPL_FieldSet(field, geom=this%geom, regridder_param_info=regridder_param_info, _RC)
         else if (allocated(regridder_param_info)) then
            call MAPL_FieldSet(field, regridder_param_info=regridder_param_info, _RC)
         end if
      else if (item_type == ESMF_STATEITEM_FIELDBUNDLE) then
         bundle = handle%get_field_bundle(_RC)
         if (allocated(this%geom)) then
            call MAPL_FieldBundleSet(bundle, geom=this%geom, regridder_param_info=regridder_param_info, _RC)
         else if (allocated(regridder_param_info)) then
            call MAPL_FieldBundleSet(bundle, regridder_param_info=regridder_param_info, _RC)
         end if
      end if

      if (allocated(regridder_param_info)) then
         call ESMF_InfoDestroy(regridder_param_info, _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine geometry_write_info

   logical function geometry_is_structural(this) result(structural)
      class(GeometryCharacteristic), intent(in) :: this

      structural = .true.
      _UNUSED_DUMMY(this)
   end function geometry_is_structural

   ! A DEFERRED geometry becomes SPECIFIED with the offered geometry when
   ! there is one; an uncompared one with no geom yet takes it and stays
   ! UNCHECKED. Otherwise it stays DEFERRED, to be filled by the
   ! component's own phase (freeze reports it if never filled).
   subroutine geometry_resolve_deferred(this, defaults, rc)
      class(GeometryCharacteristic), intent(inout) :: this
      type(CharacteristicDefaults), intent(in) :: defaults
      integer, optional, intent(out) :: rc

      type(GeomId) :: id
      character(20) :: id_buffer

      call this%take_harvested_param(defaults)

      if (this%get_status() == CHARACTERISTIC_STATUS_UNCHECKED) then
         _RETURN_IF(this%compared .or. allocated(this%geom))
      else
         _RETURN_UNLESS(this%get_status() == CHARACTERISTIC_STATUS_DEFERRED)
      end if
      _RETURN_UNLESS(defaults%has_geom())

      if (allocated(this%geom)) deallocate(this%geom)
      allocate(this%geom, source=defaults%get_geom())
      id = defaults%get_geom_id()
      if (id%is_assigned()) then
         write(id_buffer, '(I0)') id%get_value()
         this%geom_id = trim(id_buffer)
      end if
      call this%set_status(settled_status(this%compared))

      _RETURN(_SUCCESS)
   end subroutine geometry_resolve_deferred

   ! A compared entry that declares no regridder param may still be given
   ! one by its provider.
   logical function geometry_wants_harvest(this) result(wants)
      class(GeometryCharacteristic), intent(in) :: this

      wants = this%compared .and. .not. allocated(this%regridder_param)
   end function geometry_wants_harvest

   ! The regridder param the provider recorded on its Field or FieldBundle.
   ! The geom is the caller's: harvest fills only what this kind owns.
   subroutine geometry_harvest(this, handle, defaults, rc)
      class(GeometryCharacteristic), intent(in) :: this
      type(GraphStateItem), intent(in) :: handle
      type(CharacteristicDefaults), intent(inout) :: defaults
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_StateItem_Flag) :: item_type
      type(ESMF_Field) :: field
      type(ESMF_FieldBundle) :: bundle
      type(ESMF_Info), allocatable :: regridder_param_info
      type(EsmfRegridderParam) :: param

      _RETURN_IF(allocated(this%regridder_param))

      item_type = handle%itemType(_RC)
      if (item_type == ESMF_STATEITEM_FIELD) then
         field = handle%get_field(_RC)
         call MAPL_FieldGet(field, regridder_param_info=regridder_param_info, _RC)
      else if (item_type == ESMF_STATEITEM_FIELDBUNDLE) then
         bundle = handle%get_field_bundle(_RC)
         call MAPL_FieldBundleGet(bundle, regridder_param_info=regridder_param_info, _RC)
      end if
      _RETURN_UNLESS(allocated(regridder_param_info))

      param = make_EsmfRegridderParam(regridder_param_info, _RC)
      call ESMF_InfoDestroy(regridder_param_info, _RC)
      call defaults%set_regridder_param(param)

      _RETURN(_SUCCESS)
   end subroutine geometry_harvest

   subroutine take_harvested_param(this, defaults)
      class(GeometryCharacteristic), intent(inout) :: this
      type(CharacteristicDefaults), intent(in) :: defaults

      if (.not. this%compared) return
      if (allocated(this%regridder_param)) return
      if (.not. defaults%has_regridder_param()) return
      allocate(this%regridder_param, source=defaults%get_regridder_param())
   end subroutine take_harvested_param

   ! A settled item-level entry must hold the geom its field is created on.
   ! A MIRRORED entry is filled from its export, never created from.
   logical function geometry_is_complete(this) result(complete)
      class(GeometryCharacteristic), intent(in) :: this

      complete = .true.
      if (this%get_status() == CHARACTERISTIC_STATUS_MIRRORED) return
      complete = allocated(this%geom)
   end function geometry_is_complete

   function settled_status(compared) result(status)
      logical, intent(in) :: compared
      type(CharacteristicStatus) :: status

      if (compared) then
         status = CHARACTERISTIC_STATUS_SPECIFIED
      else
         status = CHARACTERISTIC_STATUS_UNCHECKED
      end if
   end function settled_status

   function get_geom_id(this) result(geom_id)
      class(GeometryCharacteristic), intent(in) :: this
      character(:), allocatable :: geom_id

      geom_id = this%geom_id
   end function get_geom_id

   function get_geom(this) result(geom)
      class(GeometryCharacteristic), intent(in) :: this
      type(ESMF_Geom) :: geom

      geom = this%geom
   end function get_geom

   logical function has_geom(this) result(has)
      class(GeometryCharacteristic), intent(in) :: this

      has = allocated(this%geom)
   end function has_geom

   ! A subroutine, not a function with rc: the result has allocatable
   ! components and would be undefined on failure.
   subroutine get_regridder_param(this, regridder_param, rc)
      class(GeometryCharacteristic), intent(in) :: this
      type(EsmfRegridderParam), intent(out) :: regridder_param
      integer, optional, intent(out) :: rc

      character(*), parameter :: MSG = &
           'GeometryCharacteristic: no regridder param declared'

      _ASSERT(allocated(this%regridder_param), MSG)
      regridder_param = this%regridder_param

      _RETURN(_SUCCESS)
   end subroutine get_regridder_param

   logical function has_regridder_param(this) result(has)
      class(GeometryCharacteristic), intent(in) :: this

      has = allocated(this%regridder_param)
   end function has_regridder_param

   ! Regridder param for regridding from `this` (source) to `goal`
   ! (destination): the one side that declares one, else the default.
   ! Declaring one on both sides is an error, even if they agree.
   subroutine select_regridder_param(this, goal, regridder_param, rc)
      class(GeometryCharacteristic), intent(in) :: this
      class(GeometryCharacteristic), intent(in) :: goal
      type(EsmfRegridderParam), intent(out) :: regridder_param
      integer, optional, intent(out) :: rc

      character(*), parameter :: BOTH_MSG = 'GeometryCharacteristic: ' // &
           'source and destination both specify a regridder param; only one may'

      if (allocated(this%regridder_param) .and. &
           allocated(goal%regridder_param)) then
         _FAIL(BOTH_MSG)
      else if (allocated(goal%regridder_param)) then
         regridder_param = goal%regridder_param
      else if (allocated(this%regridder_param)) then
         regridder_param = this%regridder_param
      else
         regridder_param = EsmfRegridderParam()
      end if

      _RETURN(_SUCCESS)
   end subroutine select_regridder_param

end module mapl_GeometryCharacteristic_mod
