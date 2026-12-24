#include "MAPL.h"

module mapl_VariableSpec_mod

   use mapl_StateItemSpec_mod
   use mapl_StateItemAspect_mod
   use mapl_AspectStatus_mod
   use mapl_GeomAspect_mod

   use mapl_ClassAspect_mod
   use mapl_FieldClassAspect_mod
   use mapl_FieldBundleClassAspect_mod
   use mapl_StateClassAspect_mod
   use mapl_VectorClassAspect_mod
   use mapl_BracketClassAspect_mod
   use mapl_VectorBracketClassAspect_mod
   use mapl_WildcardClassAspect_mod
   use mapl_ServiceClassAspect_mod
   use mapl_ExpressionClassAspect_mod

   use mapl_UnitsAspect_mod
   use mapl_StandardNameAspect_mod
   use mapl_AttributesAspect_mod
   use mapl_UngriddedDimsAspect_mod
   use mapl_VerticalGridAspect_mod
   use mapl_VerticalAlignment_mod
   use mapl_VerticalRegridMethod_mod
   use mapl_TypekindAspect_mod
   use mapl_QuantityTypeAspect_mod
   use mapl_ConservationAspect_mod
   use mapl_NormalizationAspect_mod
   use mapl_enums_api, only: MAPL_NormalizationType, MAPL_NORMALIZE_NONE, &
        MAPL_VectorBasisKind, MAPL_VECTOR_BASIS_KIND_NS, &
        MAPL_QuantityType, MAPL_QUANTITY_UNKNOWN
   use mapl_ConservationMetadata_mod, only: ConservationMetadata
   use mapl_NormalizationMetadata_mod, only: NormalizationMetadata
   use mapl_UngriddedDims_mod
   use mapl_VerticalStaggerLoc_mod
   use mapl_HorizontalDimsSpec_mod
   use mapl_typekind_mod, only: MAPL_TYPEKIND_MIRROR
    use mapl_VirtualConnectionPt_mod
    use mapl_ActualConnectionPt_mod
    use mapl_VerticalGrid_mod
    use mapl_geom_api, only: mapl_GeomId
    use mapl_VirtualConnectionPtVector_mod
    use mapl_ErrorHandling_mod
   use pflogger, only: logging, logger_t => logger
   use mapl_ValidationPolicy_mod, only: validation_is_strict, standard_name_warnings_suppressed, &
        standard_name_required
   use mapl_StandardNameCharacteristic_mod, only: UNKNOWN_STANDARD_NAME
   use mapl_NonNegativeCharacteristic_mod, only: NON_NEGATIVE_FILL_COLUMN
   use mapl_StateRegistry_mod
   use mapl_StateItem_mod
   use mapl_AspectId_mod
   use mapl_EsmfRegridder_mod, only: EsmfRegridderParam
   use mapl_FieldDictionary_mod
   use mapl_FieldDictionaryItem_mod, only: FieldDictionaryItem
   use mapl_FieldDictionaryConfig_mod, only: FieldDictionaryConfig, get_field_dictionary_config
   use mapl_ValidationMode_mod, only: MAPL_VALIDATION_MODE_STRICT => VALIDATION_MODE_STRICT
   use mapl_ValidationMode_mod, only: operator(==)
   use mapl_KeywordEnforcer_mod
   use mapl_RestartModes_mod, only: RestartMode
   use esmf
   use gFTL2_StringVector
   use nuopc
   use mapl_VariableSpec_private_mod
   use mapl_VariableSpecTag_mod, only: VariableSpecTag
   use mapl_VariableSpecMemberMap_mod
   use mapl_CallbackInterfaceId_mod, only: CallbackInterfaceId
   use mapl_CallbackInterfaceRegistry_mod, only: lookup_callback_interface_id
   use mapl_StateItemFlag_mod, only: MAPL_StateItem_Flag
   use mapl_StateItemDescriptor_mod, only: StateItemDescriptor

   implicit none
   private

   public :: VariableSpec
   public :: make_VariableSpec
   public :: MAPL_STRING_MIRROR

   ! standard_name or long_name value that requests the connected partner's
   ! value (imports only). Write it quoted in YAML ("<mirror>").
   character(*), parameter :: MAPL_STRING_MIRROR = '<mirror>'

   ! This type provides components that might be needed for _any_
   ! state item.  This is largely to support legacy interfaces, but it
   ! also allows us to defer interpretation until after user
   ! setservices() have run.
   !
   ! extends(VariableSpecTag): allows `members` below to be a map of VariableSpec
   ! itself (composite is a VariableSpec with itemType == MAPL_STATEITEM_STATE
   ! and declared members) without circular module dependency. VariableSpecTag is
   type, extends(VariableSpecTag) :: VariableSpec
      ! TODO: delete - move to StateItemSpec

      ! Mandatory values:
      type(ESMF_StateIntent_Flag) :: state_intent
      character(:), allocatable :: short_name
      type(ESMF_StateItem_Flag) :: itemType = MAPL_STATEITEM_FIELD

      !=====================
      ! class aspect
      !=====================
      !---------------------
      ! Field & Vector
      !---------------------
      character(:), allocatable :: standard_name
      ! Set by a MAPL_STRING_MIRROR request; standard_name stays unallocated.
      logical :: standard_name_mirror = .false.
      character(:), allocatable :: long_name ! from FieldDictionary or override
      ! Set by a MAPL_STRING_MIRROR request; long_name stays unallocated.
      logical :: long_name_mirror = .false.
      type(RestartMode), allocatable :: restart_mode
      ! Fill method of a field declared non-negative ('column'); unallocated
      ! when not declared.
      character(:), allocatable :: non_negative
      !---------------------
      ! Vector
      !---------------------
      type(MAPL_VectorBasisKind), allocatable :: vector_basis_kind
      real(kind=ESMF_KIND_R4), allocatable :: fill_value
      !---------------------
      ! Bracket
      !---------------------
      integer, allocatable :: bracket_size
      !---------------------
      ! Service
      !---------------------
      type(StringVector) :: service_items ! default empty
      !---------------------
      ! Expression
      !---------------------
      character(:), allocatable :: expression ! default empt


      !=====================
      ! typekind aspect
      !=====================
      type(ESMF_TypeKind_Flag) :: typekind = ESMF_TYPEKIND_R4 ! default

       !=====================
       ! geomaspect
       !=====================
       type(mapl_GeomId) :: geom_id
       type(ESMF_Geom), allocatable :: geom
       type(HorizontalDimsSpec) :: horizontal_dims_spec = HORIZONTAL_DIMS_GEOM
       logical :: mirror_geom = .false.
      ! next two items are mutually exclusive
      type(EsmfRegridderParam), allocatable :: regrid_param
      type(ESMF_RegridMethod_Flag), allocatable :: regrid_method

      !=====================
      ! vertical aspect
      !=====================
      class(VerticalGrid), allocatable :: vertical_grid
      logical :: mirror_vgrid = .false.
      type(VerticalStaggerLoc), allocatable :: vertical_stagger
      character(:), allocatable :: vertical_alignment  ! "upward" | "downward" | "with_grid" (default)
      ! Explicit deferred markers (exports and internals): the owning
      ! component records the value at realize time. Each excludes a
      ! concrete value of the same characteristic; see deferred_violation.
      logical :: vertical_grid_deferred = .false.
      logical :: vertical_stagger_deferred = .false.
      logical :: vertical_alignment_deferred = .false.

      !=====================
      ! units aspect
      !=====================
      character(:), allocatable :: units ! from FieldDictionary or override

      !=====================
      ! ungridded_dims aspect
      !=====================
      type(UngriddedDims) :: ungridded_dims ! default no ungridded
      ! Kept outside UngriddedDims, which is serialized into Info and compared.
      logical :: ungridded_dims_deferred = .false.
      logical :: typekind_deferred = .false.
      !=====================
      ! attributes aspect
      !=====================
      type(StringVector) :: attributes ! default empty

      !=====================
      ! miscellaneous
      !=====================
      type(StringVector) :: dependencies ! default empty

      !=====================
      ! Composite members
      !=====================
      ! Plain (not allocatable), always present, empty unless populated -
      ! mirrors GraphStateItem's own state_members_map component shape.
      ! Meaningful only when itemType == MAPL_STATEITEM_STATE
      ! (declare_member enforces this at declaration time); a member's
      ! own short_name field is never read - only the map key is a
      ! member's identity.
      type(VariableSpecMemberMap) :: members

      !=====================
      ! Callback interface
      !=====================
      ! Marks an import as a callback consumer expecting to satisfy the
      ! given CallbackInterface, e.g. a `tracers` import expecting the
      ! PassiveTracer interface (15-callbacks.md sec 15.3). Default
      ! unset (is_valid() == .false., IdTemplate.inc's own default) for
      ! an ordinary (non-callback) item - GraphBuilder branches on this
      ! field's validity, not on itemType, since a callback-consuming
      ! import is still an ordinary composite STATE item otherwise
      ! (mirrors MAPL_STATEITEM_SERVICE's own "mark the item, not the
      ! connection" precedent without overloading itemType itself). The
      ! same field on a STATE export marks it as a Handler of that
      ! interface. Settable by plain field assignment, or by name
      ! through the registry via the `callback_interface` keyword below
      ! and the matching YAML key `callback_interface: <name>` (import
      ! or STATE export); an unregistered name fails with
      ! CallbackInterfaceRegistry's own lookup error.
      type(CallbackInterfaceId) :: callback_interface_id

      !=====================
      ! Callback declared name
      !=====================
      ! A Handler export's name for plain-name connection matching,
      ! independent of its short_name (e.g. a template-expanded export's
      ! instance-qualified short_name vs. the callback name it declares).
      ! Default unallocated; get_callback_declared_name falls back to
      ! short_name. Set via plain field assignment only, no
      ! make_VariableSpec keyword, same as `state_item_variant`.
      character(:), allocatable :: callback_declared_name

      !=====================
      ! Composite state variant
      !=====================
      ! Tags a composite declaration (itemType == MAPL_STATEITEM_STATE,
      ! `members` above) with the graph-native MAPL_StateItem_Flag
      ! (mapl_StateItemFlag_mod) its materialized GraphStateItem should
      ! report from variant() - e.g. MAPL_STATEITEM_VERTICALGRID for a
      ! component's vertical grid, whose declared members (one per physical
      ! dimension) are otherwise ordinary composite members. Default
      ! unallocated for an ordinary (non-tagged) composite or leaf -
      ! mapl_CompositeStateMaterialization_mod only calls MAPL_StateSet(state_item_variant=)
      ! when this is allocated, so every existing composite declaration
      ! is unaffected. Follows `callback_interface_id`'s own "mark the
      ! item, not a new itemType" precedent; unlike that field,
      ! state_item_variant is set via plain field assignment only, with
      ! no make_VariableSpec keyword of its own -
      ! chosen over a polymorphic role-class hierarchy since no second
      ! composite role is anticipated yet and MAPL_StateItem_Flag already
      ! provides the needed vocabulary.
      type(MAPL_StateItem_Flag), allocatable :: state_item_variant

      !=====================
      ! Inout borrower
      !=====================
      ! Marks an import as an ordinary inout borrower (direct-alias case only):
      ! the import's payload is expected to be the same underlying payload as the matched export
      ! it borrows from, with GraphBuilder additionally wiring a
      ! borrower-to-owner return-network edge so the owner's node
      ! reflects the borrower's result after the borrower executes.
      ! Default .false. for an ordinary (non-inout) import - GraphBuilder
      ! branches on this field, not on itemType, mirroring
      ! `callback_interface_id`'s own "mark the item, not a new itemType"
      ! precedent. The owner this borrower
      ! pairs with is identified through the existing `MatchConnection`
      ! mechanism already used for ordinary connections - no owner
      ! reference is stored on the borrower's own VariableSpec. Set via
      ! plain field assignment only, no make_VariableSpec keyword, same as
      ! `state_item_variant`.
      logical :: is_inout_borrower = .false.

      !=====================
      ! Callback member alias
      !=====================
      ! A declare_member member only: an `alias:` view of one of the
      ! Handler's own INTERNAL items, named by its short_name.
      character(:), allocatable :: callback_member_alias

      !=====================
      ! Callback member template
      !=====================
      ! A declare_member member only, paired with callback_member_alias:
      ! expands the one member declaration into one callback State per
      ! matching INTERNAL item (expand_template_member), instead of a
      ! single aliased view of one literal item. Default .false. Set via
      ! plain field assignment only, no make_VariableSpec keyword, same
      ! as callback_member_alias itself.
      logical :: callback_member_template = .false.
      ! Set by declare_member: a bundle member keeps its field-level
      ! characteristics, unlike a plain top-level FIELDBUNDLE.
      logical :: is_declared_member = .false.

      !=====================
      ! Callback unit placeholder binding
      !=====================
      ! A declare_member member only: binds a CallbackInterface unit
      ! placeholder (this field, bare name) to a concrete value (`units`).
      character(:), allocatable :: callback_unit_placeholder

      !=====================
      ! declared quantity-type/conservation/normalization
      !=====================
      ! Read by the QuantityType, Conservation and Normalization factories
      ! in make_characteristics. quantity_type is also set by the
      ! make_VariableSpec keyword and the YAML key `quantity_type`;
      ! conservation and normalization only by field assignment. The legacy
      ! make_*Aspect procedures ignore all three.
      type(MAPL_QuantityType) :: quantity_type = MAPL_QUANTITY_UNKNOWN
      type(ConservationMetadata) :: conservation
      type(NormalizationMetadata) :: normalization

   contains
      procedure :: make_virtualPt
      procedure :: make_dependencies

      procedure :: make_StateItemSpec
      procedure :: make_aspects
      procedure :: make_UnitsAspect
      procedure :: make_StandardNameAspect
      procedure :: make_TypekindAspect
      procedure :: make_GeomAspect
      procedure :: make_UngriddedDimsAspect
      procedure :: make_AttributesAspect
      procedure :: make_QuantityTypeAspect
      procedure :: make_ConservationAspect
      procedure :: make_NormalizationAspect
      procedure :: make_VerticalGridAspect
      procedure :: make_ClassAspect

      procedure :: make_characteristics
      procedure :: make_compatibility_characteristics
      procedure :: make_service_port_characteristics
      procedure :: requests_mirror
      procedure :: deferred_violation

      procedure :: declare_member
      procedure :: has_member
      procedure :: get_member
      procedure :: get_member_names

      procedure :: get_callback_declared_name
      procedure :: get_template_member
      procedure :: expand_template_member
   end type VariableSpec

   interface
      module subroutine make_characteristics(this, descriptor, rc)
         class(VariableSpec), intent(in) :: this
         type(StateItemDescriptor), intent(inout) :: descriptor
         integer, optional, intent(out) :: rc
      end subroutine make_characteristics

      module subroutine make_compatibility_characteristics(this, descriptor, rc)
         class(VariableSpec), intent(in) :: this
         type(StateItemDescriptor), intent(inout) :: descriptor
         integer, optional, intent(out) :: rc
      end subroutine make_compatibility_characteristics

      module subroutine make_service_port_characteristics(this, descriptor, rc)
         class(VariableSpec), intent(in) :: this
         type(StateItemDescriptor), intent(inout) :: descriptor
         integer, optional, intent(out) :: rc
      end subroutine make_service_port_characteristics
   end interface

contains

   function make_VariableSpec( &
        state_intent, short_name, unusable, &
         standard_name, &
         long_name, &
         geom_id, &
         geom, &
        units, &
        itemtype, &
        typekind, &
        vertical_grid, &
        vertical_stagger, &
        vertical_alignment, &
        ungridded_dims, &
        fill_value, &
        service_items, &
        attributes, &
        bracket_size, &
        expression, &
        dependencies, &
        regrid_param, &
        horizontal_dims_spec, &
        mirror_geom, &
        mirror_vgrid, &
        ungridded_dims_deferred, &
        typekind_deferred, &
        vertical_grid_deferred, &
        vertical_stagger_deferred, &
        vertical_alignment_deferred, &
        vector_basis_kind, &
        restart_mode, &
        quantity_type, &
        non_negative, &
        callback_interface, &
        rc) result(var_spec)

      type(VariableSpec) :: var_spec
      character(*), intent(in) :: short_name
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      ! Optional args:
      class(KeywordEnforcer), optional, intent(in) :: unusable
      character(*), optional, intent(in) :: standard_name
      character(*), optional, intent(in) :: long_name
      type(mapl_GeomId), optional, intent(in) :: geom_id
      type(ESMF_Geom), optional, intent(in) :: geom
      character(*), optional, intent(in) :: units
      character(*), optional, intent(in) :: expression
      type(ESMF_StateItem_Flag), optional, intent(in) :: itemtype
      type(ESMF_TypeKind_Flag), optional, intent(in) :: typekind
      class(VerticalGrid), optional, intent(in) :: vertical_grid
      type(VerticalStaggerLoc), optional, intent(in) :: vertical_stagger
      character(*), optional, intent(in) :: vertical_alignment
      type(UngriddedDims), optional, intent(in) :: ungridded_dims
      real, optional, intent(in) :: fill_value
      type(StringVector), optional :: service_items
      type(StringVector), optional, intent(in) :: attributes
      integer, optional, intent(in) :: bracket_size
      type(StringVector), optional, intent(in) :: dependencies
      type(EsmfRegridderParam), optional, intent(in) :: regrid_param
      type(HorizontalDimsSpec), optional, intent(in) :: horizontal_dims_spec
      logical, optional, intent(in) :: mirror_geom
      logical, optional, intent(in) :: mirror_vgrid
      logical, optional, intent(in) :: ungridded_dims_deferred
      logical, optional, intent(in) :: typekind_deferred
      logical, optional, intent(in) :: vertical_grid_deferred
      logical, optional, intent(in) :: vertical_stagger_deferred
      logical, optional, intent(in) :: vertical_alignment_deferred
      character(*), optional, intent(in) :: vector_basis_kind
      type(RestartMode), optional, intent(in) :: restart_mode
      type(MAPL_QuantityType), optional, intent(in) :: quantity_type
      character(*), optional, intent(in) :: non_negative
      ! Resolved by name through CallbackInterfaceRegistry; an
      ! unregistered name fails with that registry's own lookup error.
      character(*), optional, intent(in) :: callback_interface
      integer, optional, intent(out) :: rc

!#      type(ESMF_RegridMethod_Flag), allocatable :: regrid_method
!#      type(EsmfRegridderParam) :: regrid_param_

      integer :: status
      type(FieldDictionaryConfig), pointer :: fd_config
      character(:), allocatable :: reason

      var_spec%short_name = short_name
      var_spec%state_intent = state_intent

#if defined(_SET_OPTIONAL)
#  undef _SET_OPTIONAL
#endif
#define _SET_OPTIONAL(opt) if (present(opt)) var_spec%opt = opt
      if (present(standard_name)) then
         if (standard_name == MAPL_STRING_MIRROR) then
            var_spec%standard_name_mirror = .true.
         else
            var_spec%standard_name = standard_name
         end if
      end if
      if (present(long_name)) then
         if (long_name == MAPL_STRING_MIRROR) then
            var_spec%long_name_mirror = .true.
         else
            var_spec%long_name = long_name
         end if
      end if
      _SET_OPTIONAL(geom_id)
      _SET_OPTIONAL(geom)
      _SET_OPTIONAL(units)
      _SET_OPTIONAL(expression)
      _SET_OPTIONAL(itemtype)
      _SET_OPTIONAL(typekind)
      _SET_OPTIONAL(vertical_grid)
      _SET_OPTIONAL(vertical_stagger)
      _SET_OPTIONAL(vertical_alignment)
      _SET_OPTIONAL(ungridded_dims)
      _SET_OPTIONAL(fill_value)
      _SET_OPTIONAL(service_items)
      _SET_OPTIONAL(attributes)
      _SET_OPTIONAL(bracket_size)
      _SET_OPTIONAL(dependencies)
      _SET_OPTIONAL(regrid_param)
      _SET_OPTIONAL(horizontal_dims_spec)
      _SET_OPTIONAL(mirror_geom)
      _SET_OPTIONAL(mirror_vgrid)
      _SET_OPTIONAL(ungridded_dims_deferred)
      _SET_OPTIONAL(typekind_deferred)
      _SET_OPTIONAL(vertical_grid_deferred)
      _SET_OPTIONAL(vertical_stagger_deferred)
      _SET_OPTIONAL(vertical_alignment_deferred)
      _SET_OPTIONAL(restart_mode)
      _SET_OPTIONAL(quantity_type)
      _SET_OPTIONAL(non_negative)

      if (present(callback_interface)) then
         var_spec%callback_interface_id = lookup_callback_interface_id(callback_interface, _RC)
      end if

      ! First, so a marker beside a mirror request reports the conflict rather
      ! than the mirror rule.
      reason = var_spec%deferred_violation()
      _ASSERT(len(reason) == 0, reason)

      reason = intent_rule_violation(state_intent, var_spec%itemType, var_spec%requests_mirror())
      _ASSERT(len(reason) == 0, reason // ': ' // short_name)

      call check_standard_name_required_(var_spec, _RC)

      if (present(non_negative)) then
         reason = 'non_negative can only be specified for a field: ' // short_name
         _ASSERT(var_spec%itemType == MAPL_STATEITEM_FIELD, reason)
         reason = 'non_negative fill must be column, not <' // non_negative // '>: ' // short_name
         _ASSERT(non_negative == NON_NEGATIVE_FILL_COLUMN, reason)
      end if

      var_spec%vector_basis_kind = MAPL_VECTOR_BASIS_KIND_NS
      if (present(vector_basis_kind)) then
         _ASSERT(any(var_spec%itemType == [MAPL_STATEITEM_VECTOR, MAPL_STATEITEM_VECTORBRACKET]), 'vector_basis_kind can only be specified for vectors')
         var_spec%vector_basis_kind = MAPL_VectorBasisKind(vector_basis_kind)
      end if

      ! FieldDictionary-driven long_name/units defaulting is unconditional
      ! (no more use_field_dictionary opt-in - see generic/standard-name-
      ! enforcement), except for item types FieldDictionaryConfig%is_exempt
      ! considers exempt from standard_name enforcement altogether (they
      ! carry no standard_name of their own to look up).
      fd_config => get_field_dictionary_config()
      if (.not. fd_config%is_exempt(var_spec%itemType)) then
         if (allocated(var_spec%standard_name)) then
            call apply_field_dictionary_defaults_(var_spec, short_name, &
                 standard_name=var_spec%standard_name, units=units, long_name=long_name, _RC)
         else
            call apply_field_dictionary_defaults_(var_spec, short_name, &
                 units=units, long_name=long_name, _RC)
         end if
      end if

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(unusable)
   end function make_VariableSpec

   ! True when the spec explicitly asks for a mirror. Expression defaults are
   ! not requests: an EXPRESSION has no geometry, grid or stagger of its own
   ! and is MIRRORED without asking.
   logical function requests_mirror(this)
      class(VariableSpec), intent(in) :: this

      requests_mirror = this%standard_name_mirror .or. this%long_name_mirror
      requests_mirror = requests_mirror .or. this%mirror_geom
      requests_mirror = requests_mirror .or. this%mirror_vgrid
      requests_mirror = requests_mirror .or. this%typekind == MAPL_TYPEKIND_MIRROR
      requests_mirror = requests_mirror .or. this%horizontal_dims_spec == HORIZONTAL_DIMS_MIRROR
      requests_mirror = requests_mirror .or. this%ungridded_dims%is_mirror()
      requests_mirror = requests_mirror .or. this%conservation%is_mirror()
      requests_mirror = requests_mirror .or. this%normalization%is_mirror()
      if (allocated(this%vertical_stagger)) then
         requests_mirror = requests_mirror .or. this%vertical_stagger%is_mirror()
      end if
      if (allocated(this%vertical_alignment)) then
         requests_mirror = requests_mirror .or. (ESMF_UtilStringLowerCase(trim(this%vertical_alignment)) == 'mirror')
      end if
   end function requests_mirror

   ! The reason a spec breaks the explicit deferred-marker rules, or '' if none.
   ! A marker is valid only on a plain export or an internal, and excludes any
   ! concrete value (including a mirror request) of its own characteristic.
   ! The message names the YAML key and the item.
   function deferred_violation(this) result(reason)
      character(:), allocatable :: reason
      class(VariableSpec), intent(in) :: this

      character(:), allocatable :: why, name
      logical :: concrete

      reason = ''
      why = deferred_intent_violation(this%state_intent, this%itemType)
      name = this%short_name

      if (this%ungridded_dims_deferred) then
         concrete = this%ungridded_dims%get_num_ungridded() > 0
         concrete = concrete .or. this%ungridded_dims%is_mirror()
         reason = deferred_reason('ungridded_dims', why, concrete, name)
      end if
      if (len(reason) > 0) return

      if (this%typekind_deferred) then
         ! The R4 default cannot be told from a declared R4.
         concrete = this%typekind == MAPL_TYPEKIND_MIRROR
         reason = deferred_reason('typekind', why, concrete, name)
      end if
      if (len(reason) > 0) return

      if (this%vertical_grid_deferred) then
         concrete = allocated(this%vertical_grid) .or. this%mirror_vgrid
         reason = deferred_reason('vertical_grid', why, concrete, name)
      end if
      if (len(reason) > 0) return

      if (this%vertical_stagger_deferred) then
         concrete = allocated(this%vertical_stagger)
         ! Compare names: operator(/=) treats a mirror stagger as equal to
         ! any other.
         if (concrete) concrete = this%vertical_stagger%to_string() /= &
              VERTICAL_STAGGER_INVALID%to_string()
         reason = deferred_reason('vertical_dim_spec', why, concrete, name)
      end if
      if (len(reason) > 0) return

      if (this%vertical_alignment_deferred) then
         concrete = allocated(this%vertical_alignment)
         reason = deferred_reason('vertical_alignment', why, concrete, name)
      end if
   end function deferred_violation

   ! One marker's rule: the intent reason first, else a conflict.
   function deferred_reason(key, why, concrete, name) result(reason)
      character(:), allocatable :: reason
      character(*), intent(in) :: key
      character(*), intent(in) :: why
      logical, intent(in) :: concrete
      character(*), intent(in) :: name

      reason = ''
      if (len(why) > 0) then
         reason = key // ': ' // why // ': ' // name
      else if (concrete) then
         reason = key // ': deferred conflicts with a concrete value ' // &
              'or a mirror request: ' // name
      end if
   end function deferred_reason

   ! With require_standard_name set, a FIELD must declare a standard_name (a
   ! mirror request counts; '<unknown>' does not). Severity follows the
   ! validation mode.
   subroutine check_standard_name_required_(var_spec, rc)
      type(VariableSpec), intent(in) :: var_spec
      integer, optional, intent(out) :: rc

      logical :: declared
      type(logger_t), pointer :: lgr
      character(:), allocatable :: msg

      _RETURN_UNLESS(standard_name_required())
      _RETURN_UNLESS(var_spec%itemType == MAPL_STATEITEM_FIELD)

      declared = var_spec%standard_name_mirror
      if (allocated(var_spec%standard_name)) then
         declared = declared .or. var_spec%standard_name /= UNKNOWN_STANDARD_NAME
      end if
      _RETURN_IF(declared)

      msg = 'standard_name required: FIELD "' // var_spec%short_name // '" declares none'
      if (validation_is_strict()) then
         _FAIL(msg // ' (strict mode).')
      end if
      if (.not. standard_name_warnings_suppressed()) then
         lgr => logging%get_logger('MAPL')
         call lgr%warning(msg // '.')
      end if

      _RETURN(_SUCCESS)
   end subroutine check_standard_name_required_

   ! Apply field dictionary defaults for units and long_name.
   ! Lookup key priority:
   !   1. standard_name (if present and not a compound vector name)
   !   2. short_name as alias
   ! Caller-supplied units/long_name always take priority over FD defaults.
   ! Compound vector names of the form "(name1,name2)" are never FD keys.
   ! A miss is warned about but never fatal.
   subroutine apply_field_dictionary_defaults_(var_spec, short_name, standard_name, units, long_name, rc)
      type(VariableSpec), intent(inout) :: var_spec
      character(*), intent(in) :: short_name
      character(*), optional, intent(in) :: standard_name
      character(*), optional, intent(in) :: units
      character(*), optional, intent(in) :: long_name
      integer, optional, intent(out) :: rc

      type(FieldDictionary), pointer :: fd
      type(FieldDictionaryItem) :: dict_item
      type(FieldDictionaryConfig), pointer :: fd_config
      type(logger_t), pointer :: lgr
      character(:), allocatable :: lookup_key
      logical :: by_alias
      integer :: status

      ! Default: look up by short_name as alias
      lookup_key = short_name
      by_alias = .true.

      ! Prefer standard_name when present and not a compound vector encoding
      if (present(standard_name)) then
         if (index(standard_name, '(') == 0) then
            lookup_key = standard_name
            by_alias = .false.
         end if
      end if

      fd => get_field_dictionary()

      if (fd%has_item(lookup_key)) then
         dict_item = fd%get_item(lookup_key, _RC)
         if (.not. present(units))     var_spec%units     = dict_item%get_units()
         if (.not. present(long_name)) var_spec%long_name = dict_item%get_long_name()
         _RETURN(_SUCCESS)
      end if

      lgr => logging%get_logger('MAPL')
      if (by_alias) then
         ! No standard_name was declared at all (falling back to short_name
         ! as a dictionary alias); a miss here is always just a warning,
         ! independent of ValidationMode - this VarSpec never claimed
         ! standard_name-convention compliance in the first place.
         fd_config => get_field_dictionary_config()
         if (.not. fd_config%suppress_field_name_warnings_flag()) then
            call lgr%warning('short_name "' // short_name // &
                 '" not found in field dictionary (as an alias); ' // &
                 'units and long_name defaults will not be applied.')
         end if
      else
         ! standard_name was declared but has no FieldDictionary entry: a
         ! standard-name-convention violation whose severity is governed by
         ! ValidationMode (generic/standard-name-enforcement).
         fd_config => get_field_dictionary_config()
         if (fd_config%get_validation_mode() == MAPL_VALIDATION_MODE_STRICT) then
            _FAIL('standard_name "' // standard_name // '" not found in field dictionary (strict mode).')
         else
            if (.not. fd_config%suppress_field_name_warnings_flag()) then
               call lgr%warning('standard_name "' // standard_name // &
                    '" not found in field dictionary; ' // &
                    'units and long_name defaults will not be applied.')
            end if
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine apply_field_dictionary_defaults_

   subroutine split_name(encoded_name, name_1, name_2, rc)
      character(*), intent(in) :: encoded_name
      character(:), allocatable, intent(out) :: name_1
      character(:), allocatable, intent(out) :: name_2
      integer, optional, intent(out) :: rc

      integer :: idx_open, idx_close, idx_comma

      idx_open = index(encoded_name, '(')
      idx_close = index(encoded_name, ')')
      idx_comma = index(encoded_name, ',')

      _ASSERT(idx_open > 0, 'VectorAspect requires standard name to have tuple for the names of the vector  components.')
      _ASSERT(idx_close > 0, 'VectorAspect requires standard name to have tuple for the names of the vector components.')
      _ASSERT(idx_comma > idx_open+1, 'VectorAspect requires standard name to have tuple for the names of the vector components.')
      _ASSERT(idx_comma < idx_close-1, 'VectorAspect requires standard name to have tuple for the names of the vector components.')

      name_1 = encoded_name(idx_open+1:idx_comma-1) // encoded_name(idx_close+1:)
      name_2 = encoded_name(idx_comma+1:idx_close-1) // encoded_name(idx_close+1:)

      _RETURN(_SUCCESS)
   end subroutine split_name

   function make_virtualPt(this) result(v_pt)
      type(VirtualConnectionPt) :: v_pt
      class(VariableSpec), intent(in) :: this
      v_pt = VirtualConnectionPt(this%state_intent, this%short_name)
   end function make_virtualPt

   function make_dependencies(this, rc) result(dependencies)
      type(VirtualConnectionPtVector) :: dependencies
      class(VariableSpec), intent(in) :: this
      integer, optional, intent(out) :: rc

      integer :: i
      type(VirtualConnectionPt) :: v_pt

      dependencies = VirtualConnectionPtVector()
      do i = 1, this%dependencies%size()
         v_pt = VirtualConnectionPt(ESMF_STATEINTENT_EXPORT, this%dependencies%of(i))
         call dependencies%push_back(v_pt)
      end do

      _RETURN(_SUCCESS)
   end function make_dependencies

   ! FieldDictionary-driven regrid-method defaulting is unconditional (no
   ! more use_field_dictionary opt-in - see generic/standard-name-enforcement).
   function get_regrid_param(requested_param, standard_name) result(regrid_param)
      type(EsmfRegridderParam) :: regrid_param
      type(EsmfRegridderParam), optional, intent(in) :: requested_param
      character(*), optional, intent(in) :: standard_name

      type(ESMF_RegridMethod_Flag) :: regrid_method
      integer :: status

      if (present(requested_param)) then
         regrid_param = requested_param
         return
      end if

      regrid_param = EsmfRegridderParam() ! default regrid method

      regrid_method = get_regrid_method_from_field_dict_(standard_name, rc=status)
      if (status==ESMF_SUCCESS) then
         regrid_param = EsmfRegridderParam(regridmethod=regrid_method)
      end if

   end function get_regrid_param

   function get_regrid_method_from_field_dict_(standard_name, rc) result(regrid_method)
      type(ESMF_RegridMethod_Flag) :: regrid_method
      character(*), optional, intent(in) :: standard_name
      integer, optional, intent(out) :: rc

      type(FieldDictionary), pointer :: fd
      integer :: status

      if (.not. present(standard_name)) then
         rc = _FAILURE
         return
      end if

      fd => get_field_dictionary()
      if (.not. fd%has_item(standard_name)) then
         rc = _FAILURE
         return
      end if

      regrid_method = fd%get_regrid_method(standard_name, _RC)

      _RETURN(_SUCCESS)
   end function get_regrid_method_from_field_dict_

   subroutine add_item(aspects, aspect, rc)
      class(AspectMap), intent(inout) :: aspects
      class(StateItemAspect), intent(in) :: aspect
      integer, optional, intent(out) :: rc

      select type(aspect)
      class is (ClassAspect)
         call aspects%insert(CLASS_ASPECT_ID, aspect)
      type is (GeomAspect)
         call aspects%insert(GEOM_ASPECT_ID, aspect)
      type is (UnitsAspect)
         call aspects%insert(UNITS_ASPECT_ID, aspect)
      type is (AttributesAspect)
         call aspects%insert(ATTRIBUTES_ASPECT_ID, aspect)
      type is (UngriddedDimsAspect)
         call aspects%insert(UNGRIDDED_DIMS_ASPECT_ID, aspect)
      type is (VerticalGridAspect)
         call aspects%insert(VERTICAL_GRID_ASPECT_ID, aspect)
      type is (TypekindAspect)
         call aspects%insert(TYPEKIND_ASPECT_ID, aspect)
      type is (QuantityTypeAspect)
         call aspects%insert(QUANTITY_TYPE_ASPECT_ID, aspect)
      type is (ConservationAspect)
         call aspects%insert(CONSERVATION_ASPECT_ID, aspect)
      type is (NormalizationAspect)
         call aspects%insert(NORMALIZATION_ASPECT_ID, aspect)
      class default
         _FAIL('Unsupported type')
      end select
      _RETURN(_SUCCESS)

   end subroutine add_item

   function make_StateitemSpec(this, registry, component_geom, component_geom_id, vertical_grid, unusable, rc) result(spec)
      type(StateItemSpec) :: spec
      class(VariableSpec), intent(in) :: this
      type(StateRegistry), pointer, intent(in) :: registry
      type(ESMF_Geom), optional, intent(in) :: component_geom
      type(mapl_GeomId), optional, intent(in) :: component_geom_id
      class(VerticalGrid), optional, intent(in) :: vertical_grid
      class(KeywordEnforcer), optional, intent(in) :: unusable
      integer, optional, intent(out) :: rc

      type(AspectMap) :: aspects, filtered_aspects
      type(VirtualConnectionPtVector) :: dependencies
      integer :: status

      aspects = this%make_aspects(registry, component_geom, component_geom_id, vertical_grid, _RC)
      dependencies = this%make_dependencies(_RC)
      spec = new_StateItemSpec(this%state_intent, aspects, dependencies=dependencies)
      call spec%set_declares_callback(this%callback_interface_id%is_valid())

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(unusable)
   end function make_StateitemSpec

   function make_aspects(this, registry, component_geom, component_geom_id, vertical_grid, unusable, rc) result(aspects)
      type(AspectMap) :: aspects
      class(VariableSpec), intent(in) :: this
      type(StateRegistry), pointer, intent(in) :: registry
      type(ESMF_Geom), optional, intent(in) :: component_geom
      type(mapl_GeomId), optional, intent(in) :: component_geom_id
      class(VerticalGrid), optional, intent(in) :: vertical_grid
      class(KeywordEnforcer), optional, intent(in) :: unusable
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemAspect), allocatable :: aspect

      aspect = this%make_UnitsAspect(RC)
      call aspects%insert(UNITS_ASPECT_ID, aspect)

      aspect = this%make_StandardNameAspect(_RC)
      call aspects%insert(STANDARD_NAME_ASPECT_ID, aspect)

      aspect = this%make_TypekindAspect(_RC)
      call aspects%insert(TYPEKIND_ASPECT_ID, aspect)

      aspect = this%make_GeomAspect(component_geom, component_geom_id, _RC)
      call aspects%insert(GEOM_ASPECT_ID, aspect)

      aspect = this%make_UngriddedDimsAspect(_RC)
      call aspects%insert(UNGRIDDED_DIMS_ASPECT_ID, aspect)

      aspect = this%make_AttributesAspect(_RC)
      call aspects%insert(ATTRIBUTES_ASPECT_ID, aspect)

      aspect = this%make_QuantityTypeAspect(_RC)
      call aspects%insert(QUANTITY_TYPE_ASPECT_ID, aspect)

      aspect = this%make_ConservationAspect(_RC)
      call aspects%insert(CONSERVATION_ASPECT_ID, aspect)

      aspect = this%make_NormalizationAspect(_RC)
      call aspects%insert(NORMALIZATION_ASPECT_ID, aspect)

       aspect = this%make_VerticalGridAspect(vertical_grid, _RC)
      call aspects%insert(VERTICAL_GRID_ASPECT_ID, aspect)

      aspect = this%make_ClassAspect(registry, _RC)
      call aspects%insert(CLASS_ASPECT_ID, aspect)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(unusable)
   end function make_aspects

   function make_UnitsAspect(this, rc) result(aspect)
      type(UnitsAspect) :: aspect
      class(VariableSpec), intent(in) :: this
      integer, optional, intent(out) :: rc
      aspect = UnitsAspect(this%units)
      _RETURN(_SUCCESS)
   end function make_UnitsAspect

   ! Built unconditionally for every VarSpec, mirroring make_UnitsAspect -
   ! exactly like UNITS_ASPECT_ID, this outer StandardNameAspect entry is
   ! simply never *consulted* (via get_aspect_order/get_mandatory_aspect_ids)
   ! for item types exempt from standard_name enforcement
   ! (FieldDictionaryConfig%is_exempt: FieldBundle, State, Wildcard,
   ! Expression, Service), or for Vector (which enforces its own two split
   ! names internally - see make_ClassAspect's MAPL_STATEITEM_VECTOR case).
   ! Passing `this%standard_name` unallocated is fine: make_StandardNameAspect/
   ! StandardNameAspect's constructor leaves the aspect ASPECT_STATUS_UNCHECKED
   ! (wildcard) when no value is present.
   function make_StandardNameAspect(this, rc) result(aspect)
      type(StandardNameAspect) :: aspect
      class(VariableSpec), intent(in) :: this
      integer, optional, intent(out) :: rc
      aspect = StandardNameAspect(this%standard_name)
      _RETURN(_SUCCESS)
   end function make_StandardNameAspect

   function make_TypekindAspect(this, rc) result(aspect)
      type(TypekindAspect) :: aspect
      class(VariableSpec), intent(in) :: this
      integer, optional, intent(out) :: rc
      aspect = TypekindAspect(this%typekind)
      _RETURN(_SUCCESS)
   end function make_TypekindAspect

   function make_GeomAspect(this, component_geom, component_geom_id, rc) result(aspect)
      type(GeomAspect) :: aspect
      class(VariableSpec), intent(in) :: this
      type(ESMF_Geom), optional, intent(in) :: component_geom
      type(mapl_GeomId), optional, intent(in) :: component_geom_id
      integer, optional, intent(out) :: rc

      type(ESMF_Geom), allocatable :: geom_
      type(mapl_GeomId) :: geom_id_
      type(AspectStatus) :: aspect_status

      aspect_status = ASPECT_STATUS_MIRRORED

      ! If geom is allocated in var spec then it is prioritized over the
      ! component-wide geom.
      ! If not specified either way, then it indicates that the geom is
      ! mirrored ind will be determined by a connection.
       if (allocated(this%geom)) then
          geom_ = this%geom
          aspect_status = ASPECT_STATUS_SPECIFIED
         if (this%geom_id%is_assigned()) then
            geom_id_ = this%geom_id
         end if
      else
          if (present(component_geom)) then
             geom_ = component_geom
             aspect_status = ASPECT_STATUS_SPECIFIED
            if (this%geom_id%is_assigned()) then
               geom_id_ = this%geom_id
            else if (present(component_geom_id)) then
               geom_id_ = component_geom_id
            end if
          else if (this%geom_id%is_assigned()) then
             geom_id_ = this%geom_id
             aspect_status = ASPECT_STATUS_SPECIFIED
          else if (present(component_geom_id)) then
             geom_id_ = component_geom_id
             aspect_status = ASPECT_STATUS_FROM_COMP
         end if
      end if

       aspect = GeomAspect(geom=geom_, regridder_param=this%regrid_param, &
            horizontal_dims_spec=this%horizontal_dims_spec, geom_id=geom_id_, aspect_status=aspect_status, &
            declared_by_item=allocated(this%geom), geom_id_declared_by_item=this%geom_id%is_assigned())

      _RETURN(_SUCCESS)
   end function make_GeomAspect

   function make_UngriddedDimsAspect(this, rc) result(aspect)
      type(UngriddedDimsAspect) :: aspect
      class(VariableSpec), intent(in) :: this
      integer, optional, intent(out) :: rc
      aspect = UngriddedDimsAspect(this%ungridded_dims)
      _RETURN(_SUCCESS)
   end function make_UngriddedDimsAspect

   function make_AttributesAspect(this, rc) result(aspect)
      type(AttributesAspect) :: aspect
      class(VariableSpec), intent(in) :: this
      integer, optional, intent(out) :: rc
      aspect = AttributesAspect(this%attributes)
      _RETURN(_SUCCESS)
   end function make_AttributesAspect

   function make_QuantityTypeAspect(this, rc) result(aspect)
      type(QuantityTypeAspect) :: aspect
      class(VariableSpec), intent(in) :: this
      integer, optional, intent(out) :: rc

      ! Create with default (QUANTITY_UNKNOWN) and explicit non-mirror behavior
      aspect = QuantityTypeAspect()
      call aspect%set_mirror(.false.)
      _RETURN(_SUCCESS)
   end function make_QuantityTypeAspect

   function make_ConservationAspect(this, rc) result(aspect)
      type(ConservationAspect) :: aspect
      class(VariableSpec), intent(in) :: this
      integer, optional, intent(out) :: rc

      ! Create default ConservationAspect (will infer from QuantityType)
      aspect = ConservationAspect()
      _RETURN(_SUCCESS)
   end function make_ConservationAspect

   function make_NormalizationAspect(this, rc) result(aspect)
      type(NormalizationAspect) :: aspect
      class(VariableSpec), intent(in) :: this
      integer, optional, intent(out) :: rc

      ! Create with explicit MAPL_NORMALIZE_NONE (non-mirror, no normalization needed)
      aspect = NormalizationAspect(normalization_type=MAPL_NORMALIZE_NONE, scale_factor=1.0)
      _RETURN(_SUCCESS)
   end function make_NormalizationAspect

    function make_VerticalGridAspect(this, vertical_grid, time_dependent, rc) result(aspect)
      type(VerticalGridAspect) :: aspect
      class(VariableSpec), intent(in) :: this
       class(VerticalGrid), optional, intent(in) :: vertical_grid
      logical, optional, intent(in) :: time_dependent
      integer, optional, intent(out) :: rc

       class(VerticalGrid), allocatable :: vgrid
       type(AspectStatus) :: aspect_status

      ! A grid in the var spec is prioritized over the component-wide grid.
      ! If neither is given, the grid is mirrored and determined by a connection,
      ! except for a 2D item (stagger NONE), which is SPECIFIED.
       aspect_status = ASPECT_STATUS_MIRRORED

      if (allocated(this%vertical_grid)) then
         vgrid = this%vertical_grid
       elseif (present(vertical_grid)) then
          vgrid = vertical_grid
          aspect_status = ASPECT_STATUS_SPECIFIED
      else if (allocated(this%vertical_stagger)) then
         ! A mirrored 2D input is skipped by check_vertical_stagger_consistency
         ! and then crashes an expression in BasicVerticalGrid%get_coordinate_field.
         ! is_none(), not ==: operator(==) treats MIRROR as equal to anything.
         if (this%vertical_stagger%is_none()) aspect_status = ASPECT_STATUS_SPECIFIED
      end if

       aspect = VerticalGridAspect(vertical_grid=vgrid, vertical_stagger=this%vertical_stagger, &
            vertical_alignment=VerticalAlignment(this%vertical_alignment), &
            aspect_status=aspect_status, declared_by_item=allocated(this%vertical_grid))

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(time_dependent)
   end function make_VerticalGridAspect

   function make_ClassAspect(this, registry, rc) result(aspect)
      class(ClassAspect), allocatable :: aspect
      class(VariableSpec), intent(in) :: this
      type(StateRegistry), pointer, optional, intent(in) :: registry
      integer, optional, intent(out) :: rc

      integer :: status
      character(:), allocatable :: std_name_1, std_name_2
      type(MAPL_VectorBasisKind) :: basis_kind

      ! An allocatable result must be allocated on error paths too; the caller copies it.
      aspect = FieldClassAspect('')

      select case (this%itemType%ot)
      case (MAPL_STATEITEM_FIELD%ot)
         deallocate(aspect)
         aspect = FieldClassAspect( &
              long_name=this%long_name, &
              fill_value=this%fill_value, &
              restart_mode=this%restart_mode)
      case (MAPL_STATEITEM_FIELDBUNDLE%ot)
         deallocate(aspect)
         aspect = FieldBundleClassAspect()
      case (MAPL_STATEITEM_STATE%ot)
         deallocate(aspect)
         aspect = StateClassAspect(state_intent=this%state_intent)
      case (MAPL_STATEITEM_VECTOR%ot)
         ! std_name_1/std_name_2 are intentionally left UNALLOCATED (not
         ! defaulted to the literal 'unknown') when this%standard_name is
         ! absent, so StandardNameAspect's own constructor treats them as
         ! unchecked/wildcard - matching every other absent-standard_name
         ! case. A literal 'unknown' string would be treated as a real,
         ! specified name, causing spurious standard_name mismatch warnings
         ! for any Vector import/export left without an explicit
         ! standard_name (e.g. the statistics gridcomp internal vector
         ! accumulators).
         if (allocated(this%standard_name)) then
            call split_name(this%standard_name, std_name_1, std_name_2, _RC)
         end if
         if (allocated(this%vector_basis_kind)) then
            basis_kind = this%vector_basis_kind
         else
            basis_kind = MAPL_VECTOR_BASIS_KIND_NS
         end if
         ! standard_name is a compound "(name1,name2)" encoding of two
         ! independent CF names (one per physical component), not one
         ! shared scalar value like units/typekind.
         ! VectorClassAspect enforces/carries the two split names itself
         ! (standard_name_1/standard_name_2), independent of the outer
         ! per-VarSpec StandardNameAspect built below (which is built from
         ! the raw, unsplit compound string and is never actually consulted
         ! for a Vector item - see VectorClassAspect%get_aspect_order).
         deallocate(aspect)
         aspect = VectorClassAspect( &
              [ &
              FieldClassAspect(fill_value=this%fill_value), &
              FieldClassAspect(fill_value=this%fill_value) &
              ], &
              basis_kind, &
              standard_name_1=std_name_1, &
              standard_name_2=std_name_2)
      case (MAPL_STATEITEM_BRACKET%ot)
         deallocate(aspect)
         aspect = BracketClassAspect(this%bracket_size, fill_value=this%fill_value)
      case (MAPL_STATEITEM_VECTORBRACKET%ot)
         deallocate(aspect)
         if (allocated(this%vector_basis_kind)) then
            aspect = VectorBracketClassAspect(this%bracket_size, vector_basis_kind=this%vector_basis_kind, fill_value=this%fill_value)
         else
            aspect = VectorBracketClassAspect(this%bracket_size, fill_value=this%fill_value)
         end if
      case (MAPL_STATEITEM_WILDCARD%ot)
         deallocate(aspect)
         allocate(aspect,source=WildcardClassAspect())
      case (MAPL_STATEITEM_SERVICE%ot)
         _ASSERT(present(registry), 'must have registry for creating a Service')
         deallocate(aspect)
         aspect = ServiceClassAspect(registry, this%service_items)
      case (MAPL_STATEITEM_EXPRESSION%ot)
         deallocate(aspect)
         aspect = ExpressionClassAspect(registry=registry, expression=this%expression, &
              long_name=this%long_name)
      case default
         _FAIL('Unsupported itemType')
      end select

      call aspect%set_characteristic_state(ASPECT_STATUS_SPECIFIED)

      _RETURN(_SUCCESS)
   end function make_ClassAspect

   ! ========================================================================
   ! ========================================================================

   ! Asserts this%itemType is already MAPL_STATEITEM_STATE (fails loudly
   ! otherwise: no implicit itemType mutation) and
   ! that no member is already declared under `name` (spec scenario
   ! "Duplicate member name at the same level is rejected"), leaving the
   ! existing entry unchanged on failure. `member`'s own short_name field
   ! is never read.
   subroutine declare_member(this, name, member, rc)
      class(VariableSpec), intent(inout) :: this
      character(*), intent(in) :: name
      type(VariableSpec), intent(in) :: member
      integer, optional, intent(out) :: rc

      class(VariableSpecTag), pointer :: inserted

      _ASSERT(this%itemType == MAPL_STATEITEM_STATE, 'VariableSpec: declare_member called on a non-STATE itemType')
      _ASSERT(this%members%count(name) == 0, 'VariableSpec: duplicate member name at this level: '//name)

      call this%members%insert(name, member)
      ! Marked in place: copying a VariableSpec copies its member map.
      inserted => this%members%at(name)
      select type (inserted)
      type is (VariableSpec)
         inserted%is_declared_member = .true.
      end select

      _RETURN(_SUCCESS)
   end subroutine declare_member

   logical function has_member(this, name) result(has)
      class(VariableSpec), intent(in) :: this
      character(*), intent(in) :: name

      has = (this%members%count(name) > 0)
   end function has_member

   function get_member(this, name, rc) result(member)
      class(VariableSpec), target, intent(in) :: this
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc
      type(VariableSpec) :: member

      class(VariableSpecTag), pointer :: found

      found => this%members%at(name)
      _ASSERT(associated(found), 'VariableSpec: no member declared with name: '//name)

      select type (found)
      type is (VariableSpec)
         member = found
      class default
         _FAIL('VariableSpec: member map contains an unexpected VariableSpecTag concrete type')
      end select

      _RETURN(_SUCCESS)
   end function get_member

   ! The name a plain-name callback connection matches against this
   ! export: callback_declared_name when set, short_name otherwise.
   function get_callback_declared_name(this) result(name)
      class(VariableSpec), intent(in) :: this
      character(:), allocatable :: name

      if (allocated(this%callback_declared_name)) then
         name = this%callback_declared_name
      else
         name = this%short_name
      end if
   end function get_callback_declared_name

   ! True when `this` is a template declaration: exactly one declared
   ! member, with both an alias pattern and the template flag set.
   ! member_name/pattern are allocated only when the result is .true.
   function get_template_member(this, member_name, pattern) result(is_template)
      class(VariableSpec), target, intent(in) :: this
      character(:), allocatable, intent(out) :: member_name
      character(:), allocatable, intent(out) :: pattern
      logical :: is_template

      type(StringVector) :: names
      type(VariableSpec) :: member
      integer :: status

      is_template = .false.
      names = this%get_member_names()
      if (names%size() /= 1) return

      member = this%get_member(names%of(1), rc=status)
      if (status /= 0) return
      if (.not. allocated(member%callback_member_alias)) return
      if (.not. member%callback_member_template) return

      member_name = names%of(1)
      pattern = member%callback_member_alias
      is_template = .true.
   end function get_template_member

   ! One expansion of a template member (get_template_member):
   ! short_name becomes <this%short_name>_<matched_name> (one
   ! ESMF_State cannot hold two same-named items), callback_declared_name
   ! becomes this's own short_name so a connection or re-export naming
   ! the template's declared name finds every expansion (several merged
   ! callback exports can share one declared name), and member_name's own
   ! member is re-pointed at matched_name as a literal (no longer
   ! template) alias. Every other declared member is copied unchanged.
   function expand_template_member(this, member_name, matched_name, rc) &
        result(clone)
      class(VariableSpec), intent(in) :: this
      character(*), intent(in) :: member_name
      character(*), intent(in) :: matched_name
      integer, optional, intent(out) :: rc
      type(VariableSpec) :: clone

      integer :: status
      type(StringVector) :: names
      type(VariableSpecMemberMap) :: empty_members
      type(VariableSpec) :: member
      character(:), allocatable :: name_i
      integer :: i

      clone = this
      clone%short_name = this%short_name // '_' // matched_name
      clone%callback_declared_name = this%short_name
      clone%members = empty_members

      names = this%get_member_names()
      do i = 1, names%size()
         name_i = names%of(i)
         member = this%get_member(name_i, _RC)
         if (name_i == member_name) then
            member%callback_member_alias = matched_name
            member%callback_member_template = .false.
         end if
         call clone%declare_member(name_i, member, _RC)
      end do

      _RETURN(_SUCCESS)
   end function expand_template_member

   function get_member_names(this) result(names)
      class(VariableSpec), target, intent(in) :: this
      type(StringVector) :: names

      type(VariableSpecMemberMapIterator) :: iter

      iter = this%members%ftn_begin()
      do while (iter /= this%members%ftn_end())
         call iter%next()
         call names%push_back(iter%first())
      end do
   end function get_member_names

   subroutine verify_variable_spec(spec, rc)

      class(VariableSpec), intent(in) :: spec
      integer, optional, intent(out) :: rc
      integer :: status

      ! VariableSpec%short_name is allocatable because the length is unknown until instantiation,
      ! but it should always be allocated. short_name is not an optional argument to
      ! make_VariableSpec so VariableSpec%short_name should be set. Because VariableSpec
      ! members are public, so I check to make short short_name is allocated before validating it.
      _ASSERT(allocated(spec%short_name), 'short_name must be allocated.')

      call verify_state_intent(spec%state_intent, _RC)
      call verify_short_name(spec%short_name, _RC)
      call verify_regrid(spec%regrid_param, spec%regrid_method, _RC)

      _RETURN(_SUCCESS)
   end subroutine verify_variable_spec

end module mapl_VariableSpec_mod
