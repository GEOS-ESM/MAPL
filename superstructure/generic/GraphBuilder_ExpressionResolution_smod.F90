#include "MAPL.h"

! Expression-item resolution: the EXPRESSION-item advertise hook, its
! operand-naming check, and building the per-consumer StateArithmeticParser
! evaluation (ExpressionTransform) at connect time.
!
! A direct sibling of GraphBuilder_ConnectionResolution_smod.F90 (both
! descend from mapl_GraphBuilder_mod directly): shared helpers it calls
! (push_warnings, find_export_node, mutable_descriptor, ...) are module
! procedures declared in mapl_GraphBuilder_mod's own interface block, not
! reached through submodule nesting.
submodule (mapl_GraphBuilder_mod) GraphBuilder_ExpressionResolution_smod
   use esmf, only: ESMF_StateCreate, ESMF_StateGet, &
        ESMF_FieldDestroy, &
        ESMF_STATEITEM_NOTFOUND, ESMF_STATEITEM_FIELD, &
        ESMF_STATEITEM_FIELDBUNDLE, ESMF_STATEITEM_STATE, &
        ESMF_STATEINTENT_INTERNAL, operator(==), operator(/=)
   use mapl_StateItemCharacteristicKind_mod, only: StateItemCharacteristicKind
   use mapl_ConnectionVector_mod, only: ConnectionVectorIterator, operator(/=)
   use mapl_ExpressionTransform_mod, only: ExpressionTransform
   use mapl_ExtensionResolution_mod, only: find_or_build_extension_chain
   use mapl_StateItemDescriptor_mod, only: resolve_descriptors, &
        resolve_characteristics
   use mapl_CharacteristicStatus_mod, only: CHARACTERISTIC_STATUS_MIRRORED, &
        CHARACTERISTIC_STATUS_SPECIFIED, operator(==)
   use mapl_StateItemCharacteristic_mod, only: &
        StateItemCharacteristicMapIterator, operator(/=)
   use mapl_FieldNamedAlias_mod, only: MAPL_NamedAlias
   use mapl_GraphMode_mod, only: GRAPH_MODE_REGISTRY
   use mapl_ExtensionMaterialization_mod, only: field_extension_is_created
   use mapl_FieldCreate_mod, only: FieldsAreAliased
   use mapl_field_bundle_api, only: MAPL_FieldBundleDestroy
   use mapl_GraphResolutionEntry_mod, only: GraphResolutionEntry
   use mapl_GriddedComponentDriver_mod, only: GriddedComponentDriver
   use mapl_StateItemNodeWalk_mod, only: for_each_state_item_node
   use mapl_PortIdNodeIdMap_mod, only: PortIdNodeIdMap, PortIdNodeIdMapIterator, operator(/=)
   use mapl_PortId_mod, only: PortId
   use mapl_StateArithmeticParser_mod, only: parser_variables_in_expression
   use mapl_TransformGraphNode_mod, only: TransformGraphNode
   use gFTL2_StringVector, only: StringVectorIterator, operator(/=)
   use pflogger, only: Logger
   use mapl_ReexportConnection_mod, only: ReexportConnection
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains
   ! Names check for each of `this`'s EXPRESSION items. The item itself is a
   ! placeholder: evaluation is built per consumer at connect time
   ! (build_expression_evaluation), so this hook adds no nodes or edges.
   ! A missing name is reported in unresolved; a nested, self-referencing
   ! or empty expression in unsupported.
   module subroutine graphbuilder_run_expression_hook(this, unusable, &
        unresolved, unsupported, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      class(KE), optional, intent(in) :: unusable
      type(GraphResolutionEntryVector), optional, intent(out) :: unresolved
      type(GraphResolutionEntryVector), optional, intent(out) :: unsupported
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(GraphResolutionEntryVector) :: local_unresolved
      type(GraphResolutionEntryVector) :: local_unsupported

      graph => this%get_component_graph()
      call for_each_state_item_node(graph, check_if_expression, _RC)

      if (present(unresolved)) unresolved = local_unresolved
      if (present(unsupported)) unsupported = local_unsupported

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(unusable)
   contains

      subroutine check_if_expression(node, rc)
         class(StateItemNode), target, intent(inout) :: node
         integer, optional, intent(out) :: rc

         integer :: status
         type(StateItemDescriptor), pointer :: descriptor

         descriptor => node%get_descriptor()
         if (.not. (descriptor%get_declared_item_type() == MAPL_STATEITEM_EXPRESSION)) then
            _RETURN(_SUCCESS)
         end if
         call check_expression_item(this, node, local_unresolved, &
              local_unsupported, _RC)

         _RETURN(_SUCCESS)
      end subroutine check_if_expression

   end subroutine graphbuilder_run_expression_hook

   ! Per-item worker for graphbuilder_run_expression_hook: one entry per
   ! problem found in node's expression.
   subroutine check_expression_item(this, node, unresolved, unsupported, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      class(StateItemNode), target, intent(in) :: node
      type(GraphResolutionEntryVector), intent(inout) :: unresolved
      type(GraphResolutionEntryVector), intent(inout) :: unsupported
      integer, optional, intent(out) :: rc

      integer :: status
      type(StateItemDescriptor), pointer :: descriptor, ref_descriptor
      character(:), allocatable :: expression, this_name, item_name
      type(StringVector) :: referenced_names
      type(StringVectorIterator) :: iter
      character(:), pointer :: name
      type(NodeId) :: ref_id
      class(StateItemNode), pointer :: ref_node
      logical :: found

      this_name = this%get_name(_RC)
      item_name = node%get_short_name()
      descriptor => node%get_descriptor()
      call descriptor%get_expression(expression, _RC)
      if (len_trim(expression) == 0) then
         call unsupported%push_back(GraphResolutionEntry(this_name, item_name, &
              'expression is empty'))
         _RETURN(_SUCCESS)
      end if

      referenced_names = parser_variables_in_expression(expression, _RC)
      iter = referenced_names%begin()
      do while (iter /= referenced_names%end())
         name => iter%of()
         call iter%next()
         if (name == item_name) then
            call unsupported%push_back(GraphResolutionEntry(this_name, &
                 item_name, 'expression references itself'))
            cycle
         end if
         found = find_export_node_id(this, SELF_COMPONENT_NAME, name, &
              ref_id, ref_node, _RC)
         if (.not. found) then
            call unresolved%push_back(GraphResolutionEntry(this_name, name, &
                 'expression ' // item_name // ' references missing item ' // name))
            cycle
         end if
         call ref_node%set_has_subscribers()
         ref_descriptor => ref_node%get_descriptor()
         if (ref_descriptor%get_declared_item_type() == MAPL_STATEITEM_EXPRESSION) then
            call unsupported%push_back(GraphResolutionEntry(this_name, &
                 item_name, 'expression references expression item'))
         end if
      end do

      _RETURN(_SUCCESS)
   end subroutine check_expression_item

   ! One evaluation of export_node's expression for a consumer described
   ! by import_item, built in `graph` (the connecting graph): a result node
   ! fed by an ExpressionTransform whose inputs are the referenced sibling
   ! exports, each through its own extension chain to the result's
   ! consumer-adopted kinds (a BRACKET input also through its time
   ! interpolation to a Field, so the expression sees interpolated values,
   ! as in legacy). Consumers whose results agree on those kinds
   ! share one evaluation (EXPREVAL: key). All input chains are built before
   ! the transform, so a failing input leaves no partial evaluation.
   ! `evaluated` is false when the names are invalid (the expression hook
   ! reports those), when a side is DEFERRED (`waiting`), or when `problem`
   ! or `conflict` is set. `strict` marks a `problem` that is an
   ! unsupported kind (kept for the freeze check).
   module subroutine build_expression_evaluation(this, graph, net_id, src_comp, &
        export_node, import_item, result_id, evaluated, problem, conflict, &
        waiting, strict, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ComponentGraph), target, intent(inout) :: graph
      type(DependencyNetworkId), intent(in) :: net_id
      character(*), intent(in) :: src_comp
      class(StateItemNode), target, intent(in) :: export_node
      type(StateItemDescriptor), intent(in) :: import_item
      type(NodeId), intent(out) :: result_id
      logical, intent(out) :: evaluated
      character(:), allocatable, intent(out) :: problem
      character(:), allocatable, intent(out) :: conflict
      logical, intent(inout) :: waiting
      logical, intent(out) :: strict
      integer, optional, intent(out) :: rc

      integer :: status, i
      type(StateItemDescriptor), pointer :: export_desc
      type(StateItemDescriptor) :: result_values
      character(:), allocatable :: key, signatures, expression
      type(NodeId), pointer :: existing
      type(StringVector) :: names
      type(NodeId), allocatable :: input_ids(:), bound_ids(:)
      type(NodeId) :: transform_id, export_id
      logical :: unresolved, located, ready

      evaluated = .false.
      problem = ''
      conflict = ''
      strict = .false.
      export_desc => export_node%get_descriptor()

      call collect_result_values(export_desc, import_item, result_values, &
           signatures, unresolved, _RC)
      if (unresolved) then
         waiting = .true.
         _RETURN(_SUCCESS)
      end if

      export_id = export_node%get_node_id()
      key = 'EXPREVAL:' // export_id%to_string() // signatures
      existing => graph%get_reuse_entry(key, _RC)
      if (associated(existing)) then
         result_id = existing
         evaluated = .true.
         _RETURN(_SUCCESS)
      end if

      call export_desc%get_expression(expression, _RC)
      _RETURN_IF(len_trim(expression) == 0)
      names = parser_variables_in_expression(expression, _RC)
      call locate_expression_inputs(this, src_comp, export_node, names, &
           input_ids, located, _RC)
      _RETURN_UNLESS(located)

      ! Every input settled and comparable before anything is built.
      call settle_input_goals(graph, input_ids, result_values, waiting, &
           problem, ready, _RC)
      _RETURN_UNLESS(ready)

      call require_input_fields(this, graph, src_comp, names, input_ids, &
           problem, _RC)
      _RETURN_IF(problem /= '')

      allocate(bound_ids(names%size()))
      do i = 1, names%size()
         call build_input_chain(this, graph, net_id, input_ids(i), &
              names%of(i), result_values, bound_ids(i), problem, conflict, &
              strict, _RC)
         _RETURN_IF(conflict /= '' .or. problem /= '')
      end do

      call add_evaluation_nodes(graph, expression, transform_id, result_id, &
           _RC)
      call mirror_result_characteristics(graph, result_id, export_desc, &
           result_values, _RC)
      call wire_evaluation(graph, net_id, names, bound_ids, transform_id, &
           result_id, _RC)
      call graph%add_reuse_entry(key, result_id, _RC)
      evaluated = .true.

      _RETURN(_SUCCESS)
   end subroutine build_expression_evaluation

   subroutine result_characteristic(kind, declared_wins, export_desc, &
        import_item, value, has, rc)
      type(StateItemCharacteristicKind), intent(in) :: kind
      logical, intent(in) :: declared_wins
      type(StateItemDescriptor), intent(in) :: export_desc
      type(StateItemDescriptor), intent(in) :: import_item
      class(StateItemCharacteristic), allocatable, intent(out) :: value
      logical, intent(out) :: has
      integer, optional, intent(out) :: rc

      integer :: status

      has = .false.
      if (declared_wins .and. export_desc%has_characteristic(kind)) then
         call export_desc%get_characteristic(kind, value, _RC)
         has = value%get_status() == CHARACTERISTIC_STATUS_SPECIFIED
         if (has) then
            _RETURN(_SUCCESS)
         end if
         deallocate(value)
      end if
      if (import_item%has_characteristic(kind)) then
         call import_item%get_characteristic(kind, value, _RC)
         has = .not. (value%get_status() == CHARACTERISTIC_STATUS_MIRRORED)
         if (has) then
            _RETURN(_SUCCESS)
         end if
         deallocate(value)
      end if
      if (export_desc%has_characteristic(kind)) then
         call export_desc%get_characteristic(kind, value, _RC)
         has = .true.
      end if
      _RETURN(_SUCCESS)
   end subroutine result_characteristic

   ! Every adopted kind's result value, gathered into `values` once so the
   ! input goals and the result node read the same set. `signatures` is
   ! the ordered ':<signature>' suffix of the reuse key; `unresolved` is
   ! true when a value is not yet known (the caller waits).
   subroutine collect_result_values(export_desc, import_item, values, &
        signatures, unresolved, rc)
      type(StateItemDescriptor), intent(in) :: export_desc
      type(StateItemDescriptor), intent(in) :: import_item
      type(StateItemDescriptor), intent(out) :: values
      character(:), allocatable, intent(out) :: signatures
      logical, intent(out) :: unresolved
      integer, optional, intent(out) :: rc

      integer :: status, k
      type(StateItemCharacteristicKind), allocatable :: kinds(:)
      logical, allocatable :: declared_wins(:)
      class(StateItemCharacteristic), allocatable :: c
      logical :: has

      unresolved = .false.
      signatures = ''
      call export_desc%get_consumer_adopted_kinds(kinds, &
           declared_wins=declared_wins, _RC)
      do k = 1, size(kinds)
         call result_characteristic(kinds(k), declared_wins(k), export_desc, &
              import_item, c, has, _RC)
         if (.not. has) cycle
         if (c%is_unresolved()) then
            unresolved = .true.
            _RETURN(_SUCCESS)
         end if
         signatures = signatures // ':' // c%get_signature()
         call values%set_characteristic(kinds(k), c, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine collect_result_values

   subroutine locate_expression_inputs(this, src_comp, export_node, names, &
        input_ids, located, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_comp
      class(StateItemNode), target, intent(in) :: export_node
      type(StringVector), intent(in) :: names
      type(NodeId), allocatable, intent(out) :: input_ids(:)
      logical, intent(out) :: located
      integer, optional, intent(out) :: rc

      integer :: status, i
      character(:), allocatable :: item_name
      type(StateItemDescriptor), pointer :: input_desc
      type(NodeId) :: input_id
      class(StateItemNode), pointer :: input_node
      type(ESMF_StateItem_Flag) :: input_type
      logical :: found

      located = .false.
      item_name = export_node%get_short_name()
      allocate(input_ids(names%size()))
      do i = 1, names%size()
         _RETURN_IF(names%of(i) == item_name)
         found = find_export_node_id(this, src_comp, names%of(i), input_id, &
              input_node, _RC)
         _RETURN_UNLESS(found)
         call input_node%set_has_subscribers()
         input_desc => input_node%get_descriptor()
         input_type = input_desc%get_declared_item_type()
         _RETURN_IF(input_type == MAPL_STATEITEM_EXPRESSION)
         input_ids(i) = input_id
      end do
      located = .true.

      _RETURN(_SUCCESS)
   end subroutine locate_expression_inputs

   subroutine input_goal(input, values, goal, rc, full)
      type(StateItemDescriptor), target, intent(in) :: input
      type(StateItemDescriptor), target, intent(in) :: values
      type(StateItemDescriptor), intent(inout) :: goal
      integer, optional, intent(out) :: rc
      logical, optional, intent(in) :: full

      integer :: status, j
      type(StateItemCharacteristicKind), allocatable :: present_kinds(:)
      type(StateItemCharacteristicKind), allocatable :: result_kinds(:)
      class(StateItemCharacteristic), allocatable :: value

      call goal%set_declared_item_type(input%get_declared_item_type())
      if (present(full)) then
         if (full) then
            ! Entry by entry: no copy of the polymorphic map.
            call input%get_kinds(present_kinds)
            do j = 1, size(present_kinds)
               call input%get_characteristic(present_kinds(j), value, _RC)
               call goal%set_characteristic(present_kinds(j), value, _RC)
               deallocate(value)
            end do
         end if
      end if
      call values%get_kinds(result_kinds)
      do j = 1, size(result_kinds)
         if (.not. input%has_characteristic(result_kinds(j))) cycle
         call values%get_characteristic(result_kinds(j), value, _RC)
         call goal%set_characteristic(result_kinds(j), value, _RC)
      end do
      if (input%get_declared_item_type() == MAPL_STATEITEM_BRACKET) then
         call goal%set_item_class(MAPL_STATEITEM_FIELD, _RC)
      end if
      _RETURN(_SUCCESS)
   end subroutine input_goal

   subroutine settle_input_goals(graph, input_ids, values, waiting, problem, &
        ready, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: input_ids(:)
      type(StateItemDescriptor), intent(in) :: values
      logical, intent(inout) :: waiting
      character(:), allocatable, intent(inout) :: problem
      logical, intent(out) :: ready
      integer, optional, intent(out) :: rc

      integer :: status, i
      type(StateItemDescriptor), pointer :: input_desc
      type(StateItemCharacteristicKind), allocatable :: mismatched(:)
      type(StateItemCharacteristicKind), allocatable :: adopted(:)
      character(:), allocatable :: status_conflict
      logical :: input_waiting

      ready = .false.
      do i = 1, size(input_ids)
         input_desc => mutable_descriptor(graph, input_ids(i), _RC)
         block
            type(StateItemDescriptor) :: goal
            call input_goal(input_desc, values, goal, _RC)
            call resolve_characteristics(input_desc%get_characteristics(), &
                 goal%get_characteristics(), &
                 input_desc%get_declared_item_type(), mismatched, adopted, &
                 status_conflict, rc=status, waiting=input_waiting)
            _VERIFY(status)
         end block
         if (input_waiting) then
            waiting = .true.
            _RETURN(_SUCCESS)
         end if
         if (status_conflict /= '') then
            problem = status_conflict
            _RETURN(_SUCCESS)
         end if
      end do
      ready = .true.

      _RETURN(_SUCCESS)
   end subroutine settle_input_goals

   subroutine require_input_fields(this, graph, src_comp, names, input_ids, &
        problem, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ComponentGraph), target, intent(inout) :: graph
      character(*), intent(in) :: src_comp
      type(StringVector), intent(in) :: names
      type(NodeId), intent(in) :: input_ids(:)
      character(:), allocatable, intent(inout) :: problem
      integer, optional, intent(out) :: rc

      integer :: status, i
      type(StateItemDescriptor), pointer :: input_desc
      type(ESMF_StateItem_Flag) :: input_type
      character(:), allocatable :: failure

      if (this%graph_mode() == GRAPH_MODE_REGISTRY) then
         _RETURN(_SUCCESS)
      end if
      do i = 1, names%size()
         ! A BRACKET input is interpolated to a Field by its extension
         ! chain; any other bundle input (VECTOR, SERVICE, ...) cannot
         ! be read as a Field, so it is refused here rather than failing
         ! when the transform computes.
         input_desc => mutable_descriptor(graph, input_ids(i), _RC)
         input_type = input_desc%get_declared_item_type()
         if (input_type /= MAPL_STATEITEM_FIELD .and. &
              input_type /= MAPL_STATEITEM_BRACKET) then
            problem = 'unsupported_item_class:' // itemtype_name(input_type)
            _RETURN(_SUCCESS)
         end if
         call ensure_export_payload(this, src_comp, names%of(i), graph, &
              input_ids(i), input_desc, input_desc, names%of(i), .true., &
              failure, _RC)
         if (failure /= '') then
            problem = failure
            _RETURN(_SUCCESS)
         end if
      end do

      _RETURN(_SUCCESS)
   end subroutine require_input_fields

   subroutine build_input_chain(this, graph, net_id, input_id, name, &
        values, bound_id, problem, conflict, strict, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ComponentGraph), target, intent(inout) :: graph
      type(DependencyNetworkId), intent(in) :: net_id
      type(NodeId), intent(in) :: input_id
      character(*), intent(in) :: name
      type(StateItemDescriptor), intent(in) :: values
      type(NodeId), intent(out) :: bound_id
      character(:), allocatable, intent(inout) :: problem
      character(:), allocatable, intent(inout) :: conflict
      logical, intent(inout) :: strict
      integer, optional, intent(out) :: rc

      integer :: status
      type(StateItemDescriptor), pointer :: input_desc
      type(StateItemDescriptor) :: goal, full_goal
      type(StateItemCharacteristicKind), allocatable :: mismatched(:)
      type(StateItemCharacteristicKind), allocatable :: adopted(:)
      type(NodeId), allocatable :: intermediates(:)
      character(:), allocatable :: status_conflict, unsupported_kind
      character(:), allocatable :: failure

      input_desc => mutable_descriptor(graph, input_id, _RC)
      bound_id = input_id
      call input_goal(input_desc, values, goal, _RC)
      call resolve_characteristics(input_desc%get_characteristics(), &
           goal%get_characteristics(), &
           input_desc%get_declared_item_type(), mismatched, adopted, &
           status_conflict, _RC)
      if (size(mismatched) == 0) then
         _RETURN(_SUCCESS)
      end if
      call find_or_build_extension_chain(graph, net_id, input_id, &
           input_desc%get_characteristics(), goal%get_characteristics(), &
           mismatched, bound_id, intermediates, unsupported_kind, &
           conflict=conflict, _RC)
      _RETURN_IF(conflict /= '')
      if (unsupported_kind /= '') then
         problem = unsupported_kind
         strict = .true.
         _RETURN(_SUCCESS)
      end if
      if (size(intermediates) == 0) then
         _RETURN(_SUCCESS)
      end if
      if (this%materialize_extensions_enabled()) then
         call input_goal(input_desc, values, full_goal, full=.true., _RC)
         ! StateEval finds each input by its field name.
         call materialize_extension_chain(input_desc, full_goal, &
              intermediates, graph, failure, name=name, _RC)
         if (failure /= '') then
            problem = failure
            _RETURN(_SUCCESS)
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine build_input_chain

   subroutine add_evaluation_nodes(graph, expression, transform_id, &
        result_id, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      character(*), intent(in) :: expression
      type(NodeId), intent(out) :: transform_id
      type(NodeId), intent(out) :: result_id
      integer, optional, intent(out) :: rc

      integer :: status
      type(ExpressionTransform) :: transformer
      type(GraphStateItem) :: empty_payload
      type(NodeRevision) :: empty_revision

      transformer = ExpressionTransform(expression, _RC)
      transform_id = graph%next_node_id(_RC)
      call graph%register_node(TransformGraphNode(transform_id, transformer), &
           _RC)
      result_id = graph%next_node_id(_RC)
      call graph%register_node(StateItemNode(result_id, empty_payload, &
           empty_revision), _RC)

      _RETURN(_SUCCESS)
   end subroutine add_evaluation_nodes

   subroutine mirror_result_characteristics(graph, result_id, export_desc, &
        values, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: result_id
      type(StateItemDescriptor), intent(in) :: export_desc
      type(StateItemDescriptor), target, intent(in) :: values
      integer, optional, intent(out) :: rc

      integer :: status, k
      type(StateItemDescriptor), pointer :: stored
      type(StateItemCharacteristicKind), allocatable :: result_kinds(:)
      class(StateItemCharacteristic), allocatable :: c
      type(StateItemCharacteristicMap), target :: export_map
      type(StateItemCharacteristicMapIterator) :: iter

      ! Filled entry by entry: whole-descriptor assignment copies a map of
      ! polymorphic values, which gfortran does not do reliably.
      stored => mutable_descriptor(graph, result_id, _RC)
      call stored%set_declared_item_type(MAPL_STATEITEM_FIELD)
      export_map = export_desc%get_characteristics()
      iter = export_map%ftn_begin()
      do while (iter /= export_map%ftn_end())
         call iter%next()
         call stored%set_characteristic(iter%first(), iter%second(), _RC)
      end do
      call values%get_kinds(result_kinds)
      do k = 1, size(result_kinds)
         call values%get_characteristic(result_kinds(k), c, _RC)
         call stored%set_characteristic(result_kinds(k), c, _RC)
      end do
      call stored%add_expression_result_defaults(_RC)

      _RETURN(_SUCCESS)
   end subroutine mirror_result_characteristics

   subroutine wire_evaluation(graph, net_id, names, bound_ids, transform_id, &
        result_id, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(DependencyNetworkId), intent(in) :: net_id
      type(StringVector), intent(in) :: names
      type(NodeId), intent(in) :: bound_ids(:)
      type(NodeId), intent(in) :: transform_id
      type(NodeId), intent(in) :: result_id
      integer, optional, intent(out) :: rc

      integer :: status, i

      do i = 1, names%size()
         call graph%bind_port(net_id, transform_id, names%of(i), bound_ids(i), &
              _RC)
         call graph%add_dependency(net_id, bound_ids(i), transform_id, _RC)
      end do
      call graph%bind_port(net_id, transform_id, 'destination_field', &
           result_id, _RC)
      call graph%add_dependency(net_id, transform_id, result_id, _RC)

      _RETURN(_SUCCESS)
   end subroutine wire_evaluation

end submodule GraphBuilder_ExpressionResolution_smod
