#include "MAPL.h"

! Invoker-side callback execution: CallbackCollectionIterator walks the
! Handler members the CallbackMethodBindingMap already bound at CONNECT
! (resolve_callback_destination), and CallbackMemberHandle%execute()
! runs one (member, method) pair after checking the member's State against
! the Invoker's interface (once per State). For a member converted for the
! Invoker it also moves each converted argument through the put network
! before the Handler's procedure and through the forward network after it.
submodule (mapl_GraphBuilder_mod) GraphBuilder_CallbackExecution_smod
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_StateItemMemberMap_mod, only: StateItemMemberMapIterator, operator(/=)
   use mapl_InfoUtilities_mod, only: MAPL_InfoGetCallbackHandler, MAPL_InfoIsCallbackChecked, &
        MAPL_InfoSetCallbackChecked
   use mapl_CallbackStateConformance_mod, only: check_callback_state_conformance
   use mapl_CallbackMethodBinding_mod, only: CallbackConvertedArgument
   use mapl_CallbackAttributeAccess_mod, only: record_callback_interface_name, &
        copy_callback_state_info, copy_callback_member_info
   use mapl_FieldNamedAlias_mod, only: MAPL_NamedAlias
   use mapl_FieldPointerUtilities_mod, only: FieldCopy
   use esmf, only: ESMF_StateGet, ESMF_StateAdd, ESMF_MAXSTR, &
        ESMF_STATEITEM_FIELD, ESMF_STATEITEM_FIELDBUNDLE, ESMF_STATEITEM_STATE
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains

   ! Resolves the Invoker's own IMPORT (by short name) to the collection
   ! node resolve_callback_destination already materialized for it - the
   ! same resource-index/reuse-entry lookup graphbuilder_fill_callback_collections
   ! uses. An import with no resource index, or no reuse entry (never
   ! matched/connected), yields a zero-member iterator rather than an
   ! error: an unresolved callback import is reported elsewhere.
   module function begin_callback_collection(this, import_short_name, rc) result(iter)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: import_short_name
      integer, optional, intent(out) :: rc
      type(CallbackCollectionIterator) :: iter

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(NodeId), pointer :: id_ptr, collection_id
      character(:), allocatable :: collection_key, msg
      class(GraphNode), pointer :: generic_node, import_node
      type(GraphStateItem), pointer :: payload
      type(StateItemMemberMap), pointer :: members
      type(StateItemMemberMapIterator) :: member_iter

      graph => this%get_component_graph()
      iter%graph => graph
      iter%member_names = StringVector()
      iter%position = 0

      id_ptr => graph%get_resource_index(item_key(ESMF_STATEINTENT_IMPORT, import_short_name))
      if (.not. associated(id_ptr)) then
         _RETURN(_SUCCESS)
      end if

      ! Recorded even for a collection with no matched Handler.
      import_node => graph%get_node(id_ptr)
      if (associated(import_node)) then
         select type (import_node)
         class is (StateItemNode)
            iter%interface_id = import_node%get_callback_interface_id()
         end select
      end if

      collection_key = 'CALLBACK_COLLECTION:' // id_ptr%to_string()
      collection_id => graph%get_reuse_entry(collection_key, _RC)
      if (.not. associated(collection_id)) then
         _RETURN(_SUCCESS)
      end if

      generic_node => graph%get_node(collection_id)
      msg = 'GraphBuilder: begin_callback_collection - collection NodeId not found: ' // import_short_name
      _ASSERT(associated(generic_node), msg)
      select type (generic_node)
      class is (StateItemNode)
         iter%collection_node => generic_node
      class default
         _FAIL('GraphBuilder: begin_callback_collection - collection node is not a StateItemNode: ' // import_short_name)
      end select

      payload => iter%collection_node%get_payload_ptr()
      members => payload%state_members_ptr()

      ! Collect names first, same idiom fill_callback_collection uses:
      ! the returned iterator must stay valid across the caller's whole
      ! loop, including intervening %execute() calls, so it cannot hold
      ! a live StateItemMemberMap iterator into a map later code could
      ! in principle touch again.
      member_iter = members%ftn_begin()
      do while (member_iter /= members%ftn_end())
         call member_iter%next()
         call iter%member_names%push_back(member_iter%first())
      end do

      _RETURN(_SUCCESS)
   end function begin_callback_collection

   module subroutine callback_collection_iterator_advance(this)
      class(CallbackCollectionIterator), intent(inout) :: this

      this%position = this%position + 1
   end subroutine callback_collection_iterator_advance

   module function callback_collection_iterator_done(this) result(is_done)
      class(CallbackCollectionIterator), intent(in) :: this
      logical :: is_done

      is_done = this%position > this%member_names%size()
   end function callback_collection_iterator_done

   ! Only meaningful after at least one %advance() and before %done() is
   ! true - a caller-ordering bug here fails loudly rather than indexing
   ! the collected name list out of range.
   module function callback_collection_iterator_current(this, rc) result(handle)
      class(CallbackCollectionIterator), intent(in) :: this
      integer, optional, intent(out) :: rc
      type(CallbackMemberHandle) :: handle

      integer :: status
      character(:), allocatable :: msg

      msg = 'CallbackCollectionIterator: current() called before advance() or after done()'
      _ASSERT(this%position >= 1 .and. this%position <= this%member_names%size(), msg)

      handle = member_handle_at(this, this%position, _RC)

      _RETURN(_SUCCESS)
   end function callback_collection_iterator_current

   function member_handle_at(this, index, rc) result(handle)
      class(CallbackCollectionIterator), intent(in) :: this
      integer, intent(in) :: index
      integer, optional, intent(out) :: rc
      type(CallbackMemberHandle) :: handle

      integer :: status
      character(:), allocatable :: name, msg
      type(StateItemMemberMap), pointer :: members
      type(NodeId), pointer :: member_id
      class(GraphNode), pointer :: member_node
      type(GraphStateItem), pointer :: member_payload
      type(GraphStateItem), pointer :: collection_payload
      type(NodeId), pointer :: view_id
      character(:), allocatable :: view_key

      name = this%member_names%of(index)

      collection_payload => this%collection_node%get_payload_ptr()
      members => collection_payload%state_members_ptr()
      member_id => members%at(name)
      msg = 'CallbackCollectionIterator: current() - matched member not found: ' // name
      _ASSERT(associated(member_id), msg)

      member_node => this%graph%get_node(member_id)
      msg = 'CallbackCollectionIterator: current() - matched member NodeId not found: ' // name
      _ASSERT(associated(member_node), msg)
      select type (member_node)
      class is (StateItemNode)
         member_payload => member_node%get_payload_ptr()
      class default
         _FAIL('CallbackCollectionIterator: current() - matched member is not a StateItemNode: ' // name)
      end select

      handle%graph => this%graph
      handle%collection_node => this%collection_node
      handle%member_qualified_name = name
      handle%member_state = member_payload%get_state(_RC)
      handle%interface_id = this%interface_id
      view_key = callback_view_key(this%collection_node%get_node_id(), name)
      view_id => this%graph%get_reuse_entry(view_key, _RC)
      if (associated(view_id)) handle%view_node_id = view_id

      _RETURN(_SUCCESS)
   end function member_handle_at

   ! Checks every member of the collection that has not been checked yet,
   ! whatever the iterator's position, and fails once with the reports of
   ! all members that do not conform. Every member is checked even after a
   ! failure, so one call reports the whole collection.
   module subroutine callback_collection_iterator_check_all(this, rc)
      class(CallbackCollectionIterator), intent(in) :: this
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      type(CallbackMemberHandle) :: handle
      character(:), allocatable :: report, all_reports

      all_reports = ''
      do i = 1, this%member_names%size()
         handle = member_handle_at(this, i, _RC)
         call member_conformance_report(handle, report, _RC)
         if (len(report) == 0) cycle
         if (len(all_reports) > 0) all_reports = all_reports // NEW_LINE('a') // NEW_LINE('a')
         all_reports = all_reports // report
      end do

      _ASSERT(len(all_reports) == 0, all_reports)

      _RETURN(_SUCCESS)
   end subroutine callback_collection_iterator_check_all

   ! Checks the member's State against the Invoker's interface unless it
   ! was checked already, and fails with the report of a non-conforming one.
   module subroutine callback_member_handle_check_conformance(this, rc)
      class(CallbackMemberHandle), intent(in) :: this
      integer, optional, intent(out) :: rc

      integer :: status
      character(:), allocatable :: report

      _ASSERT(associated(this%collection_node), 'CallbackMemberHandle: check_conformance() called on an invalid handle')

      call member_conformance_report(this, report, _RC)
      _ASSERT(len(report) == 0, report)

      _RETURN(_SUCCESS)
   end subroutine callback_member_handle_check_conformance

   ! report is empty when the member conforms, was already checked against
   ! this Invoker's interface, or the Invoker's import declares no interface.
   ! A conforming State is marked checked for that interface only; a failing
   ! one is not, so every later request fails again.
   subroutine member_conformance_report(handle, report, rc)
      class(CallbackMemberHandle), intent(in) :: handle
      character(:), allocatable, intent(out) :: report
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: is_checked
      type(CallbackInterface) :: iface
      type(CallbackContractViolation), allocatable :: violations(:)
      character(:), allocatable :: interface_name, handler_name, state_name
      integer :: slash

      report = ''
      if (.not. handle%interface_id%is_valid()) then
         _RETURN(_SUCCESS)
      end if

      is_checked = MAPL_InfoIsCallbackChecked(handle%member_state, handle%interface_id%to_string(), _RC)
      if (is_checked) then
         _RETURN(_SUCCESS)
      end if

      iface = get_callback_interface(handle%interface_id, _RC)
      interface_name = get_callback_interface_name(handle%interface_id, _RC)
      handler_name = MAPL_InfoGetCallbackHandler(handle%member_state, _RC)
      slash = index(handle%member_qualified_name, '/', back=.true.)
      state_name = handle%member_qualified_name(slash + 1:)

      call check_callback_state_conformance(handle%member_state, iface, interface_name, handler_name, &
           violations, rc=status)
      _VERIFY(status)

      if (size(violations) > 0) then
         report = format_callback_contract_report(interface_name, iface%get_version(), handler_name, &
              state_name, violations)
         _RETURN(_SUCCESS)
      end if

      call MAPL_InfoSetCallbackChecked(handle%member_state, handle%interface_id%to_string(), .true., _RC)

      _RETURN(_SUCCESS)
   end subroutine member_conformance_report

   ! Unknown method name fails before anything runs; the map lookup is the
   ! check. The first execute on a State not yet checked runs the
   ! conformance check first, so a non-conforming State never reaches its
   ! method. For a member converted for this Invoker, per argument: each
   ! argument the method hands to the Handler (in, inout) goes back to the
   ! owner through the put network first; the Handler's procedure runs once;
   ! then each argument it hands back (out, inout) is pulled into the
   ! Invoker's copy through the forward network. The revisions are advanced
   ! by hand because the Invoker and the Handler write through pointers.
   ! A regridded argument also has a snapshot: a put sends the change since
   ! it and then resets it to the copy, and a get refreshes it after the copy.
   module subroutine callback_member_handle_execute(this, method, rc)
      class(CallbackMemberHandle), intent(in) :: this
      character(*), intent(in) :: method
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      character(:), allocatable :: key, msg
      type(CallbackMethodBinding), pointer :: binding
      type(CallbackConvertedArgument) :: argument

      _ASSERT(associated(this%collection_node), 'CallbackMemberHandle: execute() called on an invalid handle')

      key = callback_method_binding_key(this%member_qualified_name, method)
      binding => this%collection_node%get_callback_method_binding(key)
      msg = 'CallbackMemberHandle: execute() - unknown method "' // method // &
           '" for member: ' // this%member_qualified_name
      _ASSERT(associated(binding), msg)

      call this%check_conformance(_RC)

      ! Every copy is advanced before any owner is pulled: a weighted put
      ! reads another argument's owner item, which its own put may write.
      do i = 1, binding%num_puts()
         argument = binding%get_put(i)
         call check_put_allowed(this, method, argument, _RC)
         call advance_item(this%graph, argument%invoker_item_id, _RC)
      end do
      do i = 1, binding%num_puts()
         argument = binding%get_put(i)
         call this%graph%update(argument%owner_item_id, &
              network_id=binding%get_put_network_id(), _RC)
      end do
      ! The owner now holds the Invoker's change, so a second put with no
      ! get in between must send only what changed since.
      do i = 1, binding%num_puts()
         argument = binding%get_put(i)
         if (.not. argument%snapshot_item_id%is_valid()) cycle
         call refresh_snapshot(this%graph, argument, _RC)
      end do

      call invoke_callback_method(this%graph, binding, _RC)

      do i = 1, binding%num_gets()
         argument = binding%get_get(i)
         call advance_item(this%graph, argument%owner_item_id, _RC)
      end do
      do i = 1, binding%num_gets()
         argument = binding%get_get(i)
         call this%graph%update(argument%invoker_item_id, _RC)
         ! Taken before the Invoker can edit the copy.
         if (argument%snapshot_item_id%is_valid()) then
            call this%graph%update(argument%snapshot_item_id, _RC)
         end if
      end do

      _RETURN(_SUCCESS)
   end subroutine callback_member_handle_execute

   ! A put sends the Invoker's copy back, so the copy must have been filled
   ! by an earlier method that returned the argument to the Invoker. The
   ! copy's revision is still invalid until that first forward pull.
   subroutine check_put_allowed(handle, method, argument, rc)
      class(CallbackMemberHandle), intent(in) :: handle
      character(*), intent(in) :: method
      type(CallbackConvertedArgument), intent(in) :: argument
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemNode), pointer :: node
      type(NodeRevision) :: revision
      character(:), allocatable :: msg

      node => state_item_node(handle%graph, argument%invoker_item_id, _RC)
      revision = node%get_revision()
      msg = "CallbackMemberHandle: execute('" // method // &
           "') would send argument '" // argument%name // &
           "' of Handler '" // handle%member_qualified_name // &
           "' back to the owner, but no earlier method returned it " // &
           'to the Invoker; execute a method in which it is out or ' // &
           'inout first'
      _ASSERT(revision%is_valid(), msg)

      _RETURN(_SUCCESS)
   end subroutine check_put_allowed

   ! Copies the Invoker's copy into its snapshot by hand: a forward pull of
   ! the snapshot would first refill the copy from the owner.
   subroutine refresh_snapshot(graph, argument, rc)
      type(ComponentGraph), intent(in) :: graph
      type(CallbackConvertedArgument), intent(in) :: argument
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemNode), pointer :: copy_node, snapshot_node
      type(GraphStateItem), pointer :: copy_payload, snapshot_payload
      type(ESMF_Field) :: copy, snapshot

      copy_node => state_item_node(graph, argument%invoker_item_id, _RC)
      snapshot_node => state_item_node(graph, argument%snapshot_item_id, _RC)
      copy_payload => copy_node%get_payload_ptr()
      snapshot_payload => snapshot_node%get_payload_ptr()
      copy = copy_payload%get_field(_RC)
      snapshot = snapshot_payload%get_field(_RC)
      call FieldCopy(copy, snapshot, _RC)
      call snapshot_node%advance_revision(_RC)

      _RETURN(_SUCCESS)
   end subroutine refresh_snapshot

   subroutine advance_item(graph, node_id, rc)
      type(ComponentGraph), intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemNode), pointer :: node

      node => state_item_node(graph, node_id, _RC)
      call node%advance_revision(_RC)

      _RETURN(_SUCCESS)
   end subroutine advance_item

   ! A StateItemNode the callback wiring registered: an owner item, an
   ! Invoker copy or the Invoker's State.
   function state_item_node(graph, node_id, rc) result(item)
      type(ComponentGraph), intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc
      class(StateItemNode), pointer :: item

      integer :: status
      class(GraphNode), pointer :: node
      character(:), allocatable :: msg

      item => null()
      node => graph%get_node(node_id)
      msg = 'CallbackMemberHandle: a callback item is not ' // &
           'a StateItemNode of the graph'
      _ASSERT(associated(node), msg)
      select type (node)
      class is (StateItemNode)
         item => node
      class default
         _FAIL(msg)
      end select

      _RETURN(_SUCCESS)
   end function state_item_node

   ! The Handler's own State, or, when some argument is converted for this
   ! Invoker, the Invoker's own State, built at the first call.
   module function callback_member_handle_get_state(this, rc) result(state)
      class(CallbackMemberHandle), intent(in) :: this
      integer, optional, intent(out) :: rc
      type(ESMF_State) :: state

      integer :: status
      class(StateItemNode), pointer :: node
      type(GraphStateItem), pointer :: payload
      character(:), allocatable :: msg

      msg = 'CallbackMemberHandle: get_state() called on an invalid handle'
      _ASSERT(associated(this%collection_node), msg)

      if (.not. this%view_node_id%is_valid()) then
         state = this%member_state
         _RETURN(_SUCCESS)
      end if

      node => state_item_node(this%graph, this%view_node_id, _RC)
      payload => node%get_payload_ptr()
      state = payload%get_state(_RC)
      call fill_callback_view(this, payload, state, _RC)

      _RETURN(_SUCCESS)
   end function callback_member_handle_get_state

   ! Fills the Invoker's State once: its own copy for each converted
   ! argument, an alias of the Handler's item for every other one, and the
   ! shared (contract) Info and Handler name of the Handler's State as they
   ! are now. Each copy also gets the shared Info of the owner's Field, so
   ! member attributes stay readable; its own MAPL keys (units) are kept.
   ! Nothing is synced later. The copies are not filled here: a get fills
   ! them.
   subroutine fill_callback_view(handle, view_payload, view_state, rc)
      class(CallbackMemberHandle), intent(in) :: handle
      type(GraphStateItem), target, intent(in) :: view_payload
      type(ESMF_State), intent(inout) :: view_state
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i, count
      type(ESMF_State) :: handler_state, sub_state, sub_alias
      character(len=ESMF_MAXSTR), allocatable :: names(:)
      type(ESMF_StateItem_Flag), allocatable :: item_types(:)
      type(StateItemMemberMap), pointer :: members
      type(NodeId), pointer :: invoker_id
      type(ESMF_Field) :: field, copy, alias
      type(ESMF_FieldBundle) :: bundle, bundle_alias
      character(:), allocatable :: name, msg

      call ESMF_StateGet(view_state, itemCount=count, _RC)
      if (count > 0) then
         _RETURN(_SUCCESS)
      end if

      handler_state = handle%member_state
      call ESMF_StateGet(handler_state, itemCount=count, _RC)
      allocate(names(count), item_types(count))
      call ESMF_StateGet(handler_state, itemNameList=names, &
           itemTypeList=item_types, _RC)
      members => view_payload%state_members_ptr()

      do i = 1, count
         name = trim(names(i))
         invoker_id => members%at(name)
         if (associated(invoker_id)) then
            msg = "CallbackMemberHandle: get_state() - converted " // &
                 "argument '" // name // "' is not a Field in the " // &
                 "Handler's State"
            _ASSERT(item_types(i) == ESMF_STATEITEM_FIELD, msg)
            call ESMF_StateGet(handler_state, name, field, _RC)
            copy = materialized_copy(handle%graph, invoker_id, name, _RC)
            call copy_callback_member_info(field, copy, _RC)
            alias = MAPL_NamedAlias(copy, name=name, _RC)
            call ESMF_StateAdd(view_state, [alias], _RC)
         else if (item_types(i) == ESMF_STATEITEM_FIELD) then
            call ESMF_StateGet(handler_state, name, field, _RC)
            alias = MAPL_NamedAlias(field, name=name, _RC)
            call ESMF_StateAdd(view_state, [alias], _RC)
         else if (item_types(i) == ESMF_STATEITEM_FIELDBUNDLE) then
            call ESMF_StateGet(handler_state, name, bundle, _RC)
            bundle_alias = MAPL_NamedAlias(bundle, name=name, _RC)
            call ESMF_StateAdd(view_state, [bundle_alias], _RC)
         else if (item_types(i) == ESMF_STATEITEM_STATE) then
            call ESMF_StateGet(handler_state, name, sub_state, _RC)
            sub_alias = MAPL_NamedAlias(sub_state, name=name, _RC)
            call ESMF_StateAdd(view_state, [sub_alias], _RC)
         end if
      end do

      call copy_callback_state_info(handler_state, view_state, _RC)
      ! The conversion follows this Invoker's contract.
      if (handle%interface_id%is_valid()) then
         name = get_callback_interface_name(handle%interface_id, _RC)
         call record_callback_interface_name(view_state, name, _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine fill_callback_view

   function materialized_copy(graph, node_id, name, rc) result(field)
      type(ComponentGraph), pointer, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc
      type(ESMF_Field) :: field

      integer :: status
      class(StateItemNode), pointer :: node
      type(GraphStateItem), pointer :: payload
      type(ESMF_StateItem_Flag) :: kind_flag
      character(:), allocatable :: msg

      node => state_item_node(graph, node_id, _RC)
      payload => node%get_payload_ptr()
      kind_flag = payload%itemType(_RC)
      msg = "CallbackMemberHandle: get_state() - the Invoker's copy of '" // &
           name // "' was not materialized at realize"
      _ASSERT(kind_flag == ESMF_STATEITEM_FIELD, msg)
      field = payload%get_field(_RC)

      _RETURN(_SUCCESS)
   end function materialized_copy

   ! The interface the Invoker's import declares (invalid when it declares
   ! none), for the lazy conformance check.
   module function callback_member_handle_get_interface_id(this) result(interface_id)
      class(CallbackMemberHandle), intent(in) :: this
      type(CallbackInterfaceId) :: interface_id

      interface_id = this%interface_id
   end function callback_member_handle_get_interface_id

   ! The matched export's own qualified name (materialize_callback_collection),
   ! e.g. "cb" for a single top-level Handler or "HANDLER2/cb" when more
   ! than one Handler matches - distinguishes which matched member a
   ! handle came from without comparing Field identity (members of
   ! different matched Handlers for the same argument may share storage;
   ! see docs/graph/callbacks.md).
   module function callback_member_handle_get_member_qualified_name(this) result(name)
      class(CallbackMemberHandle), intent(in) :: this
      character(:), allocatable :: name

      if (allocated(this%member_qualified_name)) then
         name = this%member_qualified_name
      else
         name = ''
      end if
   end function callback_member_handle_get_member_qualified_name

end submodule GraphBuilder_CallbackExecution_smod
