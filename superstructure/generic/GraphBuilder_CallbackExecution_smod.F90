#include "MAPL.h"

! Invoker-side callback execution: CallbackCollectionIterator walks the
! Handler members the CallbackMethodBindingMap already bound at CONNECT
! (resolve_callback_destination), and CallbackMemberHandle%execute()
! runs invoke_callback_method's existing three phases for one (member,
! method) pair unchanged after checking the member's State against the
! Invoker's interface (once per State).
submodule (mapl_GraphBuilder_mod) GraphBuilder_CallbackExecution_smod
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_CallbackMemberBridge_mod, only: CallbackMemberBridge
   use mapl_CallbackMethodBinding_mod, only: CallbackMethodBinding
   use mapl_CallbackMethodSpecMap_mod, only: CallbackMethodSpecMap, CallbackMethodSpecMapIterator, operator(/=)
   use mapl_StateItemMemberMap_mod, only: StateItemMemberMapIterator, operator(/=)
   use mapl_InfoUtilities_mod, only: MAPL_InfoGetCallbackHandler, MAPL_InfoIsCallbackChecked, &
        MAPL_InfoSetCallbackChecked
   use mapl_CallbackStateConformance_mod, only: check_callback_state_conformance, &
        check_callback_methods_attached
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
      handle%bridge => find_member_bridge(this%collection_node, name, this%interface_id, _RC)

      _RETURN(_SUCCESS)
   end function member_handle_at

   ! The copy bridge of one matched member: every method binding of a member
   ! shares it, so the first declared method's binding finds it. Null when the
   ! member is used in place.
   function find_member_bridge(collection_node, member_name, interface_id, rc) result(bridge)
      class(StateItemNode), intent(in) :: collection_node
      character(*), intent(in) :: member_name
      type(CallbackInterfaceId), intent(in) :: interface_id
      integer, optional, intent(out) :: rc
      type(CallbackMemberBridge), pointer :: bridge

      integer :: status
      type(CallbackInterface) :: iface
      type(CallbackMethodSpecMap), target :: methods
      type(CallbackMethodSpecMapIterator) :: method_iter
      type(CallbackMethodBinding), pointer :: binding

      bridge => null()
      if (.not. interface_id%is_valid()) then
         _RETURN(_SUCCESS)
      end if

      iface = get_callback_interface(interface_id, _RC)
      methods = iface%get_methods()
      method_iter = methods%ftn_begin()
      if (method_iter /= methods%ftn_end()) then
         call method_iter%next()
         binding => collection_node%get_callback_method_binding( &
              callback_method_binding_key(member_name, method_iter%first()))
         if (associated(binding)) bridge => binding%bridge
      end if

      _RETURN(_SUCCESS)
   end function find_member_bridge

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
      call check_callback_methods_attached(handle%member_state, iface, violations, _RC)

      if (size(violations) > 0) then
         report = format_callback_contract_report(interface_name, iface%get_version(), handler_name, &
              state_name, violations)
         _RETURN(_SUCCESS)
      end if

      call MAPL_InfoSetCallbackChecked(handle%member_state, handle%interface_id%to_string(), .true., _RC)

      _RETURN(_SUCCESS)
   end subroutine member_conformance_report

   ! Unknown method name fails before anything runs; the map lookup is the
   ! check, and invoke_callback_method runs the method node. The first
   ! execute on a State not yet checked runs the conformance check first,
   ! so a non-conforming State never reaches its method.
   module subroutine callback_member_handle_execute(this, method, rc)
      class(CallbackMemberHandle), intent(in) :: this
      character(*), intent(in) :: method
      integer, optional, intent(out) :: rc

      integer :: status, i
      character(:), allocatable :: key, msg
      type(CallbackMethodBinding), pointer :: binding
      type(ESMF_State) :: owner_state

      _ASSERT(associated(this%collection_node), 'CallbackMemberHandle: execute() called on an invalid handle')

      key = callback_method_binding_key(this%member_qualified_name, method)
      binding => this%collection_node%get_callback_method_binding(key)
      msg = 'CallbackMemberHandle: execute() - unknown method "' // method // &
           '" for member: ' // this%member_qualified_name
      _ASSERT(associated(binding), msg)

      call this%check_conformance(_RC)

      if (associated(this%bridge)) then
         owner_state = this%member_state
         call this%bridge%realize(owner_state, _RC)
         call this%bridge%before_method(owner_state, _RC)
         do i = 1, size(binding%step_index)
            if (binding%step_back(i)) call this%bridge%run_back(binding%step_index(i), _RC)
         end do
         call invoke_callback_method(this%graph, binding, _RC)
         do i = 1, size(binding%step_index)
            if (binding%step_forward(i)) call this%bridge%run_forward(binding%step_index(i), _RC)
         end do
         call this%bridge%after_method(owner_state, _RC)
      else
         call invoke_callback_method(this%graph, binding, _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine callback_member_handle_execute

   module function callback_member_handle_get_state(this, rc) result(state)
      class(CallbackMemberHandle), intent(in) :: this
      integer, optional, intent(out) :: rc
      type(ESMF_State) :: state

      integer :: status
      type(ESMF_State) :: owner_state

      _ASSERT(associated(this%collection_node), 'CallbackMemberHandle: get_state() called on an invalid handle')

      if (associated(this%bridge)) then
         owner_state = this%member_state
         call this%bridge%realize(owner_state, _RC)
         state = this%bridge%get_state()
      else
         state = this%member_state
      end if

      _RETURN(_SUCCESS)
   end function callback_member_handle_get_state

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
