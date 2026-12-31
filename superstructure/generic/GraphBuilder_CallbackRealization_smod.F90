#include "MAPL.h"

! Callback state realization: gives each Handler's top-level callback
! composite (itemType STATE, var_spec%callback_interface_id valid or not -
! any STATE-itemType EXPORT is handled uniformly) a real ESMF_State
! holding its declared members, at REALIZE_ACCEPTED. A new (non-alias)
! member gets its Field/FieldBundle created and completed here (deferred
! from ADVERTISE, which only attaches its descriptor); an alias member's
! Field is already complete by this point, shared zero-copy with its own
! INTERNAL item (graphbuilder_allocate_activated runs just
! before this). A nested composite member recurses the same
! fill-then-insert shape.

submodule (mapl_GraphBuilder_mod) GraphBuilder_CallbackRealization_smod
   use mapl_HierarchyGraph_mod, only: HierarchyGraph
   use esmf, only: ESMF_StateAddReplace, ESMF_StateAdd, ESMF_StateRemove, ESMF_StateGet, ESMF_StateCreate
   use esmf, only: ESMF_MethodGet
   use esmf, only: ESMF_STATEITEM_FIELD, ESMF_STATEITEM_FIELDBUNDLE, &
        ESMF_STATEITEM_STATE, ESMF_STATEITEM_NOTFOUND
   use mapl_ExtensionMaterialization_mod, only: node_id_is_passthrough
   use mapl_CallbackAttributeAccess_mod, only: record_callback_interface_name
   use mapl_InfoUtilities_mod, only: MAPL_InfoSetCallbackHandler
   use mapl_FieldNamedAlias_mod, only: MAPL_NamedAlias
   use mapl_CallbackInterfaceRegistry_mod, only: get_callback_interface_ptr
   use mapl_StateAddMethod_mod, only: StateAddMethod, &
        MAPL_NOT_IMPLEMENTED_METHOD
   use mapl_CallbackMethodSpecMap_mod, only: CallbackMethodSpecMap, &
        CallbackMethodSpecMapIterator, operator(/=)
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_StateItemMemberMap_mod, only: StateItemMemberMapIterator, operator(/=)
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains

   ! Walks this component's own EXPORT var_specs for a STATE itemType
   ! (a Handler's declared callback composite, or any other STATE-kind
   ! export) and realizes each one into export_state. A no-op unless the
   ! graph populates the real user states; a legacy-populated callback
   ! composite is out of scope (legacy has no such concept).
   module subroutine graphbuilder_realize_callback_states(this, export_state, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ESMF_State), intent(inout) :: export_state
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentSpec), pointer :: spec
      type(ComponentGraph), pointer :: graph
      type(HierarchyGraph), pointer :: hierarchy_graph
      type(VariableSpecVectorIterator) :: iter
      type(VariableSpec), pointer :: var_spec
      type(NodeId), pointer :: id_ptr
      class(GraphNode), pointer :: generic_node
      type(GraphStateItem), pointer :: payload
      type(ESMF_StateItem_Flag) :: kind_flag
      character(:), allocatable :: template_member_name, template_pattern
      type(StringVector) :: matched_items
      character(:), allocatable :: matched_names(:)
      type(VariableSpec) :: clone
      character(:), allocatable :: handler_name
      integer :: j, n_matched

      _RETURN_UNLESS(this%graph_populates_user_states())

      handler_name = this%get_name(_RC)
      graph => this%get_component_graph()
      hierarchy_graph => graph%get_hierarchy_graph()
      spec => this%get_component_spec()
      associate (e => spec%var_specs%ftn_end())
         iter = spec%var_specs%ftn_begin()
         do while (iter /= e)
            call iter%next()
            var_spec => iter%of()
            if (.not. (var_spec%state_intent == ESMF_STATEINTENT_EXPORT)) cycle
            if (.not. (var_spec%itemType == MAPL_STATEITEM_STATE)) cycle

            if (var_spec%get_template_member(template_member_name, &
                 template_pattern)) then
               ! The un-expanded declared var_spec never gets a node of
               ! its own (advertise_one): visit each expansion's own real
               ! node under its generated short name instead. Every
               ! matched name is copied out of matched_items before the
               ! realize_callback_state recursion below runs, same as
               ! advertise_one's own template branch: a gFTL container
               ! from this frame must not stay live across a recursive
               ! call it did not itself make. var_spec needs no such copy:
               ! it is a pointer to a scalar VariableSpec, with no array
               ! descriptor of the kind that was corrupted in
               ! matched_items. template_member_name/template_pattern
               ! also need no such copy: they are read-only for the rest
               ! of this subroutine (set once above, not reassigned
               ! inside this loop).
               matched_items = matching_internal_item_names(graph, &
                    template_pattern)
               n_matched = matched_items%size()
               if (allocated(matched_names)) deallocate(matched_names)
               allocate(character(MAX_CALLBACK_ARGUMENT_NAME_LEN) :: &
                    matched_names(n_matched))
               do j = 1, n_matched
                  matched_names(j) = matched_items%of(j)
               end do
               do j = 1, n_matched
                  clone = var_spec%expand_template_member( &
                       template_member_name, trim(matched_names(j)), _RC)
                  id_ptr => graph%get_resource_index( &
                       item_key(clone%state_intent, clone%short_name))
                  if (.not. associated(id_ptr)) cycle
                  call realize_callback_state(graph, id_ptr, clone%short_name, &
                       export_state, handler_name, _RC)
               end do
               cycle
            end if

            id_ptr => graph%get_resource_index( &
                 item_key(var_spec%state_intent, var_spec%short_name))
            if (.not. associated(id_ptr)) cycle
            generic_node => graph%get_node(id_ptr)
            if (.not. associated(generic_node)) cycle
            select type (generic_node)
            class is (StateItemNode)
               payload => generic_node%get_payload_ptr()
            class default
               cycle
            end select
            ! A zero-member STATE var_spec is registered via advertise_one's
            ! flat-item branch, not through CompositeStateMaterialization:
            ! it holds a plain empty State (or none) and is no callback
            ! composite; skip it here.
            kind_flag = payload%itemType(_RC)
            if (.not. (kind_flag == ESMF_STATEITEM_STATE)) cycle
            if (node_id_is_passthrough(hierarchy_graph, id_ptr)) cycle
            call realize_callback_state(graph, id_ptr, var_spec%short_name, export_state, handler_name, _RC)
         end do
      end associate

      _RETURN(_SUCCESS)
   end subroutine graphbuilder_realize_callback_states

   ! Fills state_node_id's own real ESMF_State with every declared
   ! member (realize_callback_member), records its interface name when
   ! it carries one and the owning Handler's name always, then inserts a MAPL_NamedAlias of itself under
   ! short_name into target_state (the component's real export State for
   ! a top-level call, or an enclosing composite's own ESMF_State for a
   ! nested one). Add-or-replace by name: idempotent across a second
   ! REALIZE_ACCEPTED pass.
   recursive subroutine realize_callback_state(graph, state_node_id, short_name, target_state, handler_name, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: state_node_id
      character(*), intent(in) :: short_name
      type(ESMF_State), intent(inout) :: target_state
      character(*), intent(in) :: handler_name
      integer, optional, intent(out) :: rc

      integer :: status
      class(GraphNode), pointer :: generic_node
      type(GraphStateItem), pointer :: payload
      type(ESMF_State) :: composite_state, named_state
      type(StateItemMemberMap), pointer :: members
      type(StateItemMemberMapIterator) :: iter
      type(StringVector) :: member_names
      integer :: i
      type(NodeId), pointer :: member_id
      type(CallbackInterfaceId) :: iface_id
      character(:), allocatable :: interface_name
      character(:), allocatable :: msg
      type(CallbackInterface), pointer :: iface

      generic_node => graph%get_node(state_node_id)
      _ASSERT(associated(generic_node), 'GraphBuilder: realize_callback_state - NodeId not found: ' // short_name)
      select type (generic_node)
      class is (StateItemNode)
         payload => generic_node%get_payload_ptr()
         iface_id = generic_node%get_callback_interface_id()
      class default
         _FAIL('GraphBuilder: realize_callback_state - node is not a StateItemNode: ' // short_name)
      end select

      composite_state = payload%get_state(_RC)
      members => payload%state_members_ptr()

      ! Collect names first: realize_callback_member may recurse into
      ! realize_callback_state for a nested composite member, and no map
      ! iterator should be live across that.
      member_names = StringVector()
      iter = members%ftn_begin()
      do while (iter /= members%ftn_end())
         call iter%next()
         call member_names%push_back(iter%first())
      end do

      do i = 1, member_names%size()
         member_id => members%at(member_names%of(i))
         msg = 'GraphBuilder: realize_callback_state - member not found: ' // member_names%of(i)
         _ASSERT(associated(member_id), msg)
         call realize_callback_member(graph, member_id, member_names%of(i), composite_state, handler_name, _RC)
      end do

      if (iface_id%is_valid()) then
         interface_name = get_callback_interface_name(iface_id, _RC)
         call record_callback_interface_name(composite_state, interface_name, _RC)
         iface => get_callback_interface_ptr(iface_id, _RC)
         call attach_default_methods(composite_state, iface, _RC)
      end if
      ! Also for a Handler that declares no interface: an Invoker may
      ! still match it by shape and check it, and the report names the
      ! Handler from the State alone.
      call MAPL_InfoSetCallbackHandler(composite_state, handler_name, _RC)

      named_state = MAPL_NamedAlias(composite_state, name=short_name, _RC)
      call ESMF_StateAddReplace(target_state, [named_state], _RC)

      _RETURN(_SUCCESS)
   end subroutine realize_callback_state

   ! A method already attached is left alone so a second pass keeps the
   ! Handler's own attach.
   subroutine attach_default_methods(state, iface, rc)
      type(ESMF_State), intent(inout) :: state
      type(CallbackInterface), target, intent(inout) :: iface
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: is_present
      type(CallbackMethodSpecMap), pointer :: methods
      type(CallbackMethodSpecMapIterator) :: iter
      character(:), allocatable :: name

      methods => iface%get_methods_ptr()
      iter = methods%ftn_begin()
      do while (iter /= methods%ftn_end())
         call iter%next()
         name = iter%first()
         call ESMF_MethodGet(state, label=name, isPresent=is_present, _RC)
         if (.not. is_present) then
            call StateAddMethod(state, name, MAPL_NOT_IMPLEMENTED_METHOD, _RC)
         end if
      end do

      _RETURN(_SUCCESS)
   end subroutine attach_default_methods

   ! Realizes one composite member and inserts it into composite_state
   ! under member_name. A member always owns its storage: a new
   ! Field/FieldBundle is created here (deferred from ADVERTISE), or, for an
   ! alias member, reused from the already-materialized INTERNAL item it
   ! aliases. The only edge into a member is an Invoker's put chain, in a put
   ! network of its own. A nested composite member (payload kind STATE)
   ! recurses rather than being treated as a leaf.
   recursive subroutine realize_callback_member(graph, member_id, member_name, composite_state, handler_name, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: member_id
      character(*), intent(in) :: member_name
      type(ESMF_State), intent(inout) :: composite_state
      character(*), intent(in) :: handler_name
      integer, optional, intent(out) :: rc

      integer :: status
      class(GraphNode), pointer :: generic_node
      type(HierarchyGraph), pointer :: hierarchy_graph
      type(GraphStateItem), pointer :: payload
      type(StateItemDescriptor), pointer :: descriptor
      type(StateItemCharacteristicKind), allocatable :: incomplete(:)
      logical :: is_alias_member
      type(ESMF_StateItem_Flag) :: kind_flag
      type(ESMF_Field) :: field, field_alias
      type(ESMF_FieldBundle) :: bundle, bundle_alias
      character(:), allocatable :: msg

      generic_node => graph%get_node(member_id)
      msg = 'GraphBuilder: realize_callback_member - NodeId not found for member: ' // member_name
      _ASSERT(associated(generic_node), msg)
      select type (generic_node)
      class is (StateItemNode)
         payload => generic_node%get_payload_ptr()
         descriptor => generic_node%get_descriptor()
         is_alias_member = generic_node%has_short_name()
      class default
         _FAIL('GraphBuilder: realize_callback_member - node is not a StateItemNode: ' // member_name)
      end select

      kind_flag = payload%itemType(_RC)

      if (kind_flag == ESMF_STATEITEM_STATE) then
         call realize_callback_state(graph, member_id, member_name, composite_state, handler_name, _RC)
         _RETURN(_SUCCESS)
      end if

      msg = 'GraphBuilder: realize_callback_member - member "' // member_name // &
           '" aliases an INTERNAL item not yet materialized; INTERNAL items must be ' // &
           'materialized before the composite that aliases them'
      _ASSERT(.not. (kind_flag == ESMF_STATEITEM_NOTFOUND .and. is_alias_member), msg)

      incomplete = descriptor%get_incomplete_kinds()
      msg = 'GraphBuilder: realize_callback_member - member "' // member_name // &
           '" has an incomplete characteristic at REALIZE_ACCEPTED'
      _ASSERT(size(incomplete) == 0, msg)

      hierarchy_graph => graph%get_hierarchy_graph()
      call materialize_field_extension(hierarchy_graph, member_id, &
           name=member_name, with_members=.true., _RC)
      kind_flag = payload%itemType(_RC)
      if (kind_flag == ESMF_STATEITEM_FIELD) field = payload%get_field(_RC)
      if (kind_flag == ESMF_STATEITEM_FIELDBUNDLE) bundle = payload%get_field_bundle(_RC)

      if (kind_flag == ESMF_STATEITEM_FIELDBUNDLE) then
         bundle_alias = MAPL_NamedAlias(bundle, name=member_name, _RC)
         call ESMF_StateAddReplace(composite_state, [bundle_alias], _RC)
      else if (kind_flag == ESMF_STATEITEM_FIELD) then
         field_alias = MAPL_NamedAlias(field, name=member_name, _RC)
         call ESMF_StateAddReplace(composite_state, [field_alias], _RC)
      else
         msg = 'GraphBuilder: realize_callback_member - member "' // member_name // &
              '" is neither Field, FieldBundle nor State after materialization'
         _FAIL(msg)
      end if

      _RETURN(_SUCCESS)
   end subroutine realize_callback_member

   ! Walks the IMPORT var_specs owned by this component for one declaring
   ! an expected callback interface (resolve_one_pair uses the same gate;
   ! such an import keeps the default FIELD declared_item_type - "members:"
   ! is Handler-EXPORT-only, so there is no itemType to filter on here) and
   ! fills the matched collection (resolve_callback_destination populates a
   ! "CALLBACK_COLLECTION:<import NodeId>" reuse entry) into import_state.
   ! An import with no reuse entry (no connection ever resolved it - an
   ! unmet import, reported elsewhere) is left alone.
   module subroutine graphbuilder_fill_callback_collections(this, import_state, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ESMF_State), intent(inout) :: import_state
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentSpec), pointer :: spec
      type(ComponentGraph), pointer :: graph
      type(VariableSpecVectorIterator) :: iter
      type(VariableSpec), pointer :: var_spec
      type(NodeId), pointer :: id_ptr
      character(:), allocatable :: collection_key
      type(NodeId), pointer :: collection_id

      _RETURN_UNLESS(this%graph_populates_user_states())

      graph => this%get_component_graph()
      spec => this%get_component_spec()
      associate (e => spec%var_specs%ftn_end())
         iter = spec%var_specs%ftn_begin()
         do while (iter /= e)
            call iter%next()
            var_spec => iter%of()
            if (.not. (var_spec%state_intent == ESMF_STATEINTENT_IMPORT)) cycle
            if (.not. var_spec%callback_interface_id%is_valid()) cycle
            id_ptr => graph%get_resource_index( &
                 item_key(var_spec%state_intent, var_spec%short_name))
            if (.not. associated(id_ptr)) cycle
            collection_key = 'CALLBACK_COLLECTION:' // id_ptr%to_string()
            collection_id => graph%get_reuse_entry(collection_key, _RC)
            if (.not. associated(collection_id)) cycle
            call fill_callback_collection(graph, collection_id, var_spec%short_name, import_state, _RC)
         end do
      end associate

      _RETURN(_SUCCESS)
   end subroutine graphbuilder_fill_callback_collections

   ! Adds member_state to collection_state under the last segment of path,
   ! inside one substate per leading segment ("DU/cb" becomes substate DU
   ! holding cb), creating each substate once. A path with no '/' goes
   ! straight into collection_state. Add-or-replace, so a second pass does
   ! not duplicate anything.
   module subroutine add_member_at_path(collection_state, path, member_state, rc)
      type(ESMF_State), intent(inout) :: collection_state
      character(*), intent(in) :: path
      type(ESMF_State), intent(in) :: member_state
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: start, slash
      type(ESMF_State) :: parent, child, named_member
      type(ESMF_StateItem_Flag) :: item_kind
      character(:), allocatable :: segment, msg

      msg = "GraphBuilder: add_member_at_path - callback member path '" // path // &
           "' has an empty segment (leading, trailing or doubled '/')"
      _ASSERT(len(path) > 0, msg)
      _ASSERT(path(1:1) /= '/' .and. path(len(path):len(path)) /= '/' .and. index(path, '//') == 0, msg)

      parent = collection_state
      start = 1
      do
         slash = index(path(start:), '/')
         if (slash == 0) exit
         segment = path(start:start + slash - 2)
         call ESMF_StateGet(parent, segment, itemType=item_kind, _RC)
         msg = "GraphBuilder: add_member_at_path - callback member path '" // path // "': '" // segment // &
              "' is already a collection item that is not a substate"
         _ASSERT(item_kind == ESMF_STATEITEM_NOTFOUND .or. item_kind == ESMF_STATEITEM_STATE, msg)
         if (item_kind == ESMF_STATEITEM_NOTFOUND) then
            child = ESMF_StateCreate(name=segment, _RC)
            call ESMF_StateAdd(parent, [child], _RC)
         end if
         call ESMF_StateGet(parent, segment, child, _RC)
         parent = child
         start = start + slash
      end do

      named_member = MAPL_NamedAlias(member_state, name=path(start:), _RC)
      call ESMF_StateAddReplace(parent, [named_member], _RC)

      _RETURN(_SUCCESS)
   end subroutine add_member_at_path

   ! A member's State sits at its full path, so no member name may be a
   ! leading path of another ('DU' next to 'DU/cb'): the server State and
   ! the substate would be one item.
   module subroutine check_callback_member_paths(member_names, rc)
      type(StringVector), intent(in) :: member_names
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i, j
      character(:), allocatable :: msg

      do i = 1, member_names%size()
         do j = 1, member_names%size()
            if (i == j) cycle
            msg = "GraphBuilder: check_callback_member_paths - callback member '" // member_names%of(i) // &
                 "' is also the leading path of member '" // member_names%of(j) // &
                 "' (a Handler State name collides with a component path)"
            _ASSERT(index(member_names%of(j), member_names%of(i) // '/') /= 1, msg)
         end do
      end do

      _RETURN(_SUCCESS)
   end subroutine check_callback_member_paths

   ! ESMF_StateAddReplace keeps an existing record's item kind, so swapping
   ! a callback import's own created FIELD for the collection STATE needs
   ! a remove then an add. Members are nested by component path (see
   ! add_member_at_path).
   subroutine fill_callback_collection(graph, collection_id, short_name, target_state, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: collection_id
      character(*), intent(in) :: short_name
      type(ESMF_State), intent(inout) :: target_state
      integer, optional, intent(out) :: rc

      integer :: status
      class(GraphNode), pointer :: generic_node
      type(GraphStateItem), pointer :: payload
      type(ESMF_State) :: collection_state, member_state, named_collection
      type(StateItemMemberMap), pointer :: members
      type(StateItemMemberMapIterator) :: iter
      type(StringVector) :: member_names
      integer :: i
      type(NodeId), pointer :: member_id
      class(GraphNode), pointer :: member_node
      type(GraphStateItem), pointer :: member_payload
      character(:), allocatable :: msg

      generic_node => graph%get_node(collection_id)
      msg = 'GraphBuilder: fill_callback_collection - collection NodeId not found: ' // short_name
      _ASSERT(associated(generic_node), msg)
      select type (generic_node)
      class is (StateItemNode)
         payload => generic_node%get_payload_ptr()
      class default
         _FAIL('GraphBuilder: fill_callback_collection - collection node is not a StateItemNode: ' // short_name)
      end select

      collection_state = payload%get_state(_RC)
      members => payload%state_members_ptr()

      ! Collect names first: the loop below only reads, but matches the
      ! established idiom already used by realize_callback_state for
      ! walking this map, rather than holding a live iterator across
      ! intervening error-handling calls.
      member_names = StringVector()
      iter = members%ftn_begin()
      do while (iter /= members%ftn_end())
         call iter%next()
         call member_names%push_back(iter%first())
      end do

      call check_callback_member_paths(member_names, _RC)

      do i = 1, member_names%size()
         member_id => members%at(member_names%of(i))
         msg = 'GraphBuilder: fill_callback_collection - matched member not found: ' // member_names%of(i)
         _ASSERT(associated(member_id), msg)
         member_node => graph%get_node(member_id)
         msg = 'GraphBuilder: fill_callback_collection - matched member NodeId not found: ' // member_names%of(i)
         _ASSERT(associated(member_node), msg)
         select type (member_node)
         class is (StateItemNode)
            member_payload => member_node%get_payload_ptr()
         class default
            _FAIL('GraphBuilder: fill_callback_collection - matched member is not a StateItemNode: ' // member_names%of(i))
         end select
         member_state = member_payload%get_state(_RC)
         call add_member_at_path(collection_state, member_names%of(i), member_state, _RC)
         call realize_callback_copies(graph, collection_id, &
              member_names%of(i), _RC)
      end do

      named_collection = MAPL_NamedAlias(collection_state, name=short_name, _RC)
      call ESMF_StateRemove(target_state, [short_name], relaxedFlag=.true., _RC)
      call ESMF_StateAdd(target_state, [named_collection], _RC)

      _RETURN(_SUCCESS)
   end subroutine fill_callback_collection

   ! Gives each Invoker copy of one matched member its Field, from the copy's
   ! own description, so the Invoker's State can hold it. A member used in
   ! place has no copies. The copy's description was taken from the owner's
   ! member at connect, so it must be complete by now.
   subroutine realize_callback_copies(graph, collection_id, member_name, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: collection_id
      character(*), intent(in) :: member_name
      integer, optional, intent(out) :: rc

      integer :: status
      type(NodeId), pointer :: view_id, copy_id
      class(GraphNode), pointer :: node
      type(HierarchyGraph), pointer :: hierarchy_graph
      type(GraphStateItem), pointer :: payload
      type(StateItemMemberMap), pointer :: copies
      type(StateItemMemberMapIterator) :: iter
      type(StringVector) :: names
      type(StateItemCharacteristicKind), allocatable :: incomplete(:)
      character(:), allocatable :: msg, view_key, prefix
      integer :: i

      hierarchy_graph => graph%get_hierarchy_graph()
      view_key = callback_view_key(collection_id, member_name)
      view_id => graph%get_reuse_entry(view_key, _RC)
      if (.not. associated(view_id)) then
         _RETURN(_SUCCESS)
      end if
      node => graph%get_node(view_id)
      msg = "GraphBuilder: realize_callback_copies - the Invoker's " // &
           'State is not a StateItemNode of the graph'
      _ASSERT(associated(node), msg)
      select type (node)
      class is (StateItemNode)
         payload => node%get_payload_ptr()
      class default
         _FAIL(msg)
      end select
      copies => payload%state_members_ptr()

      ! Names first: no map iterator stays live across materialization.
      iter = copies%ftn_begin()
      do while (iter /= copies%ftn_end())
         call iter%next()
         call names%push_back(iter%first())
      end do

      do i = 1, names%size()
         copy_id => copies%at(names%of(i))
         node => graph%get_node(copy_id)
         prefix = "GraphBuilder: realize_callback_copies - the " // &
              "Invoker's copy of '" // names%of(i) // "' of Handler '" // &
              member_name // "'"
         msg = prefix // ' is not a StateItemNode of the graph'
         _ASSERT(associated(node), msg)
         select type (node)
         class is (StateItemNode)
            block
               type(StateItemDescriptor), pointer :: descriptor
               descriptor => node%get_descriptor()
               incomplete = descriptor%get_incomplete_kinds()
            end block
         class default
            _FAIL(msg)
         end select
         msg = prefix // ' has an incomplete characteristic at ' // &
              'REALIZE_ACCEPTED'
         _ASSERT(size(incomplete) == 0, msg)
         call materialize_field_extension(hierarchy_graph, copy_id, &
              name=names%of(i), _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine realize_callback_copies

end submodule GraphBuilder_CallbackRealization_smod
