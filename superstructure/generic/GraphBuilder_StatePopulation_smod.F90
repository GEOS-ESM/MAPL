#include "MAPL.h"

! Graph-native state population: inserts resolved fields into the real
! ESMF import/export States.

submodule (mapl_GraphBuilder_mod) GraphBuilder_StatePopulation_smod
   use esmf, only: ESMF_StateAddReplace, ESMF_STATEITEM_FIELD, &
        ESMF_STATEITEM_FIELDBUNDLE, ESMF_STATEITEM_STATE, &
        ESMF_STATEITEM_NOTFOUND, operator(==), &
        ESMF_STATEINTENT_INTERNAL
   use mapl_FieldNamedAlias_mod, only: MAPL_NamedAlias
   use mapl_StateItemCharacteristic_mod, only: SYNC_PHASE_DESCRIPTIVE
   use mapl_GraphMode_mod, only: GRAPH_MODE_GRAPH
   use mapl_ExtensionMaterialization_mod, only: complete_created_field, &
        describe_created_field, field_extension_is_created, &
        write_advertised_keys, &
        is_passthrough_node, node_is_active
   use mapl_StateItemNodeWalk_mod, only: for_each_state_item_node
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_GriddedComponentDriver_mod, only: GriddedComponentDriver
   use mapl_NodeIdSet_mod, only: NodeIdSet, NodeIdSetIterator
   use mapl_VariableSpecVector_mod, only: VariableSpecVector, &
        VariableSpecVectorIterator, operator(/=)
   use mapl_PortIdNodeIdMap_mod, only: PortIdNodeIdMap, PortIdNodeIdMapIterator, operator(/=)
   use mapl_ESMF_Utilities_mod, only: get_substate
   use mapl_ErrorHandling_mod
   implicit none(type, external)

   ! A declared item paired with its node in the graph; id_ptr is
   ! unassociated if the graph has no node for it.
   type :: SpecEntry
      type(VariableSpec), pointer :: var_spec => null()
      type(NodeId), pointer :: id_ptr => null()
   end type SpecEntry

contains

   ! Populates the real ESMF States from the graph. A real producer only
   ! in GRAPH_MODE_GRAPH; a no-op in REGISTRY and BOTH mode, so `both`
   ! can never reach the ESMF_StateAdd below.
   !
   ! Two walks. (1) Items `this` advertises and connects to itself. (2)
   ! Each declared descendant's var_specs, looked up in THAT COMPONENT's
   ! graph (populate_descendants).
   ! For a connection between two children, the resolved item is each
   ! child's own StateItemNode, never a node in the parent's graph, so
   ! walking `this`'s var_specs alone would find nothing. The dependency
   ! edge lives in the hierarchy's forward network; node lookup works from
   ! any ComponentGraph in the hierarchy because node storage is shared.
   !
   ! An export's field is on its own node. An import's field is found by
   ! walking predecessor edges to the first node with a real Field
   ! (find_materialized_predecessor), which handles a direct match and
   ! an extension chain alike. With the switch on, a VECTOR or BRACKET
   ! export goes in as its bundle. Other items are skipped. An unresolved
   ! import gets its own created Field when graph_populates_user_states()
   ! is on, and nothing otherwise.
   !
   ! With graph_populates_user_states() on, the export-port table is walked
   ! too (populate_export_ports): a re-export has no declared item of that
   ! name. A propagated child export goes only to the outer state.
   !
   ! own_only (advertise time, switch on): only the user states of `this`
   ! itself, and only each item's own created Field, unconnected and
   ! undescribed except for the non-structural keys (units, names). No
   ! child walk, no completion, no allocation. The later full population
   ! replaces the same entries.
   !
   ! With graph_populates_user_states() off, only Fields already completed
   ! are inserted, and INTERNAL and EXPORT items are skipped: legacy filled
   ! those user states and must keep them. With it on, a created INTERNAL or
   ! export goes in as it is (GRIDSET); graphbuilder_allocate_activated
   ! allocates it later if it is ACTIVE.
   module subroutine graphbuilder_populate_state(this, multi_state, rc, &
        own_only)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(MultiState), intent(inout) :: multi_state
      integer, optional, intent(out) :: rc
      logical, optional, intent(in) :: own_only

      integer :: status
      logical :: only_own
      type(ComponentSpec), pointer :: this_spec, child_spec
      type(ComponentGraph), pointer :: graph
      type(ComponentGraph), pointer :: child_graph
      type(DependencyNetwork), pointer :: net
      type(SpecEntry), allocatable :: entries(:)
      character(:), allocatable :: child_name
      integer :: n, i
      type(OuterMetaComponent), pointer :: child_meta
      type(GriddedComponentDriver), pointer :: child_driver
      type(MultiState) :: child_states

      _RETURN_IF(this%graph_mode() /= GRAPH_MODE_GRAPH)
      only_own = .false.
      if (present(own_only)) only_own = own_only
      _RETURN_IF(only_own .and. .not. this%graph_populates_user_states())

      graph => this%get_component_graph()
      net => graph%get_network(graph%get_forward_network_id())

      ! Same-component case: item connected entirely to itself.
      this_spec => this%get_component_spec()
      call collect_spec_entries(graph, this_spec%var_specs, &
           want_import=.true., want_export=.true., want_internal=.true., &
           entries=entries)
      do i = 1, size(entries)
         call populate_one(graph, net, multi_state, entries(i)%id_ptr, &
              entries(i)%var_spec%state_intent, &
              entries(i)%var_spec%short_name, only_own, .true., &
              this%graph_populates_user_states(), _RC)
      end do

      ! Export ports: a re-exported or propagated item is an export under the
      ! port's name that no declared item names.
      if (this%graph_populates_user_states()) then
         call populate_export_ports(graph, multi_state, only_own, .false., _RC)
      end if

      _RETURN_IF(only_own)

      ! Cross-component case: populate INTO THE CHILD's own real
      ! MultiState, never `this`'s `multi_state`; the connected item
      ! belongs to the child. Only the parent reaches down.
      call populate_descendants(this, graph, net, .true., _RC)

      _RETURN(_SUCCESS)
   end subroutine graphbuilder_populate_state

   ! Fills the import/export States the parent sees, as legacy
   ! add_to_states(mode='outer') does, with the same Fields the user states
   ! hold. A no-op unless graph_populates_user_states() is on. Declared
   ! IMPORT and EXPORT items, then every export port including a propagated
   ! child export (a slash in the port name), which only this state gets.
   ! INTERNAL items are not outer items. No descendants: each component
   ! fills its own outer states at its own realize_accepted.
   module subroutine graphbuilder_populate_outer_state(this, multi_state, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(MultiState), intent(inout) :: multi_state
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentSpec), pointer :: this_spec
      type(ComponentGraph), pointer :: graph
      type(DependencyNetwork), pointer :: net
      type(SpecEntry), allocatable :: entries(:)
      integer :: i

      _RETURN_UNLESS(this%graph_populates_user_states())

      graph => this%get_component_graph()
      net => graph%get_network(graph%get_forward_network_id())

      this_spec => this%get_component_spec()
      call collect_spec_entries(graph, this_spec%var_specs, &
           want_import=.true., want_export=.true., want_internal=.false., &
           entries=entries)
      do i = 1, size(entries)
         call populate_one(graph, net, multi_state, entries(i)%id_ptr, &
              entries(i)%var_spec%state_intent, &
              entries(i)%var_spec%short_name, .false., .true., &
              this%graph_populates_user_states(), _RC)
      end do

      call populate_export_ports(graph, multi_state, .false., .true., _RC)

      _RETURN(_SUCCESS)
   end subroutine graphbuilder_populate_outer_state

   ! Populates the user states of every descendant of `owner`, using the
   ! hierarchy's forward network. A grandchild is reached from every
   ! ancestor. Below the direct children, an import with no producer yet is
   ! left to the ancestor whose connection will provide one: no own-created
   ! fallback, which would replace the right Field.
   recursive subroutine populate_descendants(owner, graph, net, direct, rc)
      class(OuterMetaComponent), target, intent(inout) :: owner
      type(ComponentGraph), target, intent(in) :: graph
      type(DependencyNetwork), intent(in) :: net
      logical, intent(in) :: direct
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentSpec), pointer :: child_spec
      type(ComponentGraph), pointer :: child_graph
      type(SpecEntry), allocatable :: entries(:)
      character(:), allocatable :: child_name
      integer :: n, i, k
      type(OuterMetaComponent), pointer :: child_meta
      type(GriddedComponentDriver), pointer :: child_driver
      type(MultiState) :: child_states

      n = owner%get_num_children()
      do i = 1, n
         child_name = owner%get_child_name(i, _RC)
         child_spec => owner%get_child_component_spec(child_name, _RC)
         child_graph => owner%get_child_component_graph(child_name, _RC)
         child_meta => owner%get_child_outer_meta(child_name, _RC)
         child_driver => child_meta%get_user_gc_driver()
         child_states = child_driver%get_states()
         call collect_spec_entries(child_graph, child_spec%var_specs, &
              want_import=.true., want_export=.true., want_internal=.false., &
              entries=entries)
         do k = 1, size(entries)
            call populate_one(graph, net, child_states, entries(k)%id_ptr, &
                 entries(k)%var_spec%state_intent, &
                 entries(k)%var_spec%short_name, .false., direct, &
                 owner%graph_populates_user_states(), _RC)
         end do
         if (owner%graph_populates_user_states()) then
            call populate_descendants(child_meta, graph, net, .false., _RC)
         end if
      end do

      _RETURN(_SUCCESS)
   end subroutine populate_descendants

   ! Shared by both walks in graphbuilder_populate_state: resolves
   ! id_ptr's real field (export: direct; import: predecessor walk) and,
   ! if found, inserts a NAMED ALIAS of it (not the raw field) into the
   ! State for state_intent, under short_name.
   !
   ! The alias is required because ESMF_StateAddReplace matches by name:
   ! a chain's final field has no explicit name, so inserting it raw
   ! would duplicate rather than replace on the second
   ! GENERIC_INIT_ACCEPT_TRANSFER pass. Mirrors legacy
   ! FieldClassAspect%add_to_state.
   module subroutine populate_one(graph, net, multi_state, id_ptr, &
        state_intent, short_name, own_only, may_fallback, graph_owns_states, &
        rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(DependencyNetwork), intent(in) :: net
      type(MultiState), intent(inout) :: multi_state
      type(NodeId), pointer, intent(in) :: id_ptr
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: short_name
      logical, intent(in) :: own_only
      logical, intent(in) :: may_fallback
      logical, intent(in) :: graph_owns_states
      integer, optional, intent(out) :: rc

      integer :: status
      type(NodeId) :: item_id, field_node_id
      logical :: found
      type(ESMF_Field) :: field
      type(ESMF_FieldBundle) :: bundle
      type(ESMF_State) :: state
      type(ESMF_StateItem_Flag) :: item_kind
      type(ESMF_State) :: substate
      logical :: owns, created_only
      character(:), allocatable :: inner_name
      class(GraphNode), pointer :: import_node
      type(CallbackInterfaceId) :: import_callback_interface_id

      if (.not. associated(id_ptr)) then
         _RETURN(_SUCCESS)
      end if
      item_id = id_ptr

      ! A callback IMPORT's collection is filled exclusively by
      ! fill_callback_collections. Its own node never has a materialized
      ! FIELD/FIELDBUNDLE predecessor (the matched Handler's node is a
      ! STATE, which find_materialized_predecessor below does not
      ! recognize), so leaving this walk free to run would fall back to
      ! this import's own created Field and overwrite the real collection
      ! STATE on a later pass.
      if (state_intent == ESMF_STATEINTENT_IMPORT) then
         import_node => graph%get_node(item_id)
         if (associated(import_node)) then
            select type (import_node)
            class is (StateItemNode)
               ! NAG rejects `f()%method()` on a function result; use a
               ! local temporary.
               import_callback_interface_id = import_node%get_callback_interface_id()
               if (import_callback_interface_id%is_valid()) then
                  _RETURN(_SUCCESS)
               end if
            end select
         end if
      end if

      owns = graph_owns_states
      ! The node's own bundle, never a predecessor's: no edge feeds it.
      if (service_port_in_both_states(graph, item_id)) then
         _RETURN_UNLESS(owns)
         call get_item_if_materialized(graph, item_id, field, bundle, &
              state, item_kind, found, _RC)
         _RETURN_UNLESS(found)
         call get_target_substate(multi_state, ESMF_STATEINTENT_IMPORT, &
              short_name, substate, inner_name, _RC)
         call insert_alias(graph, item_id, substate, inner_name, item_kind, &
              field, bundle, state, _RC)
         call get_target_substate(multi_state, ESMF_STATEINTENT_EXPORT, &
              short_name, substate, inner_name, _RC)
         call insert_alias(graph, item_id, substate, inner_name, item_kind, &
              field, bundle, state, _RC)
         _RETURN(_SUCCESS)
      end if
      if (state_intent == ESMF_STATEINTENT_INTERNAL .and. .not. owns) then
         _RETURN(_SUCCESS)
      end if
      ! Legacy created the export Field its gridcomp holds; replacing it
      ! leaves the gridcomp writing to a Field no one reads.
      if (state_intent == ESMF_STATEINTENT_EXPORT .and. .not. owns) then
         _RETURN(_SUCCESS)
      end if
      if (own_only) then
         call write_keys_on_created_field(graph, item_id, _RC)
      else if (owns .and. .not. (state_intent == ESMF_STATEINTENT_IMPORT)) then
         ! Described only: graphbuilder_allocate_activated allocates it.
         call prepare_created_field(graph, item_id, .false., _RC)
      end if

      if (own_only .or. state_intent == ESMF_STATEINTENT_EXPORT .or. &
           state_intent == ESMF_STATEINTENT_INTERNAL) then
         call get_item_if_materialized(graph, item_id, field, bundle, &
              state, item_kind, found, _RC)
      else
         field_node_id = find_materialized_predecessor(graph, net, item_id, found)
         ! Keep the if-then-end-if block: a one-line `if` guarding a call
         ! that ends in the error macro leaves the macro's status check
         ! unguarded and reads an uninitialized status.
         if (found) then
            call get_item_if_materialized(graph, field_node_id, field, &
                 bundle, state, item_kind, found, _RC)
         else if (owns .and. may_fallback) then
            ! No producer: the import's own created Field, as legacy leaves
            ! an unconnected import.
            call prepare_created_field(graph, item_id, .false., _RC)
            call get_item_if_materialized(graph, item_id, field, bundle, &
                 state, item_kind, found, _RC)
         end if
      end if
      if (.not. found) then
         _RETURN(_SUCCESS)
      end if
      ! Legacy fills the state with its own bundles (it adds them under the
      ! same name and rejects a different one), so the graph adds only Fields
      ! unless it owns the states.
      if ((item_kind == ESMF_STATEITEM_FIELDBUNDLE .or. &
           item_kind == ESMF_STATEITEM_STATE) .and. .not. owns) then
         _RETURN(_SUCCESS)
      end if
      if (.not. owns) then
         if (state_intent == ESMF_STATEINTENT_IMPORT) then
            created_only = field_extension_is_created(graph, field_node_id)
         else
            created_only = field_extension_is_created(graph, item_id)
         end if
         if (created_only) then
            _RETURN(_SUCCESS)
         end if
      end if

      call get_target_substate(multi_state, state_intent, short_name, &
           substate, inner_name, _RC)

      ! Per-alias keys (restart_mode, long_name) come from item_id's own
      ! descriptor, not field_node_id's: each declared item keeps its own
      ! values regardless of which field backs it. Field-wide keys belong to
      ! the exporting item and are not touched here. For a bundle alias
      ! sync_alias_info runs and does nothing.
      call insert_alias(graph, item_id, substate, inner_name, item_kind, &
           field, bundle, state, _RC)

      _RETURN(_SUCCESS)
   end subroutine populate_one

   ! Adds the Field of every export port's bound node to the user export
   ! State under the port's name. A port whose name resolves to its own
   ! node is the declared-item walk's entry and is skipped; a same-named
   ! port on another node (a re-export) is not. A propagated child export
   ! (slash in the name) is for the outer state only, as in legacy, so
   ! include_propagated is false for a user pass.
   subroutine populate_export_ports(graph, multi_state, own_only, &
        include_propagated, rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(MultiState), intent(inout) :: multi_state
      logical, intent(in) :: own_only
      logical, intent(in) :: include_propagated
      integer, optional, intent(out) :: rc

      integer :: status
      type(PortIdNodeIdMap), target :: export_ports
      type(PortIdNodeIdMapIterator) :: iter
      type(NodeId) :: node_id
      type(NodeId), pointer :: declared_id
      character(:), allocatable :: port_name

      export_ports = graph%get_export_ports()
      associate (e => export_ports%ftn_end())
         iter = export_ports%ftn_begin()
         do while (iter /= e)
            call iter%next()
            node_id = iter%second()
            port_name = graph%get_export_port_name(iter%first())
            if (len(port_name) == 0) cycle
            declared_id => graph%get_resource_index(item_key(ESMF_STATEINTENT_EXPORT, port_name))
            if (associated(declared_id)) then
               if (declared_id == node_id) cycle
            end if
            if (.not. include_propagated .and. index(port_name, '/') > 0) cycle
            call populate_export_port(graph, multi_state, node_id, &
                 port_name, own_only, _RC)
         end do
      end associate

      _RETURN(_SUCCESS)
   end subroutine populate_export_ports

   ! The substate path mirrors FieldClassAspect%add_to_state: the part of
   ! the name before the last slash is a substate, created if missing.
   subroutine populate_export_port(graph, multi_state, node_id, port_name, &
        own_only, rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(MultiState), intent(inout) :: multi_state
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: port_name
      logical, intent(in) :: own_only
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: found
      type(ESMF_Field) :: field
      type(ESMF_FieldBundle) :: bundle
      type(ESMF_State) :: state
      type(ESMF_StateItem_Flag) :: item_kind
      type(ESMF_State) :: substate
      character(:), allocatable :: inner_name

      call get_item_if_materialized(graph, node_id, field, bundle, &
           state, item_kind, found, _RC)
      if (.not. found) then
         _RETURN(_SUCCESS)
      end if
      if (own_only) then
         call write_keys_on_created_field(graph, node_id, _RC)
      else
         call prepare_created_field(graph, node_id, .false., _RC)
      end if

      call get_target_substate(multi_state, ESMF_STATEINTENT_EXPORT, &
           port_name, substate, inner_name, _RC)

      call insert_alias(graph, node_id, substate, inner_name, item_kind, &
           field, bundle, state, _RC)

      _RETURN(_SUCCESS)
   end subroutine populate_export_port

   ! Adds-or-replaces a named alias of the item's Field or FieldBundle in
   ! substate, then syncs the per-alias keys from node_id's descriptor.
   ! Keyed by the alias's stable name, so it is idempotent across the two
   ! ACCEPT_TRANSFER passes.
   subroutine insert_alias(graph, node_id, substate, inner_name, item_kind, &
        field, bundle, state, rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      type(ESMF_State), intent(inout) :: substate
      character(*), intent(in) :: inner_name
      type(ESMF_StateItem_Flag), intent(in) :: item_kind
      type(ESMF_Field), intent(in) :: field
      type(ESMF_FieldBundle), intent(in) :: bundle
      type(ESMF_State), intent(in) :: state
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_Field) :: alias
      type(ESMF_FieldBundle) :: bundle_alias
      type(ESMF_State) :: state_alias
      type(GraphStateItem) :: alias_handle

      ! A plain State has no per-alias keys to sync.
      if (item_kind == ESMF_STATEITEM_STATE) then
         state_alias = MAPL_NamedAlias(state, name=inner_name, _RC)
         call ESMF_StateAddReplace(substate, [state_alias], _RC)
         _RETURN(_SUCCESS)
      end if
      if (item_kind == ESMF_STATEITEM_FIELDBUNDLE) then
         bundle_alias = MAPL_NamedAlias(bundle, name=inner_name, _RC)
         call ESMF_StateAddReplace(substate, [bundle_alias], _RC)
         call alias_handle%set(bundle_alias, _RC)
      else
         alias = MAPL_NamedAlias(field, name=inner_name, _RC)
         call ESMF_StateAddReplace(substate, [alias], _RC)
         call alias_handle%set(alias, _RC)
      end if
      call sync_alias_info(graph, node_id, inner_name, alias_handle, _RC)

      _RETURN(_SUCCESS)
   end subroutine insert_alias

   ! The declared items of var_specs whose intent is selected, each with its
   ! node in `graph` (unassociated id_ptr if none), in declaration order.
   subroutine collect_spec_entries(graph, var_specs, want_import, &
        want_export, want_internal, entries)
      type(ComponentGraph), target, intent(in) :: graph
      type(VariableSpecVector), target, intent(in) :: var_specs
      logical, intent(in) :: want_import, want_export, want_internal
      type(SpecEntry), allocatable, intent(out) :: entries(:)

      type(VariableSpecVectorIterator) :: iter
      type(VariableSpec), pointer :: var_spec
      type(SpecEntry), allocatable :: buffer(:)
      integer :: n

      allocate(buffer(var_specs%size()))
      n = 0
      associate (e => var_specs%ftn_end())
         iter = var_specs%ftn_begin()
         do while (iter /= e)
            call iter%next()
            var_spec => iter%of()
            if (.not. ((want_import .and. &
                 var_spec%state_intent == ESMF_STATEINTENT_IMPORT) .or. &
                 (want_export .and. &
                 var_spec%state_intent == ESMF_STATEINTENT_EXPORT) .or. &
                 (want_internal .and. &
                 var_spec%state_intent == ESMF_STATEINTENT_INTERNAL))) cycle
            n = n + 1
            buffer(n)%var_spec => var_spec
            buffer(n)%id_ptr => graph%get_resource_index( &
                 item_key(var_spec%state_intent, var_spec%short_name))
         end do
      end associate

      allocate(entries(n))
      entries(:) = buffer(1:n)
   end subroutine collect_spec_entries

   ! The State a name is inserted into: the part of the name before the last
   ! slash is a substate (created if missing), the rest the inner name.
   subroutine get_target_substate(multi_state, state_intent, full_name, &
        substate, inner_name, rc)
      type(MultiState), intent(inout) :: multi_state
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: full_name
      type(ESMF_State), intent(out) :: substate
      character(:), allocatable, intent(out) :: inner_name
      integer, optional, intent(out) :: rc

      integer :: status, idx
      type(ESMF_State) :: state

      call multi_state%get_state(state, state_intent, _RC)
      idx = index(full_name, '/', back=.true.)
      if (idx > 0) then
         call get_substate(state, full_name(:idx-1), substate=substate, _RC)
         inner_name = full_name(idx+1:)
      else
         substate = state
         inner_name = full_name
      end if

      _RETURN(_SUCCESS)
   end subroutine get_target_substate

   ! Completes and allocates every ACTIVE Field or bundle this component
   ! declares, whatever activated it: the default (INTERNAL, activate_all_*)
   ! or a connection. An IMPORT is allocated only under activate_all_imports
   ! and when unconnected: a connected one aliases its producer and a
   ! callback one has its own realization. Then every ACTIVE chain link
   ! and expression result this component's graph made for a connection.
   ! Incomplete descriptors stay unallocated.
   module subroutine graphbuilder_allocate_activated(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentSpec), pointer :: spec
      type(ComponentGraph), pointer :: graph
      type(DependencyNetwork), pointer :: net
      type(SpecEntry), allocatable :: entries(:)
      type(NodeId) :: item_id
      class(GraphNode), pointer :: node
      type(CallbackInterfaceId) :: cb_id
      integer :: i

      _RETURN_UNLESS(this%graph_populates_user_states())

      graph => this%get_component_graph()
      net => graph%get_network(graph%get_forward_network_id())
      spec => this%get_component_spec()
      call collect_spec_entries(graph, spec%var_specs, want_import=.true., &
           want_export=.true., want_internal=.true., entries=entries)
      do i = 1, size(entries)
         if (.not. associated(entries(i)%id_ptr)) cycle
         item_id = entries(i)%id_ptr
         node => graph%get_node(item_id)
         if (.not. associated(node)) cycle
         select type (node)
         class is (StateItemNode)
            if (.not. node_is_active(node)) cycle
            if (node%get_state_intent() == ESMF_STATEINTENT_IMPORT) then
               ! A connection-activated import may still be waiting on its
               ! producer, so has no edge yet.
               if (.not. spec%misc%activate_all_imports) cycle
               cb_id = node%get_callback_interface_id()
               if (cb_id%is_valid()) cycle
               if (net%has_predecessors(item_id)) cycle
            end if
         class default
            cycle
         end select
         call prepare_created_field(graph, item_id, .true., _RC)
      end do

      call for_each_state_item_node(graph, allocate_unnamed, _RC)

      _RETURN(_SUCCESS)
   contains

      ! A node this graph made for a connection (a chain link or an
      ! expression result) has no name, so no declared item covers it. A
      ! bundle stays memberless: its Transform creates the members.
      subroutine allocate_unnamed(node, rc)
         class(StateItemNode), target, intent(inout) :: node
         integer, optional, intent(out) :: rc

         integer :: status

         _RETURN_IF(node%has_short_name())
         _RETURN_UNLESS(will_be_allocated(node))
         call materialize_field_extension(graph, node%get_node_id(), _RC)

         _RETURN(_SUCCESS)
      end subroutine allocate_unnamed

   end subroutine graphbuilder_allocate_activated

   ! True for an ACTIVE item that allocate_activated completes: not an
   ! import (one aliases its producer) and with a complete descriptor.
   logical function will_be_allocated(node)
      class(StateItemNode), target, intent(in) :: node

      type(StateItemDescriptor), pointer :: descriptor
      type(StateItemCharacteristicKind), allocatable :: incomplete(:)

      will_be_allocated = .false.
      if (node%get_state_intent() == ESMF_STATEINTENT_IMPORT) return
      if (.not. node_is_active(node)) return
      descriptor => node%get_descriptor()
      incomplete = descriptor%get_incomplete_kinds()
      will_be_allocated = (size(incomplete) == 0)
   end function will_be_allocated

   ! A created Field whose descriptor is complete gets its description
   ! (geom first), so a user sees a GRIDSET Field. With allocate_it it is
   ! also completed and allocated. An incomplete descriptor leaves the Field
   ! as created.
   subroutine prepare_created_field(graph, node_id, allocate_it, rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      logical, intent(in) :: allocate_it
      integer, optional, intent(out) :: rc

      integer :: status
      class(GraphNode), pointer :: node
      type(StateItemDescriptor), pointer :: descriptor
      type(StateItemCharacteristicKind), allocatable :: incomplete(:)

      node => graph%get_node(node_id)
      _RETURN_UNLESS(associated(node))
      select type (node)
      class is (StateItemNode)
         descriptor => node%get_descriptor()
         incomplete = descriptor%get_incomplete_kinds()
         if (size(incomplete) == 0) then
            if (allocate_it) then
               call complete_created_field(node, _RC)
            else
               call describe_created_field(node, _RC)
            end if
         end if
      end select

      _RETURN(_SUCCESS)
   end subroutine prepare_created_field

   ! Writes the non-structural keys of node_id onto its Field when that is
   ! only created (see write_advertised_keys).
   subroutine write_keys_on_created_field(graph, node_id, rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc

      integer :: status
      class(GraphNode), pointer :: node

      node => graph%get_node(node_id)
      _RETURN_UNLESS(associated(node))
      select type (node)
      class is (StateItemNode)
         call write_advertised_keys(node, _RC)
      end select

      _RETURN(_SUCCESS)
   end subroutine write_keys_on_created_field

   ! No-op-if-not-materialized accessor shared by graphbuilder_populate_state's
   ! export and (resolved) import cases. item_kind says which of field,
   ! bundle or state holds the payload; the other two are left at their
   ! default-initialized (intent(out)) values.
   module subroutine get_item_if_materialized(graph, node_id, field, bundle, &
        state, item_kind, found, rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      type(ESMF_Field), intent(out) :: field
      type(ESMF_FieldBundle), intent(out) :: bundle
      type(ESMF_State), intent(out) :: state
      type(ESMF_StateItem_Flag), intent(out) :: item_kind
      logical, intent(out) :: found
      integer, optional, intent(out) :: rc

      integer :: status
      class(GraphNode), pointer :: node
      type(GraphStateItem), pointer :: payload

      found = .false.
      item_kind = ESMF_STATEITEM_NOTFOUND
      node => graph%get_node(node_id)
      if (.not. associated(node)) then
         _RETURN(_SUCCESS)
      end if

      select type (node)
      class is (StateItemNode)
         payload => node%get_payload_ptr()
         item_kind = payload%itemType(_RC)
         if (item_kind == ESMF_STATEITEM_FIELD) then
            field = payload%get_field(_RC)
            found = .true.
         else if (item_kind == ESMF_STATEITEM_FIELDBUNDLE) then
            bundle = payload%get_field_bundle(_RC)
            found = .true.
         else if (item_kind == ESMF_STATEITEM_STATE) then
            ! Only a plain State is carried; a composite or callback State
            ! has its own population.
            if (is_passthrough_node(node)) then
               state = payload%get_state(_RC)
               found = .true.
            end if
         end if
      end select

      _RETURN(_SUCCESS)
   end subroutine get_item_if_materialized

   ! Writes node_id's per-alias characteristics onto the alias handle.
   ! Private to this submodule.
   subroutine sync_alias_info(graph, node_id, short_name, alias_handle, rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: short_name
      type(GraphStateItem), intent(inout) :: alias_handle
      integer, optional, intent(out) :: rc

      integer :: status
      class(GraphNode), pointer :: node
      type(StateItemDescriptor), pointer :: descriptor

      node => graph%get_node(node_id)
      _ASSERT(associated(node), 'GraphBuilder: sync_alias_info - NodeId not found in graph: ' // short_name)

      select type (node)
      class is (StateItemNode)
         descriptor => node%get_descriptor()
         call descriptor%sync_per_alias_to_info(alias_handle, SYNC_PHASE_DESCRIPTIVE, _RC)
      class default
         _FAIL('GraphBuilder: sync_alias_info - NodeId does not refer to a StateItemNode: ' // short_name)
      end select

      _RETURN(_SUCCESS)
   end subroutine sync_alias_info

   ! Walks predecessor edges from start_id, one hop at a time, until a
   ! node whose payload is a real Field or FieldBundle is reached. Takes the FIRST
   ! predecessor at each hop: validation already guarantees a single
   ! producer per import. found=.false. (not an error) if there is no
   ! predecessor (unresolved import) or the defensive hop limit is hit.
   module function find_materialized_predecessor(graph, net, start_id, found) result(field_node_id)
      type(ComponentGraph), target, intent(in) :: graph
      type(DependencyNetwork), intent(in) :: net
      type(NodeId), intent(in) :: start_id
      logical, intent(out) :: found
      type(NodeId) :: field_node_id

      integer, parameter :: MAX_CHAIN_HOPS = 64
      type(NodeId) :: current
      class(GraphNode), pointer :: node
      type(GraphStateItem), pointer :: payload
      type(ESMF_StateItem_Flag) :: kind_flag
      ! target required: the ftn_begin() iterator points into preds.
      type(NodeIdSet), target :: preds
      type(NodeIdSetIterator) :: pred_iter
      integer :: hop, status
      logical :: is_producer

      found = .false.
      current = start_id

      do hop = 1, MAX_CHAIN_HOPS
         node => graph%get_node(current)
         if (.not. associated(node)) exit

         select type (node)
         class is (StateItemNode)
            payload => node%get_payload_ptr()
            kind_flag = payload%itemType(rc=status)
            ! A plain STATE or FIELDBUNDLE import holds an empty payload of
            ! its own: it is no producer, so the walk passes it.
            if (hop == 1 .and. is_passthrough_node(node)) then
               continue
            else if (status == 0 .and. &
                 (kind_flag == ESMF_STATEITEM_FIELD .or. &
                 kind_flag == ESMF_STATEITEM_FIELDBUNDLE .or. &
                 (kind_flag == ESMF_STATEITEM_STATE .and. &
                 is_passthrough_node(node)))) then
               ! An unallocated Field its owner will allocate is already the
               ! producer: completion keeps the Field object, so an alias
               ! taken now stays valid.
               is_producer = .not. field_extension_is_created(graph, current)
               if (.not. is_producer .and. hop > 1) then
                  is_producer = will_be_allocated(node)
               end if
               if (is_producer) then
                  field_node_id = current
                  found = .true.
                  return
               end if
               ! Any other created Field is no producer. The start node is
               ! the import itself, whose own created Field is walked past;
               ! further along there is nothing to find.
               if (hop > 1) return
            end if
         end select

         if (.not. net%has_predecessors(current)) exit
         preds = net%get_predecessors(current)
         pred_iter = preds%ftn_begin()
         call pred_iter%next()
         current = pred_iter%of()
      end do
   end function find_materialized_predecessor

end submodule GraphBuilder_StatePopulation_smod
