#include "MAPL.h"

! Callback wiring: callback states and the method nodes that run a server's attached procedures.

submodule (mapl_GraphBuilder_mod) GraphBuilder_CallbackWiring_smod
   use esmf, only: ESMF_StateCreate
   use mapl_AccessSpec_mod, only: AccessSpec, MAPL_ACCESS_IN, MAPL_ACCESS_OUT, operator(/=)
   use mapl_AccessSpecMap_mod, only: AccessSpecMap, AccessSpecMapIterator, operator(/=)
   use mapl_CallbackArgumentSpec_mod, only: CallbackArgumentSpec
   use mapl_CallbackArgumentSpecMap_mod, only: CallbackArgumentSpecMap, CallbackArgumentSpecMapIterator, operator(/=)
   use mapl_CallbackMethodSpec_mod, only: CallbackMethodSpec
   use mapl_CallbackAttributeSpec_mod, only: CallbackAttributeSpec, CALLBACK_SCOPE_STATE, operator(==)
   use mapl_CallbackAttributeSpecMap_mod, only: CallbackAttributeSpecMap, CallbackAttributeSpecMapIterator, operator(/=)
   use mapl_CallbackCallScalarSpecMap_mod, only: CallbackCallScalarSpecMap, CallbackCallScalarSpecMapIterator, operator(/=)
   use gFTL2_StringVector, only: StringVector
   use mapl_CallbackMethodSpecMap_mod, only: CallbackMethodSpecMap, CallbackMethodSpecMapIterator, operator(/=)
   use mapl_CallbackMemberBridge_mod, only: CallbackMemberBridge, single_port_name
   use mapl_Transform_mod, only: Transform
   use mapl_TransformBase_mod, only: TransformBase
   use mapl_PortSpecMap_mod, only: PortSpecMap
   use mapl_EsmfStateMethodInvoker_mod, only: EsmfStateMethodInvoker
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_HorizontalDimsSpec_mod, only: HORIZONTAL_DIMS_GEOM, HORIZONTAL_DIMS_NONE, operator(==)
   use mapl_MethodGraphNode_mod, only: MethodGraphNode
   use mapl_StateItemFlag_mod, only: MAPL_StateItem_Flag
   use mapl_GeomId_mod, only: GeomId
   use mapl_StateItemDescriptor_mod, only: resolve_characteristics
   use mapl_StateMethodInvocation_mod, only: StateMethodInvocation
   use mapl_VariableSpecVector_mod, only: VariableSpecVectorIterator, operator(/=)
   use mapl_CallbackContractViolation_mod, only: CallbackContractViolation, &
        missing_argument_violation, kind_mismatch_violation, dims_mismatch_violation, &
        unreadable_argument_violation
   use mapl_VerticalStaggerLoc_mod, only: VerticalStaggerLoc, &
        VERTICAL_STAGGER_CENTER, VERTICAL_STAGGER_EDGE, operator(==)
   use pflogger, only: Logger
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains

   ! Builds root's flattened qualified-export namespace
   ! by recursing over every descendant. A fresh, uncached snapshot
   ! ("currently-known" exports only). root's exports are keyed by short
   ! name; a descendant's by comp_path/short_name.
   module subroutine build_qualified_export_namespace(root, entries, rc)
      class(OuterMetaComponent), target, intent(inout) :: root
      type(QualifiedExportEntry), allocatable, intent(out) :: entries(:)
      integer, optional, intent(out) :: rc

      integer :: status

      allocate(entries(0))
      call collect_qualified_exports(root, '', entries, _RC)

      _RETURN(_SUCCESS)
   end subroutine build_qualified_export_namespace

   recursive module subroutine collect_qualified_exports(owner, path_prefix, entries, rc)
      class(OuterMetaComponent), target, intent(inout) :: owner
      character(*), intent(in) :: path_prefix
      type(QualifiedExportEntry), allocatable, intent(inout) :: entries(:)
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i, num_children
      type(ComponentSpec), pointer :: comp_spec
      type(ComponentGraph), pointer :: graph
      type(VariableSpecVectorIterator) :: iter
      type(VariableSpec), pointer :: var_spec
      character(:), allocatable :: child_name, child_path
      type(OuterMetaComponent), pointer :: child_meta
      type(QualifiedExportEntry) :: entry
      character(:), allocatable :: template_member_name, template_pattern
      type(StringVector) :: matched_items
      type(VariableSpec) :: clone
      integer :: j

      comp_spec => owner%get_component_spec()
      graph => owner%get_component_graph()

      associate (e => comp_spec%var_specs%ftn_end())
         iter = comp_spec%var_specs%ftn_begin()
         do while (iter /= e)
            call iter%next()
            var_spec => iter%of()
            if (.not. (var_spec%state_intent == ESMF_STATEINTENT_EXPORT)) cycle

            if (var_spec%get_template_member(template_member_name, &
                 template_pattern)) then
               ! A template declaration never gets a node/port of its
               ! own (GraphBuilder_Advertising_smod.F90's advertise_one):
               ! enumerate the same matches again here so the namespace
               ! entries point at expansions that actually exist.
               matched_items = matching_internal_item_names(graph, &
                    template_pattern)
               do j = 1, matched_items%size()
                  clone = var_spec%expand_template_member( &
                       template_member_name, matched_items%of(j), _RC)
                  entry%comp_path = path_prefix
                  if (len(path_prefix) == 0) then
                     entry%qualified_name = clone%short_name
                  else
                     entry%qualified_name = path_prefix // '/' // &
                          clone%short_name
                  end if
                  entry%var_spec = clone
                  call append_qualified_export(entries, entry)
               end do
               cycle
            end if

            entry%comp_path = path_prefix
            if (len(path_prefix) == 0) then
               entry%qualified_name = var_spec%short_name
            else
               entry%qualified_name = path_prefix // '/' // var_spec%short_name
            end if
            entry%var_spec = var_spec
            call append_qualified_export(entries, entry)
         end do
      end associate

      num_children = owner%get_num_children()
      do i = 1, num_children
         child_name = owner%get_child_name(i, _RC)
         child_meta => owner%get_child_outer_meta(child_name, _RC)
         if (len(path_prefix) == 0) then
            child_path = child_name
         else
            child_path = path_prefix // '/' // child_name
         end if
         call collect_qualified_exports(child_meta, child_path, entries, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine collect_qualified_exports

   ! Appends entry to entries. Copies element by element: gfortran skips the
   ! nested gFTL map deep_copy (VariableSpec%members) in whole-array and
   ! array-section assignment of this type, leaving dangling parent pointers.
   ! No `[entries, entry]` constructor either: it ICEs classic ifort.
   module subroutine append_qualified_export(entries, entry)
      type(QualifiedExportEntry), allocatable, intent(inout) :: entries(:)
      type(QualifiedExportEntry), intent(in) :: entry

      type(QualifiedExportEntry), allocatable :: grown(:)
      integer :: k, n

      n = size(entries)
      allocate(grown(n + 1))
      do k = 1, n
         grown(k) = entries(k)
      end do
      grown(n + 1) = entry
      call move_alloc(grown, entries)
   end subroutine append_qualified_export

   ! Forwards to resolve_qualified_component in GraphBuilder.F90's
   ! shared helpers, so callers in this submodule need no change.
   ! comp_path MUST be non-empty; an empty path means root itself and
   ! callers guard it.
   module function resolve_descendant(root, comp_path, rc) result(meta)
      class(OuterMetaComponent), target, intent(inout) :: root
      character(*), intent(in) :: comp_path
      integer, optional, intent(out) :: rc
      type(OuterMetaComponent), pointer :: meta

      integer :: status

      meta => resolve_qualified_component(root, comp_path, _RC)

      _RETURN(_SUCCESS)
   end function resolve_descendant

   ! Resolves entry (found under a namespace rooted at src_component_name,
   ! relative to `this`) to the matched export's real NodeId, found via
   ! its owning component's resource index. Node storage is shared
   ! hierarchy-wide, so the owner's own NodeId is used directly and no
   ! parent-local proxy is created.
   module function resolve_qualified_export_node_id(this, src_component_name, entry, rc) result(node_id)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      integer, optional, intent(out) :: rc
      type(NodeId) :: node_id

      integer :: status
      character(:), allocatable :: full_path
      type(ComponentGraph), pointer :: owner_graph
      type(NodeId), pointer :: owner_item_id
      type(OuterMetaComponent), pointer :: owner_meta

      ! allocate(source=) rather than `=` into a deferred-length
      ! character: gfortran realloc-on-assignment memory corruption (see
      ! StateItemNode.F90's constructor).
      if (is_self(this, src_component_name)) then
         allocate(full_path, source=entry%comp_path)
      else if (len(entry%comp_path) == 0) then
         allocate(full_path, source=src_component_name)
      else
         allocate(full_path, source=src_component_name // '/' // entry%comp_path)
      end if

      if (len(full_path) == 0) then
         owner_meta => this
      else
         owner_meta => resolve_descendant(this, full_path, _RC)
      end if
      owner_graph => owner_meta%get_component_graph()
      owner_item_id => owner_graph%get_resource_index(item_key(ESMF_STATEINTENT_EXPORT, entry%var_spec%short_name))
      _ASSERT(associated(owner_item_id), 'GraphBuilder: callback wiring references an export never advertised at path ' // full_path)
      node_id = owner_item_id

      _RETURN(_SUCCESS)
   end function resolve_qualified_export_node_id

   ! An export "implements" expected_iface when its declared composite
   ! members cover every required argument name expected_iface declares
   ! (an optional argument, CallbackArgumentSpec%is_optional, may be
   ! absent with no violation), each present member matching the
   ! argument's expected itemType (compared by name) and, for a FIELD
   ! argument, its declared dims ('xyz'/'xy'/'z', read from the member's
   ! own horizontal dims and vertical stagger - a real YAML-declared
   ! member's normal source of truth - rather than from resolved graph
   ! characteristics; this runs before any graph node exists for the
   ! member). A kind mismatch skips the dims comparison for that
   ! argument: dims are only meaningful once the kind itself matches. A
   ! mirrored or not-yet-given stagger or horizontal spec (member_dims's
   ! `determinable` output false) also skips the dims comparison, rather
   ! than guessing - see member_dims. Every
   ! violation found is returned, not just the first. Method presence is
   ! not checked here or at binding time: a declared method nothing
   ! attached to the server's State is a no-op at invoke.
   module function export_conforms_to_interface(var_spec, expected_iface, violations) result(conforms)
      type(VariableSpec), target, intent(in) :: var_spec
      type(CallbackInterface), target, intent(in) :: expected_iface
      type(CallbackContractViolation), allocatable, intent(out) :: violations(:)
      logical :: conforms

      type(CallbackArgumentSpecMap), target :: arguments
      type(CallbackArgumentSpecMapIterator) :: iter
      character(:), allocatable :: argument_name
      type(CallbackArgumentSpec) :: arg_spec
      type(MAPL_StateItem_Flag) :: expected_kind
      type(VariableSpec) :: member
      character(:), allocatable :: found_dims, expected_dims
      logical :: dims_determinable
      integer :: status

      allocate(violations(0))

      arguments = expected_iface%get_arguments()
      iter = arguments%ftn_begin()
      do while (iter /= arguments%ftn_end())
         call iter%next()
         ! deallocate+allocate(source=) rather than `=` in a loop: gfortran
         ! realloc-on-assignment memory corruption (see StateItemNode.F90's
         ! constructor).
         if (allocated(argument_name)) deallocate(argument_name)
         allocate(argument_name, source=iter%first())
         arg_spec = iter%second()

         if (.not. var_spec%has_member(argument_name)) then
            if (arg_spec%is_optional()) cycle
            if (arg_spec%has_weight_for()) then
               call append_violation(violations, &
                    missing_argument_violation(argument_name, weight_of=arg_spec%get_weight_for()))
            else
               call append_violation(violations, missing_argument_violation(argument_name))
            end if
            cycle
         end if

         member = var_spec%get_member(argument_name, rc=status)
         if (status /= 0) then
            ! The member is declared but could not be read back as a
            ! VariableSpec (StateItemSpecMap holding an unexpected
            ! concrete type) - a real structural error, not "this
            ! argument wasn't declared".
            call append_violation(violations, unreadable_argument_violation(argument_name))
            cycle
         end if

         expected_kind = arg_spec%get_expected_kind()
         if (itemtype_name(member%itemType) /= expected_kind%to_string()) then
            call append_violation(violations, kind_mismatch_violation(argument_name, &
                 itemtype_name(member%itemType), expected_kind%to_string()))
            cycle
         end if

         if (expected_kind%to_string() == 'FIELD' .and. arg_spec%has_dims()) then
            expected_dims = arg_spec%get_dims()
            dims_determinable = member_dims(member, found_dims)
            if (dims_determinable) then
               if (found_dims /= expected_dims) then
                  call append_violation(violations, dims_mismatch_violation(argument_name, found_dims, expected_dims))
               end if
            end if
         end if
      end do

      conforms = size(violations) == 0
   end function export_conforms_to_interface

   ! Duplicated from CallbackStateConformance.F90's own append: not
   ! shared across module boundaries, same grow-allocate-copy pattern.
   subroutine append_violation(violations, violation)
      type(CallbackContractViolation), allocatable, intent(inout) :: violations(:)
      type(CallbackContractViolation), intent(in) :: violation

      type(CallbackContractViolation), allocatable :: grown(:)
      integer :: n

      n = size(violations)
      allocate(grown(n + 1))
      grown(1:n) = violations
      grown(n + 1) = violation
      call move_alloc(grown, violations)
   end subroutine append_violation

   ! Dims come from the member's own horizontal dims spec and vertical
   ! info because no graph node exists for it yet, so a resolved
   ! characteristic is not available. A vertical_grid wins over the stagger
   ! (a member's own 'vertical_grid:' key sets one). A member with neither
   ! dimension returns 'none', which matches nothing, so the caller reports
   ! it rather than guessing. A MIRROR or unset spec defers the answer to
   ! another item, so it is undeterminable and skipped; only a top-level
   ! item can have one (a member always gets an explicit spec and stagger).
   function member_dims(member, dims) result(determinable)
      type(VariableSpec), intent(in) :: member
      character(:), allocatable, intent(out) :: dims
      logical :: determinable

      logical :: gridded, vertical

      determinable = .true.

      if (member%horizontal_dims_spec == HORIZONTAL_DIMS_GEOM) then
         gridded = .true.
      else if (member%horizontal_dims_spec == HORIZONTAL_DIMS_NONE) then
         gridded = .false.
      else
         determinable = .false.
         return
      end if

      if (allocated(member%vertical_grid)) then
         vertical = .true.
      else if (.not. allocated(member%vertical_stagger)) then
         determinable = .false.
         return
      else if (member%vertical_stagger%is_mirror()) then
         determinable = .false.
         return
      else if (member%vertical_stagger%is_none()) then
         vertical = .false.
      else if (member%vertical_stagger == VERTICAL_STAGGER_CENTER .or. &
           member%vertical_stagger == VERTICAL_STAGGER_EDGE) then
         vertical = .true.
      else
         ! Explicit VERTICAL_STAGGER_INVALID: a top-level item's default
         ! when its YAML omits vertical_dim_spec, deferred to a later
         ! harvest pass. Not reachable for a member (parse_callback_members
         ! never leaves a member's stagger INVALID).
         determinable = .false.
         return
      end if

      if (gridded .and. vertical) then
         dims = 'xyz'
      else if (gridded) then
         dims = 'xy'
      else if (vertical) then
         dims = 'z'
      else
         dims = 'none'
      end if
   end function member_dims

   ! Materializes a flat callback collection: builds one
   ! StateItemNode (a real, structurally empty ESMF_State) in this's
   ! graph whose state_members map has one entry per resolved match,
   ! keyed by callback_member_key and mapping to the match's NodeId
   ! (resolve_qualified_export_node_id). Built directly rather than via
   ! CompositeStateMaterialization's VariableSpec-tree walk.
   module function materialize_callback_collection(this, src_pt, matches, rc) result(collection_id)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ConnectionPt), intent(in) :: src_pt
      type(QualifiedExportEntry), intent(in) :: matches(:)
      integer, optional, intent(out) :: rc
      type(NodeId) :: collection_id

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(ESMF_State) :: state
      type(GraphStateItem) :: payload
      type(NodeRevision) :: revision
      type(StateItemNode) :: node

      graph => this%get_component_graph()

      state = ESMF_StateCreate(_RC)
      call payload%set(state, _RC)

      call add_matches_to_payload(this, payload, src_pt, matches, _RC)

      collection_id = graph%next_node_id(_RC)
      node = StateItemNode(collection_id, payload, revision)
      call graph%register_node(node, _RC)

      _RETURN(_SUCCESS)
   end function materialize_callback_collection

   ! Adds one connection's matches to a collection that already exists, in
   ! place: an import fed by several connections has one collection.
   module subroutine extend_callback_collection(this, collection_id, src_pt, matches, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(NodeId), intent(in) :: collection_id
      type(ConnectionPt), intent(in) :: src_pt
      type(QualifiedExportEntry), intent(in) :: matches(:)
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentGraph), pointer :: graph
      class(GraphNode), pointer :: generic_node
      type(GraphStateItem), pointer :: payload

      graph => this%get_component_graph()
      generic_node => graph%get_node(collection_id)
      _ASSERT(associated(generic_node), 'GraphBuilder: extend_callback_collection - collection node not found')
      select type (generic_node)
      class is (StateItemNode)
         payload => generic_node%get_payload_ptr()
      class default
         _FAIL('GraphBuilder: extend_callback_collection - collection node is not a StateItemNode')
      end select

      call add_matches_to_payload(this, payload, src_pt, matches, _RC)

      _RETURN(_SUCCESS)
   end subroutine extend_callback_collection

   ! One state member per match, named by callback_member_key. A name
   ! already in the collection is an error: it would make two Handlers one.
   subroutine add_matches_to_payload(this, payload, src_pt, matches, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(GraphStateItem), target, intent(inout) :: payload
      type(ConnectionPt), intent(in) :: src_pt
      type(QualifiedExportEntry), intent(in) :: matches(:)
      integer, optional, intent(out) :: rc

      integer :: status
      type(NodeId) :: member_id
      type(StateItemMemberMap), pointer :: members
      type(NodeId), pointer :: existing_id
      character(:), allocatable :: member_key
      class(GraphNode), pointer :: member
      type(ComponentGraph), pointer :: graph
      integer :: i

      graph => this%get_component_graph()
      do i = 1, size(matches)
         member_key = callback_member_key(this, src_pt%component_name, matches(i))
         members => payload%state_members_ptr()
         existing_id => members%at(member_key)
         _ASSERT(.not. associated(existing_id), 'GraphBuilder: callback collection already holds a Handler named ' // member_key)
         member_id = resolve_qualified_export_node_id(this, src_pt%component_name, matches(i), _RC)
         call payload%add_state_member(member_key, member_id, _RC)
         ! The collection consumes this export; freeze must check it.
         member => graph%get_node(member_id)
         if (associated(member)) then
            select type (member)
            class is (StateItemNode)
               call member%set_has_subscribers()
            end select
         end if
      end do

      _RETURN(_SUCCESS)
   end subroutine add_matches_to_payload

   ! Builds a CallbackStateBinding using the matched callback state's
   ! already-materialized composite member NodeIds, read from its owning
   ! component's graph via GraphStateItem%state_members(), not
   ! re-derived from VariableSpec.
   module function build_callback_state_binding(this, src_component_name, entry, expected_interface_id, &
        expected_iface, rc) result(binding)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      type(CallbackInterfaceId), intent(in) :: expected_interface_id
      type(CallbackInterface), intent(in) :: expected_iface
      integer, optional, intent(out) :: rc
      type(CallbackStateBinding) :: binding

      integer :: status
      character(:), allocatable :: full_path
      class(OuterMetaComponent), pointer :: owner_meta
      type(ComponentGraph), pointer :: owner_graph
      type(NodeId), pointer :: state_node_id_ptr
      type(NodeId) :: state_node_id
      class(GraphNode), pointer :: state_node
      type(GraphStateItem), pointer :: state_payload
      type(StateItemMemberMap), pointer :: members
      type(CallbackArgumentSpecMap), target :: arguments
      type(CallbackArgumentSpecMapIterator) :: iter
      character(:), allocatable :: argument_name
      type(NodeId), pointer :: member_node_id
      type(CallbackArgumentSpec) :: arg_spec
      type(CallbackMethodSpecMap), target :: methods
      type(CallbackMethodSpecMapIterator) :: method_iter
      character(:), allocatable :: method_name

      ! allocate(source=): see resolve_qualified_export_node_id.
      if (is_self(this, src_component_name)) then
         allocate(full_path, source=entry%comp_path)
      else if (len(entry%comp_path) == 0) then
         allocate(full_path, source=src_component_name)
      else
         allocate(full_path, source=src_component_name // '/' // entry%comp_path)
      end if

      if (len(full_path) == 0) then
         owner_meta => this
      else
         owner_meta => resolve_descendant(this, full_path, _RC)
      end if
      owner_graph => owner_meta%get_component_graph()

      state_node_id_ptr => owner_graph%get_resource_index(item_key(ESMF_STATEINTENT_EXPORT, entry%var_spec%short_name))
      _ASSERT(associated(state_node_id_ptr), 'GraphBuilder: callback state binding - export was never advertised: ' // entry%qualified_name)
      state_node_id = state_node_id_ptr

      state_node => owner_graph%get_node(state_node_id)
      _ASSERT(associated(state_node), 'GraphBuilder: callback state binding - state node not found')
      select type (state_node)
      class is (StateItemNode)
         state_payload => state_node%get_payload_ptr()
      class default
         _ASSERT(.false., 'GraphBuilder: callback state binding - state node is not a StateItemNode')
      end select
      members => state_payload%state_members_ptr()

      binding = CallbackStateBinding(expected_interface_id, expected_iface, state_node_id)

      arguments = expected_iface%get_arguments()
      iter = arguments%ftn_begin()
      do while (iter /= arguments%ftn_end())
         call iter%next()
         ! deallocate+allocate(source=) rather than `=` in a loop: gfortran
         ! realloc-on-assignment memory corruption (see StateItemNode.F90's
         ! constructor).
         if (allocated(argument_name)) deallocate(argument_name)
         allocate(argument_name, source=iter%first())

         member_node_id => members%at(argument_name)
         if (.not. associated(member_node_id)) then
            ! export_conforms_to_interface already accepted this server, so
            ! only an optional argument can be absent.
            arg_spec = iter%second()
            _ASSERT(arg_spec%is_optional(), 'GraphBuilder: callback state binding - member not found for argument: ' // argument_name)
            cycle
         end if
         call binding%bind_argument(argument_name, member_node_id, _RC)
      end do

      ! Production binding: attach the ESMF-backed invoker to every method
      ! the interface declares, so build_callback_method_binding (called
      ! per method below) finds a method_attachment via
      ! get_method_attachment. Tests that build a CallbackStateBinding
      ! directly (not through this function) attach a mock invoker instead.
      methods = expected_iface%get_methods()
      method_iter = methods%ftn_begin()
      do while (method_iter /= methods%ftn_end())
         call method_iter%next()
         if (allocated(method_name)) deallocate(method_name)
         allocate(method_name, source=method_iter%first())
         call binding%bind_method(method_name, status, invoker=EsmfStateMethodInvoker(owner_graph))
         _VERIFY(status)
      end do

      _RETURN(_SUCCESS)
   end function build_callback_state_binding

   ! Builds one CallbackMethodBinding for method_name on state_binding.
   ! Registers a MethodGraphNode (holding the attachment from
   ! CallbackStateBinding%bind_method) in this's graph and binds each
   ! argument the server's State actually has. No edge is added: the method
   ! runs the server's own attached procedure on the server's own State.
   module function build_callback_method_binding(this, iface, method_name, state_binding, rc) result(binding)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(CallbackInterface), intent(in) :: iface
      character(*), intent(in) :: method_name
      type(CallbackStateBinding), target, intent(in) :: state_binding
      integer, optional, intent(out) :: rc
      type(CallbackMethodBinding) :: binding

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(StateMethodInvocation), pointer :: attachment
      type(NodeId) :: method_node_id
      type(MethodGraphNode) :: method_node
      type(CallbackMethodSpec) :: method_spec
      type(AccessSpecMap), target :: accesses
      type(AccessSpecMapIterator) :: iter
      character(:), allocatable :: argument_name
      type(AccessSpec) :: access
      type(CallbackArgumentSpec) :: arg_spec
      type(MAPL_StateItem_Flag) :: expected_kind
      type(NodeId), pointer :: member_id

      graph => this%get_component_graph()

      attachment => state_binding%get_method_attachment(method_name)
      _ASSERT(associated(attachment), 'GraphBuilder: build_callback_method_binding - method not bound on state binding')

      method_node_id = graph%next_node_id(_RC)
      ! Declare/bind on the local value before register_node(), which
      ! copies it into the graph's node map.
      method_node = MethodGraphNode(method_node_id, attachment)

      binding = CallbackMethodBinding(method_node_id)

      method_spec = iface%get_method(method_name, _RC)
      accesses = method_spec%get_argument_accesses()

      iter = accesses%ftn_begin()
      do while (iter /= accesses%ftn_end())
         call iter%next()
         ! deallocate+allocate(source=) rather than `=` in a loop: gfortran
         ! realloc-on-assignment memory corruption (see StateItemNode.F90's
         ! constructor).
         if (allocated(argument_name)) deallocate(argument_name)
         allocate(argument_name, source=iter%first())
         access = iter%second()

         arg_spec = iface%get_argument(argument_name, _RC)
         member_id => state_binding%get_argument_binding(argument_name)
         if (.not. associated(member_id)) then
            ! An optional argument the server did not provide.
            _ASSERT(arg_spec%is_optional(), 'GraphBuilder: build_callback_method_binding - argument not bound on state binding: ' // argument_name)
            cycle
         end if

         ! Populate the node's argument/binding storage with
         ! what CallbackStateBinding's invoke_method() would build per
         ! call, so method_node%invoke() is self-sufficient.
         expected_kind = arg_spec%get_expected_kind()
         call method_node%declare_argument(argument_name, access, expected_kind=expected_kind, rc=status)
         _VERIFY(status)
         call method_node%bind_argument(argument_name, member_id, actual_kind=expected_kind, rc=status)
         _VERIFY(status)
      end do

      call graph%register_node(method_node, _RC)

      _RETURN(_SUCCESS)
   end function build_callback_method_binding

   ! Compares every bound member with the Invoker's contract, once per
   ! matched member, before any method binding. The Invoker side is a probe
   ! spec carrying only its geometry and that one unit, so the comparison
   ! names no characteristic and an undeclared unit compares nothing. A member
   ! that agrees is used in place. A member that differs only in
   ! characteristics that bridge a callback copy gets an entry in `bridge`
   ! (Transforms built by those characteristics); any other difference is
   ! fatal, naming the characteristic.
   subroutine check_callback_members_compatible(this, src_component_name, caller_component_name, entry, iface, &
        state_binding, bridge, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_component_name
      character(*), intent(in) :: caller_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      type(CallbackInterface), intent(in) :: iface
      type(CallbackStateBinding), target, intent(in) :: state_binding
      type(CallbackMemberBridge), intent(inout) :: bridge
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(OuterMetaComponent), pointer :: caller_meta
      type(CallbackArgumentSpecMap), target :: arguments
      type(CallbackArgumentSpecMapIterator) :: iter
      character(:), allocatable :: argument_name
      character(:), allocatable :: unit_text
      type(CallbackArgumentSpec) :: arg_spec
      type(NodeId), pointer :: member_id
      class(GraphNode), pointer :: member_node
      type(StateItemDescriptor), pointer :: member_descriptor
      type(StateItemCharacteristicMap), target :: member_map, caller_map
      type(StateItemCharacteristicKind), allocatable :: mismatched(:), adopted(:), unresolved(:)
      character(:), allocatable :: conflict
      character(:), allocatable :: prefix, kinds, handler_name
      class(Logger), pointer :: lgr
      logical :: waiting
      logical :: caller_has_geom
      type(ESMF_Geom) :: caller_geom
      type(GeomId) :: caller_geom_id
      integer :: i

      handler_name = callback_member_key(this, src_component_name, entry)

      graph => this%get_component_graph()
      caller_meta => resolve_qualified_component(this, caller_component_name, _RC)
      caller_has_geom = caller_meta%has_geom()
      if (caller_has_geom) caller_geom = caller_meta%get_geom()
      caller_geom_id = caller_meta%get_geom_id()
      if (.not. caller_has_geom) then
         ! Pre-concatenated: pflogger would treat '%' in the text as a format.
         lgr => this%get_logger()
         call lgr%debug("callback Handler '" // handler_name // "': Invoker '" // caller_component_name // &
              "' has no geometry yet, so the grid of its members is not compared")
      end if

      arguments = iface%get_arguments()
      iter = arguments%ftn_begin()
      do while (iter /= arguments%ftn_end())
         call iter%next()
         if (allocated(argument_name)) deallocate(argument_name)
         allocate(argument_name, source=iter%first())
         arg_spec = iter%second()

         member_id => state_binding%get_argument_binding(argument_name)
         if (.not. associated(member_id)) cycle

         member_node => graph%get_node(member_id)
         _ASSERT(associated(member_node), 'GraphBuilder: callback compatibility - member node not found: ' // argument_name)
         select type (member_node)
         class is (StateItemNode)
            member_descriptor => member_node%get_descriptor()
         class default
            _FAIL('GraphBuilder: callback compatibility - member is not a StateItemNode: ' // argument_name)
         end select

         ! Per-argument state: nothing carries over from the previous argument.
         block
            type(VariableSpec) :: probe
            type(StateItemDescriptor) :: caller_descriptor

            probe%state_intent = ESMF_STATEINTENT_IMPORT
            probe%short_name = argument_name
            probe%itemType = member_descriptor%get_declared_item_type()
            if (caller_has_geom) then
               probe%geom = caller_geom
               if (caller_geom_id%is_assigned()) probe%geom_id = caller_geom_id
            else
               probe%mirror_geom = .true.
            end if
            if (allocated(probe%units)) deallocate(probe%units)
            if (arg_spec%has_units()) then
               unit_text = arg_spec%get_units()
               if (len(unit_text) > 0) then
                  if (unit_text(1:1) /= '$') probe%units = unit_text
               end if
            end if

            call probe%make_compatibility_characteristics(caller_descriptor, _RC)
            member_map = member_descriptor%get_characteristics()
            caller_map = caller_descriptor%get_characteristics()

            waiting = .false.
            call resolve_characteristics(member_map, caller_map, member_descriptor%get_declared_item_type(), &
                 mismatched, adopted, conflict, rc=status, waiting=waiting)
            _VERIFY(status)

            prefix = "callback argument '" // argument_name // "' of Handler '" // handler_name // &
                 "' differs from Invoker '" // caller_component_name // "'"
            if (size(mismatched) > 0) then
               call plan_argument_bridge(bridge, argument_name, member_descriptor, member_map, caller_map, &
                    mismatched, prefix, _RC)
            end if
            _ASSERT(conflict == '', prefix // ': ' // conflict)
            if (waiting) then
               kinds = ''
               unresolved = member_descriptor%get_unresolved_kinds()
               do i = 1, size(unresolved)
                  if (caller_map%count(unresolved(i)) == 0) cycle
                  if (len(kinds) > 0) kinds = kinds // ', '
                  kinds = kinds // unresolved(i)%to_string()
               end do
               _FAIL(prefix // ': still unresolved (DEFERRED) in ' // kinds // '; the member must be resolved before callbacks bind')
            end if
         end block
      end do

      _RETURN(_SUCCESS)
   end subroutine check_callback_members_compatible

   ! Records, for one argument whose member differs from the Invoker's
   ! contract, the Transforms that move data between the owner's Field and
   ! the Invoker's copy. Each differing characteristic builds its own
   ! Transforms (build_transform_for_item); a characteristic that does not
   ! bridge a callback copy, one with no Transform, or a member that is not
   ! a Field is fatal, naming the argument and the characteristic.
   subroutine plan_argument_bridge(bridge, argument_name, member_descriptor, member_map, caller_map, mismatched, &
        prefix, rc)
      type(CallbackMemberBridge), intent(inout) :: bridge
      character(*), intent(in) :: argument_name
      type(StateItemDescriptor), intent(in) :: member_descriptor
      type(StateItemCharacteristicMap), target, intent(in) :: member_map, caller_map
      type(StateItemCharacteristicKind), intent(in) :: mismatched(:)
      character(*), intent(in) :: prefix
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i, k, slot
      character(:), allocatable :: kinds, msg
      class(StateItemCharacteristic), pointer :: member_char, caller_char
      class(TransformBase), allocatable :: forward_base, back_base
      type(StateItemCharacteristicKind), allocatable :: covered(:), covered_back(:)
      type(PortSpecMap), target :: ports
      logical :: is_covered, is_covered_back
      character(:), allocatable :: problem

      kinds = ''
      do i = 1, size(mismatched)
         if (i > 1) kinds = kinds // ', '
         kinds = kinds // mismatched(i)%to_string()
      end do
      msg = prefix // ' in ' // kinds // '; only a Field member can be converted for a callback argument ' // &
           '(FieldBundle and other items are not supported yet)'
      _ASSERT(member_descriptor%get_declared_item_type() == MAPL_STATEITEM_FIELD, msg)

      kinds = ''
      do i = 1, size(mismatched)
         member_char => member_map%at(mismatched(i))
         if (member_char%bridges_callback_copy()) cycle
         if (len(kinds) > 0) kinds = kinds // ', '
         kinds = kinds // mismatched(i)%to_string()
      end do
      msg = prefix // ' in ' // kinds // "; MAPL cannot convert that characteristic for a callback argument yet, " // &
           "so it must match the Invoker's (cross-grid callbacks are not supported yet)"
      _ASSERT(len(kinds) == 0, msg)

      do i = 1, size(mismatched)
         member_char => member_map%at(mismatched(i))
         caller_char => caller_map%at(mismatched(i))
         problem = member_char%callback_copy_problem(caller_char)
         msg = prefix // ' in ' // mismatched(i)%to_string() // ': ' // problem
         _ASSERT(len(problem) == 0, msg)
      end do

      member_char => member_map%at(mismatched(1))
      caller_char => caller_map%at(mismatched(1))

      ! One conversion step, in each direction, must cover every differing
      ! characteristic.
      covered = member_char%covered_kinds(member_map, caller_map)
      covered_back = caller_char%covered_kinds(caller_map, member_map)
      do i = 2, size(mismatched)
         is_covered = .false.
         is_covered_back = .false.
         do k = 1, size(covered)
            if (covered(k) == mismatched(i)) is_covered = .true.
         end do
         do k = 1, size(covered_back)
            if (covered_back(k) == mismatched(i)) is_covered_back = .true.
         end do
         msg = prefix // ' in ' // mismatched(i)%to_string() // '; a callback argument that differs in more than ' // &
              'one conversion step is not supported yet'
         _ASSERT(is_covered .and. is_covered_back, msg)
      end do

      call member_char%build_transform_for_item(caller_char, member_map, forward_base, status)
      msg = prefix // ' in ' // mismatched(1)%to_string() // '; no conversion from the owner to the Invoker exists'
      _ASSERT(status == 0, msg)
      call caller_char%build_transform_for_item(member_char, caller_map, back_base, status)
      msg = prefix // ' in ' // mismatched(1)%to_string() // '; no conversion from the Invoker back to the owner exists'
      _ASSERT(status == 0, msg)

      slot = 1
      do while (slot <= size(bridge%arguments))
         if (.not. bridge%arguments(slot)%active) exit
         slot = slot + 1
      end do
      _ASSERT(slot <= size(bridge%arguments), 'GraphBuilder: callback bridge has no free argument slot')

      bridge%arguments(slot)%active = .true.
      bridge%arguments(slot)%name = argument_name

      select type (forward_base)
      class is (Transform)
         allocate(bridge%arguments(slot)%forward, source=forward_base)
      class default
         _FAIL('GraphBuilder: callback bridge - build_transform allocated a non-Transform')
      end select
      select type (back_base)
      class is (Transform)
         allocate(bridge%arguments(slot)%back, source=back_base)
      class default
         _FAIL('GraphBuilder: callback bridge - build_transform allocated a non-Transform')
      end select

      ports = bridge%arguments(slot)%forward%get_input_ports()
      bridge%arguments(slot)%forward_in = single_port_name(ports, _RC)
      ports = bridge%arguments(slot)%forward%get_output_ports()
      bridge%arguments(slot)%forward_out = single_port_name(ports, _RC)
      ports = bridge%arguments(slot)%back%get_input_ports()
      bridge%arguments(slot)%back_in = single_port_name(ports, _RC)
      ports = bridge%arguments(slot)%back%get_output_ports()
      bridge%arguments(slot)%back_out = single_port_name(ports, _RC)

      allocate(bridge%arguments(slot)%goals(size(mismatched)))
      do i = 1, size(mismatched)
         caller_char => caller_map%at(mismatched(i))
         allocate(bridge%arguments(slot)%goals(i)%characteristic, source=caller_char)
      end do

      _RETURN(_SUCCESS)
   end subroutine plan_argument_bridge

   ! The scalars a bridge keeps current: State-scoped attributes and call
   ! scalars go Handler to copy after a method; call scalars also go copy to
   ! Handler before one. Keys are relative to the shared namespace.
   subroutine set_bridge_scalar_keys(bridge, interface_id, iface, rc)
      type(CallbackMemberBridge), intent(inout) :: bridge
      type(CallbackInterfaceId), intent(in) :: interface_id
      type(CallbackInterface), intent(in) :: iface
      integer, optional, intent(out) :: rc

      integer :: status
      character(:), allocatable :: interface_name, name
      type(CallbackAttributeSpecMap), target :: attributes
      type(CallbackAttributeSpecMapIterator) :: attr_iter
      type(CallbackCallScalarSpecMap), target :: call_scalars
      type(CallbackCallScalarSpecMapIterator) :: scalar_iter
      type(CallbackAttributeSpec) :: spec
      type(StringVector) :: forward_keys, return_keys

      interface_name = get_callback_interface_name(interface_id, _RC)

      attributes = iface%get_attributes()
      attr_iter = attributes%ftn_begin()
      do while (attr_iter /= attributes%ftn_end())
         call attr_iter%next()
         name = attr_iter%first()
         spec = attr_iter%second()
         if (spec%get_scope() == CALLBACK_SCOPE_STATE .and. .not. spec%is_list()) then
            call forward_keys%push_back(interface_name // '/' // name)
         end if
      end do

      call_scalars = iface%get_call_scalars()
      scalar_iter = call_scalars%ftn_begin()
      do while (scalar_iter /= call_scalars%ftn_end())
         call scalar_iter%next()
         name = scalar_iter%first()
         call forward_keys%push_back(interface_name // '/' // name)
         call return_keys%push_back(interface_name // '/' // name)
      end do

      call bridge%set_scalar_keys(forward_keys, return_keys)

      _RETURN(_SUCCESS)
   end subroutine set_bridge_scalar_keys

   ! Per bridged argument a method touches: an `in`/`inout` argument sends the
   ! copy back to the owner before the Handler's procedure, an `out`/`inout`
   ! one refreshes the copy from the owner after it.
   subroutine add_bridge_steps(iface, method_name, bridge, binding, rc)
      type(CallbackInterface), intent(in) :: iface
      character(*), intent(in) :: method_name
      type(CallbackMemberBridge), pointer, intent(in) :: bridge
      type(CallbackMethodBinding), intent(inout) :: binding
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: index
      type(CallbackMethodSpec) :: method_spec
      type(AccessSpecMap), target :: accesses
      type(AccessSpecMapIterator) :: iter
      character(:), allocatable :: argument_name
      type(AccessSpec) :: access

      call binding%set_bridge(bridge)
      method_spec = iface%get_method(method_name, _RC)
      accesses = method_spec%get_argument_accesses()
      iter = accesses%ftn_begin()
      do while (iter /= accesses%ftn_end())
         call iter%next()
         if (allocated(argument_name)) deallocate(argument_name)
         allocate(argument_name, source=iter%first())
         access = iter%second()
         index = bridge%find(argument_name)
         if (index == 0) cycle
         call binding%add_step(index, back_first=(access /= MAPL_ACCESS_OUT), forward_after=(access /= MAPL_ACCESS_IN))
      end do

      _RETURN(_SUCCESS)
   end subroutine add_bridge_steps

   ! Builds and stores every (matched member, declared method) binding for
   ! one callback collection: a CallbackStateBinding (shared by every
   ! method on the same member, since arguments/method attachments do not
   ! vary by method), then one CallbackMethodBinding per method the
   ! interface declares, stored on collection_node under
   ! callback_method_binding_key(callback_member_key(...), method_name), for an
   ! Invoker to look up a matched member's bound methods later.
   module subroutine build_callback_bindings_for_match(this, src_component_name, caller_component_name, entry, &
        expected_interface_id, iface, collection_node, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_component_name
      character(*), intent(in) :: caller_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      type(CallbackInterfaceId), intent(in) :: expected_interface_id
      type(CallbackInterface), intent(in) :: iface
      class(StateItemNode), intent(inout) :: collection_node
      integer, optional, intent(out) :: rc

      integer :: status
      type(CallbackStateBinding) :: state_binding
      type(CallbackMethodSpecMap), target :: methods
      type(CallbackMethodSpecMapIterator) :: method_iter
      character(:), allocatable :: method_name
      type(CallbackMethodBinding) :: method_binding
      type(CallbackMemberBridge), pointer :: bridge
      type(CallbackArgumentSpecMap), target :: arguments
      logical :: uses_bridge
      integer :: i

      state_binding = build_callback_state_binding(this, src_component_name, entry, &
           expected_interface_id, iface, _RC)

      arguments = iface%get_arguments()
      allocate(bridge)
      call bridge%init(int(arguments%size()))
      call check_callback_members_compatible(this, src_component_name, caller_component_name, entry, iface, &
           state_binding, bridge, rc=status)
      if (status /= 0) deallocate(bridge)
      _VERIFY(status)

      uses_bridge = .false.
      do i = 1, size(bridge%arguments)
         if (bridge%arguments(i)%active) uses_bridge = .true.
      end do
      if (uses_bridge) then
         call set_bridge_scalar_keys(bridge, expected_interface_id, iface, _RC)
      else
         deallocate(bridge)
         nullify(bridge)
      end if

      methods = iface%get_methods()
      method_iter = methods%ftn_begin()
      do while (method_iter /= methods%ftn_end())
         call method_iter%next()
         if (allocated(method_name)) deallocate(method_name)
         allocate(method_name, source=method_iter%first())

         method_binding = build_callback_method_binding(this, iface, method_name, state_binding, _RC)
         if (associated(bridge)) call add_bridge_steps(iface, method_name, bridge, method_binding, _RC)
         call collection_node%add_callback_method_binding( &
              callback_method_binding_key(callback_member_key(this, src_component_name, entry), method_name), &
              method_binding, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine build_callback_bindings_for_match

   ! Runs the method node once; the attached procedure works on the server's
   ! own State, so nothing is pulled or advanced around it.
   module subroutine invoke_callback_method(graph, binding, rc)
      class(ComponentGraph), target, intent(inout) :: graph
      type(CallbackMethodBinding), target, intent(in) :: binding
      integer, optional, intent(out) :: rc

      integer :: status
      class(GraphNode), pointer :: generic_node
      class(MethodGraphNode), pointer :: method_node

      generic_node => graph%get_node(binding%get_method_node_id())
      _ASSERT(associated(generic_node), 'GraphBuilder: invoke_callback_method - method node not found')
      select type (generic_node)
      class is (MethodGraphNode)
         method_node => generic_node
      class default
         _ASSERT(.false., 'GraphBuilder: invoke_callback_method - node_id does not identify a MethodGraphNode')
      end select

      call method_node%invoke(_RC)

      _RETURN(_SUCCESS)
   end subroutine invoke_callback_method

end submodule GraphBuilder_CallbackWiring_smod
