#include "MAPL.h"

! Callback wiring: callback states and the method nodes that run a server's attached procedures.

submodule (mapl_GraphBuilder_mod) GraphBuilder_CallbackWiring_smod
   use esmf, only: ESMF_StateCreate, ESMF_KIND_R4
   use mapl_AccessSpec_mod, only: AccessSpec, MAPL_ACCESS_IN, MAPL_ACCESS_OUT, &
        MAPL_ACCESS_INOUT, operator(==)
   use mapl_AccessSpecMap_mod, only: AccessSpecMap, AccessSpecMapIterator, operator(/=)
   use mapl_CallbackArgumentSpec_mod, only: CallbackArgumentSpec
   use mapl_CallbackArgumentSpecMap_mod, only: CallbackArgumentSpecMap, CallbackArgumentSpecMapIterator, operator(/=)
   use mapl_CallbackMethodSpec_mod, only: CallbackMethodSpec
   use mapl_CallbackMethodSpecMap_mod, only: CallbackMethodSpecMap, CallbackMethodSpecMapIterator, operator(/=)
   use mapl_EsmfStateMethodInvoker_mod, only: EsmfStateMethodInvoker
   use mapl_CallbackMethodBinding_mod, only: CallbackConvertedArgument
   use mapl_ExtensionResolution_mod, only: find_or_build_extension_chain
   use mapl_BuildTransformOutcome_mod, only: BuildTransformOutcome, &
        BUILD_TRANSFORM_OK, BUILD_TRANSFORM_UNSUPPORTED, operator(==)
   use mapl_TransformBase_mod, only: TransformBase
   use mapl_TransformGraphNode_mod, only: TransformGraphNode
   use mapl_SnapshotTransform_mod, only: SnapshotTransform
   use mapl_WeightedDeltaBackTransform_mod, only: WeightedDeltaBackTransform
   use mapl_StateItemCharacteristic_mod, only: &
        StateItemCharacteristicMapIterator, operator(/=)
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
   ! component's graph via GraphStateItem%state_members_ptr(), not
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

   ! Compares every bound member with the Invoker's side, once per matched
   ! member, before any method binding. The Invoker side is a probe spec
   ! carrying only its geometry and, where the interface declares a concrete
   ! unit, that unit, so an undeclared unit compares nothing. A member that
   ! agrees is used in place. A member that differs only in characteristics
   ! that convert for callbacks gets a private forward chain to a new
   ! Invoker item and, when some method hands it to the Handler, a put chain
   ! back into the member (convert_callback_argument); it is appended to
   ! `converted`. Any other difference is fatal, naming the characteristic.
   subroutine check_callback_members_compatible(this, src_component_name, caller_component_name, entry, iface, &
        state_binding, converted, put_network_id, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: src_component_name
      character(*), intent(in) :: caller_component_name
      type(QualifiedExportEntry), intent(in) :: entry
      type(CallbackInterface), intent(in) :: iface
      type(CallbackStateBinding), target, intent(in) :: state_binding
      type(CallbackConvertedArgument), allocatable, &
           intent(inout) :: converted(:)
      type(DependencyNetworkId), intent(inout) :: put_network_id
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
      type(StateItemCharacteristicMap), pointer :: member_map, caller_map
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
            type(StateItemDescriptor), target :: caller_descriptor

            probe%state_intent = ESMF_STATEINTENT_IMPORT
            probe%short_name = argument_name
            probe%itemType = member_descriptor%get_declared_item_type()
            ! A callback argument bundle is compared on units and geometry.
            probe%is_declared_member = .true.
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
            member_map => member_descriptor%get_characteristics_ptr()
            caller_map => caller_descriptor%get_characteristics_ptr()

            waiting = .false.
            call resolve_characteristics(member_map, caller_map, member_descriptor%get_declared_item_type(), &
                 mismatched, adopted, conflict, rc=status, waiting=waiting)
            _VERIFY(status)
            call take_callback_copy_goals(caller_descriptor, member_map, &
                 mismatched, _RC)
            caller_map => caller_descriptor%get_characteristics_ptr()

            prefix = "callback argument '" // argument_name // "' of Handler '" // handler_name // &
                 "' differs from Invoker '" // caller_component_name // "'"
            if (size(mismatched) > 0) then
               call check_callback_argument_convertible(iface, &
                    member_descriptor, member_map, caller_map, &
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
            if (size(mismatched) > 0) then
               call convert_callback_argument(graph, iface, argument_name, &
                    member_id, member_map, caller_map, &
                    mismatched, prefix, converted, put_network_id, _RC)
            end if
         end block
      end do

      call build_delta_put_legs(graph, iface, state_binding, converted, &
           put_network_id, handler_name, caller_component_name, _RC)

      _RETURN(_SUCCESS)
   end subroutine check_callback_members_compatible

   ! Fails, naming the reason, unless MAPL can convert this argument for the
   ! Invoker. Every differing kind must opt in to callback conversion
   ! (build_return_transform); units and geometry do. A pair that can never
   ! convert, a member that is not a Field, and a contract with call scalars
   ! (they are not copied between the two States) are errors too.
   subroutine check_callback_argument_convertible(iface, member_descriptor, &
        member_map, caller_map, mismatched, prefix, rc)
      type(CallbackInterface), intent(in) :: iface
      type(StateItemDescriptor), intent(in) :: member_descriptor
      type(StateItemCharacteristicMap), target, intent(in) :: member_map, &
           caller_map
      type(StateItemCharacteristicKind), intent(in) :: mismatched(:)
      character(*), intent(in) :: prefix
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      character(:), allocatable :: kinds, msg
      class(StateItemCharacteristic), pointer :: member_char, caller_char
      class(TransformBase), allocatable :: probe
      type(BuildTransformOutcome) :: outcome
      logical :: is_field

      ! The tip of a return is the Invoker's copy, which has the member's
      ! item shape; the probe has none.
      kinds = ''
      do i = 1, size(mismatched)
         member_char => member_map%at(mismatched(i))
         caller_char => caller_map%at(mismatched(i))
         call caller_char%build_return_transform(member_char, member_map, &
              probe, outcome, _RC)
         if (outcome == BUILD_TRANSFORM_UNSUPPORTED) then
            if (len(kinds) > 0) kinds = kinds // ', '
            kinds = kinds // mismatched(i)%to_string()
         end if
      end do
      msg = prefix // ' in ' // kinds // &
           '; MAPL cannot convert that characteristic for a callback ' // &
           "argument yet, so it must match the Invoker's " // &
           '(cross-grid callbacks are not supported yet)'
      _ASSERT(len(kinds) == 0, msg)

      ! A delta return has one step: a delta in other units, for example,
      ! is not built.
      if (size(mismatched) > 1 .and. &
           any_returns_delta(member_map, mismatched)) then
         kinds = ''
         do i = 1, size(mismatched)
            if (len(kinds) > 0) kinds = kinds // ', '
            kinds = kinds // mismatched(i)%to_string()
         end do
         msg = prefix // ' in ' // kinds // &
              '; a callback argument whose return is a delta cannot ' // &
              'need another conversion yet'
         _FAIL(msg)
      end if

      do i = 1, size(mismatched)
         member_char => member_map%at(mismatched(i))
         caller_char => caller_map%at(mismatched(i))
         call member_char%build_transform_for_item(caller_char, member_map, &
              probe, outcome, _RC)
         if (outcome == BUILD_TRANSFORM_OK) then
            call caller_char%build_return_transform(member_char, &
                 member_map, probe, outcome, _RC)
         end if
         msg = prefix // ' in ' // mismatched(i)%to_string() // &
              ": the owner's " // member_char%get_signature() // &
              " cannot be converted to the Invoker's " // &
              caller_char%get_signature()
         _ASSERT(outcome == BUILD_TRANSFORM_OK, msg)
      end do

      msg = prefix // &
           '; only a Field member can be converted for a callback argument'
      is_field = member_descriptor%get_declared_item_type() == &
           MAPL_STATEITEM_FIELD
      _ASSERT(is_field, msg)

      msg = prefix // &
           '; the contract declares call scalars, and MAPL does not ' // &
           "carry them between the Handler's State and the Invoker's " // &
           'converted State'
      _ASSERT(iface%num_call_scalars() == 0, msg)

      _RETURN(_SUCCESS)
   end subroutine check_callback_argument_convertible

   ! Replaces each differing kind of the Invoker's side by the goal the
   ! owner's characteristic builds a callback copy to
   ! (StateItemCharacteristic%callback_copy_goal).
   subroutine take_callback_copy_goals(caller_descriptor, member_map, &
        kinds, rc)
      type(StateItemDescriptor), target, intent(inout) :: caller_descriptor
      type(StateItemCharacteristicMap), target, intent(in) :: member_map
      type(StateItemCharacteristicKind), intent(in) :: kinds(:)
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      type(StateItemCharacteristicMap), pointer :: caller_map
      class(StateItemCharacteristic), pointer :: member_char, caller_char
      class(StateItemCharacteristic), allocatable :: copy_goal

      do i = 1, size(kinds)
         caller_map => caller_descriptor%get_characteristics_ptr()
         member_char => member_map%at(kinds(i))
         caller_char => caller_map%at(kinds(i))
         call member_char%callback_copy_goal(caller_char, copy_goal)
         call caller_descriptor%set_characteristic(kinds(i), copy_goal, _RC)
         deallocate(copy_goal)
      end do

      _RETURN(_SUCCESS)
   end subroutine take_callback_copy_goals

   ! Whether the owner's characteristic of some differing kind returns a
   ! delta (StateItemCharacteristic%returns_delta).
   logical function any_returns_delta(member_map, kinds) result(any_delta)
      type(StateItemCharacteristicMap), target, intent(in) :: member_map
      type(StateItemCharacteristicKind), intent(in) :: kinds(:)

      class(StateItemCharacteristic), pointer :: member_char
      integer :: i

      any_delta = .false.
      do i = 1, size(kinds)
         member_char => member_map%at(kinds(i))
         if (member_char%returns_delta()) any_delta = .true.
      end do
   end function any_returns_delta

   ! Builds the conversion of one argument for the Invoker: a private
   ! forward chain from the member to a new Invoker item and, when some method
   ! hands the argument to the Handler, a put chain from that item back into
   ! the member, in the member's put network (created by the first argument
   ! that needs one). Both legs are one step: two chained return transforms
   ! are not supported. An argument whose return is a delta (a regrid) and
   ! that is sent back gets a snapshot of the Invoker item instead; its put
   ! leg needs the weights of every argument, so build_delta_put_legs wires
   ! it afterwards.
   subroutine convert_callback_argument(graph, iface, argument_name, &
        member_id, member_map, caller_map, mismatched, prefix, converted, &
        put_network_id, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(CallbackInterface), intent(in) :: iface
      character(*), intent(in) :: argument_name
      type(NodeId), intent(in) :: member_id
      type(StateItemCharacteristicMap), target, intent(in) :: member_map, &
           caller_map
      type(StateItemCharacteristicKind), intent(in) :: mismatched(:)
      character(*), intent(in) :: prefix
      type(CallbackConvertedArgument), allocatable, &
           intent(inout) :: converted(:)
      type(DependencyNetworkId), intent(inout) :: put_network_id
      integer, optional, intent(out) :: rc

      integer :: status
      type(DependencyNetworkId) :: forward_id
      type(NodeId) :: invoker_id, final_id
      type(NodeId), allocatable :: steps(:)
      character(:), allocatable :: unsupported, conflict, msg, one_step
      class(GraphNode), pointer :: invoker_node
      type(StateItemCharacteristicMap), pointer :: invoker_map
      type(StateItemCharacteristicKind), allocatable :: back_mismatched(:), &
           adopted(:)
      type(CallbackConvertedArgument) :: argument

      one_step = prefix // '; a callback argument that needs more than ' // &
           'one conversion step is not supported yet'

      forward_id = graph%get_forward_network_id(_RC)
      call find_or_build_extension_chain(graph, forward_id, member_id, &
           member_map, caller_map, mismatched, invoker_id, steps, &
           unsupported, conflict=conflict, private_chain=.true., _RC)
      msg = prefix // ': no conversion for ' // unsupported
      _ASSERT(unsupported == '', msg)
      _ASSERT(conflict == '', prefix // ': ' // conflict)
      _ASSERT(size(steps) == 1, one_step)

      argument%delta_return = any_returns_delta(member_map, mismatched)
      if (iface%is_argument_returned(argument_name)) then
         call check_one_return_per_item(graph, iface, member_id, converted, &
              prefix, _RC)
         if (.not. put_network_id%is_valid()) then
            put_network_id = graph%create_network(_RC)
         end if
      end if
      if (iface%is_argument_returned(argument_name) .and. &
           argument%delta_return) then
         argument%snapshot_item_id = add_snapshot(graph, forward_id, &
              invoker_id, _RC)
         call graph%add_reuse_entry(callback_snapshot_key(invoker_id), &
              argument%snapshot_item_id, _RC)
      else if (iface%is_argument_returned(argument_name)) then
         invoker_node => graph%get_node(invoker_id)
         msg = 'GraphBuilder: callback conversion - Invoker item not found'
         _ASSERT(associated(invoker_node), msg)
         select type (invoker_node)
         class is (StateItemNode)
            block
               type(StateItemDescriptor), pointer :: invoker_descriptor
               invoker_descriptor => invoker_node%get_descriptor()
               invoker_map => invoker_descriptor%get_characteristics_ptr()
            end block
         class default
            msg = 'GraphBuilder: callback conversion - ' // &
                 'Invoker item is not a StateItemNode'
            _FAIL(msg)
         end select
         ! The return compares the Invoker item's full description with the
         ! owner's, not the probe's.
         call resolve_characteristics(invoker_map, member_map, &
              MAPL_STATEITEM_FIELD, back_mismatched, adopted, &
              conflict, _RC)
         _ASSERT(conflict == '', prefix // ': ' // conflict)
         call find_or_build_extension_chain(graph, put_network_id, &
              invoker_id, invoker_map, member_map, back_mismatched, &
              final_id, steps, unsupported, conflict=conflict, &
              target_node_id=member_id, put_leg=.true., _RC)
         msg = prefix // ': no return conversion for ' // unsupported
         _ASSERT(unsupported == '', msg)
         _ASSERT(conflict == '', prefix // ': ' // conflict)
         _ASSERT(size(steps) == 0 .and. final_id == member_id, one_step)
      end if

      argument%name = argument_name
      argument%owner_item_id = member_id
      argument%invoker_item_id = invoker_id
      call append_converted(converted, argument)

      _RETURN(_SUCCESS)
   end subroutine convert_callback_argument

   ! Two arguments that alias one owner item and are both sent back would
   ! give that item two producers in one put network.
   subroutine check_one_return_per_item(graph, iface, member_id, converted, &
        prefix, rc)
      type(ComponentGraph), target, intent(in) :: graph
      type(CallbackInterface), intent(in) :: iface
      type(NodeId), intent(in) :: member_id
      type(CallbackConvertedArgument), intent(in) :: converted(:)
      character(*), intent(in) :: prefix
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: k
      class(GraphNode), pointer :: node
      character(:), allocatable :: item_name, msg

      item_name = member_id%to_string()
      node => graph%get_node(member_id)
      if (associated(node)) then
         select type (node)
         class is (StateItemNode)
            if (node%has_short_name()) item_name = node%get_short_name()
         end select
      end if
      do k = 1, size(converted)
         if (.not. (converted(k)%owner_item_id == member_id)) cycle
         if (.not. iface%is_argument_returned(converted(k)%name)) cycle
         msg = prefix // "; it and argument '" // converted(k)%name // &
              "' alias the same owner item '" // item_name // &
              "', and only one converted argument can be sent back to an item"
         _FAIL(msg)
      end do

      _RETURN(_SUCCESS)
   end subroutine check_one_return_per_item

   ! A new item described like the Invoker item, filled from it by a
   ! SnapshotTransform in the forward network, so every get refreshes it.
   function add_snapshot(graph, forward_id, invoker_id, rc) result(snapshot_id)
      type(ComponentGraph), target, intent(inout) :: graph
      type(DependencyNetworkId), intent(in) :: forward_id
      type(NodeId), intent(in) :: invoker_id
      integer, optional, intent(out) :: rc
      type(NodeId) :: snapshot_id

      integer :: status
      class(GraphNode), pointer :: node
      type(StateItemDescriptor), pointer :: source, link
      type(StateItemCharacteristicMap), pointer :: source_map
      type(StateItemCharacteristicMapIterator) :: iter
      type(StateItemNode), target :: snapshot_node
      type(TransformGraphNode) :: transform_node
      type(GraphStateItem) :: empty_payload
      type(NodeRevision) :: empty_revision
      type(NodeId) :: transform_id
      real(ESMF_KIND_R4) :: fill_value
      logical :: has_fill_value
      character(:), allocatable :: msg

      msg = 'GraphBuilder: callback snapshot - Invoker item is not ' // &
           'a StateItemNode of the graph'
      node => graph%get_node(invoker_id)
      _ASSERT(associated(node), msg)
      select type (node)
      class is (StateItemNode)
         source => node%get_descriptor()
      class default
         _FAIL(msg)
      end select
      source_map => source%get_characteristics_ptr()

      snapshot_id = graph%next_node_id(_RC)
      snapshot_node = StateItemNode(snapshot_id, empty_payload, &
           empty_revision)
      link => snapshot_node%get_descriptor()
      iter = source_map%ftn_begin()
      do while (iter /= source_map%ftn_end())
         call iter%next()
         call link%set_characteristic(iter%first(), iter%second(), _RC)
      end do
      call link%take_declared_item_type_from_shape(_RC)
      call source%get_fill_value(fill_value, has_fill_value)
      if (has_fill_value) call link%set_fill_value(fill_value)
      call graph%register_node(snapshot_node, _RC)

      transform_id = graph%next_node_id(_RC)
      transform_node = TransformGraphNode(transform_id, SnapshotTransform())
      call graph%register_node(transform_node, _RC)
      call graph%bind_port(forward_id, transform_id, 'source_field', &
           invoker_id, _RC)
      call graph%bind_port(forward_id, transform_id, 'destination_field', &
           snapshot_id, _RC)
      call graph%add_dependency(forward_id, invoker_id, transform_id, _RC)
      call graph%add_dependency(forward_id, transform_id, snapshot_id, _RC)

      _RETURN(_SUCCESS)
   end function add_snapshot

   ! The put leg of each argument with a delta return that is sent back: a
   ! WeightedDeltaBackTransform in the put network from the Invoker item and
   ! its snapshot into the owner item, which it reads in place. An argument
   ! whose contract weight is bound is weighted by it: the weight the
   ! Invoker was given (its snapshot when it has one) and the owner's.
   subroutine build_delta_put_legs(graph, iface, state_binding, converted, &
        put_network_id, handler_name, caller_component_name, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(CallbackInterface), intent(in) :: iface
      type(CallbackStateBinding), target, intent(in) :: state_binding
      type(CallbackConvertedArgument), intent(in) :: converted(:)
      type(DependencyNetworkId), intent(in) :: put_network_id
      character(*), intent(in) :: handler_name, caller_component_name
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: k, w
      character(:), allocatable :: weight_name, msg
      type(NodeId) :: transform_id, weight_invoker_id
      type(NodeId), pointer :: weight_id
      type(TransformGraphNode) :: transform_node
      logical :: weighted

      do k = 1, size(converted)
         if (.not. converted(k)%delta_return) cycle
         if (.not. converted(k)%snapshot_item_id%is_valid()) cycle

         weight_name = iface%get_weight_argument_name(converted(k)%name)
         w = 0
         if (len(weight_name) > 0) then
            weight_id => state_binding%get_argument_binding(weight_name)
            if (associated(weight_id)) then
               w = find_converted(converted, weight_name)
               msg = "callback argument '" // converted(k)%name // &
                    "' of Handler '" // handler_name // &
                    "' differs from Invoker '" // caller_component_name // &
                    "', and its weight '" // weight_name // &
                    "' is not converted the same way"
               _ASSERT(w > 0, msg)
               _ASSERT(converted(w)%delta_return, msg)
            end if
         end if
         weighted = w > 0

         transform_id = graph%next_node_id(_RC)
         transform_node = TransformGraphNode(transform_id, &
              WeightedDeltaBackTransform(weighted=weighted))
         call graph%register_node(transform_node, _RC)
         call wire_input(graph, put_network_id, transform_id, 'value', &
              converted(k)%invoker_item_id, _RC)
         call wire_input(graph, put_network_id, transform_id, 'snapshot', &
              converted(k)%snapshot_item_id, _RC)
         if (weighted) then
            weight_invoker_id = converted(w)%invoker_item_id
            if (converted(w)%snapshot_item_id%is_valid()) then
               weight_invoker_id = converted(w)%snapshot_item_id
            end if
            call wire_input(graph, put_network_id, transform_id, &
                 'weight_invoker', weight_invoker_id, _RC)
            call wire_input(graph, put_network_id, transform_id, &
                 'weight_owner', converted(w)%owner_item_id, _RC)
         end if
         ! The owner is read in place: an edge to it would close a cycle.
         call graph%bind_port(put_network_id, transform_id, 'owner_in', &
              converted(k)%owner_item_id, _RC)
         call graph%bind_port(put_network_id, transform_id, 'owner_out', &
              converted(k)%owner_item_id, _RC)
         call graph%add_dependency(put_network_id, transform_id, &
              converted(k)%owner_item_id, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine build_delta_put_legs

   subroutine wire_input(graph, network_id, transform_id, port, item_id, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: transform_id, item_id
      character(*), intent(in) :: port
      integer, optional, intent(out) :: rc

      integer :: status

      call graph%bind_port(network_id, transform_id, port, item_id, _RC)
      call graph%add_dependency(network_id, item_id, transform_id, _RC)

      _RETURN(_SUCCESS)
   end subroutine wire_input

   integer function find_converted(converted, name) result(index)
      type(CallbackConvertedArgument), intent(in) :: converted(:)
      character(*), intent(in) :: name

      integer :: k

      index = 0
      do k = 1, size(converted)
         if (converted(k)%name == name) index = k
      end do
   end function find_converted

   subroutine append_converted(converted, argument)
      type(CallbackConvertedArgument), allocatable, &
           intent(inout) :: converted(:)
      type(CallbackConvertedArgument), intent(in) :: argument

      type(CallbackConvertedArgument), allocatable :: grown(:)
      integer :: k, n

      n = size(converted)
      allocate(grown(n + 1))
      do k = 1, n
         grown(k) = converted(k)
      end do
      grown(n + 1) = argument
      call move_alloc(grown, converted)
   end subroutine append_converted

   ! The Invoker's own State for one member with converted arguments: a
   ! STATE node whose members are the Invoker items, by argument name. It is
   ! filled at the first get_state; the other members are added there as
   ! aliases of the Handler's.
   function make_callback_view(graph, state_name, converted, rc) result(view_id)
      type(ComponentGraph), target, intent(inout) :: graph
      character(*), intent(in) :: state_name
      type(CallbackConvertedArgument), intent(in) :: converted(:)
      integer, optional, intent(out) :: rc
      type(NodeId) :: view_id

      integer :: status
      integer :: i
      type(ESMF_State) :: state
      type(GraphStateItem) :: payload
      type(NodeRevision) :: revision
      type(StateItemNode) :: node

      state = ESMF_StateCreate(name=state_name, _RC)
      call payload%set(state, _RC)
      do i = 1, size(converted)
         call payload%add_state_member(converted(i)%name, &
              converted(i)%invoker_item_id, _RC)
      end do
      view_id = graph%next_node_id(_RC)
      node = StateItemNode(view_id, payload, revision)
      call graph%register_node(node, _RC)

      _RETURN(_SUCCESS)
   end function make_callback_view

   ! Builds and stores every (matched member, declared method) binding for
   ! one callback collection: a CallbackStateBinding (shared by every
   ! method on the same member, since arguments/method attachments do not
   ! vary by method), then one CallbackMethodBinding per method the
   ! interface declares, stored on collection_node under
   ! callback_method_binding_key(callback_member_key(...), method_name), for an
   ! Invoker to look up a matched member's bound methods later. A member with
   ! converted arguments also gets the Invoker's own State, found through
   ! callback_view_key, and each method binding lists the converted
   ! arguments it sends back (in, inout) and pulls (out, inout).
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
      character(:), allocatable :: method_name, member_key, view_key
      type(CallbackMethodBinding) :: method_binding
      type(CallbackConvertedArgument), allocatable :: converted(:)
      type(DependencyNetworkId) :: put_network_id
      type(ComponentGraph), pointer :: graph
      type(NodeId) :: view_id
      type(AccessSpec) :: access
      integer :: i

      member_key = callback_member_key(this, src_component_name, entry)
      state_binding = build_callback_state_binding(this, src_component_name, entry, &
           expected_interface_id, iface, _RC)

      allocate(converted(0))
      call check_callback_members_compatible(this, src_component_name, caller_component_name, entry, iface, &
           state_binding, converted, put_network_id, _RC)

      if (size(converted) > 0) then
         graph => this%get_component_graph()
         view_id = make_callback_view(graph, entry%var_spec%short_name, &
              converted, _RC)
         view_key = callback_view_key(collection_node%get_node_id(), &
              member_key)
         call graph%add_reuse_entry(view_key, view_id, _RC)
      end if

      methods = iface%get_methods()
      method_iter = methods%ftn_begin()
      do while (method_iter /= methods%ftn_end())
         call method_iter%next()
         if (allocated(method_name)) deallocate(method_name)
         allocate(method_name, source=method_iter%first())

         method_binding = build_callback_method_binding(this, iface, method_name, state_binding, _RC)
         call method_binding%set_put_network_id(put_network_id)
         do i = 1, size(converted)
            if (.not. iface%find_method_access(method_name, &
                 converted(i)%name, access)) cycle
            if (access == MAPL_ACCESS_IN .or. access == MAPL_ACCESS_INOUT) then
               call method_binding%add_put(converted(i))
            end if
            if (access == MAPL_ACCESS_OUT .or. access == MAPL_ACCESS_INOUT) then
               call method_binding%add_get(converted(i))
            end if
         end do
         call collection_node%add_callback_method_binding( &
              callback_method_binding_key(member_key, method_name), &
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
