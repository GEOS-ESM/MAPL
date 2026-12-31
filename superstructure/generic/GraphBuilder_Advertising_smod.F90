#include "MAPL.h"

! Advertising: one StateItemNode per declared import/export/internal item.

submodule (mapl_GraphBuilder_mod) GraphBuilder_Advertising_smod
   use mapl_HierarchyGraph_mod, only: HierarchyGraph
   use esmf, only: operator(==), operator(/=), ESMF_STATEINTENT_INTERNAL
   use mapl_CompositeStateMaterialization_mod, only: materialize_composite
   use mapl_GraphMode_mod, only: GRAPH_MODE_REGISTRY
   use mapl_comms_mod, only: am_i_root
   use mapl_ExtensionMaterialization_mod, only: create_field_extension, &
        create_bundle_extension, create_passthrough_extension, activate_node
   use mapl_ItemClassPredicates_mod, only: is_graph_passthrough_class
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_VariableSpecVector_mod, only: VariableSpecVectorIterator, operator(/=)
   use pflogger, only: Logger
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains

   ! One StateItemNode per advertised import/export/internal
   ! item. Imports and exports are also recorded as public ports (any
   ! sibling's connect_all can reach them by name); internal items are
   ! component-private.
   module subroutine graphbuilder_advertise(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentSpec), pointer :: comp_spec
      type(ComponentGraph), pointer :: graph
      type(VariableSpecVectorIterator) :: iter
      type(VariableSpec), pointer :: var_spec

      comp_spec => this%get_component_spec()
      graph => this%get_component_graph()

      associate (e => comp_spec%var_specs%ftn_end())
         iter = comp_spec%var_specs%ftn_begin()
         do while (iter /= e)
            call iter%next()
            var_spec => iter%of()
            call warn_if_callback_unwired(this, graph, var_spec)
            call advertise_one(graph, var_spec, &
                 this%graph_mode() /= GRAPH_MODE_REGISTRY, &
                 this%graph_populates_user_states(), &
                 comp_spec%misc%activate_all_imports, &
                 comp_spec%misc%activate_all_exports, _RC)
         end do
      end associate

      _RETURN(_SUCCESS)
   end subroutine graphbuilder_advertise

   ! Legacy connections leave a callback declaration to the graph, so while
   ! the graph does not populate the user States nothing wires it. Warned once
   ! per declaration: an already-advertised one is skipped. A template
   ! declaration is never indexed under its own name, only through its
   ! expansions, so the first expansion stands in for it.
   subroutine warn_if_callback_unwired(this, graph, var_spec)
      class(OuterMetaComponent), target, intent(inout) :: this
      type(ComponentGraph), target, intent(inout) :: graph
      type(VariableSpec), intent(in) :: var_spec

      type(NodeId), pointer :: existing
      class(Logger), pointer :: lgr
      character(:), allocatable :: template_member_name, template_pattern, key
      character(:), allocatable :: msg
      type(StringVector) :: matched_items

      if (.not. var_spec%callback_interface_id%is_valid()) return
      if (this%graph_populates_user_states()) return
      key = item_key(var_spec%state_intent, var_spec%short_name)
      if (var_spec%get_template_member(template_member_name, template_pattern)) then
         matched_items = matching_internal_item_names(graph, template_pattern)
         if (matched_items%size() > 0) then
            key = item_key(var_spec%state_intent, var_spec%short_name // '_' // matched_items%of(1))
         end if
      end if
      existing => graph%get_resource_index(key)
      if (associated(existing)) return
      ! Every process wires the same, so the root's warning stands for all.
      if (.not. am_i_root()) return

      lgr => this%get_logger()
      ! Pre-concatenated: pflogger would treat '%' in the text as a format.
      msg = "callback declaration '" // var_spec%short_name // &
           "' is not wired: the graph is not populating user States, " // &
           "and the legacy connections leave callbacks to the graph; " // &
           "set 'mapl: graph_mode: graph' in the framework configuration"
      call lgr%warning(msg)
   end subroutine warn_if_callback_unwired

   ! A member declared with both an alias pattern and the template flag
   ! set (declare_member's template: true) is not itself advertised: it
   ! expands into one callback State per matching INTERNAL item, each
   ! advertised separately under its own generated name through
   ! advertise_single below. Zero matches is fine: no State is built and
   ! no error is raised. Not declared `recursive`: advertise_single never
   ! calls back into advertise_one, so each expansion's own advertise
   ! work runs in this same stack frame, one call at a time.
   module subroutine advertise_one(graph, var_spec, create_fields, &
        create_passthrough, activate_all_imports, activate_all_exports, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(VariableSpec), intent(in) :: var_spec
      logical, intent(in) :: create_fields
      logical, intent(in) :: create_passthrough
      logical, intent(in) :: activate_all_imports
      logical, intent(in) :: activate_all_exports
      integer, optional, intent(out) :: rc

      integer :: status
      character(:), allocatable :: template_member_name, template_pattern
      type(StringVector) :: matched_items
      character(:), allocatable :: matched_names(:)
      type(VariableSpec) :: clone
      integer :: i, n

      if (var_spec%get_template_member(template_member_name, &
           template_pattern)) then
         matched_items = matching_internal_item_names(graph, template_pattern)
         n = matched_items%size()
         allocate(character(MAX_CALLBACK_ARGUMENT_NAME_LEN) :: &
              matched_names(n))
         do i = 1, n
            matched_names(i) = matched_items%of(i)
         end do
         do i = 1, n
            clone = var_spec%expand_template_member(template_member_name, &
                 trim(matched_names(i)), _RC)
            call advertise_single(graph, clone, create_fields, &
                 create_passthrough, activate_all_imports, &
                 activate_all_exports, _RC)
         end do
         _RETURN(_SUCCESS)
      end if

      call advertise_single(graph, var_spec, create_fields, &
           create_passthrough, activate_all_imports, activate_all_exports, _RC)
      _RETURN(_SUCCESS)
   end subroutine advertise_one

   ! One StateItemNode for one already-concrete item (a plain declaration,
   ! or one template expansion built by advertise_one above).
   subroutine advertise_single(graph, var_spec, create_fields, &
        create_passthrough, activate_all_imports, activate_all_exports, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(VariableSpec), intent(in) :: var_spec
      logical, intent(in) :: create_fields
      logical, intent(in) :: create_passthrough
      logical, intent(in) :: activate_all_imports
      logical, intent(in) :: activate_all_exports
      integer, optional, intent(out) :: rc

      integer :: status
      character(:), allocatable :: key, leaf
      type(NodeId), pointer :: existing
      type(NodeId) :: id
      type(StateItemNode) :: node
      type(GraphStateItem) :: payload
      type(NodeRevision) :: revision
      type(PortId) :: port_id
      type(StringVector) :: member_names
      class(GraphNode), pointer :: registered_node
      type(HierarchyGraph), pointer :: hierarchy_graph
      type(StateItemDescriptor), pointer :: descriptor

      key = item_key(var_spec%state_intent, var_spec%short_name)

      ! Idempotent: an already-indexed identity already has its node.
      existing => graph%get_resource_index(key)
      if (associated(existing)) then
         _RETURN(_SUCCESS)
      end if

      ! A VariableSpec with declared members is a composite: build its
      ! node tree instead of the flat node below. Identity key, resource
      ! index and port registration apply uniformly to both cases.
      member_names = var_spec%get_member_names()
      if (member_names%size() > 0) then
         id = materialize_composite(graph, var_spec, _RC)
      else
         id = graph%next_node_id(_RC)

         ! payload/revision stay default-initialized: the item is
         ! advertised, not yet realized. Identity fields are set once
         ! here so later resolution steps read them off the node.
         node = StateItemNode(id, payload, revision, short_name=var_spec%short_name, &
              state_intent=var_spec%state_intent, is_inout_borrower=var_spec%is_inout_borrower, &
              callback_interface_id=var_spec%callback_interface_id)
         call graph%register_node(node, _RC)
      end if
      call graph%add_resource_index(key, id, _RC)

      ! Populate the node's characteristics once at advertise time, for
      ! both branches above (a composite VERTICALGRID item needs its
      ! vertical-coordinate entry too, and materialize_composite cannot
      ! derive it without the var_spec). Also (re)sets the identity
      ! fields: materialize_composite builds its top-level node without
      ! them, so a composite import/export would otherwise be invisible
      ! to for_each_matching_import. Harmless repeat for the flat branch.
      hierarchy_graph => graph%get_hierarchy_graph()
      registered_node => hierarchy_graph%get_node(id)
      _ASSERT(associated(registered_node), 'GraphBuilder: advertise_single - newly-registered node not found')
      select type (registered_node)
      class is (StateItemNode)
         call registered_node%set_short_name(var_spec%short_name)
         call registered_node%set_state_intent(var_spec%state_intent)
         call registered_node%set_is_inout_borrower(var_spec%is_inout_borrower)
         call registered_node%set_callback_interface_id(var_spec%callback_interface_id)
         ! Mutate the stored descriptor in place through a pointer, not a
         ! copy: copying a populated characteristics map can corrupt
         ! nondeterministically under gfortran -fcheck=all.
         descriptor => registered_node%get_descriptor()
         call var_spec%make_characteristics(descriptor, _RC)

         ! Legacy creates every declared item's Field or bundle (empty, not
         ! allocated) at advertise. A name with a slash (a propagated
         ! name) gets a Field named by the part after the last slash,
         ! as legacy names the Field it puts in a substate.
         if (create_fields .and. &
              member_names%size() == 0) then
            if (descriptor%get_declared_item_type() == &
                 MAPL_STATEITEM_FIELD) then
               leaf = var_spec%short_name(index(var_spec%short_name, '/', &
                    back=.true.)+1:)
               call create_field_extension(hierarchy_graph, id, leaf, _RC)
            else if (descriptor%get_declared_item_type() == &
                 MAPL_STATEITEM_VECTOR .or. &
                 (descriptor%get_declared_item_type() == &
                 MAPL_STATEITEM_BRACKET .and. &
                 var_spec%state_intent == ESMF_STATEINTENT_EXPORT)) then
               ! As a Field. A BRACKET exists only for ExtData as an export,
               ! so one declared as an import or internal gets none.
               leaf = var_spec%short_name(index(var_spec%short_name, '/', &
                    back=.true.)+1:)
               call create_bundle_extension(hierarchy_graph, id, leaf, _RC)
            else if (descriptor%get_declared_item_type() == &
                 MAPL_STATEITEM_SERVICE) then
               leaf = var_spec%short_name(index(var_spec%short_name, '/', &
                    back=.true.)+1:)
               call service_port_create_bundle(graph, id, leaf, _RC)
            else if (create_passthrough .and. is_graph_passthrough_class( &
                 descriptor%get_declared_item_type())) then
               ! Only where the graph fills the user states: elsewhere
               ! nothing would free the placeholder.
               leaf = var_spec%short_name(index(var_spec%short_name, '/', &
                    back=.true.)+1:)
               call create_passthrough_extension(hierarchy_graph, id, leaf, _RC)
            end if
            ! Gated like connection activation: only graph-owned user
            ! states hold the graph's items.
            if (create_passthrough .and. is_default_active(var_spec, &
                 activate_all_imports, activate_all_exports)) then
               call activate_node(registered_node, _RC)
            end if
         end if
      class default
         _FAIL('GraphBuilder: advertise_single - newly-registered node is not a StateItemNode')
      end select

      if (var_spec%state_intent == ESMF_STATEINTENT_IMPORT) then
         port_id = graph%next_port_id(_RC)
         call graph%add_import_port(port_id, id, _RC)
      else if (var_spec%state_intent == ESMF_STATEINTENT_EXPORT) then
         port_id = graph%next_port_id(_RC)
         call graph%add_export_port(port_id, id, _RC)
      end if
      ! INTERNAL items get no port: not visible outside the component.

      _RETURN(_SUCCESS)
   end subroutine advertise_single

   ! Legacy set_default_activation: an INTERNAL item is always wanted; an
   ! EXPORT or a non-callback IMPORT only under its activate_all_* flag.
   logical function is_default_active(var_spec, activate_all_imports, &
        activate_all_exports) result(active)
      type(VariableSpec), intent(in) :: var_spec
      logical, intent(in) :: activate_all_imports
      logical, intent(in) :: activate_all_exports

      active = .false.
      if (var_spec%state_intent == ESMF_STATEINTENT_INTERNAL) then
         active = .true.
      else if (var_spec%state_intent == ESMF_STATEINTENT_EXPORT) then
         active = activate_all_exports
      else if (var_spec%state_intent == ESMF_STATEINTENT_IMPORT) then
         active = activate_all_imports .and. &
              .not. var_spec%callback_interface_id%is_valid()
      end if
   end function is_default_active

end submodule GraphBuilder_Advertising_smod
