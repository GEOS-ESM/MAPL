#include "MAPL.h"

! Temporary, limited graph support for SERVICE items. SERVICE is being
! retired in favor of callbacks; this submodule and its hooks are deleted
! with it. Every hook in source and test code names service_port_, so
! `git grep -n service_port_` finds all of them except the two file-name
! lines marked below. The hooks:
!   - GraphBuilder.F90: the interface entries for this submodule's
!     procedures and the type-bound service_port_connect.
!   - graph/StateItemDescriptor.F90: the service_port_items attribute
!     (set_service_port_items, get_service_port_items, the copy), set by
!     record_bundle_member_attributes in VariableSpec/make_characteristics.
!   - GraphBuilder_Advertising_smod.F90 (advertise_single): every SERVICE
!     node gets its own bundle.
!   - GraphBuilder_ConnectionMatching_smod.F90 (resolve_one_pair): a
!     SERVICE pair is left to service_port_connect, with no edge.
!   - GraphBuilder_Geometry_smod.F90 (graphbuilder_harvest_deferred): a
!     SERVICE node is skipped.
!   - GraphBuilder_StatePopulation_smod.F90 (populate_one): a SERVICE node
!     puts its own bundle in both the import and the export state.
!   - OuterMetaComponent/initialize_accept_transfer.F90: calls
!     service_port_connect after the connect hook.
!   - specs/VariableSpec.F90 and VariableSpec/make_characteristics.F90:
!     make_service_port_characteristics builds the provider-side probe.
!   - CMakeLists.txt: this file's source line (not matched by the grep).
! Tests that go with it: tests/Test_GraphServicePort.pf and its line in
! tests/CMakeLists.txt (not matched by the grep); the test_service_port_*
! tests in Test_GraphBuilder_Advertising.pf and
! Test_GraphBuilderMaterializeGate.pf; the service_port_items checks in
! graph/tests/Test_RegisterNodeCopy.pf; the service_* rows of
! tests/Test_Scenarios.pf and their tests/scenarios/service_* fixtures.
!
! A SERVICE pair shares the subscriber's INTERNAL Fields in place, so a
! member must already match the provider: a different grid or vertical
! grid, an ungridded dimension, a duplicate member name or a component
! subscribing to itself is an error, never a Transform. Units and typekind
! are not compared.

submodule (mapl_GraphBuilder_mod) GraphBuilder_ServicePort_smod
   use esmf, only: ESMF_FieldBundleAdd, ESMF_FieldBundleGet, &
        ESMF_MAXSTR, ESMF_STATEINTENT_INTERNAL, ESMF_STATEITEM_FIELD
   use mapl_field_bundle_api, only: MAPL_FieldBundleCreate, &
        MAPL_FieldBundleSet
   use mapl_FieldNamedAlias_mod, only: MAPL_NamedAlias
   use mapl_enums_api, only: MAPL_FIELDBUNDLETYPE_SERVICE, &
        MAPL_STATEITEM_ALLOCATION_ACTIVE
   use mapl_GraphMode_mod, only: graph_mode, GRAPH_MODE_REGISTRY, &
        GRAPH_MODE_GRAPH
   use mapl_GeomId_mod, only: GeomId
   use mapl_StateItemDescriptor_mod, only: resolve_characteristics
   use mapl_VerticalStaggerLoc_mod, only: VERTICAL_STAGGER_NONE
   use pflogger, only: Logger
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains

   ! An empty SERVICE bundle as the node's payload, as legacy
   ! ServiceClassAspect%create makes one for the provider's export and for
   ! each subscriber's import. Marked ACTIVE, never CREATED: the paths that
   ! complete a created bundle would treat it as a VECTOR or BRACKET.
   module subroutine service_port_create_bundle(graph, node_id, name, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: status
      class(GraphNode), pointer :: node
      type(GraphStateItem), pointer :: payload
      type(ESMF_FieldBundle) :: bundle

      node => graph%get_node(node_id)
      _ASSERT(associated(node), 'service_port_create_bundle: node not found')
      select type (node)
      class is (StateItemNode)
         bundle = MAPL_FieldBundleCreate(name=name, &
              fieldBundleType=MAPL_FIELDBUNDLETYPE_SERVICE, _RC)
         call MAPL_FieldBundleSet(bundle, &
              allocation_status=MAPL_STATEITEM_ALLOCATION_ACTIVE, _RC)
         payload => node%get_payload_ptr()
         call payload%set(bundle, _RC)
      class default
         _FAIL('service_port_create_bundle: not a StateItemNode')
      end select

      _RETURN(_SUCCESS)
   end subroutine service_port_create_bundle

   ! Legacy ServiceClassAspect%add_to_state puts a SERVICE item's bundle in
   ! both the import and the export state, for provider and subscriber.
   logical module function service_port_in_both_states(graph, node_id)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id

      class(GraphNode), pointer :: node
      type(StateItemDescriptor), pointer :: descriptor

      service_port_in_both_states = .false.
      node => graph%get_node(node_id)
      if (.not. associated(node)) return
      select type (node)
      class is (StateItemNode)
         descriptor => node%get_descriptor()
         service_port_in_both_states = &
              descriptor%get_declared_item_type() == MAPL_STATEITEM_SERVICE
      end select
   end function service_port_in_both_states

   ! A SERVICE bundle's members are other components' Fields, possibly
   ! without a geom yet; there is nothing of the item's own to read back.
   logical module function service_port_skips_harvest(descriptor)
      type(StateItemDescriptor), intent(in) :: descriptor

      service_port_skips_harvest = &
           descriptor%get_declared_item_type() == MAPL_STATEITEM_SERVICE
   end function service_port_skips_harvest

   logical module function service_port_owns_pair(export_item, import_item)
      type(StateItemDescriptor), intent(in) :: export_item
      type(StateItemDescriptor), intent(in) :: import_item

      service_port_owns_pair = &
           export_item%get_declared_item_type() == MAPL_STATEITEM_SERVICE &
           .and. &
           import_item%get_declared_item_type() == MAPL_STATEITEM_SERVICE
   end function service_port_owns_pair

   ! For each SERVICE pair among this component's connections, in
   ! declaration order: adds the subscriber's items, as named aliases of its
   ! INTERNAL Fields, to the subscriber's own bundle and to the provider's.
   ! A pair that fails a check adds nothing. In GRAPH mode the failures are
   ! fatal; in BOTH mode legacy fills the States, so they are only logged.
   module subroutine graphbuilder_service_port_connect(this, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

      integer :: status
      type(StringVector) :: failures
      type(ConnectionPt) :: src_pt, dst_pt
      character(:), allocatable :: simple_source_name
      type(OuterMetaComponent), pointer :: src_meta, dst_meta
      type(ComponentGraph), pointer :: dst_graph
      character(:), allocatable :: message
      class(Logger), pointer :: lgr
      integer :: i

      _RETURN_IF(graph_mode() == GRAPH_MODE_REGISTRY)

      call for_each_connection_pair(this, connect_pair, _RC)
      _RETURN_IF(failures%size() == 0)

      if (graph_mode() == GRAPH_MODE_GRAPH) then
         message = ''
         do i = 1, int(failures%size())
            if (i > 1) message = message // new_line('a')
            message = message // 'GraphBuilder: ' // failures%of(i)
         end do
         _FAIL(message)
      end if
      lgr => this%get_logger()
      do i = 1, int(failures%size())
         call lgr%warning('GraphBuilder: ' // failures%of(i))
      end do

      _RETURN(_SUCCESS)
   contains

      subroutine connect_pair(conn, done, rc)
         class(Connection), intent(in) :: conn
         logical, intent(out) :: done
         integer, optional, intent(out) :: rc

         integer :: status
         type(ConnectionPt) :: source_pt

         done = .false.
         src_pt = conn%get_source()
         dst_pt = conn%get_destination()
         if (allocated(simple_source_name)) deallocate(simple_source_name)
         select type (conn)
         class is (SimpleConnection)
            source_pt = conn%get_source()
            simple_source_name = source_pt%get_esmf_name()
         end select

         src_meta => resolve_qualified_component(this, &
              src_pt%component_name, _RC)
         dst_meta => resolve_qualified_component(this, &
              dst_pt%component_name, _RC)
         dst_graph => dst_meta%get_component_graph()
         call for_each_matching_import(dst_graph, dst_pt, connect_one, _RC)

         _RETURN(_SUCCESS)
      end subroutine connect_pair

      subroutine connect_one(dst_node, rc)
         class(StateItemNode), target, intent(in) :: dst_node
         integer, optional, intent(out) :: rc

         integer :: status
         type(StateItemDescriptor), pointer :: import_item
         type(NodeId) :: export_node_id, import_node_id
         class(StateItemNode), pointer :: export_node
         type(ComponentGraph), pointer :: this_graph
         type(NodeId), pointer :: done_marker
         character(:), allocatable :: source_name, label, pair_key
         type(ESMF_FieldBundle) :: provider_bundle, subscriber_bundle
         type(ESMF_Field), allocatable :: members(:)
         type(StringVector) :: items
         logical :: has_export, is_service
         integer :: n_failures, k

         import_item => dst_node%get_descriptor()
         is_service = &
              import_item%get_declared_item_type() == MAPL_STATEITEM_SERVICE
         _RETURN_UNLESS(is_service)

         source_name = dst_node%get_short_name()
         if (allocated(simple_source_name)) source_name = simple_source_name
         has_export = find_export_node_id(this, src_pt%component_name, &
              source_name, export_node_id, export_node, _RC)
         _RETURN_UNLESS(has_export)
         is_service = service_port_owns_pair(export_node%get_descriptor(), &
              import_item)
         _RETURN_UNLESS(is_service)

         ! ACCEPT_TRANSFER may run more than once; a pair is wired only once.
         ! A reuse-index key: the settled-import record of ordinary
         ! resolution cannot serve, resolve_one_pair has already set it.
         import_node_id = dst_node%get_node_id()
         this_graph => this%get_component_graph()
         pair_key = 'SERVICE_PAIR:' // export_node_id%to_string() // '|' // &
              import_node_id%to_string()
         done_marker => this_graph%get_reuse_entry(pair_key, _RC)
         _RETURN_IF(associated(done_marker))
         call this_graph%add_reuse_entry(pair_key, import_node_id, _RC)

         label = 'service ' // src_pt%component_name // ':' // &
              source_name // ': '
         if (associated(src_meta, dst_meta)) then
            call failures%push_back(label // dst_pt%component_name // &
                 ' subscribes to its own service')
            _RETURN(_SUCCESS)
         end if

         call get_node_bundle(export_node, provider_bundle, _RC)
         call get_node_bundle(dst_node, subscriber_bundle, _RC)

         items = import_item%get_service_port_items()
         n_failures = int(failures%size())
         call gather_members(src_meta, dst_meta, dst_pt%component_name, items, &
              provider_bundle, label, members, failures, _RC)
         _RETURN_IF(int(failures%size()) > n_failures)

         do k = 1, size(members)
            call add_member(subscriber_bundle, members(k), items%of(k), _RC)
            call add_member(provider_bundle, members(k), items%of(k), _RC)
         end do

         _RETURN(_SUCCESS)
      end subroutine connect_one

   end subroutine graphbuilder_service_port_connect

   ! The INTERNAL Field behind each item of a subscriber, checked against
   ! the provider component's grid and vertical grid. Every failed check is
   ! appended to failures; members is complete only when none was added.
   subroutine gather_members(provider_meta, subscriber_meta, subscriber_name, &
        items, provider_bundle, label, members, failures, rc)
      type(OuterMetaComponent), pointer, intent(in) :: provider_meta
      type(OuterMetaComponent), pointer, intent(in) :: subscriber_meta
      character(*), intent(in) :: subscriber_name
      type(StringVector), intent(in) :: items
      type(ESMF_FieldBundle), intent(in) :: provider_bundle
      character(*), intent(in) :: label
      type(ESMF_Field), allocatable, intent(out) :: members(:)
      type(StringVector), intent(inout) :: failures
      integer, optional, intent(out) :: rc

      integer :: status, k, n_items
      type(StateItemDescriptor) :: probe_descriptor
      type(StateItemCharacteristicMap) :: probe_map
      type(StringVector) :: taken
      character(:), allocatable :: item, member_label
      type(ComponentGraph), pointer :: subscriber_graph
      type(NodeId), pointer :: member_id
      class(GraphNode), pointer :: member_node
      type(ESMF_Field) :: field
      logical :: found
      character(:), allocatable :: message

      call make_provider_probe(provider_meta, probe_descriptor, _RC)
      probe_map = probe_descriptor%get_characteristics()
      call get_member_names(provider_bundle, taken, _RC)
      subscriber_graph => subscriber_meta%get_component_graph()

      n_items = int(items%size())
      allocate(members(n_items))
      do k = 1, n_items
         item = items%of(k)
         member_label = label // "member '" // item // "' of " // &
              subscriber_name
         if (contains_name(taken, item)) then
            call failures%push_back(label // "two members named '" // &
                 item // "'")
            cycle
         end if
         call taken%push_back(item)

         member_id => subscriber_graph%get_resource_index( &
              item_key(ESMF_STATEINTENT_INTERNAL, item))
         if (.not. associated(member_id)) then
            call failures%push_back(member_label // &
                 ' is not an INTERNAL item')
            cycle
         end if
         member_node => subscriber_graph%get_node(member_id)
         message = 'gather_members: member node not found: ' // item
         _ASSERT(associated(member_node), message)
         select type (member_node)
         class is (StateItemNode)
            call check_member(member_node, probe_map, member_label, &
                 failures, _RC)
            call get_node_field(member_node, field, found, _RC)
            if (.not. found) then
               call failures%push_back(member_label // ' has no Field')
               cycle
            end if
            members(k) = field
         class default
            _FAIL('gather_members: member is not a StateItemNode: ' // item)
         end select
      end do

      _RETURN(_SUCCESS)
   end subroutine gather_members

   ! The provider's side of the comparison: its component's grid and
   ! vertical grid, and no ungridded dimensions. Built from a probe spec, so
   ! no characteristic is named here.
   subroutine make_provider_probe(provider_meta, probe_descriptor, rc)
      type(OuterMetaComponent), pointer, intent(in) :: provider_meta
      type(StateItemDescriptor), intent(inout) :: probe_descriptor
      integer, optional, intent(out) :: rc

      integer :: status
      type(VariableSpec) :: probe
      type(GeomId) :: geom_id
      class(VerticalGrid), pointer :: vertical_grid

      probe%state_intent = ESMF_STATEINTENT_IMPORT
      probe%short_name = 'service_provider_probe'
      probe%itemType = MAPL_STATEITEM_FIELD
      if (provider_meta%has_geom()) then
         probe%geom = provider_meta%get_geom(_RC)
         geom_id = provider_meta%get_geom_id()
         if (geom_id%is_assigned()) probe%geom_id = geom_id
      else
         probe%mirror_geom = .true.
      end if
      vertical_grid => provider_meta%get_vertical_grid()
      if (associated(vertical_grid)) then
         allocate(probe%vertical_grid, source=vertical_grid)
      else
         probe%vertical_stagger = VERTICAL_STAGGER_NONE
      end if

      call probe%make_service_port_characteristics(probe_descriptor, _RC)

      _RETURN(_SUCCESS)
   end subroutine make_provider_probe

   ! A member differing from the probe in any kind both carry is a failure:
   ! nothing converts between them.
   subroutine check_member(member_node, probe_map, member_label, failures, rc)
      class(StateItemNode), target, intent(in) :: member_node
      type(StateItemCharacteristicMap), target, intent(in) :: probe_map
      character(*), intent(in) :: member_label
      type(StringVector), intent(inout) :: failures
      integer, optional, intent(out) :: rc

      integer :: status, i
      type(StateItemDescriptor), pointer :: member_descriptor
      type(StateItemCharacteristicMap) :: member_map
      type(StateItemCharacteristicKind), allocatable :: mismatched(:)
      type(StateItemCharacteristicKind), allocatable :: adopted(:)
      character(:), allocatable :: conflict, kinds
      character(*), parameter :: RULE = '; a service member must be on ' // &
           "the provider's grid and vertical grid, with no ungridded " // &
           'dimensions (no transforms)'
      logical :: waiting

      member_descriptor => member_node%get_descriptor()
      member_map = member_descriptor%get_characteristics()
      waiting = .false.
      call resolve_characteristics(member_map, probe_map, &
           MAPL_STATEITEM_FIELD, mismatched, adopted, conflict, rc=status, &
           waiting=waiting)
      _VERIFY(status)

      if (size(mismatched) > 0) then
         kinds = ''
         do i = 1, size(mismatched)
            if (i > 1) kinds = kinds // ', '
            kinds = kinds // mismatched(i)%to_string()
         end do
         call failures%push_back(member_label // &
              ' differs from the provider in ' // kinds // RULE)
      else if (conflict /= '') then
         call failures%push_back(member_label // ': ' // conflict // RULE)
      else if (waiting) then
         call failures%push_back(member_label // &
              ' is still unresolved (DEFERRED)')
      end if

      _RETURN(_SUCCESS)
   end subroutine check_member

   subroutine get_node_bundle(node, bundle, rc)
      class(StateItemNode), target, intent(in) :: node
      type(ESMF_FieldBundle), intent(out) :: bundle
      integer, optional, intent(out) :: rc

      integer :: status
      type(GraphStateItem), pointer :: payload

      payload => node%get_payload_ptr()
      bundle = payload%get_field_bundle(_RC)

      _RETURN(_SUCCESS)
   end subroutine get_node_bundle

   subroutine get_node_field(node, field, found, rc)
      class(StateItemNode), target, intent(in) :: node
      type(ESMF_Field), intent(out) :: field
      logical, intent(out) :: found
      integer, optional, intent(out) :: rc

      integer :: status
      type(GraphStateItem), pointer :: payload
      type(ESMF_StateItem_Flag) :: item_kind

      payload => node%get_payload_ptr()
      item_kind = payload%itemType(_RC)
      found = (item_kind == ESMF_STATEITEM_FIELD)
      if (found) field = payload%get_field(_RC)

      _RETURN(_SUCCESS)
   end subroutine get_node_field

   subroutine get_member_names(bundle, names, rc)
      type(ESMF_FieldBundle), intent(in) :: bundle
      type(StringVector), intent(out) :: names
      integer, optional, intent(out) :: rc

      integer :: status, n, i
      character(ESMF_MAXSTR), allocatable :: name_list(:)

      call ESMF_FieldBundleGet(bundle, fieldCount=n, _RC)
      allocate(name_list(n))
      if (n > 0) call ESMF_FieldBundleGet(bundle, fieldNameList=name_list, _RC)
      do i = 1, n
         call names%push_back(trim(name_list(i)))
      end do

      _RETURN(_SUCCESS)
   end subroutine get_member_names

   logical function contains_name(names, name)
      type(StringVector), intent(in) :: names
      character(*), intent(in) :: name

      integer :: i

      contains_name = .false.
      do i = 1, int(names%size())
         if (names%of(i) == name) then
            contains_name = .true.
            return
         end if
      end do
   end function contains_name

   ! A named alias per bundle, as legacy FieldClassAspect%add_to_bundle.
   subroutine add_member(bundle, field, name, rc)
      type(ESMF_FieldBundle), intent(inout) :: bundle
      type(ESMF_Field), intent(in) :: field
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_Field) :: alias

      alias = MAPL_NamedAlias(field, name=name, _RC)
      call ESMF_FieldBundleAdd(bundle, [alias], multiflag=.true., _RC)

      _RETURN(_SUCCESS)
   end subroutine add_member

end submodule GraphBuilder_ServicePort_smod
