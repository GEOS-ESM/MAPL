#include "MAPL.h"

! Items that outside code supplies or reads: an ESMF application such as a
! NUOPC model fills a component's declared imports and reads its exports.
!
! Part of the GraphBuilder layer (the only layer that may use both the graph
! core and OuterMetaComponent), as a separate module that uses only the
! public interfaces of GraphBuilder, the graph core and OuterMetaComponent.
! It adds no node kind: an item that outside code writes is the ordinary
! declared import, with no producer in the graph.
!
! Two levels:
!   - per item, on an OuterMetaComponent: wire_to_same_name_imports,
!     mark_external_import_updated, complete_external_export;
!   - per component, on its outer GridComp, with only ESMF types and string
!     names in the interface (exported through mapl_generic_api): the
!     boundary's Field names, metadata and Fields, connecting it, and
!     recording that outside code wrote the imports.
!
! The boundary is the component's declared Field imports and exports and
! its re-exports. An export port with a qualified name (<child>/<name>) is a
! descendant's export passed up and is not part of it. A descendant's
! import that nothing inside provides and the component did not declare is
! an error: outside code would otherwise supply it silently.
module mapl_GraphBuilderExternal_mod
   use esmf
   use mapl_OuterMetaComponent_mod, only: OuterMetaComponent, get_outer_meta
   use mapl_GraphBuilder_mod, only: item_key
   use mapl_ComponentGraph_mod, only: ComponentGraph
   use mapl_DependencyNetwork_mod, only: DependencyNetwork
   use mapl_DependencyNetworkId_mod, only: DependencyNetworkId
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_StateItemNode_mod, only: StateItemNode
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_NodeId_mod, only: NodeId, operator(==)
   use mapl_PortIdNodeIdMap_mod, only: PortIdNodeIdMap, PortIdNodeIdMapIterator, operator(/=)
   use mapl_StateItemDescriptor_mod, only: StateItemDescriptor, resolve_descriptors
   use mapl_StateItemCharacteristic_mod, only: StateItemCharacteristic
   use mapl_StateItemCharacteristicKind_mod, only: StateItemCharacteristicKind
   use mapl_StateItemCharacteristicKind_mod, only: STANDARD_NAME_CHARACTERISTIC_KIND
   use mapl_StateItemCharacteristicKind_mod, only: PHYSICAL_UNITS_CHARACTERISTIC_KIND
   use mapl_StandardNameCharacteristic_mod, only: StandardNameCharacteristic, UNKNOWN_STANDARD_NAME
   use mapl_PhysicalUnitsCharacteristic_mod, only: PhysicalUnitsCharacteristic
   use mapl_ExtensionResolution_mod, only: find_or_build_extension_chain, materialize_extensions_enabled
   use mapl_ExtensionMaterialization_mod, only: materialize_field_extension
   use mapl_GraphMode_mod, only: graph_mode, GRAPH_MODE_REGISTRY
   use mapl_StateItem_mod, only: MAPL_STATEITEM_FIELD
   use mapl_FieldNamedAlias_mod, only: MAPL_NamedAlias
   use mapl_GriddedComponentDriver_mod, only: GriddedComponentDriver
   use gFTL2_StringVector, only: StringVector
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: wire_to_same_name_imports
   public :: mark_external_import_updated
   public :: complete_external_export

   public :: ExternalGetFieldNames
   public :: ExternalGetFieldMetadata
   public :: ExternalGetField
   public :: ExternalHasGeom
   public :: ExternalConnect
   public :: ExternalMarkImportsUpdated

contains

   ! -- per item -----------------------------------------------------------

   ! For every import of a descendant that has the name item_name and is not
   ! provided from inside (the component's import-port table mirrors exactly
   ! those), adds the edge from this component's own declared import: direct
   ! when the two match, through an extension chain when a characteristic
   ! differs. Run it after geometry is known, so that no characteristic is
   ! still deferred, and before the accept phase, which fills the descendants'
   ! states. Repeating it changes nothing.
   !
   ! Outside the registry graph mode it also gives the declared import a
   ! complete Field, first: a descendant's state takes its Field from a
   ! producer only once that Field is complete, and a Field that is only
   ! created is no producer, so without this a descendant keeps a Field of
   ! its own that outside code never writes.
   subroutine wire_to_same_name_imports(meta, item_name, rc)
      class(OuterMetaComponent), target, intent(inout) :: meta
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(NodeId) :: source_id
      type(NodeId), allocatable :: member_ids(:)
      type(StateItemDescriptor), pointer :: source_item
      type(DependencyNetworkId) :: net_id
      integer :: i

      graph => meta%get_component_graph()
      source_id = declared_import(graph, item_name, _RC)
      source_item => descriptor_of(graph, source_id, _RC)
      _ASSERT(source_item%get_declared_item_type() == MAPL_STATEITEM_FIELD, 'External import is not a Field: ' // item_name)
      call complete_field(graph, source_id, source_item, item_name, _RC)

      member_ids = same_name_import_ids(graph, source_id, item_name)
      net_id = graph%get_forward_network_id()
      do i = 1, size(member_ids)
         call wire_member(graph, net_id, source_id, source_item, member_ids(i), item_name, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine wire_to_same_name_imports

   ! Records that outside code has written the declared import, so that work
   ! downstream of it (an extension chain to a descendant's import) is stale
   ! until it runs again. The import must have no producer in the graph: a
   ! second writer would overwrite what outside code wrote.
   subroutine mark_external_import_updated(meta, item_name, rc)
      class(OuterMetaComponent), target, intent(inout) :: meta
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(NodeId) :: source_id
      type(DependencyNetwork), pointer :: net
      class(GraphNode), pointer :: node

      graph => meta%get_component_graph()
      source_id = declared_import(graph, item_name, _RC)

      net => graph%get_network(graph%get_forward_network_id())
      _ASSERT(associated(net), 'External import: forward network not found')
      _ASSERT(.not. net%has_predecessors(source_id), 'External import also has a producer in the graph: ' // item_name)

      node => graph%get_node(source_id)
      _ASSERT(associated(node), 'External import: node not found')
      select type (node)
      class is (StateItemNode)
         call node%advance_revision(_RC)
      class default
         _FAIL('External import is not a state item: ' // item_name)
      end select

      _RETURN(_SUCCESS)
   end subroutine mark_external_import_updated

   ! Gives the export named item_name, one of this component's own or a
   ! re-export of a descendant's (the name is that of the export port), a
   ! complete Field. A descendant's export is completed where it is: the
   ! user component writes to that Field. An export that something in the
   ! graph consumes is completed when its connection resolves; one that only
   ! outside code reads has no consumer, so nothing else completes it. Needs
   ! the geometry, so run it after geometry is known, and before the accept
   ! phase. Nothing is created in the registry graph mode.
   !
   ! Outside code is the export's consumer, so the export is marked as
   ! subscribed: the freeze check then covers it as it covers an export
   ! that a connection pairs with an import.
   subroutine complete_external_export(meta, item_name, rc)
      class(OuterMetaComponent), target, intent(inout) :: meta
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(NodeId) :: node_id
      type(StateItemDescriptor), pointer :: item
      class(GraphNode), pointer :: node

      graph => meta%get_component_graph()
      node_id = export_port_node(graph, item_name, _RC)
      item => descriptor_of(graph, node_id, _RC)
      _ASSERT(item%get_declared_item_type() == MAPL_STATEITEM_FIELD, 'External export is not a Field: ' // item_name)

      node => graph%get_node(node_id)
      select type (node)
      class is (StateItemNode)
         call node%set_has_subscribers()
      end select

      call complete_field(graph, node_id, item, item_name, _RC)

      _RETURN(_SUCCESS)
   end subroutine complete_external_export

   ! -- per component (public API) -----------------------------------------

   ! Names of the boundary Field items of one intent. For imports, fails if a
   ! descendant needs an import that nothing inside provides and the
   ! component did not declare.
   subroutine ExternalGetFieldNames(gridcomp, state_intent, names, rc)
      type(ESMF_GridComp), intent(inout) :: gridcomp
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      type(StringVector), intent(out) :: names
      integer, optional, intent(out) :: rc

      integer :: status
      type(OuterMetaComponent), pointer :: meta

      meta => get_outer_meta(gridcomp, _RC)
      names = boundary_field_names(meta, state_intent, _RC)

      _RETURN(_SUCCESS)
   end subroutine ExternalGetFieldNames

   ! The standard name (the item name if none was declared) and units ('' if
   ! none) of a boundary item.
   subroutine ExternalGetFieldMetadata(gridcomp, state_intent, name, standard_name, units, rc)
      type(ESMF_GridComp), intent(inout) :: gridcomp
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: name
      character(:), allocatable, intent(out) :: standard_name
      character(:), allocatable, intent(out) :: units
      integer, optional, intent(out) :: rc

      integer :: status
      type(OuterMetaComponent), pointer :: meta
      type(ComponentGraph), pointer :: graph
      type(StateItemDescriptor), pointer :: item
      type(NodeId) :: node_id

      meta => get_outer_meta(gridcomp, _RC)
      graph => meta%get_component_graph()
      node_id = boundary_node(graph, state_intent, name, _RC)
      item => descriptor_of(graph, node_id, _RC)
      call get_metadata(item, name, standard_name, units, _RC)

      _RETURN(_SUCCESS)
   end subroutine ExternalGetFieldMetadata

   ! The Field of a boundary item, under the item's boundary name (the
   ! re-export's name for a re-export). The memory is the component's: what
   ! outside code writes to an import's Field is what the component reads.
   ! Complete only after ExternalConnect and the accept phases.
   subroutine ExternalGetField(gridcomp, state_intent, name, field, rc)
      type(ESMF_GridComp), intent(inout) :: gridcomp
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: name
      type(ESMF_Field), intent(out) :: field
      integer, optional, intent(out) :: rc

      integer :: status
      type(OuterMetaComponent), pointer :: meta
      type(ComponentGraph), pointer :: graph
      type(NodeId) :: node_id
      class(GraphNode), pointer :: node
      type(GraphStateItem) :: payload

      meta => get_outer_meta(gridcomp, _RC)
      graph => meta%get_component_graph()
      node_id = boundary_node(graph, state_intent, name, _RC)
      node => graph%get_node(node_id)
      _ASSERT(associated(node), 'External boundary: node not found for ' // name)
      select type (node)
      class is (StateItemNode)
         payload = node%get_payload()
         field = payload%get_field(_RC)
         field = MAPL_NamedAlias(field, name=name, _RC)
      class default
         _FAIL('External boundary: not a state item: ' // name)
      end select

      _RETURN(_SUCCESS)
   end subroutine ExternalGetField

   logical function ExternalHasGeom(gridcomp, rc) result(has_geom)
      type(ESMF_GridComp), intent(inout) :: gridcomp
      integer, optional, intent(out) :: rc

      integer :: status
      type(OuterMetaComponent), pointer :: meta

      has_geom = .false.
      meta => get_outer_meta(gridcomp, _RC)
      has_geom = meta%has_geom()

      _RETURN(_SUCCESS)
   end function ExternalHasGeom

   ! Wires every boundary import to the same-name imports of descendants and
   ! completes every boundary export. Run after geometry is known and before
   ! the first accept phase (between the first REALIZE_PROVIDED and
   ! ACCEPT_TRANSFER).
   subroutine ExternalConnect(gridcomp, rc)
      type(ESMF_GridComp), intent(inout) :: gridcomp
      integer, optional, intent(out) :: rc

      integer :: status
      type(OuterMetaComponent), pointer :: meta
      type(StringVector) :: names
      integer :: i

      meta => get_outer_meta(gridcomp, _RC)
      names = boundary_field_names(meta, ESMF_STATEINTENT_IMPORT, _RC)
      do i = 1, names%size()
         call wire_to_same_name_imports(meta, names%of(i), _RC)
      end do
      names = boundary_field_names(meta, ESMF_STATEINTENT_EXPORT, _RC)
      do i = 1, names%size()
         call complete_external_export(meta, names%of(i), _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine ExternalConnect

   ! Outside code has written every boundary import: work downstream of them
   ! runs again at the component's next pull (before its user run).
   subroutine ExternalMarkImportsUpdated(gridcomp, rc)
      type(ESMF_GridComp), intent(inout) :: gridcomp
      integer, optional, intent(out) :: rc

      integer :: status
      type(OuterMetaComponent), pointer :: meta
      type(StringVector) :: names
      integer :: i

      meta => get_outer_meta(gridcomp, _RC)
      names = boundary_field_names(meta, ESMF_STATEINTENT_IMPORT, _RC)
      do i = 1, names%size()
         call mark_external_import_updated(meta, names%of(i), _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine ExternalMarkImportsUpdated

   ! -- helpers ------------------------------------------------------------

   function boundary_field_names(meta, state_intent, rc) result(names)
      type(StringVector) :: names
      class(OuterMetaComponent), target, intent(inout) :: meta
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: is_import
      type(ComponentGraph), pointer :: graph
      type(PortIdNodeIdMap) :: ports
      type(PortIdNodeIdMapIterator) :: iter
      type(NodeId) :: node_id
      type(NodeId), pointer :: declared_id
      class(GraphNode), pointer :: node
      type(StateItemDescriptor), pointer :: item
      character(:), allocatable :: name, msg

      is_import = (state_intent == ESMF_STATEINTENT_IMPORT)
      graph => meta%get_component_graph()
      if (is_import) then
         ports = graph%get_import_ports()
      else
         ports = graph%get_export_ports()
      end if

      associate (e => ports%ftn_end())
         iter = ports%ftn_begin()
         do while (iter /= e)
            call iter%next()
            node_id = iter%second()
            node => graph%get_node(node_id)
            _ASSERT(associated(node), 'External boundary: a port refers to a node that does not exist')
            select type (node)
            class is (StateItemNode)
               if (is_import) then
                  name = node%get_short_name()
                  if (.not. graph%owns_node(node_id)) then
                     declared_id => graph%get_resource_index(item_key(ESMF_STATEINTENT_IMPORT, name))
                     msg = 'Unsatisfied import <' // name // '> is needed by a child of <' // &
                          user_name(meta) // '> but is not provided within the hierarchy and is not ' // &
                          'declared by it. Declare it as an import of the top-level MAPL component.'
                     _ASSERT(associated(declared_id), msg)
                     cycle
                  end if
               else
                  name = graph%get_export_port_name(iter%first())
                  if (index(name, '/') > 0) cycle
               end if
               item => node%get_descriptor()
               if (.not. (item%get_declared_item_type() == MAPL_STATEITEM_FIELD)) cycle
               call names%push_back(name)
            end select
         end do
      end associate

      _RETURN(_SUCCESS)
   end function boundary_field_names

   function user_name(meta) result(name)
      character(:), allocatable :: name
      class(OuterMetaComponent), target, intent(in) :: meta

      class(GriddedComponentDriver), pointer :: driver

      driver => meta%get_user_gc_driver()
      name = driver%get_name()
   end function user_name

   function boundary_node(graph, state_intent, name, rc) result(node_id)
      type(NodeId) :: node_id
      type(ComponentGraph), target, intent(in) :: graph
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: status

      if (state_intent == ESMF_STATEINTENT_IMPORT) then
         node_id = declared_import(graph, name, _RC)
      else
         node_id = export_port_node(graph, name, _RC)
      end if

      _RETURN(_SUCCESS)
   end function boundary_node

   function declared_import(graph, item_name, rc) result(node_id)
      type(NodeId) :: node_id
      type(ComponentGraph), target, intent(in) :: graph
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      type(NodeId), pointer :: found

      found => graph%get_resource_index(item_key(ESMF_STATEINTENT_IMPORT, item_name))
      _ASSERT(associated(found), 'This component declares no import named ' // item_name)
      node_id = found

      _RETURN(_SUCCESS)
   end function declared_import

   function export_port_node(graph, item_name, rc) result(node_id)
      type(NodeId) :: node_id
      type(ComponentGraph), target, intent(in) :: graph
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      type(PortIdNodeIdMap), target :: export_ports
      type(PortIdNodeIdMapIterator) :: iter
      logical :: found

      found = .false.
      export_ports = graph%get_export_ports()
      associate (e => export_ports%ftn_end())
         iter = export_ports%ftn_begin()
         do while (iter /= e)
            call iter%next()
            if (graph%get_export_port_name(iter%first()) == item_name) then
               node_id = iter%second()
               found = .true.
               exit
            end if
         end do
      end associate
      _ASSERT(found, 'This component has no export named ' // item_name)

      _RETURN(_SUCCESS)
   end function export_port_node

   function descriptor_of(graph, node_id, rc) result(item)
      type(StateItemDescriptor), pointer :: item
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc

      class(GraphNode), pointer :: node

      item => null()
      node => graph%get_node(node_id)
      _ASSERT(associated(node), 'External item: node not found')
      select type (node)
      class is (StateItemNode)
         item => node%get_descriptor()
      class default
         _FAIL('External item: not a state item')
      end select

      _RETURN(_SUCCESS)
   end function descriptor_of

   ! Completes a Field item's payload from its descriptor (a no-op if it is
   ! already complete). Nothing is created in the registry graph mode.
   subroutine complete_field(graph, node_id, item, name, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(NodeId), intent(in) :: node_id
      type(StateItemDescriptor), intent(in) :: item
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: status
      type(StateItemCharacteristicKind), allocatable :: incomplete(:)

      _RETURN_IF(graph_mode() == GRAPH_MODE_REGISTRY)
      incomplete = item%get_incomplete_kinds()
      if (size(incomplete) > 0) then
         _FAIL('No Field can be created for ' // name // ': ' // incomplete(1)%to_string() // ' is not known')
      end if
      call materialize_field_extension(graph, node_id, name=name, with_members=.true., _RC)

      _RETURN(_SUCCESS)
   end subroutine complete_field

   ! The imports in the component's import-port table named item_name other
   ! than its own declared one. The table holds the component's own imports
   ! and the mirrored unresolved imports of its descendants.
   function same_name_import_ids(graph, source_id, item_name) result(ids)
      type(NodeId), allocatable :: ids(:)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: source_id
      character(*), intent(in) :: item_name

      type(PortIdNodeIdMap), target :: import_ports
      type(PortIdNodeIdMapIterator) :: iter
      type(NodeId) :: candidate_id
      class(GraphNode), pointer :: node

      allocate(ids(0))
      import_ports = graph%get_import_ports()
      associate (e => import_ports%ftn_end())
         iter = import_ports%ftn_begin()
         do while (iter /= e)
            call iter%next()
            candidate_id = iter%second()
            if (candidate_id == source_id) cycle
            node => graph%get_node(candidate_id)
            if (.not. associated(node)) cycle
            select type (node)
            class is (StateItemNode)
               if (.not. node%has_short_name()) cycle
               if (node%get_short_name() /= item_name) cycle
               if (.not. (node%get_state_intent() == ESMF_STATEINTENT_IMPORT)) cycle
               ids = [ids, candidate_id]
            end select
         end do
      end associate
   end function same_name_import_ids

   subroutine wire_member(graph, net_id, source_id, source_item, member_id, item_name, rc)
      type(ComponentGraph), target, intent(inout) :: graph
      type(DependencyNetworkId), intent(in) :: net_id
      type(NodeId), intent(in) :: source_id
      type(StateItemDescriptor), intent(in) :: source_item
      type(NodeId), intent(in) :: member_id
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      integer :: status
      type(StateItemDescriptor), pointer :: member_item, link_item
      type(StateItemCharacteristicKind), allocatable :: mismatched(:)
      character(:), allocatable :: conflict, unsupported, producer
      logical :: waiting
      type(NodeId) :: final_id
      type(NodeId), allocatable :: intermediate_ids(:)
      character(:), allocatable :: prefix
      integer :: i

      prefix = 'Import ' // item_name // ' of a descendant '
      member_item => descriptor_of(graph, member_id, _RC)
      _ASSERT(member_item%get_declared_item_type() == MAPL_STATEITEM_FIELD, prefix // 'is not a Field')

      call resolve_descriptors(source_item, member_item, mismatched, conflict, rc=status, waiting=waiting)
      _VERIFY(status)
      _ASSERT(conflict == '', prefix // 'conflicts with the external import: ' // conflict)
      _ASSERT(.not. waiting, prefix // 'has a characteristic still deferred; wire after geometry is set')

      if (size(mismatched) == 0) then
         final_id = source_id
      else
         call find_or_build_extension_chain(graph, net_id, source_id, source_item%get_characteristics(), &
              member_item%get_characteristics(), mismatched, final_id, intermediate_ids, unsupported, &
              conflict=conflict, _RC)
         _ASSERT(conflict == '', prefix // 'cannot be converted from the external import: ' // conflict)
         _ASSERT(unsupported == '', prefix // 'needs a conversion that is not supported: ' // unsupported)
         if (materialize_extensions_enabled()) then
            do i = 1, size(intermediate_ids)
               link_item => descriptor_of(graph, intermediate_ids(i), _RC)
               _ASSERT(link_item%get_declared_item_type() == MAPL_STATEITEM_FIELD, prefix // 'needs a conversion step that is not a Field')
               call complete_field(graph, intermediate_ids(i), link_item, item_name, _RC)
            end do
         end if
      end if

      producer = graph%forward_producer_conflict(final_id, member_id)
      _ASSERT(producer == '', prefix // 'already has a producer')
      call graph%add_dependency(net_id, final_id, member_id, _RC)

      _RETURN(_SUCCESS)
   end subroutine wire_member

   ! NUOPC and similar couplers accept an empty units string; without a
   ! declared standard name the item name is used.
   subroutine get_metadata(item, name, standard_name, units, rc)
      type(StateItemDescriptor), intent(in) :: item
      character(*), intent(in) :: name
      character(:), allocatable, intent(out) :: standard_name
      character(:), allocatable, intent(out) :: units
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemCharacteristic), allocatable :: characteristic

      standard_name = name
      units = ''

      if (item%has_characteristic(STANDARD_NAME_CHARACTERISTIC_KIND)) then
         call item%get_characteristic(STANDARD_NAME_CHARACTERISTIC_KIND, characteristic, _RC)
         select type (characteristic)
         type is (StandardNameCharacteristic)
            standard_name = characteristic%get_standard_name()
            if (standard_name == '' .or. standard_name == UNKNOWN_STANDARD_NAME) standard_name = name
         end select
      end if

      if (item%has_characteristic(PHYSICAL_UNITS_CHARACTERISTIC_KIND)) then
         call item%get_characteristic(PHYSICAL_UNITS_CHARACTERISTIC_KIND, characteristic, _RC)
         select type (characteristic)
         type is (PhysicalUnitsCharacteristic)
            units = characteristic%get_units()
         end select
      end if

      _RETURN(_SUCCESS)
   end subroutine get_metadata

end module mapl_GraphBuilderExternal_mod
