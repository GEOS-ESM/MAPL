#include "MAPL.h"

! Imports that outside code writes. A component declares an import in its
! YAML as for any other; outside code (a coupler, for example) fills its Field.
! The graph has to give the same data to every same-name import of the
! descendants, which nothing else provides, and to know when the data changed.
!
! Nothing here names the outside code: GraphBuilder sees an import node whose
! producer is not in the graph.
submodule (mapl_GraphBuilder_mod) GraphBuilder_External_smod
   use esmf, only: operator(==)
   use mapl_DependencyNetwork_mod, only: DependencyNetwork
   use mapl_DependencyNetworkId_mod, only: DependencyNetworkId
   use mapl_ExtensionResolution_mod, only: find_or_build_extension_chain, materialize_extensions_enabled
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_PortIdNodeIdMap_mod, only: PortIdNodeIdMap, PortIdNodeIdMapIterator, operator(/=)
   use mapl_StateItemCharacteristicKind_mod, only: StateItemCharacteristicKind
   use mapl_StateItemDescriptor_mod, only: resolve_descriptors
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains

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
   module subroutine graphbuilder_wire_to_same_name_imports(this, item_name, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(NodeId) :: source_id
      type(NodeId), allocatable :: member_ids(:)
      type(StateItemDescriptor), pointer :: source_item
      type(DependencyNetworkId) :: net_id
      character(:), allocatable :: failure
      integer :: i

      graph => this%get_component_graph()
      source_id = declared_import(graph, item_name, _RC)
      source_item => mutable_descriptor(graph, source_id, _RC)
      _ASSERT(source_item%get_declared_item_type() == MAPL_STATEITEM_FIELD, 'GraphBuilder: wire_to_same_name_imports - external import is not a Field: ' // item_name)

      call ensure_export_payload(this, '', item_name, graph, source_id, source_item, source_item, &
           item_name, .false., failure, _RC)
      _ASSERT(failure == '', 'GraphBuilder: wire_to_same_name_imports - no Field can be created for ' // item_name // ': ' // failure)

      member_ids = same_name_import_ids(graph, source_id, item_name, _RC)
      net_id = graph%get_forward_network_id()
      do i = 1, size(member_ids)
         call wire_member(graph, net_id, source_id, source_item, member_ids(i), item_name, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine graphbuilder_wire_to_same_name_imports

   ! Records that outside code has written the declared import, so that work
   ! downstream of it (an extension chain to a descendant's import) is stale
   ! until it runs again. The import must have no producer in the graph: a
   ! second writer would overwrite what outside code wrote.
   module subroutine graphbuilder_mark_external_import_updated(this, item_name, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(NodeId) :: source_id
      type(DependencyNetwork), pointer :: net
      class(GraphNode), pointer :: node

      graph => this%get_component_graph()
      source_id = declared_import(graph, item_name, _RC)

      net => graph%get_network(graph%get_forward_network_id())
      _ASSERT(associated(net), 'GraphBuilder: mark_external_import_updated - forward network not found')
      _ASSERT(.not. net%has_predecessors(source_id), 'GraphBuilder: mark_external_import_updated - external import also has a producer in the graph: ' // item_name)

      node => graph%get_node(source_id)
      _ASSERT(associated(node), 'GraphBuilder: mark_external_import_updated - node not found')
      select type (node)
      class is (StateItemNode)
         call node%advance_revision(_RC)
      class default
         _FAIL('GraphBuilder: mark_external_import_updated - not a state item: ' // item_name)
      end select

      _RETURN(_SUCCESS)
   end subroutine graphbuilder_mark_external_import_updated

   ! Gives the export named item_name, one of this component's own or a
   ! re-export of a descendant's (the name is that of the export port), a
   ! complete Field. A descendant's export is completed where it is: the
   ! user component writes to that Field. An export that something in the
   ! graph consumes is completed when its connection resolves; one that only
   ! outside code reads has no consumer, so nothing else completes it. Needs
   ! the geometry, so run it after geometry is known, and before the accept
   ! phase. A no-op in the registry graph mode.
   module subroutine graphbuilder_complete_external_export(this, item_name, rc)
      class(OuterMetaComponent), target, intent(inout) :: this
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      integer :: status
      type(ComponentGraph), pointer :: graph
      type(NodeId) :: node_id
      type(StateItemDescriptor), pointer :: item
      character(:), allocatable :: failure

      graph => this%get_component_graph()
      node_id = export_port_node(graph, item_name, _RC)
      item => mutable_descriptor(graph, node_id, _RC)
      _ASSERT(item%get_declared_item_type() == MAPL_STATEITEM_FIELD, 'GraphBuilder: complete_external_export - external export is not a Field: ' // item_name)

      call ensure_export_payload(this, '', item_name, graph, node_id, item, item, item_name, .false., failure, _RC)
      _ASSERT(failure == '', 'GraphBuilder: complete_external_export - no Field can be created for ' // item_name // ': ' // failure)

      _RETURN(_SUCCESS)
   end subroutine graphbuilder_complete_external_export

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
      _ASSERT(found, 'GraphBuilder: this component has no export named ' // item_name)

      _RETURN(_SUCCESS)
   end function export_port_node

   function declared_import(graph, item_name, rc) result(node_id)
      type(NodeId) :: node_id
      type(ComponentGraph), target, intent(in) :: graph
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      type(NodeId), pointer :: found

      found => graph%get_resource_index(item_key(ESMF_STATEINTENT_IMPORT, item_name))
      _ASSERT(associated(found), 'GraphBuilder: this component declares no import named ' // item_name)
      node_id = found

      _RETURN(_SUCCESS)
   end function declared_import

   ! The imports in the component's import-port table named item_name other
   ! than its own declared one. The table holds the component's own imports
   ! and the mirrored unresolved imports of its descendants.
   function same_name_import_ids(graph, source_id, item_name, rc) result(ids)
      type(NodeId), allocatable :: ids(:)
      type(ComponentGraph), target, intent(in) :: graph
      type(NodeId), intent(in) :: source_id
      character(*), intent(in) :: item_name
      integer, optional, intent(out) :: rc

      type(PortIdNodeIdMap), target :: import_ports
      type(PortIdNodeIdMapIterator) :: iter
      type(NodeId) :: candidate_id
      class(GraphNode), pointer :: node
      type(NodeId), allocatable :: found(:)

      allocate(found(0))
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
               found = [found, candidate_id]
            end select
         end do
      end associate
      ids = found

      _RETURN(_SUCCESS)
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
      type(StateItemDescriptor), pointer :: member_item
      type(StateItemCharacteristicKind), allocatable :: mismatched(:)
      character(:), allocatable :: conflict, unsupported, producer, failure
      logical :: waiting
      type(NodeId) :: final_id
      type(NodeId), allocatable :: intermediate_ids(:)
      character(:), allocatable :: prefix

      prefix = 'GraphBuilder: wire_to_same_name_imports - import ' // item_name // ' of a descendant '
      member_item => mutable_descriptor(graph, member_id, _RC)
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
            call materialize_extension_chain(source_item, member_item, intermediate_ids, graph, failure, _RC)
            _ASSERT(failure == '', prefix // 'cannot get a Field for its conversion: ' // failure)
         end if
      end if

      producer = graph%forward_producer_conflict(final_id, member_id)
      _ASSERT(producer == '', prefix // 'already has a producer')
      call graph%add_dependency(net_id, final_id, member_id, _RC)

      _RETURN(_SUCCESS)
   end subroutine wire_member

end submodule GraphBuilder_External_smod
