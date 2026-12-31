#include "MAPL.h"

!------------------------------------------------------------------------------
! HierarchyGraph: the hierarchy-wide owner of the polymorphic
! NodeId -> GraphNode map, the DependencyNetworkId -> DependencyNetwork map,
! and the one NodeIdGenerator/DependencyNetworkIdGenerator pair that issues
! fresh ids for the entire hierarchy.
!
! Exactly one instance exists per component hierarchy, held inside that
! hierarchy's HierarchyResources entry in the private registry
! (mapl_HierarchyRegistry_mod). ComponentGraph and OuterMetaComponent never
! construct or hold it; they resolve it on every access via
! get_hierarchy_resources(hierarchy_id).
!
! It also holds the one forward network (every edge that carries data toward
! a consumer, whichever component declared it), the transform port-binding
! table, and the reuse index (extension chains, expression evaluations,
! collections). It also carries the hierarchy-wide graph operations that
! need no component identity: the forward-edge rules (one producer per state
! item), port-binding validation, network validation and freeze, and the
! demand-driven update(). PortId generation, the advertised-item resource
! indexes, ports, write-back network ownership and lifecycle state stay
! component-local in ComponentGraph.
!
! A caller may hold the pointer from get_hierarchy_resources (and so this
! type) for the length of one routine; see mapl_HierarchyRegistry_mod.
!
! update() is type-bound here but implemented in the submodule
! HierarchyGraph_DemandDrivenUpdate.F90 purely for file size.
!
! MUST NOT depend on OuterComponent, StateRegistry, GriddedComponentDriver,
! GraphBuilder, or any component-hierarchy type.
!------------------------------------------------------------------------------
module mapl_HierarchyGraph_mod
   use mapl_NodeId_mod, only: NodeId, NodeIdGenerator
   use mapl_ComponentId_mod, only: ComponentId, ComponentIdGenerator, &
        operator(==)
   use mapl_DependencyNetworkId_mod, only: DependencyNetworkId, DependencyNetworkIdGenerator, operator(==)
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_StateItemNode_mod, only: StateItemNode
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_TransformGraphNode_mod, only: TransformGraphNode
   use mapl_PortSpecMap_mod, only: PortSpecMap, PortSpecMapIterator, &
        operator(/=)
   use mapl_PortSpec_mod, only: PortSpec
   use gFTL2_StringVector, only: StringVector
   use mapl_StateItemFlag_mod, only: MAPL_StateItem_Flag, operator(==)
   use mapl_NodeIdSet_mod, only: NodeIdSet, NodeIdSetIterator, &
        operator(/=)
   use mapl_MethodGraphNode_mod, only: MethodGraphNode
   use mapl_NodeRevision_mod, only: NodeRevision
   use mapl_DependencyNetwork_mod, only: DependencyNetwork
   use mapl_NodeIdGraphNodeMap_mod, only: NodeIdGraphNodeMap
   use mapl_NodeIdComponentIdMap_mod, only: NodeIdComponentIdMap, &
        NodeIdComponentIdMapIterator, operator(/=)
   use mapl_DependencyNetworkIdNetworkMap_mod, only: &
        DependencyNetworkIdNetworkMap
   use mapl_PortBindingTable_mod, only: PortBindingTable
   use mapl_StateItemMemberMap_mod, only: StateItemMemberMap, &
        StateItemMemberMapIterator, operator(/=)
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: HierarchyGraph

   type :: HierarchyGraph
      private
      type(NodeIdGraphNodeMap) :: nodes
      type(DependencyNetworkIdNetworkMap) :: networks
      ! Held here, not per ComponentGraph, so ownership stays correct when a
      ! ComponentGraph value is copied.
      type(NodeIdComponentIdMap) :: node_owners
      type(NodeIdGenerator) :: node_generator
      type(ComponentIdGenerator) :: component_generator
      type(DependencyNetworkIdGenerator) :: network_generator
      type(DependencyNetworkId) :: forward_network_id
      type(PortBindingTable) :: port_bindings
      type(StateItemMemberMap) :: reuse_index
      ! Required input ports of registered transforms, read at registration:
      ! a stored transform's port map shares storage with the registered one.
      type(NodeId), allocatable :: required_port_nodes(:)
      type(StringVector) :: required_port_names
   contains
      procedure :: initialize => hgraph_initialize
      procedure :: get_forward_network_id => hgraph_get_forward_network_id
      procedure :: get_port_bindings_ptr => hgraph_get_port_bindings_ptr
      procedure :: add_reuse_entry => hgraph_add_reuse_entry
      procedure :: get_reuse_entry => hgraph_get_reuse_entry
      procedure :: next_node_id => hgraph_next_node_id
      procedure :: next_component_id => hgraph_next_component_id
      procedure :: register_node => hgraph_register_node
      procedure :: get_node => hgraph_get_node
      procedure :: owns_node => hgraph_owns_node
      procedure :: get_node_ids => hgraph_get_node_ids
      procedure :: next_network_id => hgraph_next_network_id
      procedure :: register_network => hgraph_register_network
      procedure :: get_network => hgraph_get_network
      ! registered in this hierarchy by any component
      procedure :: has_node => hgraph_has_node
      procedure :: is_forward_network => hgraph_is_forward_network
      procedure :: get_port_binding => hgraph_get_port_binding
      procedure :: add_dependency => hgraph_add_dependency
      procedure :: forward_producer_conflict => hgraph_forward_producer_conflict
      procedure :: bind_port => hgraph_bind_port
      procedure :: validate_network => hgraph_validate_network
      procedure :: unbound_required_input => hgraph_unbound_required_input
      procedure :: freeze_forward_network => hgraph_freeze_forward_network
      procedure :: update => hgraph_update_item
      procedure, private :: classify_nodes => hgraph_classify_nodes
   end type HierarchyGraph

   ! One explicit-stack frame for hgraph_update_item's iterative traversal; not
   ! part of the public API. Declared here rather than in the submodule because
   ! a submodule-local derived type broke the ifx shared-library version script
   ! (`version node not found for symbol ...@..._UPDATEFRAME`).
   type :: UpdateFrame
      type(NodeId) :: node_id
      class(GraphNode), pointer :: node => null()
      type(NodeId), allocatable :: predecessor_ids(:)
      integer :: next_index = 1
   end type UpdateFrame

   interface
      module subroutine hgraph_update_item(this, node_id, network_id, rc)
         class(HierarchyGraph), target, intent(in) :: this
         type(NodeId), intent(in) :: node_id
         type(DependencyNetworkId), optional, intent(in) :: network_id
         integer, optional, intent(out) :: rc
      end subroutine hgraph_update_item
   end interface

contains

   ! Creates the forward network; called once, when the hierarchy is created.
   subroutine hgraph_initialize(this, rc)
      class(HierarchyGraph), intent(inout) :: this
      integer, optional, intent(out) :: rc

      type(DependencyNetwork) :: empty_network
      integer :: status

      this%forward_network_id = this%next_network_id(_RC)
      call this%register_network(this%forward_network_id, empty_network, _RC)

      _RETURN(_SUCCESS)
   end subroutine hgraph_initialize

   function hgraph_get_forward_network_id(this) result(id)
      class(HierarchyGraph), intent(in) :: this
      type(DependencyNetworkId) :: id

      id = this%forward_network_id
   end function hgraph_get_forward_network_id

   function hgraph_get_port_bindings_ptr(this) result(table)
      class(HierarchyGraph), target, intent(in) :: this
      type(PortBindingTable), pointer :: table

      table => this%port_bindings
   end function hgraph_get_port_bindings_ptr

   subroutine hgraph_add_reuse_entry(this, key, node_id, rc)
      class(HierarchyGraph), intent(inout) :: this
      character(*), intent(in) :: key
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc

      _ASSERT(this%reuse_index%count(key) == 0, 'HierarchyGraph: add_reuse_entry - key is already bound')
      call this%reuse_index%insert(key, node_id)

      _RETURN(_SUCCESS)
   end subroutine hgraph_add_reuse_entry

   function hgraph_get_reuse_entry(this, key) result(node_id)
      class(HierarchyGraph), target, intent(in) :: this
      character(*), intent(in) :: key
      type(NodeId), pointer :: node_id

      node_id => this%reuse_index%at(key)
   end function hgraph_get_reuse_entry

   ! One counter for the whole hierarchy: two components can only be issued the
   ! same NodeId if two generators exist, and this type guarantees one.
   function hgraph_next_node_id(this, rc) result(id)
      class(HierarchyGraph), intent(inout) :: this
      integer, optional, intent(out) :: rc
      type(NodeId) :: id

      integer :: status

      id = this%node_generator%next(status)
      _ASSERT(status == 0, 'HierarchyGraph: NodeId generator exhausted')

      _RETURN(_SUCCESS)
   end function hgraph_next_node_id

   ! Same single-counter guarantee as next_node_id, for component identities.
   function hgraph_next_component_id(this, rc) result(id)
      class(HierarchyGraph), intent(inout) :: this
      integer, optional, intent(out) :: rc
      type(ComponentId) :: id

      integer :: status

      id = this%component_generator%next(status)
      _ASSERT(status == 0, 'HierarchyGraph: ComponentId generator exhausted')

      _RETURN(_SUCCESS)
   end function hgraph_next_component_id

   ! No second node silently replaces one registered under the same NodeId,
   ! anywhere in the hierarchy. owner_id records which component registered
   ! the node.
   subroutine hgraph_register_node(this, node, owner_id, rc)
      class(HierarchyGraph), intent(inout) :: this
      class(GraphNode), target, intent(in) :: node
      type(ComponentId), intent(in) :: owner_id
      integer, optional, intent(out) :: rc

      type(NodeId) :: id
      integer :: status

      id = node%get_node_id()
      _ASSERT(id%is_valid(), 'HierarchyGraph: register_node requires a NodeId obtained via next_node_id()')
      _ASSERT(owner_id%is_valid(), 'HierarchyGraph: owner_id is not valid')
      _ASSERT(this%nodes%count(id) == 0, 'HierarchyGraph: register_node - NodeId is already registered')

      select type (node)
      type is (StateItemNode)
         call register_state_item_node(this, node, _RC)
      type is (MethodGraphNode)
         call register_method_node(this, node, _RC)
      class is (TransformGraphNode)
         call record_required_ports(this, node)
         call this%nodes%insert(id, node)
      class default
         call this%nodes%insert(id, node)
      end select
      call this%node_owners%insert(id, owner_id)

      _RETURN(_SUCCESS)
   end subroutine hgraph_register_node

   subroutine record_required_ports(this, node)
      class(HierarchyGraph), intent(inout) :: this
      class(TransformGraphNode), intent(in) :: node

      type(StringVector) :: names
      integer :: i

      if (.not. allocated(this%required_port_nodes)) then
         allocate(this%required_port_nodes(0))
      end if
      call node%get_required_input_ports(names)
      do i = 1, int(names%size())
         this%required_port_nodes = [this%required_port_nodes, &
              node%get_node_id()]
         call this%required_port_names%push_back(names%of(i))
      end do
   end subroutine record_required_ports

   ! The map stores a copy made by a sourced allocation, which under gfortran
   ! shares a StateItemNode's nested containers with the original. Insert an
   ! empty node (nothing nested to share) and fill the stored one in place.
   subroutine register_state_item_node(this, node, rc)
      class(HierarchyGraph), target, intent(inout) :: this
      type(StateItemNode), intent(in) :: node
      integer, optional, intent(out) :: rc

      type(StateItemNode) :: shell
      type(GraphStateItem) :: empty_payload
      type(NodeRevision) :: empty_revision
      class(GraphNode), pointer :: stored

      shell = StateItemNode(node%get_node_id(), empty_payload, empty_revision)
      call this%nodes%insert(node%get_node_id(), shell)

      stored => this%nodes%at(node%get_node_id())
      _ASSERT(associated(stored), 'HierarchyGraph: register_node - stored StateItemNode not found after insert')
      select type (stored)
      type is (StateItemNode)
         call stored%copy_from(node)
      class default
         _FAIL('HierarchyGraph: register_node - stored node lost its StateItemNode type')
      end select

      _RETURN(_SUCCESS)
   end subroutine register_state_item_node

   ! Same reason as register_state_item_node, for the argument and binding maps.
   subroutine register_method_node(this, node, rc)
      class(HierarchyGraph), target, intent(inout) :: this
      type(MethodGraphNode), intent(in) :: node
      integer, optional, intent(out) :: rc

      type(MethodGraphNode) :: shell
      class(GraphNode), pointer :: stored

      shell = MethodGraphNode(node%get_node_id())
      call this%nodes%insert(node%get_node_id(), shell)

      stored => this%nodes%at(node%get_node_id())
      _ASSERT(associated(stored), 'HierarchyGraph: register_node - stored MethodGraphNode not found after insert')
      select type (stored)
      type is (MethodGraphNode)
         call stored%copy_from(node)
      class default
         _FAIL('HierarchyGraph: register_node - stored node lost its MethodGraphNode type')
      end select

      _RETURN(_SUCCESS)
   end subroutine register_method_node

   ! Any node in the hierarchy is retrievable by NodeId, with no ownership
   ! check; ComponentGraph's owns_node() is the ownership-scoped query.
   function hgraph_get_node(this, id) result(node)
      class(HierarchyGraph), target, intent(in) :: this
      type(NodeId), intent(in) :: id
      class(GraphNode), pointer :: node

      node => this%nodes%at(id)
   end function hgraph_get_node

   ! The ownership-scoped query: true only for the component that registered
   ! the node.
   logical function hgraph_owns_node(this, owner_id, id) result(owns)
      class(HierarchyGraph), target, intent(in) :: this
      type(ComponentId), intent(in) :: owner_id
      type(NodeId), intent(in) :: id

      type(ComponentId), pointer :: registered_by

      registered_by => this%node_owners%at(id)
      owns = associated(registered_by)
      if (owns) owns = (registered_by == owner_id)
   end function hgraph_owns_node

   ! Every node the component registered. Scans the owner map, so it is for
   ! whole-graph walks, not hot paths. A subroutine so the set is filled in
   ! the caller's variable, never copied out of a function result.
   subroutine hgraph_get_node_ids(this, owner_id, ids)
      class(HierarchyGraph), target, intent(in) :: this
      type(ComponentId), intent(in) :: owner_id
      type(NodeIdSet), intent(out) :: ids

      type(NodeIdComponentIdMapIterator) :: iter
      type(ComponentId), pointer :: registered_by
      type(NodeId), pointer :: id

      iter = this%node_owners%ftn_begin()
      do while (iter /= this%node_owners%ftn_end())
         call iter%next()
         registered_by => iter%second()
         if (registered_by == owner_id) then
            id => iter%first()
            call ids%insert(id)
         end if
      end do
   end subroutine hgraph_get_node_ids

   function hgraph_next_network_id(this, rc) result(id)
      class(HierarchyGraph), intent(inout) :: this
      integer, optional, intent(out) :: rc
      type(DependencyNetworkId) :: id

      integer :: status

      id = this%network_generator%next(status)
      _ASSERT(status == 0, 'HierarchyGraph: DependencyNetworkId generator exhausted')

      _RETURN(_SUCCESS)
   end function hgraph_next_network_id

   subroutine hgraph_register_network(this, id, network, rc)
      class(HierarchyGraph), intent(inout) :: this
      type(DependencyNetworkId), intent(in) :: id
      type(DependencyNetwork), intent(in) :: network
      integer, optional, intent(out) :: rc

      _ASSERT(id%is_valid(), 'HierarchyGraph: register_network requires a DependencyNetworkId obtained via next_network_id()')
      _ASSERT(this%networks%count(id) == 0, 'HierarchyGraph: register_network - DependencyNetworkId is already registered')

      call this%networks%insert(id, network)

      _RETURN(_SUCCESS)
   end subroutine hgraph_register_network

   function hgraph_get_network(this, id) result(network)
      class(HierarchyGraph), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: id
      type(DependencyNetwork), pointer :: network

      network => this%networks%at(id)
   end function hgraph_get_network

   ! True iff id is registered in this hierarchy by ANY component. Admits
   ! already-resolved cross-component edge endpoints; it does not answer "is
   ! this mine" and does not enforce the "descendant only" rule
   ! (resolve_qualified_component does).
   logical function hgraph_has_node(this, id) result(found)
      class(HierarchyGraph), target, intent(in) :: this
      type(NodeId), intent(in) :: id

      class(GraphNode), pointer :: node

      node => this%get_node(id)
      found = associated(node)
   end function hgraph_has_node

   logical function hgraph_is_forward_network(this, id) result(is_forward)
      class(HierarchyGraph), intent(in) :: this
      type(DependencyNetworkId), intent(in) :: id

      is_forward = (id == this%forward_network_id)
   end function hgraph_is_forward_network

   function hgraph_get_port_binding(this, network_id, node_id, port_name) result(target_id)
      class(HierarchyGraph), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: port_name
      type(NodeId), pointer :: target_id

      target_id => this%port_bindings%get_binding(network_id, node_id, port_name)
   end function hgraph_get_port_binding

   ! Adds source -> target to network_id; the caller has already checked that
   ! the network is the forward network or a write-back network it may use
   ! (write-back ownership is component state).
   !
   ! source/target may be another component's real NodeId (resolved by
   ! GraphBuilder's resolve_qualified_component, whose one-directional tree walk
   ! is what prevents resolving upward past the declaring component; this layer
   ! cannot know the component tree). Either endpoint must be registered in
   ! this hierarchy; an id never registered is rejected.
   !
   ! In the forward network a state item has at most one producer, whichever
   ! component declares the edge; re-adding the identical edge is a no-op,
   ! since two-pass initialization may resolve one connection twice.
   subroutine hgraph_add_dependency(this, network_id, source, target, rc)
      class(HierarchyGraph), target, intent(inout) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: source
      type(NodeId), intent(in) :: target
      integer, optional, intent(out) :: rc

      type(DependencyNetwork), pointer :: network
      character(:), allocatable :: item_name
      integer :: status

      network => this%get_network(network_id)
      _ASSERT(associated(network), 'HierarchyGraph: add_dependency - unknown DependencyNetworkId')
      _ASSERT(.not. network%is_frozen(), 'HierarchyGraph: add_dependency called on a frozen network')

      _ASSERT(this%has_node(source), 'HierarchyGraph: add_dependency - source NodeId is not registered anywhere in this hierarchy')
      _ASSERT(this%has_node(target), 'HierarchyGraph: add_dependency - target NodeId is not registered anywhere in this hierarchy')

      if (network%contains_dependency(source, target)) then
         _RETURN(_SUCCESS)
      end if

      if (this%is_forward_network(network_id)) then
         item_name = this%forward_producer_conflict(source, target)
         _ASSERT(item_name == '', 'HierarchyGraph: forward network item "' // item_name // '" already has a different producer')
      end if

      call network%add_dependency(source, target, _RC)

      _RETURN(_SUCCESS)
   end subroutine hgraph_add_dependency

   ! Returns the item's name when adding source -> target to the forward
   ! network would give StateItemNode target a second, different producer;
   ! '' otherwise (no conflict, identical edge, or target not a state item).
   function hgraph_forward_producer_conflict(this, source, target) result(item_name)
      character(:), allocatable :: item_name
      class(HierarchyGraph), target, intent(in) :: this
      type(NodeId), intent(in) :: source
      type(NodeId), intent(in) :: target

      class(GraphNode), pointer :: node
      type(DependencyNetwork), pointer :: network

      item_name = ''
      network => this%get_network(this%forward_network_id)
      if (.not. associated(network)) return
      if (network%contains_dependency(source, target)) return
      if (.not. network%has_predecessors(target)) return
      node => this%get_node(target)
      if (.not. associated(node)) return
      select type (node)
      class is (StateItemNode)
         if (node%has_short_name()) then
            item_name = node%get_short_name()
         else
            item_name = target%to_string()
         end if
      class default
         ! Transforms and other operations may have many inputs.
      end select
   end function hgraph_forward_producer_conflict

   ! Validates: network_id is registered and not frozen; node_id is a
   ! TransformGraphNode registered in this hierarchy that declared port_name;
   ! if that declaration is kind-constrained and target_id is a StateItemNode,
   ! its GraphStateItem%variant() matches. Storage (no silent replace) is the
   ! shared PortBindingTable. The caller has already checked network ownership.
   subroutine hgraph_bind_port(this, network_id, node_id, port_name, target_id, rc)
      class(HierarchyGraph), target, intent(inout) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: port_name
      type(NodeId), intent(in) :: target_id
      integer, optional, intent(out) :: rc

      class(GraphNode), pointer :: node, target_node
      logical :: is_input, is_output
      type(PortSpec) :: spec
      type(MAPL_StateItem_Flag) :: expected_kind, actual_kind
      type(GraphStateItem) :: target_payload
      type(DependencyNetwork), pointer :: network
      character(:), allocatable :: message
      integer :: status

      network => this%get_network(network_id)
      _ASSERT(associated(network), 'HierarchyGraph: bind_port - unknown DependencyNetworkId')
      _ASSERT(.not. network%is_frozen(), 'HierarchyGraph: bind_port called on a frozen network')
      _ASSERT(this%has_node(node_id), 'HierarchyGraph: bind_port - transform NodeId is not registered anywhere in this hierarchy')
      _ASSERT(this%has_node(target_id), 'HierarchyGraph: bind_port - target NodeId is not registered anywhere in this hierarchy')
      ! A transform keeps one execution baseline, so it serves one network.
      message = 'HierarchyGraph: bind_port - transform is already bound in another network'
      _ASSERT(.not. this%port_bindings%is_bound_in_other_network(network_id, node_id), message)

      node => this%get_node(node_id)
      select type (node)
      class is (TransformGraphNode)
         is_input = node%is_input_port(port_name)
         is_output = node%is_output_port(port_name)
         _ASSERT(is_input .or. is_output, 'HierarchyGraph: bind_port - port name not declared by this TransformGraphNode')

         if (is_input) then
            spec = node%get_input_port(port_name, _RC)
         else
            spec = node%get_output_port(port_name, _RC)
         end if

         if (spec%is_kind_constrained()) then
            expected_kind = spec%get_expected_kind(_RC)
            target_node => this%get_node(target_id)
            select type (target_node)
            class is (StateItemNode)
               target_payload = target_node%get_payload()
               actual_kind = target_payload%variant(_RC)
               _ASSERT(actual_kind == expected_kind, 'HierarchyGraph: bind_port - bound NodeId kind does not match declared port kind constraint')
            class default
               ! Binding target is not a StateItemNode: the kind
               ! constraint is not checkable at this layer - documented
               ! intentional no-op, not an oversight. In practice every
               ! port binding target is expected to be a StateItemNode.
            end select
         end if
      class default
         _ASSERT(.false., 'HierarchyGraph: bind_port - node_id does not refer to a TransformGraphNode')
      end select

      call this%port_bindings%bind(network_id, node_id, port_name, target_id, _RC)

      _RETURN(_SUCCESS)
   end subroutine hgraph_bind_port

   ! Every referenced id must be registered in this hierarchy; producer
   ! counts use the referenced nodes' own kinds, whichever component
   ! registered them.
   subroutine hgraph_validate_network(this, network_id, rc)
      class(HierarchyGraph), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      integer, optional, intent(out) :: rc

      type(DependencyNetwork), pointer :: network
      type(NodeIdSet), target :: referenced_ids, state_item_ids
      type(NodeIdSetIterator) :: ref_iter
      type(NodeId) :: ref_id
      character(:), allocatable :: message
      integer :: status

      network => this%get_network(network_id)
      _ASSERT(associated(network), 'HierarchyGraph: validate - unknown DependencyNetworkId')

      referenced_ids = network%get_referenced_ids()
      ref_iter = referenced_ids%ftn_begin()
      do while (ref_iter /= referenced_ids%ftn_end())
         call ref_iter%next()
         ref_id = ref_iter%of()
         _ASSERT(this%has_node(ref_id), 'HierarchyGraph: validate - referenced NodeId is not registered anywhere in this hierarchy')
      end do

      call this%classify_nodes(referenced_ids, state_item_ids)
      call network%validate(valid_ids=referenced_ids, &
           state_item_ids=state_item_ids, _RC)
      call check_input_edges(this, network_id, _RC)
      message = this%unbound_required_input(network_id)
      _ASSERT(message == '', message)

      _RETURN(_SUCCESS)
   end subroutine hgraph_validate_network

   ! '' when every transform in the network (by edge or binding) has each
   ! required input port bound in it; otherwise names the first step and port.
   ! A transform with neither edges nor bindings belongs to no network.
   function hgraph_unbound_required_input(this, network_id) result(message)
      class(HierarchyGraph), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      character(:), allocatable :: message

      type(DependencyNetwork), pointer :: network
      type(NodeIdSet), target :: candidates
      type(NodeIdSet), pointer :: bound_ids
      type(NodeIdSetIterator) :: iter
      type(NodeId) :: transform_id
      type(NodeId), pointer :: bound
      character(:), allocatable :: port_name
      integer :: i

      message = ''
      network => this%get_network(network_id)
      if (.not. associated(network)) return
      candidates = network%get_referenced_ids()
      bound_ids => this%port_bindings%get_bound_node_ids_ptr(network_id)
      if (associated(bound_ids)) then
         iter = bound_ids%ftn_begin()
         do while (iter /= bound_ids%ftn_end())
            call iter%next()
            call candidates%insert(iter%of())
         end do
      end if

      if (.not. allocated(this%required_port_nodes)) return
      do i = 1, size(this%required_port_nodes)
         transform_id = this%required_port_nodes(i)
         if (candidates%count(transform_id) == 0) cycle
         port_name = this%required_port_names%of(i)
         bound => this%get_port_binding(network_id, transform_id, port_name)
         if (associated(bound)) cycle
         message = 'HierarchyGraph: validate - step ' // &
              transform_id%to_string() // ' required input port "' // &
              port_name // '" is unbound'
         return
      end do
   end function hgraph_unbound_required_input

   ! An input port bound with no edge is read as it is: never pulled and never
   ! a reason to re-run. That is legal only for an in-place input, whose edge
   ! would close a cycle; anywhere else it is a forgotten edge. Checks every
   ! transform with bindings, including one that has no edge at all.
   subroutine check_input_edges(this, network_id, rc)
      class(HierarchyGraph), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      integer, optional, intent(out) :: rc

      type(DependencyNetwork), pointer :: network
      type(NodeIdSet), pointer :: bound_ids
      type(NodeIdSetIterator) :: iter
      type(StateItemMemberMap), pointer :: bindings
      type(StateItemMemberMapIterator) :: port_iter
      type(NodeId) :: transform_id
      type(NodeId), pointer :: bound_id
      class(GraphNode), pointer :: node
      character(:), pointer :: port_name
      character(:), allocatable :: message
      logical :: ok

      network => this%get_network(network_id)
      bound_ids => this%port_bindings%get_bound_node_ids_ptr(network_id)
      if (.not. associated(bound_ids)) then
         _RETURN(_SUCCESS)
      end if
      iter = bound_ids%ftn_begin()
      do while (iter /= bound_ids%ftn_end())
         call iter%next()
         transform_id = iter%of()
         node => this%get_node(transform_id)
         if (.not. associated(node)) cycle
         select type (node)
         class is (TransformGraphNode)
            bindings => this%port_bindings%get_bindings_ptr(network_id, &
                 transform_id)
            if (.not. associated(bindings)) cycle
            port_iter = bindings%ftn_begin()
            do while (port_iter /= bindings%ftn_end())
               call port_iter%next()
               port_name => port_iter%first()
               if (.not. node%is_input_port(port_name)) cycle
               bound_id => port_iter%second()
               ok = network%contains_dependency(bound_id, transform_id)
               if (.not. ok) then
                  ok = network%would_create_cycle(bound_id, transform_id)
               end if
               message = 'HierarchyGraph: validate - input port "' // &
                    port_name // '" is bound but has no dependency edge'
               _ASSERT(ok, message)
            end do
         class default
            cycle
         end select
      end do

      _RETURN(_SUCCESS)
   end subroutine check_input_edges

   ! Validates and freezes the one forward network. Idempotent.
   subroutine hgraph_freeze_forward_network(this, rc)
      class(HierarchyGraph), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

      type(DependencyNetwork), pointer :: network
      integer :: status

      network => this%get_network(this%forward_network_id)
      _ASSERT(associated(network), 'HierarchyGraph: freeze_forward_network - forward network not found')
      if (network%is_frozen()) then
         _RETURN(_SUCCESS)
      end if

      call this%validate_network(this%forward_network_id, _RC)
      call network%freeze()

      _RETURN(_SUCCESS)
   end subroutine hgraph_freeze_forward_network

   ! Collects the StateItemNodes among ids: they are subject to the
   ! one-producer-per-state-item check.
   subroutine hgraph_classify_nodes(this, ids, state_item_ids)
      class(HierarchyGraph), target, intent(in) :: this
      type(NodeIdSet), target, intent(in) :: ids
      type(NodeIdSet), intent(out) :: state_item_ids

      type(NodeIdSetIterator) :: iter
      type(NodeId) :: id
      class(GraphNode), pointer :: node

      iter = ids%ftn_begin()
      do while (iter /= ids%ftn_end())
         call iter%next()
         id = iter%of()
         node => this%get_node(id)
         if (.not. associated(node)) cycle
         select type (node)
         class is (StateItemNode)
            call state_item_ids%insert(id)
         class default
            ! Other node kinds are not subject to the check.
         end select
      end do
   end subroutine hgraph_classify_nodes

end module mapl_HierarchyGraph_mod
