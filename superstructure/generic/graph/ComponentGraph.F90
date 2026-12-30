#include "MAPL.h"

!------------------------------------------------------------------------------
! ComponentGraph: graph-neutral owner of a component's own public import/
! export ports, advertised-item resource index, write-back networks,
! port-identity generation, and mutable/frozen/finalized lifecycle state.
!
! The polymorphic node map (NodeId -> GraphNode), the dependency-network
! map (DependencyNetworkId -> DependencyNetwork), the node/network id
! generators, the one forward network, the transform port-binding table and
! the reuse index live in one HierarchyGraph per hierarchy, held in the
! HierarchyId-keyed registry (mapl_HierarchyRegistry_mod). This type holds
! only a HierarchyId and resolves the shared storage through
! get_hierarchy_resources() wherever needed, never caching a reference.
! Operations that need no component identity (add_dependency, bind_port,
! update, forward-network freeze) are forwarders here: they check this
! instance's lifecycle and write-back ownership, then call HierarchyGraph.
! Each instance also keeps explicit NodeIdSet/DependencyNetworkIdSet
! records of the ids it registered itself: "owned" means "recorded in this
! instance's set", since every component's ids share the one HierarchyGraph.
!
! MUST NOT depend on OuterComponent, StateRegistry, GriddedComponentDriver,
! GraphBuilder, or any component-hierarchy type.
!
! Transform-port declarations live on TransformGraphNode; the external
! port binding table (bind_port()/get_port_binding()/get_port_bindings(),
! keyed (DependencyNetworkId, NodeId) -> port name -> NodeId) is shared by
! the hierarchy (external storage, never on-node).
!
! mapl_GraphExport_mod is deliberately a separate module: a submodule can
! reach private components, which would void the "depends only on the public
! query API" guarantee of REQ-VIZ-003.
!
! PortId is the only per-instance generator. The two PortId -> NodeId
! tables (import ports, export ports) and the export-name side table are
! bundled in the private GraphPortRegistry. lifecycle_status is a single
! mutable/frozen/finalized state; see graph_freeze() and graph_finalize()
! for the only two transitions.
!
! Iteration convention: gFTL walks use ftn_begin()/ftn_end() with the
! %next() call at the top of the loop body (iter starts one position before
! the first element).
!------------------------------------------------------------------------------
module mapl_ComponentGraph_mod
   use mapl_NodeId_mod
   use mapl_DependencyNetworkId_mod
   use mapl_PortId_mod
   use mapl_HierarchyId_mod, only: HierarchyId
   use mapl_HierarchyResources_mod, only: HierarchyResources
   use mapl_HierarchyGraph_mod, only: HierarchyGraph
   use mapl_HierarchyRegistry_mod, only: request_new_hierarchy, get_hierarchy_resources
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_StateItemNode_mod, only: StateItemNode
   use mapl_DependencyNetwork_mod, only: DependencyNetwork
   use mapl_NodeIdSet_mod, only: NodeIdSet, NodeIdSetIterator, &
        operator(/=)
   use mapl_DependencyNetworkIdSet_mod, only: DependencyNetworkIdSet, DependencyNetworkIdSetIterator, operator(/=)
   use mapl_PortIdNodeIdMap_mod, only: PortIdNodeIdMap, PortIdNodeIdMapIterator, operator(/=)
   use mapl_PortIdStringMap_mod, only: PortIdStringMap
   use mapl_StateItemMemberMap_mod, only: StateItemMemberMap, &
        StateItemMemberMapIterator, operator(/=)
   use mapl_StateItemKeyPrefix_mod, only: INTERNAL_ITEM_KEY_PREFIX
   use mapl_PortBindingTable_mod, only: PortBindingTable
   use gFTL2_StringVector, only: StringVector
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: ComponentGraph

   integer, parameter :: GRAPH_LIFECYCLE_MUTABLE = 1
   integer, parameter :: GRAPH_LIFECYCLE_FROZEN = 2
   integer, parameter :: GRAPH_LIFECYCLE_FINALIZED = 3

   ! Private aggregation of the PortId -> NodeId lookup tables (import
   ! ports, export ports) and the export-name side table.
   !
   ! export_port_names is a sparse side-table, PortId -> overriding qualified
   ! name, populated only for export ports created by export propagation, never
   ! for directly advertised ones (those match on the node's own unqualified
   ! short_name). It is read only through graph_get_export_port_name, which
   ! find_export_port, has_export_port and export propagation all go through.
   type :: GraphPortRegistry
      private
      type(PortIdNodeIdMap) :: import_ports
      type(PortIdNodeIdMap) :: export_ports
      type(PortIdStringMap) :: export_port_names
   end type GraphPortRegistry

   type :: ComponentGraph
      private
      type(HierarchyId) :: hierarchy_id
      ! Explicit record of which ids this instance registered itself (not a
      ! reverse hierarchy-wide lookup); filled by graph_register_node/
      ! graph_create_network, read by owns_node()/owns_network().
      ! own_network_ids holds only write-back networks; the forward network
      ! belongs to the hierarchy.
      type(NodeIdSet) :: own_node_ids
      type(DependencyNetworkIdSet) :: own_network_ids
      type(PortIdGenerator) :: port_generator
      type(GraphPortRegistry) :: ports
      type(StateItemMemberMap) :: resource_index
      integer :: lifecycle_status = GRAPH_LIFECYCLE_MUTABLE
   contains
      ! the hierarchy-wide graph; fetch it where needed, never store it
      procedure :: get_hierarchy_graph => graph_get_hierarchy_graph
      ! -- node registry --------------------------------------------------
      procedure :: next_node_id => graph_next_node_id
      procedure :: register_node => graph_register_node
      procedure :: get_node => graph_get_node
      procedure :: owns_node => graph_owns_node
      ! registered somewhere in this hierarchy, not necessarily by this
      ! instance (see graph_add_dependency)
      procedure :: allowed_foreign_node => graph_allowed_foreign_node
      ! -- network registry ------------------------------------------------
      procedure :: get_forward_network_id => graph_get_forward_network_id
      procedure :: is_forward_network => graph_is_forward_network
      procedure :: create_network => graph_create_network
      procedure :: get_network => graph_get_network
      procedure :: owns_network => graph_owns_network
      procedure :: add_dependency => graph_add_dependency
      ! -- ports / bindings / resource index --------------------------------
      procedure :: next_port_id => graph_next_port_id
      procedure :: add_import_port => graph_add_import_port
      procedure :: add_export_port => graph_add_export_port
      ! the name an export port matches connections by: the export-propagation
      ! override if one exists, else the node's own unqualified short_name
      procedure :: get_export_port_name => graph_get_export_port_name
      ! in-place scans of the port tables (no table copy)
      procedure :: find_export_port => graph_find_export_port
      procedure :: has_export_port => graph_has_export_port
      procedure :: has_import_port_value => graph_has_import_port_value
      ! full-table enumeration: same "return a copy, empty once finalized"
      ! contract as get_node_ids()
      procedure :: get_import_ports => graph_get_import_ports
      procedure :: get_export_ports => graph_get_export_ports
      ! -- transform port bindings --------------------------
      procedure :: bind_port => graph_bind_port
      procedure :: get_port_binding => graph_get_port_binding
      procedure :: get_port_bindings => graph_get_port_bindings
      procedure :: add_resource_index => graph_add_resource_index
      procedure :: get_resource_index => graph_get_resource_index
      procedure :: get_internal_item_names => graph_get_internal_item_names
      procedure :: add_reuse_entry => graph_add_reuse_entry
      procedure :: forward_producer_conflict => graph_forward_producer_conflict
      procedure :: get_reuse_entry => graph_get_reuse_entry
      ! -- full-graph enumeration (for exporters / full-graph walks) --------
      procedure :: get_node_ids => graph_get_node_ids
      procedure :: get_node_count => graph_get_node_count
      procedure :: get_network_ids => graph_get_network_ids
      procedure :: get_network_count => graph_get_network_count
      ! -- demand-driven update (implemented by HierarchyGraph) --
      procedure :: update => graph_update_item
      ! -- validation / lifecycle -------------------------------------------
      procedure :: validate => graph_validate
      procedure :: freeze => graph_freeze
      ! hierarchy-wide: called once, after every component graph froze
      procedure :: freeze_forward_network => graph_freeze_forward_network
      procedure :: is_frozen => graph_is_frozen
      procedure :: finalize => graph_finalize
      procedure :: is_finalized => graph_is_finalized
   end type ComponentGraph

   interface ComponentGraph
      module procedure new_ComponentGraph
   end interface ComponentGraph

contains

   ! When hierarchy_id is omitted (standalone synthetic graphs in tests), a
   ! fresh hierarchy is requested and this graph becomes its root. A real
   ! OuterMetaComponent always passes the hierarchy's hierarchy_id (see
   ! OuterMetaComponent/init_meta.F90), so all its ComponentGraphs share one
   ! HierarchyGraph.
   function new_ComponentGraph(hierarchy_id) result(graph)
      type(HierarchyId), optional, intent(in) :: hierarchy_id
      type(ComponentGraph) :: graph

      if (present(hierarchy_id)) then
         graph%hierarchy_id = hierarchy_id
      else
         graph%hierarchy_id = request_new_hierarchy()
      end if
   end function new_ComponentGraph

   function graph_get_hierarchy_graph(this) result(hierarchy_graph)
      class(ComponentGraph), intent(in) :: this
      type(HierarchyGraph), pointer :: hierarchy_graph

      type(HierarchyResources), pointer :: resources

      hierarchy_graph => null()
      resources => get_hierarchy_resources(this%hierarchy_id)
      if (associated(resources)) hierarchy_graph => resources%graph
   end function graph_get_hierarchy_graph

   ! -- node registry -------------------------------------------------------

   function graph_next_node_id(this, rc) result(id)
      class(ComponentGraph), intent(inout) :: this
      integer, optional, intent(out) :: rc
      type(NodeId) :: id

      type(HierarchyResources), pointer :: resources
      integer :: status

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: next_node_id called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: next_node_id called on a frozen graph')

      resources => get_hierarchy_resources(this%hierarchy_id)
      id = resources%graph%next_node_id(status)
      _ASSERT(status == 0, 'ComponentGraph: NodeId generator exhausted')

      _RETURN(_SUCCESS)
   end function graph_next_node_id

   ! The shared HierarchyGraph is authoritative; a
   ! node cannot make itself a member by claiming an id, and no second node
   ! silently replaces a registered one anywhere in the hierarchy.
   ! own_node_ids records that THIS instance registered id.
   subroutine graph_register_node(this, node, rc)
      class(ComponentGraph), intent(inout) :: this
      class(GraphNode), target, intent(in) :: node
      integer, optional, intent(out) :: rc

      type(HierarchyResources), pointer :: resources
      type(NodeId) :: id
      integer :: status

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: register_node called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: register_node called on a frozen graph')

      id = node%get_node_id()
      _ASSERT(id%is_valid(), 'ComponentGraph: register_node requires a NodeId obtained via next_node_id()')

      resources => get_hierarchy_resources(this%hierarchy_id)
      call resources%graph%register_node(node, status)
      _ASSERT(status == 0, 'ComponentGraph: register_node - NodeId is already registered')

      call this%own_node_ids%insert(id)

      _RETURN(_SUCCESS)
   end subroutine graph_register_node

   ! Any node in the hierarchy is retrievable by NodeId, with no ownership
   ! filtering; owns_node() is the ownership-scoped query.
   function graph_get_node(this, id) result(node)
      class(ComponentGraph), target, intent(in) :: this
      type(NodeId), intent(in) :: id
      class(GraphNode), pointer :: node

      type(HierarchyResources), pointer :: resources

      node => null()
      if (this%is_finalized()) return
      resources => get_hierarchy_resources(this%hierarchy_id)
      node => resources%graph%get_node(id)
   end function graph_get_node

   ! Ownership is the explicit own_node_ids record, not presence in the
   ! shared HierarchyGraph (every component's nodes are present there).
   logical function graph_owns_node(this, id) result(owns)
      class(ComponentGraph), intent(in) :: this
      type(NodeId), intent(in) :: id

      owns = (.not. this%is_finalized()) .and. (this%own_node_ids%count(id) > 0)
   end function graph_owns_node

   ! -- network registry ------------------------------------------------------

   ! The hierarchy's one forward network: the same id from every
   ! ComponentGraph in the hierarchy.
   function graph_get_forward_network_id(this, rc) result(id)
      class(ComponentGraph), intent(in) :: this
      integer, optional, intent(out) :: rc
      type(DependencyNetworkId) :: id

      type(HierarchyResources), pointer :: resources

      resources => get_hierarchy_resources(this%hierarchy_id)
      _ASSERT(associated(resources), 'ComponentGraph: get_forward_network_id - hierarchy not found')
      id = resources%graph%get_forward_network_id()

      _RETURN(_SUCCESS)
   end function graph_get_forward_network_id

   logical function graph_is_forward_network(this, id) result(is_forward)
      class(ComponentGraph), intent(in) :: this
      type(DependencyNetworkId), intent(in) :: id

      type(HierarchyResources), pointer :: resources

      resources => get_hierarchy_resources(this%hierarchy_id)
      is_forward = resources%graph%is_forward_network(id)
   end function graph_is_forward_network

   ! No new DependencyNetworks may be created after freeze.
   ! A created network is a write-back network owned by this instance.
   function graph_create_network(this, rc) result(id)
      class(ComponentGraph), intent(inout) :: this
      integer, optional, intent(out) :: rc
      type(DependencyNetworkId) :: id

      type(HierarchyResources), pointer :: resources
      type(DependencyNetwork) :: empty_network
      integer :: status

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: create_network called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: create_network called on a frozen graph')

      resources => get_hierarchy_resources(this%hierarchy_id)
      id = resources%graph%next_network_id(status)
      _ASSERT(status == 0, 'ComponentGraph: DependencyNetworkId generator exhausted')

      call resources%graph%register_network(id, empty_network, status)
      _ASSERT(status == 0, 'ComponentGraph: create_network - DependencyNetworkId is already registered')

      call this%own_network_ids%insert(id)

      _RETURN(_SUCCESS)
   end function graph_create_network

   ! Any network in the hierarchy is retrievable by id, with no ownership
   ! filtering; owns_network() is the ownership-scoped query.
   function graph_get_network(this, id) result(network)
      class(ComponentGraph), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: id
      type(DependencyNetwork), pointer :: network

      type(HierarchyResources), pointer :: resources

      network => null()
      if (this%is_finalized()) return
      resources => get_hierarchy_resources(this%hierarchy_id)
      network => resources%graph%get_network(id)
   end function graph_get_network

   ! Same explicit-ownership rule as owns_node().
   logical function graph_owns_network(this, id) result(owns)
      class(ComponentGraph), intent(in) :: this
      type(DependencyNetworkId), intent(in) :: id

      owns = (.not. this%is_finalized()) .and. (this%own_network_ids%count(id) > 0)
   end function graph_owns_network

   ! network_id is the hierarchy's forward network (accepted from any graph in
   ! the hierarchy) or a write-back network this instance created. The edge
   ! rules live in HierarchyGraph%add_dependency.
   subroutine graph_add_dependency(this, network_id, source, target, rc)
      class(ComponentGraph), target, intent(inout) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: source
      type(NodeId), intent(in) :: target
      integer, optional, intent(out) :: rc

      type(HierarchyResources), pointer :: resources

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: add_dependency called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: add_dependency called on a frozen graph')
      _ASSERT(this%is_forward_network(network_id) .or. this%owns_network(network_id), 'ComponentGraph: add_dependency - unknown DependencyNetworkId')

      resources => get_hierarchy_resources(this%hierarchy_id)
      ! rc passes straight through so a failure raises one exception, not two
      call resources%graph%add_dependency(network_id, source, target, rc=rc)
   end subroutine graph_add_dependency

   ! Returns the item's name when adding source -> target to the forward
   ! network would give StateItemNode target a second, different producer;
   ! '' otherwise (also once finalized).
   function graph_forward_producer_conflict(this, source, target) result(item_name)
      character(:), allocatable :: item_name
      class(ComponentGraph), target, intent(in) :: this
      type(NodeId), intent(in) :: source
      type(NodeId), intent(in) :: target

      type(HierarchyResources), pointer :: resources

      item_name = ''
      if (this%is_finalized()) return
      resources => get_hierarchy_resources(this%hierarchy_id)
      item_name = resources%graph%forward_producer_conflict(source, target)
   end function graph_forward_producer_conflict

   ! True iff id is registered in this hierarchy's shared HierarchyGraph by
   ! ANY component; it does not answer "is this mine" (owns_node()).
   logical function graph_allowed_foreign_node(this, id) result(allowed)
      class(ComponentGraph), target, intent(in) :: this
      type(NodeId), intent(in) :: id

      type(HierarchyResources), pointer :: resources

      allowed = .false.
      if (this%is_finalized()) return
      resources => get_hierarchy_resources(this%hierarchy_id)
      allowed = resources%graph%has_node(id)
   end function graph_allowed_foreign_node

   ! -- ports / bindings / resource index ---------------------------------

   function graph_next_port_id(this, rc) result(id)
      class(ComponentGraph), intent(inout) :: this
      integer, optional, intent(out) :: rc
      type(PortId) :: id

      integer :: status

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: next_port_id called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: next_port_id called on a frozen graph')

      id = this%port_generator%next(status)
      _ASSERT(status == 0, 'ComponentGraph: PortId generator exhausted')

      _RETURN(_SUCCESS)
   end function graph_next_port_id

   ! Not finalized, not frozen, port_id valid and not already bound (no
   ! silent replace). node_id must be registered in this hierarchy by any
   ! component: a mirrored import port's node is a child component's real
   ! NodeId.
   subroutine graph_add_import_port(this, port_id, node_id, rc)
      class(ComponentGraph), target, intent(inout) :: this
      type(PortId), intent(in) :: port_id
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: add_import_port called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: add_import_port called on a frozen graph')
      _ASSERT(port_id%is_valid(), 'ComponentGraph: add_import_port requires a PortId obtained via next_port_id()')
      _ASSERT(this%ports%import_ports%count(port_id) == 0, 'ComponentGraph: add_import_port - PortId is already bound')
      _ASSERT(this%allowed_foreign_node(node_id), 'ComponentGraph: add_import_port - NodeId is not registered anywhere in this hierarchy')

      call this%ports%import_ports%insert(port_id, node_id)

      _RETURN(_SUCCESS)
   end subroutine graph_add_import_port

   ! Optional qualified_name records an export-propagation override (see
   ! GraphPortRegistry); absent for a directly advertised export, present for
   ! a propagated one. As for import ports, any node registered in this
   ! hierarchy is admitted: a propagated export's node is a descendant's.
   subroutine graph_add_export_port(this, port_id, node_id, rc, qualified_name)
      class(ComponentGraph), target, intent(inout) :: this
      type(PortId), intent(in) :: port_id
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc
      character(*), optional, intent(in) :: qualified_name

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: add_export_port called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: add_export_port called on a frozen graph')
      _ASSERT(port_id%is_valid(), 'ComponentGraph: add_export_port requires a PortId obtained via next_port_id()')
      _ASSERT(this%ports%export_ports%count(port_id) == 0, 'ComponentGraph: add_export_port - PortId is already bound')
      _ASSERT(this%allowed_foreign_node(node_id), 'ComponentGraph: add_export_port - NodeId is not registered anywhere in this hierarchy')

      call this%ports%export_ports%insert(port_id, node_id)
      if (present(qualified_name)) then
         call this%ports%export_port_names%insert(port_id, qualified_name)
      end if

      _RETURN(_SUCCESS)
   end subroutine graph_add_export_port

   ! The name an exact-match connection matches this export port against:
   ! the export-propagation override if one was recorded for port_id, else
   ! the node's own unqualified short_name. Returns '' if port_id is unbound
   ! or not a StateItemNode (not an export candidate).
   ! '' is never a valid export name (names come from a VariableSpec short
   ! name or child/name).
   function graph_get_export_port_name(this, port_id) result(name)
      class(ComponentGraph), target, intent(in) :: this
      type(PortId), intent(in) :: port_id
      character(:), allocatable :: name

      character(:), pointer :: override
      type(NodeId), pointer :: node_id
      class(GraphNode), pointer :: generic_node

      allocate(name, source='')
      if (this%is_finalized()) return

      override => this%ports%export_port_names%at(port_id)
      if (associated(override)) then
         name = override
         return
      end if

      node_id => this%ports%export_ports%at(port_id)
      if (.not. associated(node_id)) return
      generic_node => this%get_node(node_id)
      if (.not. associated(generic_node)) return
      select type (generic_node)
      class is (StateItemNode)
         name = generic_node%get_short_name()
      end select
   end function graph_get_export_port_name

   ! First export port (in PortId order) whose get_export_port_name equals
   ! name; node_id is its node. Skips unnamed ports and targets that are not
   ! StateItemNodes. found is .false. once finalized and for an empty name
   ! (an unbound or non-StateItemNode port's name is '', which would
   ! otherwise match). Scans in place; get_export_ports would copy the table.
   function graph_find_export_port(this, name, node_id) result(found)
      class(ComponentGraph), target, intent(in) :: this
      character(*), intent(in) :: name
      type(NodeId), intent(out) :: node_id
      logical :: found

      type(PortIdNodeIdMapIterator) :: iter
      class(GraphNode), pointer :: candidate_node
      character(:), allocatable :: candidate_name

      found = .false.
      if (this%is_finalized()) return
      if (len(name) == 0) return

      associate (e => this%ports%export_ports%ftn_end())
         iter = this%ports%export_ports%ftn_begin()
         do while (iter /= e)
            call iter%next()
            candidate_node => this%get_node(iter%second())
            if (.not. associated(candidate_node)) cycle
            select type (candidate_node)
            class is (StateItemNode)
               candidate_name = this%get_export_port_name(iter%first())
               if (len(candidate_name) == 0) cycle
               if (candidate_name == name) then
                  found = .true.
                  node_id = iter%second()
                  return
               end if
            class default
               ! Not a StateItemNode: not an export candidate.
            end select
         end do
      end associate
   end function graph_find_export_port

   ! Is the pair (id, name) present in the export-port table? Both must
   ! match, not id alone: in a diamond-shaped hierarchy one export NodeId can
   ! legitimately appear under several qualified names, and only an identical
   ! pair indicates a repeat advertise. Unnamed ports never match. Scans in
   ! place; .false. once finalized.
   function graph_has_export_port(this, id, name) result(found)
      class(ComponentGraph), target, intent(in) :: this
      type(NodeId), intent(in) :: id
      character(*), intent(in) :: name
      logical :: found

      type(PortIdNodeIdMapIterator) :: iter
      character(:), allocatable :: candidate_name

      found = .false.
      if (this%is_finalized()) return

      associate (e => this%ports%export_ports%ftn_end())
         iter = this%ports%export_ports%ftn_begin()
         do while (iter /= e)
            call iter%next()
            if (.not. (iter%second() == id)) cycle
            candidate_name = this%get_export_port_name(iter%first())
            if (len(candidate_name) == 0) cycle
            if (candidate_name == name) then
               found = .true.
               return
            end if
         end do
      end associate
   end function graph_has_export_port

   ! Does any import port hold node_id as its VALUE (not a key: PortId keys
   ! are freshly minted, so a key check would never match)? A mirrored import
   ! stores the child's NodeId, so this is hierarchy-wide. .false. once
   ! finalized.
   function graph_has_import_port_value(this, node_id) result(found)
      class(ComponentGraph), target, intent(in) :: this
      type(NodeId), intent(in) :: node_id
      logical :: found

      type(PortIdNodeIdMapIterator) :: iter

      found = .false.
      if (this%is_finalized()) return

      associate (e => this%ports%import_ports%ftn_end())
         iter = this%ports%import_ports%ftn_begin()
         do while (iter /= e)
            call iter%next()
            if (iter%second() == node_id) then
               found = .true.
               return
            end if
         end do
      end associate
   end function graph_has_import_port_value

   ! Full import-port table, returned by value; empty once finalized like
   ! every other post-finalize accessor.
   function graph_get_import_ports(this) result(ports)
      class(ComponentGraph), target, intent(in) :: this
      type(PortIdNodeIdMap) :: ports

      if (this%is_finalized()) return
      ports = this%ports%import_ports
   end function graph_get_import_ports

   function graph_get_export_ports(this) result(ports)
      class(ComponentGraph), target, intent(in) :: this
      type(PortIdNodeIdMap) :: ports

      if (this%is_finalized()) return
      ports = this%ports%export_ports
   end function graph_get_export_ports

   ! -- transform port bindings --

   ! Validates: graph not finalized/frozen; network_id is the forward network
   ! or owned by this instance. The rest (port declaration, kind constraint,
   ! storage) is HierarchyGraph%bind_port.
   subroutine graph_bind_port(this, network_id, node_id, port_name, target_id, rc)
      class(ComponentGraph), target, intent(inout) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: port_name
      type(NodeId), intent(in) :: target_id
      integer, optional, intent(out) :: rc

      type(HierarchyResources), pointer :: resources

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: bind_port called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: bind_port called on a frozen graph')
      _ASSERT(this%is_forward_network(network_id) .or. this%owns_network(network_id), 'ComponentGraph: bind_port - unknown DependencyNetworkId')

      resources => get_hierarchy_resources(this%hierarchy_id)
      ! rc passes straight through so a failure raises one exception, not two
      call resources%graph%bind_port(network_id, node_id, port_name, target_id, rc=rc)
   end subroutine graph_bind_port

   function graph_get_port_binding(this, network_id, node_id, port_name) result(target_id)
      class(ComponentGraph), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: port_name
      type(NodeId), pointer :: target_id

      type(HierarchyResources), pointer :: resources

      target_id => null()
      if (this%is_finalized()) return
      resources => get_hierarchy_resources(this%hierarchy_id)
      target_id => resources%graph%get_port_binding(network_id, node_id, port_name)
   end function graph_get_port_binding

   function graph_get_port_bindings(this, network_id, node_id) result(port_map)
      class(ComponentGraph), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      type(StateItemMemberMap) :: port_map

      type(HierarchyResources), pointer :: resources
      type(PortBindingTable), pointer :: table

      if (this%is_finalized()) return
      resources => get_hierarchy_resources(this%hierarchy_id)
      table => resources%graph%get_port_bindings_ptr()
      port_map = table%get_bindings(network_id, node_id)
   end function graph_get_port_bindings

   subroutine graph_add_resource_index(this, key, node_id, rc)
      class(ComponentGraph), intent(inout) :: this
      character(*), intent(in) :: key
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: add_resource_index called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: add_resource_index called on a frozen graph')
      _ASSERT(this%owns_node(node_id), 'ComponentGraph: add_resource_index - NodeId is not owned by this graph')
      _ASSERT(this%resource_index%count(key) == 0, 'ComponentGraph: add_resource_index - key is already bound')

      call this%resource_index%insert(key, node_id)

      _RETURN(_SUCCESS)
   end subroutine graph_add_resource_index

   function graph_get_resource_index(this, key) result(node_id)
      class(ComponentGraph), target, intent(in) :: this
      character(*), intent(in) :: key
      type(NodeId), pointer :: node_id

      node_id => null()
      if (this%is_finalized()) return
      node_id => this%resource_index%at(key)
   end function graph_get_resource_index

   ! Every INTERNAL item's own short name (its resource_index key with
   ! the INTERNAL_ITEM_KEY_PREFIX stripped), for a caller that needs to
   ! enumerate already-advertised INTERNAL items rather than look one up
   ! by exact name (template expansion's own pattern match, see
   ! GraphBuilder.F90's matching_internal_item_names).
   function graph_get_internal_item_names(this) result(names)
      class(ComponentGraph), target, intent(in) :: this
      type(StringVector) :: names

      type(StateItemMemberMapIterator) :: iter
      character(:), allocatable :: key
      integer :: prefix_len

      if (this%is_finalized()) return
      prefix_len = len(INTERNAL_ITEM_KEY_PREFIX)
      iter = this%resource_index%ftn_begin()
      do while (iter /= this%resource_index%ftn_end())
         call iter%next()
         key = iter%first()
         if (len(key) > prefix_len) then
            if (key(1:prefix_len) == INTERNAL_ITEM_KEY_PREFIX) then
               call names%push_back(key(prefix_len + 1:))
            end if
         end if
      end do
   end function graph_get_internal_item_names

   ! Hierarchy-wide index of built extension chains, expression evaluations
   ! and collections, so a second declaring component reuses them. Unlike
   ! the resource index, the node need not be owned by this instance.
   subroutine graph_add_reuse_entry(this, key, node_id, rc)
      class(ComponentGraph), intent(inout) :: this
      character(*), intent(in) :: key
      type(NodeId), intent(in) :: node_id
      integer, optional, intent(out) :: rc

      type(HierarchyResources), pointer :: resources
      integer :: status

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: add_reuse_entry called after finalize')
      _ASSERT(.not. this%is_frozen(), 'ComponentGraph: add_reuse_entry called on a frozen graph')
      _ASSERT(this%allowed_foreign_node(node_id), 'ComponentGraph: add_reuse_entry - NodeId is not registered anywhere in this hierarchy')

      resources => get_hierarchy_resources(this%hierarchy_id)
      call resources%graph%add_reuse_entry(key, node_id, _RC)

      _RETURN(_SUCCESS)
   end subroutine graph_add_reuse_entry

   function graph_get_reuse_entry(this, key, rc) result(node_id)
      class(ComponentGraph), intent(in) :: this
      character(*), intent(in) :: key
      integer, optional, intent(out) :: rc
      type(NodeId), pointer :: node_id

      type(HierarchyResources), pointer :: resources

      node_id => null()
      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: get_reuse_entry called after finalize')
      resources => get_hierarchy_resources(this%hierarchy_id)
      node_id => resources%graph%get_reuse_entry(key)

      _RETURN(_SUCCESS)
   end function graph_get_reuse_entry

   ! -- validation / lifecycle --

   ! Validates each write-back network this instance owns, on its
   ! own. The forward network spans the hierarchy and is validated once, by
   ! freeze_forward_network. A write-back target may also have a forward
   ! producer: the one-producer rule is per network and each pull walks one
   ! network.
   subroutine graph_validate(this, rc)
      class(ComponentGraph), target, intent(in) :: this
      integer, optional, intent(out) :: rc

      type(DependencyNetworkIdSetIterator) :: net_iter
      type(DependencyNetworkId) :: net_id
      type(HierarchyResources), pointer :: resources
      integer :: status

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: validate called after finalize')
      resources => get_hierarchy_resources(this%hierarchy_id)

      net_iter = this%own_network_ids%ftn_begin()
      do while (net_iter /= this%own_network_ids%ftn_end())
         call net_iter%next()
         net_id = net_iter%of()
         call resources%graph%validate_network(net_id, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine graph_validate

   ! Validates first (no freeze state changes on
   ! failure), then freezes every write-back network this instance owns,
   ! then the instance itself. Idempotent if already frozen. The forward
   ! network is frozen by freeze_forward_network.
   subroutine graph_freeze(this, rc)
      class(ComponentGraph), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

      type(DependencyNetworkIdSetIterator) :: net_iter
      type(DependencyNetworkId) :: net_id
      type(DependencyNetwork), pointer :: network
      integer :: status

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: freeze called after finalize')

      if (this%is_frozen()) then
         _RETURN(_SUCCESS)
      end if

      call this%validate(_RC)

      net_iter = this%own_network_ids%ftn_begin()
      do while (net_iter /= this%own_network_ids%ftn_end())
         call net_iter%next()
         net_id = net_iter%of()
         network => this%get_network(net_id)
         if (associated(network)) call network%freeze()
      end do

      this%lifecycle_status = GRAPH_LIFECYCLE_FROZEN

      _RETURN(_SUCCESS)
   end subroutine graph_freeze

   ! Validates and freezes the hierarchy's forward network. Called once per
   ! hierarchy (the freeze hook), through any of its graphs. Idempotent.
   subroutine graph_freeze_forward_network(this, rc)
      class(ComponentGraph), target, intent(inout) :: this
      integer, optional, intent(out) :: rc

      type(HierarchyResources), pointer :: resources

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: freeze_forward_network called after finalize')
      resources => get_hierarchy_resources(this%hierarchy_id)
      ! rc passes straight through so a failure raises one exception, not two
      call resources%graph%freeze_forward_network(rc=rc)
   end subroutine graph_freeze_forward_network

   ! Frozen and finalized are both "structure is immutable" states -
   ! finalize() may be called directly from mutable (finalize does not
   ! require a prior freeze), so this reports true for either.
   logical function graph_is_frozen(this) result(frozen)
      class(ComponentGraph), intent(in) :: this

      frozen = this%lifecycle_status /= GRAPH_LIFECYCLE_MUTABLE
   end function graph_is_frozen

   ! Explicit, fallible, never folded into a destructor.
   subroutine graph_finalize(this, rc)
      class(ComponentGraph), intent(inout) :: this
      integer, optional, intent(out) :: rc

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: finalize called on an already-finalized graph')

      this%lifecycle_status = GRAPH_LIFECYCLE_FINALIZED

      _RETURN(_SUCCESS)
   end subroutine graph_finalize

   logical function graph_is_finalized(this) result(finalized)
      class(ComponentGraph), intent(in) :: this

      finalized = this%lifecycle_status == GRAPH_LIFECYCLE_FINALIZED
   end function graph_is_finalized

   ! -- full-graph enumeration (public; needed by the graph-neutral --------
   ! -- exporter (REQ-VIZ-003) and any other caller that must walk the -----
   ! -- whole graph via public API only) -----------------------------------

   ! Copy of this instance's own_node_ids record; empty once finalized like
   ! every other post-finalize accessor.
   function graph_get_node_ids(this) result(ids)
      class(ComponentGraph), target, intent(in) :: this
      type(NodeIdSet) :: ids

      if (this%is_finalized()) return
      ids = this%own_node_ids
   end function graph_get_node_ids

   ! Number of nodes this instance registered, without copying the id set.
   integer function graph_get_node_count(this) result(n)
      class(ComponentGraph), intent(in) :: this

      n = 0
      if (this%is_finalized()) return
      n = int(this%own_node_ids%size())
   end function graph_get_node_count

   ! The forward network plus the write-back networks this instance created.
   function graph_get_network_ids(this) result(ids)
      class(ComponentGraph), target, intent(in) :: this
      type(DependencyNetworkIdSet) :: ids

      if (this%is_finalized()) return
      ids = this%own_network_ids
      call ids%insert(this%get_forward_network_id())
   end function graph_get_network_ids

   ! Size of get_network_ids (the forward network plus the write-back
   ! networks this instance created), without copying the id set.
   integer function graph_get_network_count(this) result(n)
      class(ComponentGraph), intent(in) :: this

      n = 0
      if (this%is_finalized()) return
      n = 1 + int(this%own_network_ids%size())
   end function graph_get_network_count

   ! -- demand-driven update ------------------------------------------------

   ! Delegates to HierarchyGraph%update, which follows the forward network
   ! unless network_id names another; ownership is not checked.
   subroutine graph_update_item(this, node_id, network_id, rc)
      class(ComponentGraph), target, intent(in) :: this
      type(NodeId), intent(in) :: node_id
      type(DependencyNetworkId), optional, intent(in) :: network_id
      integer, optional, intent(out) :: rc

      type(HierarchyResources), pointer :: resources

      _ASSERT(.not. this%is_finalized(), 'ComponentGraph: update called after finalize')
      resources => get_hierarchy_resources(this%hierarchy_id)
      ! rc passes straight through so a failure raises one exception, not two
      call resources%graph%update(node_id, rc=rc, network_id=network_id)
   end subroutine graph_update_item

end module mapl_ComponentGraph_mod
