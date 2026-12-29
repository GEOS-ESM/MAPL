#include "MAPL.h"

!------------------------------------------------------------------------------
! PortBindingTable: the external (DependencyNetworkId, NodeId) -> port
! name -> NodeId table. Wraps a gFTL map of PortBindingKey ->
! StateItemMemberMap, enforcing "no silent replace" for both the
! per-(network,node) entry and individual port-name bindings within it,
! matching every other registration API in this repo (ComponentGraph's
! node/port registration, GraphStateItem's membership maps).
!
! This type does not itself know about ComponentGraph ownership or
! TransformGraphNode port declarations - those checks (network/node id
! ownership, "does this node actually declare this port name",
! kind-constraint matching) are ComponentGraph%bind_port()'s job, one
! layer up, keeping this type a plain, reusable keyed-storage container
! analogous to DependencyNetwork's own "no ownership knowledge" stance.
!------------------------------------------------------------------------------
module mapl_PortBindingTable_mod
   use mapl_PortBindingKey_mod, only: PortBindingKey
   use mapl_PortBindingKeyPortMap_mod, only: PortBindingKeyPortMap, &
        PortBindingKeyPortMapIterator, operator(/=)
   use mapl_NodeIdSet_mod, only: NodeIdSet
   use mapl_NodeIdNetworkIdMap_mod, only: NodeIdNetworkIdMap
   use mapl_NetworkIdNodeIdSetMap_mod, only: NetworkIdNodeIdSetMap
   use mapl_StateItemMemberMap_mod, only: StateItemMemberMap
   use mapl_DependencyNetworkId_mod, only: DependencyNetworkId, operator(==)
   use mapl_NodeId_mod, only: NodeId, operator(==)
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: PortBindingTable

   type :: PortBindingTable
      private
      type(PortBindingKeyPortMap) :: bindings
      ! Each node is bound in one network, so these two indexes are exact.
      type(NodeIdNetworkIdMap) :: node_network
      type(NetworkIdNodeIdSetMap) :: network_nodes
   contains
      procedure :: bind => table_bind
      procedure :: get_binding => table_get_binding
      procedure :: get_bindings => table_get_bindings
      procedure :: has_binding => table_has_binding
      procedure :: get_bindings_ptr => table_get_bindings_ptr
      procedure :: get_bound_node_ids_ptr => table_get_bound_node_ids_ptr
      procedure :: is_bound_in_other_network => table_is_bound_in_other
   end type PortBindingTable

contains

   ! Rejects rebinding an already-bound port name for the same
   ! (network, node) pair; leaves the existing binding unchanged.
   subroutine table_bind(this, network_id, node_id, port_name, target_id, rc)
      class(PortBindingTable), target, intent(inout) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: port_name
      type(NodeId), intent(in) :: target_id
      integer, optional, intent(out) :: rc

      type(PortBindingKey) :: key
      type(StateItemMemberMap), pointer :: port_map
      type(StateItemMemberMap) :: empty_map
      type(NodeIdSet) :: empty_set
      type(DependencyNetworkId), pointer :: home
      type(NodeIdSet), pointer :: nodes

      home => this%node_network%at(node_id)
      if (associated(home)) then
         _ASSERT(home == network_id, 'PortBindingTable: node is already bound in another network')
      end if

      key = PortBindingKey(network_id, node_id)
      if (this%bindings%count(key) == 0) then
         call this%bindings%insert(key, empty_map)
         call this%node_network%insert(node_id, network_id)
         if (this%network_nodes%count(network_id) == 0) then
            call this%network_nodes%insert(network_id, empty_set)
         end if
         nodes => this%network_nodes%at(network_id)
         call nodes%insert(node_id)
      end if

      port_map => this%bindings%at(key)
      _ASSERT(port_map%count(port_name) == 0, 'PortBindingTable: port name is already bound for this (network, node) pair')
      call port_map%insert(port_name, target_id)

      _RETURN(_SUCCESS)
   end subroutine table_bind

   ! Pointer to the bound NodeId, or null if no binding exists for this
   ! (network, node, port name) combination - the exporter degrades gracefully
   ! on a missing binding and relies on this returning null rather
   ! than failing.
   function table_get_binding(this, network_id, node_id, port_name) result(target_id)
      class(PortBindingTable), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: port_name
      type(NodeId), pointer :: target_id

      type(PortBindingKey) :: key
      type(StateItemMemberMap), pointer :: port_map

      target_id => null()
      key = PortBindingKey(network_id, node_id)
      port_map => this%bindings%at(key)
      if (.not. associated(port_map)) return
      target_id => port_map%at(port_name)
   end function table_get_binding

   ! Copy of the whole port name -> NodeId map for one (network, node)
   ! pair; empty if none bound.
   function table_get_bindings(this, network_id, node_id) result(port_map_copy)
      class(PortBindingTable), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      type(StateItemMemberMap) :: port_map_copy

      type(PortBindingKey) :: key
      type(StateItemMemberMap), pointer :: found

      key = PortBindingKey(network_id, node_id)
      found => this%bindings%at(key)
      if (associated(found)) port_map_copy = found
   end function table_get_bindings

   ! Pointer to one (network, node) pair's map; null if nothing is bound.
   function table_get_bindings_ptr(this, network_id, node_id) result(port_map)
      class(PortBindingTable), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      type(StateItemMemberMap), pointer :: port_map

      port_map => this%bindings%at(PortBindingKey(network_id, node_id))
   end function table_get_bindings_ptr

   ! Pointer to the set of nodes bound in the network; null if there are none.
   function table_get_bound_node_ids_ptr(this, network_id) result(ids)
      class(PortBindingTable), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeIdSet), pointer :: ids

      ids => this%network_nodes%at(network_id)
   end function table_get_bound_node_ids_ptr

   ! True if the node has a binding in any network other than network_id.
   logical function table_is_bound_in_other(this, network_id, node_id) &
        result(other)
      class(PortBindingTable), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id

      type(DependencyNetworkId), pointer :: home

      home => this%node_network%at(node_id)
      other = .false.
      if (associated(home)) other = .not. (home == network_id)
   end function table_is_bound_in_other

   logical function table_has_binding(this, network_id, node_id, port_name) result(has)
      class(PortBindingTable), target, intent(in) :: this
      type(DependencyNetworkId), intent(in) :: network_id
      type(NodeId), intent(in) :: node_id
      character(*), intent(in) :: port_name

      type(NodeId), pointer :: found

      found => this%get_binding(network_id, node_id, port_name)
      has = associated(found)
   end function table_has_binding

end module mapl_PortBindingTable_mod
