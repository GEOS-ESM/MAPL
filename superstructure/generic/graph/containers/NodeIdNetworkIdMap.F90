!------------------------------------------------------------------------------
! NodeIdNetworkIdMap: gFTL map of NodeId -> DependencyNetworkId, the network
! a transform node is bound in (PortBindingTable).
!------------------------------------------------------------------------------
module mapl_NodeIdNetworkIdMap_mod
   use mapl_NodeId_mod, only: NodeId, operator(<)
   use mapl_DependencyNetworkId_mod, only: DependencyNetworkId

#define Key NodeId
#define Key_LT(a,b) (a < b)
#define T DependencyNetworkId
#define Map NodeIdNetworkIdMap
#define MapIterator NodeIdNetworkIdMapIterator
#define Pair NodeIdNetworkIdPair

#include "map/template.inc"

#undef Pair
#undef MapIterator
#undef Map
#undef T
#undef Key_LT
#undef Key

end module mapl_NodeIdNetworkIdMap_mod
