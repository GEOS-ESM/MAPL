!------------------------------------------------------------------------------
! NetworkIdNodeIdSetMap: gFTL map of DependencyNetworkId -> NodeIdSet, the
! transform nodes bound in each network (PortBindingTable).
!------------------------------------------------------------------------------
module mapl_NetworkIdNodeIdSetMap_mod
   use mapl_DependencyNetworkId_mod, only: DependencyNetworkId, operator(<)
   use mapl_NodeIdSet_mod, only: NodeIdSet

#define Key DependencyNetworkId
#define Key_LT(a,b) (a < b)
#define T NodeIdSet
#define Map NetworkIdNodeIdSetMap
#define MapIterator NetworkIdNodeIdSetMapIterator
#define Pair NetworkIdNodeIdSetPair

#include "map/template.inc"

#undef Pair
#undef MapIterator
#undef Map
#undef T
#undef Key_LT
#undef Key

end module mapl_NetworkIdNodeIdSetMap_mod
