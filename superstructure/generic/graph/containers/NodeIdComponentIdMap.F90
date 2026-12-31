!------------------------------------------------------------------------------
! NodeIdComponentIdMap: gFTL map of NodeId -> ComponentId, the component
! whose ComponentGraph registered each node (HierarchyGraph).
!------------------------------------------------------------------------------
module mapl_NodeIdComponentIdMap_mod
   use mapl_NodeId_mod, only: NodeId, operator(<)
   use mapl_ComponentId_mod, only: ComponentId

#define Key NodeId
#define Key_LT(a,b) (a < b)
#define T ComponentId
#define Map NodeIdComponentIdMap
#define MapIterator NodeIdComponentIdMapIterator
#define Pair NodeIdComponentIdPair

#include "map/template.inc"

#undef Pair
#undef MapIterator
#undef Map
#undef T
#undef Key_LT
#undef Key

end module mapl_NodeIdComponentIdMap_mod
