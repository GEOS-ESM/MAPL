!------------------------------------------------------------------------------
! ComponentId: encapsulated identity type distinguishing one component's
! ComponentGraph from another within a hierarchy; the owner key of the
! HierarchyGraph node-owner map.
!
! Generated from the authoritative template IdTemplate.inc, exactly like
! NodeId/HierarchyId - a leaf value type with no dependency on any graph
! storage type.
!------------------------------------------------------------------------------
module mapl_ComponentId_mod

#define ID_NAME ComponentId
#include "IdTemplate.inc"

end module mapl_ComponentId_mod
