#include "MAPL.h"

! Temporary, limited graph support for SERVICE items. SERVICE is being
! retired in favor of callbacks; this submodule and its hooks are deleted
! with it. Every hook is a call to a procedure named service_port_*, so
! `git grep -n service_port_` lists them all:
!   - GraphBuilder.F90: the interface entries below this submodule's
!     procedures.
!   - GraphBuilder_Advertising_smod.F90 (advertise_single): every SERVICE
!     node gets its own bundle.

submodule (mapl_GraphBuilder_mod) GraphBuilder_ServicePort_smod
   use mapl_field_bundle_api, only: MAPL_FieldBundleCreate, &
        MAPL_FieldBundleSet
   use mapl_enums_api, only: MAPL_FIELDBUNDLETYPE_SERVICE, &
        MAPL_STATEITEM_ALLOCATION_ACTIVE
   use mapl_GraphNode_mod, only: GraphNode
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

end submodule GraphBuilder_ServicePort_smod
