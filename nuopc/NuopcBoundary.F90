#include "MAPL.h"

! The NUOPC boundary of a MAPL component run under NUOPC.
!
! The MAPL hierarchy below the top-level MAPL component is opaque to NUOPC:
! the boundary is declared, not inferred. It consists of the registry items
! at the top-level component's own level (comp_name == ''):
!
!   - the component's own declared imports and exports;
!   - child exports the component explicitly re-exported.
!
! Child exports that were only propagated up carry the child's name and stay
! hidden. An import at this level with no primary is a child import that
! nothing in the hierarchy provides and that the component never declared;
! that is an error, since NUOPC would otherwise import it silently.
!
! Two ways to find these items. The registry path above reads the legacy
! StateRegistry. The graph path (advertise_boundary_graph,
! wire_boundary_imports, complete_boundary_exports,
! mark_boundary_imports_updated) reads the component's
! dependency graph and uses the GraphBuilder layer's external-import procedures; it
! needs the graph mode.
module mapl_NuopcBoundary_mod
   use esmf
   use NUOPC, only: NUOPC_Advertise, NUOPC_Realize, NUOPC_GetStateMemberLists
   use mapl_StateRegistry_mod, only: StateRegistry
   use mapl_VirtualConnectionPt_mod, only: VirtualConnectionPt
   use mapl_VirtualConnectionPtVector_mod, only: VirtualConnectionPtVector
   use mapl_ExtensionFamily_mod, only: ExtensionFamily
   use mapl_StateItemSpec_mod, only: StateItemSpec
   use mapl_StateItemAspect_mod, only: StateItemAspect
   use mapl_FieldClassAspect_mod, only: FieldClassAspect
   use mapl_StandardNameAspect_mod, only: StandardNameAspect
   use mapl_UnitsAspect_mod, only: UnitsAspect
   use mapl_AspectId_mod, only: AspectId, CLASS_ASPECT_ID, STANDARD_NAME_ASPECT_ID, UNITS_ASPECT_ID
   use mapl_ActualConnectionPt_mod, only: ActualConnectionPt
   use mapl_state_api, only: MAPL_StateGet
   use mapl_OuterMetaComponent_mod, only: OuterMetaComponent
   use mapl_ComponentGraph_mod, only: ComponentGraph
   use mapl_GraphBuilder_mod, only: item_key
   use mapl_GraphBuilderExternal_mod, only: wire_to_same_name_imports, mark_external_import_updated
   use mapl_GraphBuilderExternal_mod, only: complete_external_export
   use mapl_GraphNode_mod, only: GraphNode
   use mapl_StateItemNode_mod, only: StateItemNode
   use mapl_StateItemDescriptor_mod, only: StateItemDescriptor
   use mapl_StateItemCharacteristic_mod, only: StateItemCharacteristic
   use mapl_StateItemCharacteristicKind_mod, only: STANDARD_NAME_CHARACTERISTIC_KIND
   use mapl_StateItemCharacteristicKind_mod, only: PHYSICAL_UNITS_CHARACTERISTIC_KIND
   use mapl_StandardNameCharacteristic_mod, only: StandardNameCharacteristic, UNKNOWN_STANDARD_NAME
   use mapl_PhysicalUnitsCharacteristic_mod, only: PhysicalUnitsCharacteristic
   use mapl_PortIdNodeIdMap_mod, only: PortIdNodeIdMap, PortIdNodeIdMapIterator, operator(/=)
   use mapl_PortId_mod, only: PortId
   use mapl_NodeId_mod, only: NodeId
   use mapl_StateItem_mod, only: MAPL_STATEITEM_FIELD
   use gFTL2_StringVector, only: StringVector
   use mapl_ErrorHandling_mod
   implicit none(type,external)
   private

   public :: advertise_boundary
   public :: realize_boundary
   public :: share_imports
   public :: advertise_boundary_graph
   public :: wire_boundary_imports
   public :: complete_boundary_exports
   public :: mark_boundary_imports_updated

contains

   ! Advertises the boundary items of one state intent in nuopc_state.
   ! comp_name is used only in error messages.
   subroutine advertise_boundary(registry, nuopc_state, state_intent, comp_name, rc)
      type(StateRegistry), target, intent(inout) :: registry
      type(ESMF_State), intent(inout) :: nuopc_state
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: comp_name
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      logical :: is_import
      character(len=:), allocatable :: short_name, standard_name, units, msg
      type(VirtualConnectionPt) :: pattern
      type(VirtualConnectionPtVector), target :: v_pts
      type(VirtualConnectionPt), pointer :: v_pt
      type(ExtensionFamily), pointer :: family
      type(StateItemSpec), pointer :: primary

      is_import = (state_intent == ESMF_STATEINTENT_IMPORT)

      ! Filtering on comp_name explicitly is clearer than encoding it in the
      ! regex, which matches against full names.
      pattern = VirtualConnectionPt(state_intent, '^.*$')
      v_pts = registry%filter(pattern)

      do i = 1, v_pts%size()
         v_pt => v_pts%of(i)
         if (v_pt%get_comp_name() /= '') cycle

         short_name = v_pt%get_esmf_name()
         family => registry%get_extension_family(v_pt, _RC)

         if (.not. family%has_primary()) then
            msg = 'Unsatisfied import <' // short_name // '> is needed by a child of <' // &
                 comp_name // '> but is not provided within the hierarchy and is not ' // &
                 'declared by it. Declare it as an import of the top-level MAPL component.'
            _ASSERT(.not. is_import, msg)
            cycle
         end if

         primary => family%get_primary(_RC)
         if (.not. is_field_spec(primary)) cycle

         ! NUOPC is the consumer of a boundary export and the producer of a
         ! boundary import, so MAPL must allocate both. Child imports joined to
         ! a declared import are consumers too; share_imports feeds them.
         call primary%activate(_RC)
         if (is_import) call activate_extensions(family, _RC)
         call get_field_metadata(primary, short_name, standard_name, units, _RC)
         call NUOPC_Advertise(nuopc_state, StandardName=standard_name, Units=units, &
              name=short_name, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine advertise_boundary

   ! The graph path's advertise_boundary: the boundary is the top component's
   ! own declared imports and exports, and its re-exports (an export port
   ! with a qualified name, such as <child>/<name>, is a descendant's export
   ! passed up, and stays hidden). An import that a descendant needs, that is
   ! not provided inside, and that the component did not declare is an error.
   ! NUOPC advertises every declared Field import and export; items that are
   ! not Fields do not cross the boundary.
   subroutine advertise_boundary_graph(meta, nuopc_state, state_intent, comp_name, rc)
      class(OuterMetaComponent), target, intent(inout) :: meta
      type(ESMF_State), intent(inout) :: nuopc_state
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: comp_name
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: is_import
      type(ComponentGraph), pointer :: graph
      type(PortIdNodeIdMap) :: ports
      type(PortIdNodeIdMapIterator) :: iter
      type(PortId) :: port
      type(NodeId) :: node_id
      type(NodeId), pointer :: declared_id
      class(GraphNode), pointer :: node
      type(StateItemDescriptor), pointer :: descriptor
      character(len=:), allocatable :: short_name, standard_name, units, msg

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
            port = iter%first()
            node_id = iter%second()

            node => graph%get_node(node_id)
            _ASSERT(associated(node), 'NUOPC boundary: a port refers to a node that does not exist')
            select type (node)
            class is (StateItemNode)
               if (is_import) then
                  short_name = node%get_short_name()
                  ! A descendant's import that nothing provides.
                  if (.not. graph%owns_node(node_id)) then
                     declared_id => graph%get_resource_index(item_key(ESMF_STATEINTENT_IMPORT, short_name))
                     msg = 'Unsatisfied import <' // short_name // '> is needed by a child of <' // &
                          comp_name // '> but is not provided within the hierarchy and is not ' // &
                          'declared by it. Declare it as an import of the top-level MAPL component.'
                     _ASSERT(associated(declared_id), msg)
                     cycle
                  end if
               else
                  short_name = graph%get_export_port_name(port)
                  if (index(short_name, '/') > 0) cycle
               end if

               descriptor => node%get_descriptor()
               if (.not. (descriptor%get_declared_item_type() == MAPL_STATEITEM_FIELD)) cycle

               call get_descriptor_metadata(descriptor, short_name, standard_name, units, _RC)
               call NUOPC_Advertise(nuopc_state, StandardName=standard_name, Units=units, &
                    name=short_name, _RC)
            end select
         end do
      end associate

      _RETURN(_SUCCESS)
   end subroutine advertise_boundary_graph

   ! Wires each declared Field import of the top component to the same-name
   ! imports of its descendants. After the geometry is known and before the
   ! ACCEPT_TRANSFER that fills the descendants' states.
   subroutine wire_boundary_imports(meta, rc)
      class(OuterMetaComponent), target, intent(inout) :: meta
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      type(StringVector) :: names

      names = boundary_field_names(meta, ESMF_STATEINTENT_IMPORT, _RC)
      do i = 1, names%size()
         call wire_to_same_name_imports(meta, names%of(i), _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine wire_boundary_imports

   ! Gives each boundary export (declared or re-exported) a complete Field:
   ! NUOPC reads it, and nothing in the graph consumes it. Run with
   ! wire_boundary_imports.
   subroutine complete_boundary_exports(meta, rc)
      class(OuterMetaComponent), target, intent(inout) :: meta
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      type(StringVector) :: names

      names = boundary_field_names(meta, ESMF_STATEINTENT_EXPORT, _RC)
      do i = 1, names%size()
         call complete_external_export(meta, names%of(i), _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine complete_boundary_exports

   ! Tells the graph that NUOPC has delivered new data in the declared
   ! imports, so work downstream of them runs again.
   subroutine mark_boundary_imports_updated(meta, rc)
      class(OuterMetaComponent), target, intent(inout) :: meta
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      type(StringVector) :: names

      names = boundary_field_names(meta, ESMF_STATEINTENT_IMPORT, _RC)
      do i = 1, names%size()
         call mark_external_import_updated(meta, names%of(i), _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine mark_boundary_imports_updated

   ! Names of the boundary Field items of one intent: the imports the
   ! component's own graph owns, or its export ports without a qualified name.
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
      class(GraphNode), pointer :: node
      type(StateItemDescriptor), pointer :: descriptor
      character(len=:), allocatable :: name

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
            if (is_import) then
               if (.not. graph%owns_node(node_id)) cycle
            end if
            node => graph%get_node(node_id)
            if (.not. associated(node)) cycle
            select type (node)
            class is (StateItemNode)
               if (is_import) then
                  name = node%get_short_name()
               else
                  name = graph%get_export_port_name(iter%first())
                  if (index(name, '/') > 0) cycle
               end if
               descriptor => node%get_descriptor()
               if (.not. (descriptor%get_declared_item_type() == MAPL_STATEITEM_FIELD)) cycle
               call names%push_back(name)
            end select
         end do
      end associate

      _RETURN(_SUCCESS)
   end function boundary_field_names

   ! NUOPC accepts an empty Units; without a declared standard name the short
   ! name is used.
   subroutine get_descriptor_metadata(descriptor, short_name, standard_name, units, rc)
      type(StateItemDescriptor), intent(in) :: descriptor
      character(len=*), intent(in) :: short_name
      character(len=:), allocatable, intent(out) :: standard_name
      character(len=:), allocatable, intent(out) :: units
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemCharacteristic), allocatable :: characteristic

      standard_name = short_name
      units = ''

      if (descriptor%has_characteristic(STANDARD_NAME_CHARACTERISTIC_KIND)) then
         call descriptor%get_characteristic(STANDARD_NAME_CHARACTERISTIC_KIND, characteristic, _RC)
         select type (characteristic)
         type is (StandardNameCharacteristic)
            standard_name = characteristic%get_standard_name()
            if (standard_name == '' .or. standard_name == UNKNOWN_STANDARD_NAME) standard_name = short_name
         end select
      end if

      if (descriptor%has_characteristic(PHYSICAL_UNITS_CHARACTERISTIC_KIND)) then
         call descriptor%get_characteristic(PHYSICAL_UNITS_CHARACTERISTIC_KIND, characteristic, _RC)
         select type (characteristic)
         type is (PhysicalUnitsCharacteristic)
            units = characteristic%get_units()
         end select
      end if

      _RETURN(_SUCCESS)
   end subroutine get_descriptor_metadata

   ! Realizes every item advertised in nuopc_state with the MAPL field of the
   ! same name in mapl_state. The field object is shared, so connectors read
   ! and write MAPL's data directly.
   subroutine realize_boundary(nuopc_state, mapl_state, rc)
      type(ESMF_State), intent(inout) :: nuopc_state
      type(ESMF_State), intent(inout) :: mapl_state
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      character(len=ESMF_MAXSTR), pointer :: item_names(:)
      type(ESMF_Field) :: field

      item_names => null()
      call NUOPC_GetStateMemberLists(nuopc_state, itemNameList=item_names, _RC)
      ! NUOPC leaves the list unassociated for an empty state.
      _RETURN_UNLESS(associated(item_names))

      do i = 1, size(item_names)
         call MAPL_StateGet(mapl_state, trim(item_names(i)), field=field, _RC)
         call NUOPC_Realize(nuopc_state, field, _RC)
      end do

      deallocate(item_names)
      _RETURN(_SUCCESS)
   end subroutine realize_boundary

   ! NUOPC fills only the declared import's field, the primary of its family.
   ! A descendant import with the same name that nothing inside provides joins
   ! that family as a further member with a field of its own. Connect each
   ! member to the primary, as MAPL connects an export to the imports it
   ! feeds: the member takes the primary's field.
   !
   ! Run after the first ACCEPT_TRANSFER, when the primary is allocated and
   ! the geometry is set, and before the REALIZE_ACCEPTED that puts the
   ! members' fields into their components' states.
   !
   ! A member that differs from the primary in an aspect that needs a
   ! conversion (units, typekind, geometry, ...) is an error: the bridge
   ! shares the field and has no coupler to convert it.
   subroutine share_imports(registry, rc)
      type(StateRegistry), target, intent(inout) :: registry
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i, j
      type(VirtualConnectionPt) :: pattern
      type(VirtualConnectionPtVector), target :: v_pts
      type(VirtualConnectionPt), pointer :: v_pt
      type(ExtensionFamily), pointer :: family
      type(StateItemSpec), pointer :: primary, member
      type(ActualConnectionPt) :: actual_pt

      pattern = VirtualConnectionPt(ESMF_STATEINTENT_IMPORT, '^.*$')
      v_pts = registry%filter(pattern)

      do i = 1, v_pts%size()
         v_pt => v_pts%of(i)
         if (v_pt%get_comp_name() /= '') cycle
         family => registry%get_extension_family(v_pt, _RC)
         if (.not. family%has_primary()) cycle
         primary => family%get_primary(_RC)
         if (.not. is_field_spec(primary)) cycle

         actual_pt = ActualConnectionPt(v_pt)
         do j = 2, family%num_variants()
            member => family%get_spec(j)
            if (.not. is_field_spec(member)) cycle
            call require_same_aspects(primary, member, v_pt%get_esmf_name(), _RC)
            call member%connect(primary, actual_pt, _RC)
         end do
      end do

      _RETURN(_SUCCESS)
   end subroutine share_imports

   subroutine require_same_aspects(primary, member, name, rc)
      type(StateItemSpec), pointer, intent(in) :: primary, member
      character(*), intent(in) :: name
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      type(AspectId), allocatable :: ids(:)
      class(StateItemAspect), pointer :: src_aspect, dst_aspect
      character(:), allocatable :: differing, msg

      ids = primary%get_aspect_order(member, _RC)
      differing = ''
      do i = 1, size(ids)
         src_aspect => primary%get_aspect(ids(i), _RC)
         dst_aspect => member%get_aspect(ids(i), _RC)
         _ASSERT(associated(src_aspect) .and. associated(dst_aspect), 'aspect missing from a boundary import')
         if (src_aspect%needs_extension_for(dst_aspect)) then
            differing = differing // ' ' // ids(i)%to_string()
         end if
      end do

      if (differing /= '') then
         msg = 'A descendant import named <' // name // '> differs from the top-level import in:' // &
              differing // '. The NUOPC bridge shares the field and cannot convert it; ' // &
              'declare the same item in both.'
         _FAIL(msg)
      end if

      _RETURN(_SUCCESS)
   end subroutine require_same_aspects

   subroutine activate_extensions(family, rc)
      type(ExtensionFamily), target, intent(inout) :: family
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: j
      type(StateItemSpec), pointer :: member

      do j = 2, family%num_variants()
         member => family%get_spec(j)
         if (.not. is_field_spec(member)) cycle
         call member%activate(_RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine activate_extensions

   ! Only Field items cross the boundary: NUOPC connectors operate on fields,
   ! and there is no agreed mapping for the composite item types yet.
   logical function is_field_spec(spec)
      type(StateItemSpec), pointer, intent(in) :: spec

      integer :: status
      class(StateItemAspect), pointer :: aspect

      is_field_spec = .false.
      aspect => spec%get_aspect_by_id(CLASS_ASPECT_ID, rc=status)
      if (status /= ESMF_SUCCESS) return
      if (.not. associated(aspect)) return

      select type (aspect)
      type is (FieldClassAspect)
         is_field_spec = .true.
      end select
   end function is_field_spec

   ! NUOPC accepts an empty Units; without a declared standard name the short
   ! name is used.
   subroutine get_field_metadata(spec, short_name, standard_name, units, rc)
      type(StateItemSpec), pointer, intent(in) :: spec
      character(len=*), intent(in) :: short_name
      character(len=:), allocatable, intent(out) :: standard_name
      character(len=:), allocatable, intent(out) :: units
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemAspect), pointer :: aspect

      standard_name = short_name
      units = ''

      aspect => spec%get_aspect_by_id(STANDARD_NAME_ASPECT_ID, rc=status)
      if (status == ESMF_SUCCESS .and. associated(aspect)) then
         select type (aspect)
         type is (StandardNameAspect)
            call aspect%get_standard_name(standard_name)
            if (.not. allocated(standard_name)) standard_name = short_name
         end select
      end if

      aspect => spec%get_aspect_by_id(UNITS_ASPECT_ID, rc=status)
      if (status == ESMF_SUCCESS .and. associated(aspect)) then
         select type (aspect)
         type is (UnitsAspect)
            units = aspect%get_units(rc=status)
            if (status /= ESMF_SUCCESS) units = ''
         end select
      end if

      _RETURN(_SUCCESS)
   end subroutine get_field_metadata

end module mapl_NuopcBoundary_mod
