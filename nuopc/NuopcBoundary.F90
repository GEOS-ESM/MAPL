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
   use mapl_AspectId_mod, only: CLASS_ASPECT_ID, STANDARD_NAME_ASPECT_ID, UNITS_ASPECT_ID
   use mapl_state_api, only: MAPL_StateGet
   use mapl_ErrorHandling_mod
   implicit none(type,external)
   private

   public :: advertise_boundary
   public :: realize_boundary
   public :: BoundaryCopy
   public :: collect_import_copies
   public :: copy_imports

   ! NUOPC fills only the declared import's field (the family primary).
   ! A child import with the same name is a further member of that family
   ! with its own field, which MAPL would otherwise fill from a producer.
   type :: BoundaryCopy
      type(ESMF_Field) :: src
      type(ESMF_Field) :: dst
   end type BoundaryCopy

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
         ! a declared import are consumers too; copy_imports feeds them.
         call primary%activate(_RC)
         if (is_import) call activate_extensions(family, _RC)
         call get_field_metadata(primary, short_name, standard_name, units, _RC)
         call NUOPC_Advertise(nuopc_state, StandardName=standard_name, Units=units, &
              name=short_name, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine advertise_boundary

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

   ! Pairs each boundary import's field with the fields of the other members
   ! of its family. Call after MAPL has allocated the fields.
   subroutine collect_import_copies(registry, copies, rc)
      type(StateRegistry), target, intent(inout) :: registry
      type(BoundaryCopy), allocatable, intent(out) :: copies(:)
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i, j
      type(VirtualConnectionPt) :: pattern
      type(VirtualConnectionPtVector), target :: v_pts
      type(VirtualConnectionPt), pointer :: v_pt
      type(ExtensionFamily), pointer :: family
      type(StateItemSpec), pointer :: primary, member
      type(ESMF_Field) :: src, dst

      allocate(copies(0))
      pattern = VirtualConnectionPt(ESMF_STATEINTENT_IMPORT, '^.*$')
      v_pts = registry%filter(pattern)

      do i = 1, v_pts%size()
         v_pt => v_pts%of(i)
         if (v_pt%get_comp_name() /= '') cycle
         family => registry%get_extension_family(v_pt, _RC)
         if (.not. family%has_primary()) cycle
         primary => family%get_primary(_RC)
         if (.not. is_field_spec(primary)) cycle

         src = get_field(primary, _RC)
         do j = 2, family%num_variants()
            member => family%get_spec(j)
            if (.not. is_field_spec(member)) cycle
            dst = get_field(member, _RC)
            copies = [copies, BoundaryCopy(src, dst)]
         end do
      end do

      _RETURN(_SUCCESS)
   end subroutine collect_import_copies

   ! Run after the NUOPC connectors have updated the boundary imports.
   subroutine copy_imports(copies, rc)
      type(BoundaryCopy), intent(inout) :: copies(:)
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i

      do i = 1, size(copies)
         call ESMF_FieldCopy(fieldOut=copies(i)%dst, fieldIn=copies(i)%src, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine copy_imports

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

   function get_field(spec, rc) result(field)
      type(ESMF_Field) :: field
      type(StateItemSpec), pointer, intent(in) :: spec
      integer, optional, intent(out) :: rc

      integer :: status
      class(StateItemAspect), pointer :: aspect
      type(ESMF_Field), allocatable :: payload

      aspect => spec%get_aspect_by_id(CLASS_ASPECT_ID, _RC)
      select type (aspect)
      type is (FieldClassAspect)
         call aspect%get_payload(field=payload, _RC)
      class default
         _FAIL('boundary item is not a Field')
      end select
      _ASSERT(allocated(payload), 'boundary Field has no payload')
      field = payload

      _RETURN(_SUCCESS)
   end function get_field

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
