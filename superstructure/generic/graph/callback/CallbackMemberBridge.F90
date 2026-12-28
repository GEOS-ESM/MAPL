#include "MAPL.h"

!------------------------------------------------------------------------------
! CallbackMemberBridge: what one Invoker needs when a matched Handler's
! member differs from the Invoker's contract in a characteristic MAPL can
! convert. The Handler's attached procedure always runs on the Handler's own
! State (the owner's Fields). The Invoker is handed a per-Invoker copy State:
! the converted copy Field for each bridged argument, and an alias (or the
! shared item) for every other member, plus a copy of the State's Info so the
! contract attributes stay readable.
!
! Data moves in two directions per argument, each by the Transform the
! differing characteristic built (GraphBuilder never names a kind):
!   forward: owner Field -> copy Field   (after a method that writes it)
!   back:    copy Field  -> owner Field  (before a method that reads it)
! The copy is filled from the owner once, when the copy State is built (the
! first get_state or execute), before the Invoker can see or write it. A back
! step therefore never sends an unfilled copy to the owner, and never
! overwrites what the Invoker wrote.
!
! Shared metadata stays current without sharing the objects. After a method
! the declared State-scoped attributes and call scalars are copied from the
! Handler's State to the copy State and the copy Field's Info is refreshed
! from the owner Field (the copy's own units are written again). Before a
! method the declared call scalars are copied from the copy State to the
! Handler's State. Only scalar values are carried.
!
! A member with no differing characteristic never gets a bridge: the Invoker
! works in place on the Handler's State.
!------------------------------------------------------------------------------
module mapl_CallbackMemberBridge_mod
   use mapl_Transform_mod, only: Transform
   use mapl_PortSpecMap_mod, only: PortSpecMap, PortSpecMapIterator, operator(/=)
   use mapl_PortNameGraphStateItemMap_mod, only: PortNameGraphStateItemMap
   use mapl_GraphStateItem_mod, only: GraphStateItem
   use mapl_StateItemCharacteristic_mod, only: StateItemCharacteristic, SYNC_PHASE_ADVERTISED
   use mapl_FieldNamedAlias_mod, only: MAPL_NamedAlias
   use mapl_FieldPointerUtilities_mod, only: FieldClone
   use gFTL2_StringVector, only: StringVector
   use mapl_InfoUtilities_mod, only: MAPL_InfoGetValueKind, MAPL_InfoGetShared, MAPL_InfoSetShared, &
        INFO_VALUE_INTEGER, INFO_VALUE_REAL, INFO_VALUE_LOGICAL, INFO_VALUE_STRING, InfoValueKind, operator(==)
   use ESMF, only: ESMF_State, ESMF_StateCreate, ESMF_StateGet, ESMF_StateAdd, ESMF_StateDestroy, ESMF_FieldDestroy
   use ESMF, only: ESMF_KIND_I4, ESMF_KIND_R8
   use ESMF, only: ESMF_Field, ESMF_FieldBundle, ESMF_Info, ESMF_InfoGetFromHost, ESMF_InfoUpdate
   use ESMF, only: ESMF_StateItem_Flag, ESMF_STATEITEM_FIELD, ESMF_STATEITEM_FIELDBUNDLE
   use ESMF, only: ESMF_STATEITEM_STATE, ESMF_MAXSTR
   use ESMF, only: operator(==)
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: CallbackMemberBridge
   public :: CallbackArgumentBridge
   public :: single_port_name

   type :: CharacteristicBox
      class(StateItemCharacteristic), allocatable :: characteristic
   end type CharacteristicBox

   type :: CallbackArgumentBridge
      logical :: active = .false.
      character(:), allocatable :: name
      class(Transform), allocatable :: forward
      class(Transform), allocatable :: back
      character(:), allocatable :: forward_in, forward_out, back_in, back_out
      ! The Invoker's side of each characteristic the copy differs in.
      type(CharacteristicBox), allocatable :: goals(:)
      type(ESMF_Field) :: owner_field
      type(ESMF_Field) :: copy_field
   end type CallbackArgumentBridge

   type :: CallbackMemberBridge
      type(CallbackArgumentBridge), allocatable :: arguments(:)
      type(ESMF_State) :: copy_state
      logical :: realized = .false.
      ! Keys, relative to the shared namespace, of the scalars carried
      ! Handler -> copy after a method and copy -> Handler before one.
      type(StringVector) :: forward_keys
      type(StringVector) :: return_keys
   contains
      procedure :: set_scalar_keys => bridge_set_scalar_keys
      procedure :: release => bridge_release
      procedure :: before_method => bridge_before_method
      procedure :: after_method => bridge_after_method
      procedure :: init => bridge_init
      procedure :: find => bridge_find
      procedure :: realize => bridge_realize
      procedure :: run_forward => bridge_run_forward
      procedure :: run_back => bridge_run_back
      procedure :: get_state => bridge_get_state
   end type CallbackMemberBridge

contains

   subroutine bridge_init(this, num_arguments)
      class(CallbackMemberBridge), intent(inout) :: this
      integer, intent(in) :: num_arguments

      if (allocated(this%arguments)) deallocate(this%arguments)
      allocate(this%arguments(num_arguments))
   end subroutine bridge_init

   ! Index of the active bridged argument called name, 0 if none.
   function bridge_find(this, name) result(index)
      class(CallbackMemberBridge), intent(in) :: this
      character(*), intent(in) :: name
      integer :: index

      integer :: i

      index = 0
      if (.not. allocated(this%arguments)) return
      do i = 1, size(this%arguments)
         if (.not. this%arguments(i)%active) cycle
         if (this%arguments(i)%name == name) then
            index = i
            return
         end if
      end do
   end function bridge_find

   ! The one port of a Transform that has exactly one in the given
   ! direction; anything else cannot be driven from a callback copy.
   function single_port_name(ports, rc) result(name)
      type(PortSpecMap), target, intent(in) :: ports
      integer, optional, intent(out) :: rc
      character(:), allocatable :: name

      type(PortSpecMapIterator) :: iter
      integer :: count

      name = ''
      count = 0
      iter = ports%ftn_begin()
      do while (iter /= ports%ftn_end())
         call iter%next()
         count = count + 1
         name = iter%first()
      end do
      _ASSERT(count == 1, 'CallbackMemberBridge: a bridging Transform must have exactly one input and one output port')

      _RETURN(_SUCCESS)
   end function single_port_name

   subroutine bridge_set_scalar_keys(this, forward_keys, return_keys)
      class(CallbackMemberBridge), intent(inout) :: this
      type(StringVector), intent(in) :: forward_keys
      type(StringVector), intent(in) :: return_keys

      this%forward_keys = forward_keys
      this%return_keys = return_keys
   end subroutine bridge_set_scalar_keys

   ! Builds the copy State from the Handler's own State (once) and fills each
   ! copy from its owner Field. Needs the owner Fields to exist, so it is
   ! called when the Invoker first asks for the member, not at connect. A
   ! failure leaves nothing behind: the pieces built so far are released, so a
   ! later call starts clean.
   subroutine bridge_realize(this, handler_state, rc)
      class(CallbackMemberBridge), intent(inout) :: this
      type(ESMF_State), intent(inout) :: handler_state
      integer, optional, intent(out) :: rc

      integer :: status

      if (this%realized) then
         _RETURN(_SUCCESS)
      end if

      call build_copy_state(this, handler_state, rc=status)
      if (status == 0) call prime_copies(this, rc=status)
      if (status /= 0) then
         call this%release()
         _FAIL('CallbackMemberBridge: could not build the Invoker copy of a callback member (see the error just before)')
      end if

      this%realized = .true.

      _RETURN(_SUCCESS)
   end subroutine bridge_realize

   subroutine build_copy_state(this, handler_state, rc)
      class(CallbackMemberBridge), intent(inout) :: this
      type(ESMF_State), intent(inout) :: handler_state
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i, n, index, k
      character(len=ESMF_MAXSTR), allocatable :: names(:)
      type(ESMF_StateItem_Flag), allocatable :: item_types(:)
      character(len=ESMF_MAXSTR) :: state_name
      type(ESMF_Field) :: field, alias
      type(ESMF_FieldBundle) :: bundle, bundle_alias
      type(ESMF_State) :: member_state, state_alias
      type(ESMF_Info) :: source_info, copy_info
      type(GraphStateItem) :: handle
      character(:), allocatable :: msg

      call ESMF_StateGet(handler_state, name=state_name, itemCount=n, _RC)
      this%copy_state = ESMF_StateCreate(name=trim(state_name), _RC)
      allocate(names(n), item_types(n))
      call ESMF_StateGet(handler_state, itemNameList=names, itemTypeList=item_types, _RC)

      do i = 1, n
         index = this%find(trim(names(i)))
         if (item_types(i) == ESMF_STATEITEM_FIELD) then
            call ESMF_StateGet(handler_state, trim(names(i)), field, _RC)
            if (index > 0) then
               this%arguments(index)%owner_field = field
               call FieldClone(field, this%arguments(index)%copy_field, name=trim(names(i)), _RC)
               call handle%set(this%arguments(index)%copy_field, _RC)
               do k = 1, size(this%arguments(index)%goals)
                  call this%arguments(index)%goals(k)%characteristic%write_info(handle, SYNC_PHASE_ADVERTISED, _RC)
               end do
               call ESMF_StateAdd(this%copy_state, [this%arguments(index)%copy_field], _RC)
            else
               alias = MAPL_NamedAlias(field, name=trim(names(i)), _RC)
               call ESMF_StateAdd(this%copy_state, [alias], _RC)
            end if
         else
            msg = 'CallbackMemberBridge: a bridged argument is not a Field in the Handler State: ' // trim(names(i))
            _ASSERT(index == 0, msg)
            if (item_types(i) == ESMF_STATEITEM_FIELDBUNDLE) then
               call ESMF_StateGet(handler_state, trim(names(i)), bundle, _RC)
               bundle_alias = MAPL_NamedAlias(bundle, name=trim(names(i)), _RC)
               call ESMF_StateAdd(this%copy_state, [bundle_alias], _RC)
            else if (item_types(i) == ESMF_STATEITEM_STATE) then
               call ESMF_StateGet(handler_state, trim(names(i)), member_state, _RC)
               state_alias = MAPL_NamedAlias(member_state, name=trim(names(i)), _RC)
               call ESMF_StateAdd(this%copy_state, [state_alias], _RC)
            end if
         end if
      end do

      ! The recorded interface, handler and checked marks, and the scalars
      ! as they are now; later changes travel through after_method.
      call ESMF_InfoGetFromHost(handler_state, source_info, _RC)
      call ESMF_InfoGetFromHost(this%copy_state, copy_info, _RC)
      call ESMF_InfoUpdate(copy_info, source_info, recursive=.true., _RC)

      _RETURN(_SUCCESS)
   end subroutine build_copy_state

   ! The copy starts as the owner's values, so an Invoker that writes it
   ! (before or without a get) never loses its data to a later fill.
   subroutine prime_copies(this, rc)
      class(CallbackMemberBridge), intent(inout) :: this
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      character(:), allocatable :: msg

      do i = 1, size(this%arguments)
         if (.not. this%arguments(i)%active) cycle
         call this%run_forward(i, rc=status)
         msg = "callback argument '" // this%arguments(i)%name // &
              "': the owner's Field cannot be converted into the Invoker's copy (the Field must be a real Field)"
         _ASSERT(status == 0, msg)
      end do

      _RETURN(_SUCCESS)
   end subroutine prime_copies

   ! Destroys what realize built: the copy Fields and the copy State
   ! container. The Handler's Fields and State, which the aliases in the copy
   ! State point at, are never destroyed.
   subroutine bridge_release(this)
      class(CallbackMemberBridge), intent(inout) :: this

      integer :: i, status

      if (allocated(this%arguments)) then
         do i = 1, size(this%arguments)
            if (.not. this%arguments(i)%active) cycle
            call ESMF_FieldDestroy(this%arguments(i)%copy_field, noGarbage=.true., rc=status)
         end do
      end if
      call ESMF_StateDestroy(this%copy_state, noGarbage=.true., rc=status)
      this%realized = .false.
   end subroutine bridge_release

   function bridge_get_state(this) result(state)
      class(CallbackMemberBridge), intent(in) :: this
      type(ESMF_State) :: state

      state = this%copy_state
   end function bridge_get_state

   ! Before a method: the Invoker's call scalars reach the Handler's State.
   subroutine bridge_before_method(this, handler_state, rc)
      class(CallbackMemberBridge), intent(inout) :: this
      type(ESMF_State), intent(inout) :: handler_state
      integer, optional, intent(out) :: rc

      integer :: status

      call copy_scalars(this%copy_state, handler_state, this%return_keys, _RC)

      _RETURN(_SUCCESS)
   end subroutine bridge_before_method

   ! After a method: the Handler's attributes and call scalars reach the copy
   ! State, and each copy Field's Info follows its owner Field (the copy's own
   ! characteristics, units for one, are written again on top). ESMF's Info
   ! update has no MAPL facade for a Field's whole Info.
   subroutine bridge_after_method(this, handler_state, rc)
      class(CallbackMemberBridge), intent(inout) :: this
      type(ESMF_State), intent(inout) :: handler_state
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i, k
      type(ESMF_Info) :: owner_info, copy_info
      type(GraphStateItem) :: handle

      call copy_scalars(handler_state, this%copy_state, this%forward_keys, _RC)

      do i = 1, size(this%arguments)
         if (.not. this%arguments(i)%active) cycle
         call ESMF_InfoGetFromHost(this%arguments(i)%owner_field, owner_info, _RC)
         call ESMF_InfoGetFromHost(this%arguments(i)%copy_field, copy_info, _RC)
         call ESMF_InfoUpdate(copy_info, owner_info, recursive=.true., _RC)
         call handle%set(this%arguments(i)%copy_field, _RC)
         do k = 1, size(this%arguments(i)%goals)
            call this%arguments(i)%goals(k)%characteristic%write_info(handle, SYNC_PHASE_ADVERTISED, _RC)
         end do
      end do

      _RETURN(_SUCCESS)
   end subroutine bridge_after_method

   ! Copies each named scalar that is set in source to destination, by its
   ! stored kind. A key the source does not hold is left alone.
   subroutine copy_scalars(source, destination, keys, rc)
      type(ESMF_State), intent(inout) :: source
      type(ESMF_State), intent(inout) :: destination
      type(StringVector), intent(in) :: keys
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: i
      type(InfoValueKind) :: kind
      integer(ESMF_KIND_I4) :: i_value
      real(ESMF_KIND_R8) :: r_value
      logical :: l_value
      character(:), allocatable :: s_value, key

      do i = 1, keys%size()
         key = keys%of(i)
         call MAPL_InfoGetValueKind(source, key, kind, _RC)
         if (kind == INFO_VALUE_INTEGER) then
            call MAPL_InfoGetShared(source, key=key, value=i_value, _RC)
            call MAPL_InfoSetShared(destination, key=key, value=i_value, _RC)
         else if (kind == INFO_VALUE_REAL) then
            call MAPL_InfoGetShared(source, key=key, value=r_value, _RC)
            call MAPL_InfoSetShared(destination, key=key, value=r_value, _RC)
         else if (kind == INFO_VALUE_LOGICAL) then
            call MAPL_InfoGetShared(source, key=key, value=l_value, _RC)
            call MAPL_InfoSetShared(destination, key=key, value=l_value, _RC)
         else if (kind == INFO_VALUE_STRING) then
            call MAPL_InfoGetShared(source, key=key, value=s_value, _RC)
            call MAPL_InfoSetShared(destination, key=key, value=s_value, _RC)
         end if
      end do

      _RETURN(_SUCCESS)
   end subroutine copy_scalars

   ! owner -> copy
   subroutine bridge_run_forward(this, index, rc)
      class(CallbackMemberBridge), intent(inout) :: this
      integer, intent(in) :: index
      integer, optional, intent(out) :: rc

      integer :: status
      type(PortNameGraphStateItemMap) :: inputs, outputs
      type(GraphStateItem) :: in_item, out_item

      call in_item%set(this%arguments(index)%owner_field, _RC)
      call out_item%set(this%arguments(index)%copy_field, _RC)
      call inputs%insert(this%arguments(index)%forward_in, in_item)
      call outputs%insert(this%arguments(index)%forward_out, out_item)
      call this%arguments(index)%forward%compute(inputs, outputs, status)
      _VERIFY(status)

      _RETURN(_SUCCESS)
   end subroutine bridge_run_forward

   ! copy -> owner
   subroutine bridge_run_back(this, index, rc)
      class(CallbackMemberBridge), intent(inout) :: this
      integer, intent(in) :: index
      integer, optional, intent(out) :: rc

      integer :: status
      type(PortNameGraphStateItemMap) :: inputs, outputs
      type(GraphStateItem) :: in_item, out_item

      call in_item%set(this%arguments(index)%copy_field, _RC)
      call out_item%set(this%arguments(index)%owner_field, _RC)
      call inputs%insert(this%arguments(index)%back_in, in_item)
      call outputs%insert(this%arguments(index)%back_out, out_item)
      call this%arguments(index)%back%compute(inputs, outputs, status)
      _VERIFY(status)

      _RETURN(_SUCCESS)
   end subroutine bridge_run_back

end module mapl_CallbackMemberBridge_mod
