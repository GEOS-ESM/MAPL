#include "MAPL.h"

!------------------------------------------------------------------------------
! mapl_BridgeProbeHandler_mod: a test-only Handler of the bridge_probe and
! bridge_probe_plain contracts. It owns one 2-D field (the INTERNAL item the
! export member "quantity" aliases) and attaches:
!   get: adds 1 to the field, so a get that changes the owner is visible
!        to whatever moves data after it;
!   put: records the field it sees, so a put that reads the owner shows
!        whether the Invoker's values reached it first, then adds put_adds
!        (default 0) to the owner, so a stray refresh of the Invoker's copy
!        after put would show;
!   apply: adds 10 to the field.
! get sets mix_like to "after_get" when the YAML asks for it with
! get_sets_mix_like.
! The YAML section "bridge_probe_handler" holds the field name, its initial
! value, the contract name, an optional mix_like value, put_noop and put_adds.
!
! The log is module data in a shared library the test links, so the dlopen the
! framework does for the component finds the same module data.
!------------------------------------------------------------------------------
module mapl_BridgeProbeHandler_mod
   use mapl_Generic_api, only: MAPL_GridCompSetEntryPoint, MAPL_GridCompGet, &
        MAPL_GridCompGetInternalState
   use MAPL, only: MAPL_NOOP_METHOD
   use mapl_StateAddMethod_mod, only: StateAddMethod
   use mapl_InfoUtilities_mod, only: MAPL_InfoSetShared, MAPL_InfoGetShared, MAPL_InfoGetValueKind, &
        InfoValueKind, INFO_VALUE_INTEGER, operator(==)
   use mapl_ErrorHandling_mod
   use esmf
   implicit none(type, external)
   private

   public :: setServices
   public :: CALLBACK_STATE_NAME
   public :: reset_handler_log
   public :: owner_data
   public :: get_calls
   public :: put_calls
   public :: put_seen
   public :: request_seen

   character(*), parameter :: CALLBACK_STATE_NAME = 'BP_CB'
   character(*), parameter :: HANDLER_SECTION = 'bridge_probe_handler'
   integer, parameter :: MAX_LOG = 8

   ! The owner's own storage, for the test to compare with the Invoker's view.
   real(ESMF_KIND_R8), pointer, save :: owner_data(:,:) => null()
   integer, save :: num_get_calls = 0
   integer, save :: num_put_calls = 0
   real(ESMF_KIND_R8), save :: seen_by_put(MAX_LOG) = 0
   real(ESMF_KIND_R8), save :: put_adds_value = 0
   logical, save :: get_sets_mix_like = .false.
   integer, save :: request_in_put = -1
   character(:), allocatable, save :: interface_name_saved

contains

   subroutine setServices(gridcomp, rc)
      type(ESMF_GridComp) :: gridcomp
      integer, intent(out) :: rc

      integer :: status

      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_INITIALIZE, initialize, _RC)
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_RUN, run, phase_name='run', _RC)

      _RETURN(_SUCCESS)
   end subroutine setServices

   subroutine reset_handler_log()
      num_get_calls = 0
      num_put_calls = 0
      seen_by_put = 0
      put_adds_value = 0
      get_sets_mix_like = .false.
      request_in_put = -1
      nullify(owner_data)
   end subroutine reset_handler_log

   integer function get_calls() result(n)
      n = num_get_calls
   end function get_calls

   integer function put_calls() result(n)
      n = num_put_calls
   end function put_calls

   ! The value of the owner's field when the i-th put procedure ran.
   function put_seen(i) result(value)
      integer, intent(in) :: i
      real(ESMF_KIND_R8) :: value

      value = seen_by_put(i)
   end function put_seen

   ! The call scalar request as the last put saw it on the Handler's State.
   integer function request_seen() result(value)
      value = request_in_put
   end function request_seen

   subroutine initialize(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gridcomp
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      type(ESMF_HConfig) :: hconfig, handler_cfg
      type(ESMF_State) :: internal_state, cb_state
      type(ESMF_Field) :: field
      character(:), allocatable :: field_name, interface_name, mix_like
      logical :: is_present, put_noop
      integer :: status

      call MAPL_GridCompGet(gridcomp, hconfig=hconfig, _RC)
      call MAPL_GridCompGetInternalState(gridcomp, internal_state, _RC)
      handler_cfg = ESMF_HConfigCreateAt(hconfig, keyString=HANDLER_SECTION, _RC)

      field_name = ESMF_HConfigAsString(handler_cfg, keyString='field', _RC)
      interface_name = ESMF_HConfigAsString(handler_cfg, keyString='interface', _RC)
      call ESMF_StateGet(internal_state, field_name, field, _RC)
      call ESMF_FieldGet(field, farrayPtr=owner_data, _RC)
      owner_data = ESMF_HConfigAsR8(handler_cfg, keyString='initial', _RC)

      call ESMF_StateGet(exportState, CALLBACK_STATE_NAME, cb_state, _RC)

      is_present = ESMF_HConfigIsDefined(handler_cfg, keyString='mix_like', _RC)
      if (is_present) then
         mix_like = ESMF_HConfigAsString(handler_cfg, keyString='mix_like', _RC)
         call MAPL_InfoSetShared(cb_state, interface_name // '/mix_like', mix_like, _RC)
      end if

      is_present = ESMF_HConfigIsDefined(handler_cfg, keyString='put_adds', _RC)
      if (is_present) put_adds_value = ESMF_HConfigAsR8(handler_cfg, keyString='put_adds', _RC)
      is_present = ESMF_HConfigIsDefined(handler_cfg, keyString='get_sets_mix_like', _RC)
      if (is_present) get_sets_mix_like = ESMF_HConfigAsLogical(handler_cfg, keyString='get_sets_mix_like', _RC)
      interface_name_saved = interface_name

      call StateAddMethod(cb_state, 'get', get_method, _RC)
      call StateAddMethod(cb_state, 'apply', apply_method, _RC)
      put_noop = .false.
      is_present = ESMF_HConfigIsDefined(handler_cfg, keyString='put_noop', _RC)
      if (is_present) put_noop = ESMF_HConfigAsLogical(handler_cfg, keyString='put_noop', _RC)
      if (put_noop) then
         call StateAddMethod(cb_state, 'put', MAPL_NOOP_METHOD, _RC)
      else
         call StateAddMethod(cb_state, 'put', put_method, _RC)
      end if

      call ESMF_HConfigDestroy(handler_cfg, _RC)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(clock)
   end subroutine initialize

   subroutine run(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gridcomp
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      rc = ESMF_SUCCESS
      _UNUSED_DUMMY(gridcomp)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
      _UNUSED_DUMMY(clock)
   end subroutine run

   subroutine get_method(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      type(ESMF_Field) :: field
      real(ESMF_KIND_R8), pointer :: quantity(:,:)
      integer :: status

      call ESMF_StateGet(state, 'quantity', field, _RC)
      call ESMF_FieldGet(field, farrayPtr=quantity, _RC)
      quantity = quantity + 1
      num_get_calls = num_get_calls + 1
      if (get_sets_mix_like) then
         call MAPL_InfoSetShared(state, interface_name_saved // '/mix_like', 'after_get', _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine get_method

   subroutine put_method(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      type(ESMF_Field) :: field
      real(ESMF_KIND_R8), pointer :: quantity(:,:)
      type(InfoValueKind) :: kind
      integer :: status

      call ESMF_StateGet(state, 'quantity', field, _RC)
      call ESMF_FieldGet(field, farrayPtr=quantity, _RC)
      num_put_calls = num_put_calls + 1
      if (num_put_calls <= MAX_LOG) seen_by_put(num_put_calls) = quantity(1,1)
      quantity = quantity + put_adds_value
      call MAPL_InfoGetValueKind(state, interface_name_saved // '/request', kind, _RC)
      if (kind == INFO_VALUE_INTEGER) then
         call MAPL_InfoGetShared(state, key=interface_name_saved // '/request', value=request_in_put, _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine put_method

   subroutine apply_method(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      type(ESMF_Field) :: field
      real(ESMF_KIND_R8), pointer :: quantity(:,:)
      integer :: status

      call ESMF_StateGet(state, 'quantity', field, _RC)
      call ESMF_FieldGet(field, farrayPtr=quantity, _RC)
      quantity = quantity + 10

      _RETURN(_SUCCESS)
   end subroutine apply_method

end module mapl_BridgeProbeHandler_mod

subroutine setServicesBridgeProbeHandler(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_BridgeProbeHandler_mod, only: handler_setServices => setServices
   implicit none(type, external)
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call handler_setServices(gridcomp, _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesBridgeProbeHandler
