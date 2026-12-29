#include "MAPL.h"

!------------------------------------------------------------------------------
! mapl_BridgeProbeHandler_mod: a test-only Handler of the bridge_probe
! contracts. It owns one 2-D field (the INTERNAL item the export member
! "quantity" aliases) and attaches:
!   get: adds 1 to every defined cell, so a get that changes the owner is
!        visible to whatever moves data after it;
!   put: records the field it sees, so a put that reads the owner shows
!        whether the Invoker's values reached it first;
!   apply: adds 10 to every defined cell.
! The YAML section "bridge_probe_handler" holds the field name, its initial
! value, and optionally the contract name with a mix_like value (set on the
! State) and undefined_cell (cell (2,1) starts as MAPL_UNDEFINED_REAL64).
!
! The log is module data in a shared library the test links, so the dlopen the
! framework does for the component finds the same module data.
!------------------------------------------------------------------------------
module mapl_BridgeProbeHandler_mod
   use mapl_Generic_api, only: MAPL_GridCompSetEntryPoint, MAPL_GridCompGet, &
        MAPL_GridCompGetInternalState, MAPL_GridCompAddVarSpec
   use mapl_VariableSpec_mod, only: VariableSpec, make_VariableSpec
   use mapl_StateItem_mod, only: MAPL_STATEITEM_STATE, MAPL_STATEITEM_FIELD
   use mapl_VerticalStaggerLoc_mod, only: VERTICAL_STAGGER_NONE
   use mapl_HorizontalDimsSpec_mod, only: HORIZONTAL_DIMS_GEOM
   use mapl_StateAddMethod_mod, only: StateAddMethod
   use mapl_InfoUtilities_mod, only: MAPL_InfoSetShared
   use MAPL_Constants, only: MAPL_UNDEFINED_REAL64
   use mapl_ErrorHandling_mod
   use esmf
   implicit none(type, external)
   private

   public :: setServices
   public :: declare_export_in_code
   public :: reset_handler_log
   public :: owner_data
   public :: get_calls
   public :: put_calls
   public :: apply_calls
   public :: put_seen

   character(*), parameter :: CALLBACK_STATE_NAME = 'BP_CB'
   character(*), parameter :: HANDLER_SECTION = 'bridge_probe_handler'
   integer, parameter :: MAX_LOG = 8

   ! The owner's own storage, for the test to compare with the Invoker's view.
   real(ESMF_KIND_R8), pointer, save :: owner_data(:,:) => null()
   integer, save :: num_get_calls = 0
   integer, save :: num_put_calls = 0
   integer, save :: num_apply_calls = 0
   real(ESMF_KIND_R8), save :: seen_by_put(MAX_LOG) = 0

contains

   subroutine setServices(gridcomp, rc)
      type(ESMF_GridComp) :: gridcomp
      integer, intent(out) :: rc

      integer :: status

      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_INITIALIZE, &
           initialize, _RC)
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_RUN, run, &
           phase_name='run', _RC)

      _RETURN(_SUCCESS)
   end subroutine setServices

   ! The callback State BP_CB with member quantity aliasing BP001, declared
   ! in code with no contract: YAML members need one, and a Handler with
   ! none matches Invokers of several contracts.
   subroutine declare_export_in_code(gridcomp, rc)
      type(ESMF_GridComp) :: gridcomp
      integer, optional, intent(out) :: rc

      type(VariableSpec) :: export_spec, member
      integer :: status

      member = make_VariableSpec(ESMF_STATEINTENT_EXPORT, &
           short_name='quantity', &
           itemtype=MAPL_STATEITEM_FIELD, &
           vertical_stagger=VERTICAL_STAGGER_NONE, &
           horizontal_dims_spec=HORIZONTAL_DIMS_GEOM, _RC)
      member%callback_member_alias = 'BP001'
      export_spec = make_VariableSpec(ESMF_STATEINTENT_EXPORT, &
           short_name=CALLBACK_STATE_NAME, &
           itemtype=MAPL_STATEITEM_STATE, _RC)
      call export_spec%declare_member('quantity', member, _RC)
      call MAPL_GridCompAddVarSpec(gridcomp, export_spec, _RC)

      _RETURN(_SUCCESS)
   end subroutine declare_export_in_code

   subroutine reset_handler_log()
      num_get_calls = 0
      num_put_calls = 0
      num_apply_calls = 0
      seen_by_put = 0
      nullify(owner_data)
   end subroutine reset_handler_log

   integer function get_calls() result(n)
      n = num_get_calls
   end function get_calls

   integer function put_calls() result(n)
      n = num_put_calls
   end function put_calls

   integer function apply_calls() result(n)
      n = num_apply_calls
   end function apply_calls

   ! The value of the owner's field when the i-th put procedure ran.
   function put_seen(i) result(value)
      integer, intent(in) :: i
      real(ESMF_KIND_R8) :: value

      value = seen_by_put(i)
   end function put_seen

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
      logical :: is_present, undefined_cell
      integer :: status

      call MAPL_GridCompGet(gridcomp, hconfig=hconfig, _RC)
      call MAPL_GridCompGetInternalState(gridcomp, internal_state, _RC)
      handler_cfg = ESMF_HConfigCreateAt(hconfig, keyString=HANDLER_SECTION, &
           _RC)

      field_name = ESMF_HConfigAsString(handler_cfg, keyString='field', _RC)
      call ESMF_StateGet(internal_state, field_name, field, _RC)
      call ESMF_FieldGet(field, farrayPtr=owner_data, _RC)
      owner_data = ESMF_HConfigAsR8(handler_cfg, keyString='initial', _RC)
      undefined_cell = .false.
      is_present = ESMF_HConfigIsDefined(handler_cfg, &
           keyString='undefined_cell', _RC)
      if (is_present) undefined_cell = ESMF_HConfigAsLogical(handler_cfg, &
           keyString='undefined_cell', _RC)
      if (undefined_cell) owner_data(2,1) = MAPL_UNDEFINED_REAL64

      call ESMF_StateGet(exportState, CALLBACK_STATE_NAME, cb_state, _RC)

      is_present = ESMF_HConfigIsDefined(handler_cfg, keyString='mix_like', _RC)
      if (is_present) then
         interface_name = ESMF_HConfigAsString(handler_cfg, &
              keyString='interface', _RC)
         mix_like = ESMF_HConfigAsString(handler_cfg, keyString='mix_like', _RC)
         call MAPL_InfoSetShared(cb_state, interface_name // '/mix_like', &
              mix_like, _RC)
      end if

      call StateAddMethod(cb_state, 'get', get_method, _RC)
      call StateAddMethod(cb_state, 'put', put_method, _RC)
      call StateAddMethod(cb_state, 'apply', apply_method, _RC)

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

      real(ESMF_KIND_R8), pointer :: quantity(:,:)
      integer :: status

      call field_data(state, quantity, _RC)
      where (quantity /= MAPL_UNDEFINED_REAL64) quantity = quantity + 1
      num_get_calls = num_get_calls + 1

      _RETURN(_SUCCESS)
   end subroutine get_method

   subroutine put_method(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      real(ESMF_KIND_R8), pointer :: quantity(:,:)
      integer :: status

      call field_data(state, quantity, _RC)
      num_put_calls = num_put_calls + 1
      if (num_put_calls <= MAX_LOG) seen_by_put(num_put_calls) = quantity(1,1)

      _RETURN(_SUCCESS)
   end subroutine put_method

   subroutine apply_method(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      real(ESMF_KIND_R8), pointer :: quantity(:,:)
      integer :: status

      call field_data(state, quantity, _RC)
      where (quantity /= MAPL_UNDEFINED_REAL64) quantity = quantity + 10
      num_apply_calls = num_apply_calls + 1

      _RETURN(_SUCCESS)
   end subroutine apply_method

   subroutine field_data(state, quantity, rc)
      type(ESMF_State), intent(inout) :: state
      real(ESMF_KIND_R8), pointer, intent(out) :: quantity(:,:)
      integer, optional, intent(out) :: rc

      type(ESMF_Field) :: field
      integer :: status

      call ESMF_StateGet(state, 'quantity', field, _RC)
      call ESMF_FieldGet(field, farrayPtr=quantity, _RC)

      _RETURN(_SUCCESS)
   end subroutine field_data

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

subroutine setServicesBridgeProbeHandlerAny(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_BridgeProbeHandler_mod, only: handler_setServices => setServices, &
        declare_export_in_code
   implicit none(type, external)
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call declare_export_in_code(gridcomp, _RC)
   call handler_setServices(gridcomp, _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesBridgeProbeHandlerAny
