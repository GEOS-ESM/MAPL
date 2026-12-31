#include "MAPL.h"

!------------------------------------------------------------------------------
! mapl_BridgeProbeInvoker_mod: a test-only Invoker of the bridge_probe
! contracts. Every Run, for each Handler of its import BP_CB, it does what
! the mode says:
!   'cycle' (default): execute get, read the field in the State it is handed
!     and the attribute mix_like, add 0.001 to every defined cell, ask for
!     the State again (its edit must still be there), execute put;
!   'cycle_plain': the same without reading mix_like;
!   'put_only': look at the State, execute put with no get before it;
!   'get_apply': execute get, add 0.001, execute the inout method apply and
!     read the field again;
!   'apply_first': execute the inout method apply with no get before it;
!   'idle': do nothing, so a test can drive the handles itself.
! What it saw is module data for the test to read; the module sits in a
! shared library the test links. Both Invokers of a test share the log, in
! run order.
!------------------------------------------------------------------------------
module mapl_BridgeProbeInvoker_mod
   use mapl_Generic_api, only: MAPL_GridCompSetEntryPoint, &
        MAPL_GridCompGetOuterMeta, MAPL_GridCompAddVarSpec
   use mapl_VariableSpec_mod, only: VariableSpec, make_VariableSpec
   use mapl_StateItem_mod, only: MAPL_STATEITEM_STATE
   use mapl_OuterMetaComponent_mod, only: OuterMetaComponent
   use mapl_GraphBuilder_mod, only: begin_callback_collection, &
        CallbackCollectionIterator, CallbackMemberHandle
   use mapl_CallbackAttributeAccess_mod, only: MAPL_CallbackGetAttribute
   use mapl_field_api, only: MAPL_FieldGet
   use MAPL_Constants, only: MAPL_UNDEFINED_REAL64
   use mapl_ErrorHandling_mod
   use esmf
   implicit none(type, external)
   private

   public :: setServices
   public :: reset_invoker_log
   public :: set_invoker_mode
   public :: invoker_data
   public :: run_data_ptr
   public :: num_runs
   public :: seen_after_get
   public :: seen_after_reget
   public :: seen_after_put
   public :: seen_after_apply
   public :: undefined_after_get
   public :: mix_like_seen
   public :: units_seen

   character(*), parameter :: BP_IMPORT_NAME = 'BP_CB'
   integer, parameter :: MAX_LOG = 8
   real(ESMF_KIND_R8), parameter :: INVOKER_DELTA = 0.001_ESMF_KIND_R8

   type :: DataPtr
      real(ESMF_KIND_R8), pointer :: p(:,:) => null()
   end type DataPtr

   ! The storage of the field the Invoker was handed at its last run.
   real(ESMF_KIND_R8), pointer, save :: invoker_data(:,:) => null()
   integer, save :: runs = 0
   character(len=16), save :: mode = 'cycle'
   type(DataPtr), save :: run_ptrs(MAX_LOG)
   real(ESMF_KIND_R8), save :: after_get(MAX_LOG) = 0
   real(ESMF_KIND_R8), save :: after_reget(MAX_LOG) = 0
   real(ESMF_KIND_R8), save :: after_put(MAX_LOG) = 0
   real(ESMF_KIND_R8), save :: after_apply(MAX_LOG) = 0
   real(ESMF_KIND_R8), save :: undefined_seen(MAX_LOG) = 0
   character(len=32), save :: mix_like_text = ''
   character(len=64), save :: units_text(MAX_LOG) = ''

contains

   subroutine setServices(gridcomp, interface_name, rc)
      type(ESMF_GridComp) :: gridcomp
      character(*), intent(in) :: interface_name
      integer, intent(out) :: rc

      type(VariableSpec) :: import_spec
      integer :: status

      import_spec = make_VariableSpec(ESMF_STATEINTENT_IMPORT, &
           short_name=BP_IMPORT_NAME, itemtype=MAPL_STATEITEM_STATE, &
           callback_interface=interface_name, _RC)
      call MAPL_GridCompAddVarSpec(gridcomp, import_spec, _RC)
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_RUN, run, &
           phase_name='run', _RC)

      _RETURN(_SUCCESS)
   end subroutine setServices

   subroutine reset_invoker_log()
      integer :: i

      runs = 0
      mode = 'cycle'
      after_get = 0
      after_reget = 0
      after_put = 0
      after_apply = 0
      undefined_seen = 0
      do i = 1, MAX_LOG
         nullify(run_ptrs(i)%p)
      end do
      mix_like_text = ''
      units_text = ''
      nullify(invoker_data)
   end subroutine reset_invoker_log

   subroutine set_invoker_mode(new_mode)
      character(*), intent(in) :: new_mode

      mode = new_mode
   end subroutine set_invoker_mode

   ! The field the i-th run was handed, to compare copies between Invokers.
   function run_data_ptr(i) result(p)
      integer, intent(in) :: i
      real(ESMF_KIND_R8), pointer :: p(:,:)

      p => run_ptrs(i)%p
   end function run_data_ptr

   integer function num_runs() result(n)
      n = runs
   end function num_runs

   real(ESMF_KIND_R8) function seen_after_get(i) result(value)
      integer, intent(in) :: i
      value = after_get(i)
   end function seen_after_get

   ! What the i-th run read after editing and asking for the State again.
   real(ESMF_KIND_R8) function seen_after_reget(i) result(value)
      integer, intent(in) :: i
      value = after_reget(i)
   end function seen_after_reget

   ! What the i-th run read from its field after put.
   real(ESMF_KIND_R8) function seen_after_put(i) result(value)
      integer, intent(in) :: i
      value = after_put(i)
   end function seen_after_put

   real(ESMF_KIND_R8) function seen_after_apply(i) result(value)
      integer, intent(in) :: i
      value = after_apply(i)
   end function seen_after_apply

   ! Cell (2,1) as the i-th run read it after get.
   real(ESMF_KIND_R8) function undefined_after_get(i) result(value)
      integer, intent(in) :: i
      value = undefined_seen(i)
   end function undefined_after_get

   function mix_like_seen() result(text)
      character(:), allocatable :: text

      text = trim(mix_like_text)
   end function mix_like_seen

   function units_seen(i) result(text)
      integer, intent(in) :: i
      character(:), allocatable :: text

      text = trim(units_text(i))
   end function units_seen

   ! Reads the State the Invoker is handed: the field (kept as quantity) and
   ! its units go to the log, and mix_like when with_attribute.
   subroutine look(handle, with_attribute, quantity, rc)
      type(CallbackMemberHandle), intent(in) :: handle
      logical, intent(in) :: with_attribute
      real(ESMF_KIND_R8), pointer, intent(out) :: quantity(:,:)
      integer, optional, intent(out) :: rc

      type(ESMF_State) :: state
      type(ESMF_Field) :: field
      character(len=32) :: mix_like
      character(:), allocatable :: units
      integer :: status

      state = handle%get_state(_RC)
      call ESMF_StateGet(state, 'quantity', field, _RC)
      call ESMF_FieldGet(field, farrayPtr=quantity, _RC)
      call MAPL_FieldGet(field, units=units, _RC)
      if (with_attribute) then
         call MAPL_CallbackGetAttribute(state, 'mix_like', mix_like, _RC)
         mix_like_text = mix_like
      end if

      if (runs <= MAX_LOG) then
         run_ptrs(runs)%p => quantity
         units_text(runs) = units
      end if
      invoker_data => quantity

      _RETURN(_SUCCESS)
   end subroutine look

   subroutine run(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gridcomp
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      type(OuterMetaComponent), pointer :: outer_meta
      type(CallbackCollectionIterator) :: iter
      type(CallbackMemberHandle) :: handle
      real(ESMF_KIND_R8), pointer :: quantity(:,:), again(:,:)
      integer :: status
      integer :: k

      call MAPL_GridCompGetOuterMeta(gridcomp, outer_meta, _RC)
      iter = begin_callback_collection(outer_meta, BP_IMPORT_NAME, _RC)

      call iter%advance()
      do while (.not. iter%done())
         handle = iter%current(_RC)
         runs = runs + 1
         k = min(runs, MAX_LOG)

         select case (trim(mode))
         case ('cycle', 'cycle_plain')
            call handle%execute('get', _RC)
            call look(handle, trim(mode) == 'cycle', quantity, _RC)
            after_get(k) = quantity(1,1)
            undefined_seen(k) = quantity(2,1)
            where (quantity /= MAPL_UNDEFINED_REAL64)
               quantity = quantity + INVOKER_DELTA
            end where
            call look(handle, .false., again, _RC)
            after_reget(k) = again(1,1)
            call handle%execute('put', _RC)
         case ('put_only')
            call look(handle, .false., quantity, _RC)
            call handle%execute('put', _RC)
         case ('get_apply')
            call handle%execute('get', _RC)
            call look(handle, .false., quantity, _RC)
            after_get(k) = quantity(1,1)
            quantity = quantity + INVOKER_DELTA
            call handle%execute('apply', _RC)
            after_apply(k) = quantity(1,1)
         case ('apply_first')
            call look(handle, .false., quantity, _RC)
            call handle%execute('apply', _RC)
         case ('idle')
            call iter%advance()
            cycle
         case default
            _FAIL('BridgeProbeInvoker: unknown mode')
         end select
         after_put(k) = quantity(1,1)
         call iter%advance()
      end do

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
      _UNUSED_DUMMY(clock)
   end subroutine run

end module mapl_BridgeProbeInvoker_mod

subroutine setServicesBridgeProbeInvokerUnits(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_BridgeProbeInvoker_mod, only: invoker_setServices => setServices
   implicit none(type, external)
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call invoker_setServices(gridcomp, 'bridge_probe', _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesBridgeProbeInvokerUnits

subroutine setServicesBridgeProbeInvokerMilli(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_BridgeProbeInvoker_mod, only: invoker_setServices => setServices
   implicit none(type, external)
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call invoker_setServices(gridcomp, 'bridge_probe_milli', _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesBridgeProbeInvokerMilli

subroutine setServicesBridgeProbeInvokerPlain(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_BridgeProbeInvoker_mod, only: invoker_setServices => setServices
   implicit none(type, external)
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call invoker_setServices(gridcomp, 'bridge_probe_plain', _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesBridgeProbeInvokerPlain

subroutine setServicesBridgeProbeInvokerBad(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_BridgeProbeInvoker_mod, only: invoker_setServices => setServices
   implicit none(type, external)
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call invoker_setServices(gridcomp, 'bridge_probe_bad', _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesBridgeProbeInvokerBad

subroutine setServicesBridgeProbeInvokerGrid(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_BridgeProbeInvoker_mod, only: invoker_setServices => setServices
   implicit none(type, external)
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call invoker_setServices(gridcomp, 'bridge_probe_grid', _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesBridgeProbeInvokerGrid
