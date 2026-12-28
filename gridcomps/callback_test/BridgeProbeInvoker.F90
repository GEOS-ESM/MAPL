#include "MAPL.h"

!------------------------------------------------------------------------------
! mapl_BridgeProbeInvoker_mod: a test-only Invoker of the bridge_probe and
! bridge_probe_plain contracts. Every Run, for each Handler of its import
! BP_CB, it does what its mode says (default 'cycle': executes get, reads the
! field in the State it is handed and the contract attribute mix_like, adds
! 0.001 to that field, sets the call scalar request to 42 and executes put).
! The other modes: 'put_only' (look at the State, run put), 'write_put'
! (write the State's field, run put with no get) and 'apply' (run the inout
! method apply first).
! What it saw is module data for the test to read; the module sits in a
! shared library the test links.
!------------------------------------------------------------------------------
module mapl_BridgeProbeInvoker_mod
   use mapl_Generic_api, only: MAPL_GridCompSetEntryPoint, &
        MAPL_GridCompGetOuterMeta, MAPL_GridCompAddVarSpec
   use mapl_VariableSpec_mod, only: VariableSpec, make_VariableSpec
   use mapl_StateItem_mod, only: MAPL_STATEITEM_STATE
   use mapl_OuterMetaComponent_mod, only: OuterMetaComponent
   use mapl_GraphBuilder_mod, only: begin_callback_collection, &
        CallbackCollectionIterator, CallbackMemberHandle
   use mapl_CallbackAttributeAccess_mod, only: MAPL_CallbackGetAttribute, MAPL_CallbackSetScalar
   use mapl_field_api, only: MAPL_FieldGet
   use mapl_ErrorHandling_mod
   use esmf
   implicit none(type, external)
   private

   public :: setServices
   public :: reset_invoker_log
   public :: invoker_data
   public :: set_invoker_mode
   public :: run_data_ptr
   public :: copy_after_put
   public :: num_runs
   public :: seen_after_get
   public :: mix_like_seen
   public :: copy_units_seen

   character(*), parameter :: BP_IMPORT_NAME = 'BP_CB'
   integer, parameter :: MAX_LOG = 8
   real(ESMF_KIND_R8), parameter :: INVOKER_DELTA = 0.001_ESMF_KIND_R8

   ! The storage of the field the Invoker was handed at its last run.
   real(ESMF_KIND_R8), pointer, save :: invoker_data(:,:) => null()
   integer, save :: runs = 0
   character(len=16), save :: mode = 'cycle'
   type :: DataPtr
      real(ESMF_KIND_R8), pointer :: p(:,:) => null()
   end type DataPtr
   type(DataPtr), save :: run_ptrs(MAX_LOG)
   real(ESMF_KIND_R8), save :: after_put(MAX_LOG) = 0
   real(ESMF_KIND_R8), save :: after_get(MAX_LOG) = 0
   character(len=32), save :: mix_like_text = ''
   character(len=64), save :: copy_units_text = ''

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
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_RUN, run, phase_name='run', _RC)

      _RETURN(_SUCCESS)
   end subroutine setServices

   subroutine reset_invoker_log()
      integer :: i

      runs = 0
      mode = 'cycle'
      after_get = 0
      after_put = 0
      do i = 1, MAX_LOG
         nullify(run_ptrs(i)%p)
      end do
      mix_like_text = ''
      copy_units_text = ''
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

   ! What the i-th run read from its field after put.
   function copy_after_put(i) result(value)
      integer, intent(in) :: i
      real(ESMF_KIND_R8) :: value

      value = after_put(i)
   end function copy_after_put

   integer function num_runs() result(n)
      n = runs
   end function num_runs

   ! The value the i-th Invoker run read right after get.
   function seen_after_get(i) result(value)
      integer, intent(in) :: i
      real(ESMF_KIND_R8) :: value

      value = after_get(i)
   end function seen_after_get

   function mix_like_seen() result(text)
      character(:), allocatable :: text

      text = trim(mix_like_text)
   end function mix_like_seen

   function copy_units_seen() result(text)
      character(:), allocatable :: text

      text = trim(copy_units_text)
   end function copy_units_seen

   ! Reads the State the Invoker is handed: the field (kept as quantity),
   ! mix_like and the field's units go to the log.
   subroutine look(handle, quantity, rc)
      type(CallbackMemberHandle), intent(in) :: handle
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
      call MAPL_CallbackGetAttribute(state, 'mix_like', mix_like, _RC)
      call MAPL_FieldGet(field, units=units, _RC)

      if (runs <= MAX_LOG) then
         after_get(runs) = quantity(1,1)
         run_ptrs(runs)%p => quantity
      end if
      invoker_data => quantity
      mix_like_text = mix_like
      copy_units_text = units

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
      real(ESMF_KIND_R8), pointer :: quantity(:,:)
      type(ESMF_State) :: state
      integer :: status

      call MAPL_GridCompGetOuterMeta(gridcomp, outer_meta, _RC)
      iter = begin_callback_collection(outer_meta, BP_IMPORT_NAME, _RC)

      call iter%advance()
      do while (.not. iter%done())
         handle = iter%current(_RC)
         runs = runs + 1

         select case (trim(mode))
         case ('cycle')
            call handle%execute('get', _RC)
            call look(handle, quantity, _RC)
            quantity = quantity + INVOKER_DELTA
            state = handle%get_state(_RC)
            call MAPL_CallbackSetScalar(state, 'request', 42, _RC)
            call handle%execute('put', _RC)
         case ('put_only')
            call look(handle, quantity, _RC)
            call handle%execute('put', _RC)
         case ('write_put')
            call look(handle, quantity, _RC)
            quantity = quantity + 2 * INVOKER_DELTA
            call handle%execute('put', _RC)
         case ('apply')
            call handle%execute('apply', _RC)
            call look(handle, quantity, _RC)
         case default
            _FAIL('BridgeProbeInvoker: unknown mode')
         end select
         if (runs <= MAX_LOG) after_put(runs) = quantity(1,1)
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
