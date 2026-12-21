#include "MAPL.h"

!------------------------------------------------------------------------------
! mapl_TurbulentMixingTestInvoker_mod: a real ESMF_GridComp that invokes
! turbulent_mixing on every Handler its import "MIXING_CB" matched. SetServices
! declares that import through the Fortran API as a STATE item; the YAML
! variant (setServicesTurbulentMixingTestInvokerYaml) leaves the declaration
! to a callback_interface key in the component's YAML, which makes a FIELD
! item the graph fills with the collection all the same.
!
! Run walks the import's collection with the iterator: for each Handler it
! executes the Handler's "get" method, mixes the Handler's tracer in place
! with run_turbulent_mixing_step (the owner's own Field, nothing copied),
! and executes "put". A method the owner did not attach is a logged no-op,
! so an owner that needs neither hook attaches neither.
!
! Each mix is appended to a module-level log the test reads afterwards;
! the module sits in a shared library the test links, so the dlopen the
! framework does for the component finds the same module data.
!------------------------------------------------------------------------------
module mapl_TurbulentMixingTestInvoker_mod
   use mapl_Generic_api, only: MAPL_GridCompSetEntryPoint, MAPL_GridCompGetOuterMeta, MAPL_GridCompAddVarSpec
   use mapl_VariableSpec_mod, only: VariableSpec, make_VariableSpec
   use mapl_StateItem_mod, only: MAPL_STATEITEM_STATE
   use mapl_OuterMetaComponent_mod, only: OuterMetaComponent
   use mapl_GraphBuilder_mod, only: begin_callback_collection, CallbackCollectionIterator, &
        CallbackMemberHandle
   use mapl_TurbulentMixingStep_mod, only: run_turbulent_mixing_step
   use mapl_TurbulentMixingConstants_mod, only: TURBULENT_MIXING_METHOD_GET, TURBULENT_MIXING_METHOD_PUT
   use mapl_ErrorHandling_mod
   use esmf
   use, intrinsic :: iso_fortran_env, only: REAL64
   implicit none(type, external)
   private

   public :: setServices
   public :: setServicesYamlImport
   public :: MixingRecord
   public :: MIXING_IMPORT_NAME
   public :: get_mixing_log
   public :: reset_mixing_log

   character(*), parameter :: MIXING_IMPORT_NAME = 'MIXING_CB'
   integer, parameter :: NAME_LEN = 128
   integer, parameter :: MAX_RECORDS = 256

   ! One mix of one Handler by one Invoker. The flux is the first column's
   ! realized surface flux, the Invoker-owned diagnostic of the step.
   type :: MixingRecord
      character(len=NAME_LEN) :: invoker_name = ''
      character(len=NAME_LEN) :: handler_name = ''
      integer :: step = -1
      real(REAL64) :: dt = 0
      real(REAL64) :: first_column_flux = 0
   end type MixingRecord

   ! Fixed-size storage, not a growing array of derived type: a copy of an
   ! allocatable array of derived type is not deep under every compiler.
   type(MixingRecord), save :: mixing_log(MAX_RECORDS)
   integer, save :: num_records = 0

contains

   subroutine setServices(gridcomp, rc)
      type(ESMF_GridComp) :: gridcomp
      integer, intent(out) :: rc

      type(VariableSpec) :: import_spec
      integer :: status

      import_spec = make_VariableSpec(ESMF_STATEINTENT_IMPORT, short_name=MIXING_IMPORT_NAME, &
           itemtype=MAPL_STATEITEM_STATE, callback_interface='turbulent_mixing', _RC)
      call MAPL_GridCompAddVarSpec(gridcomp, import_spec, _RC)
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_RUN, run, phase_name='run', _RC)

      _RETURN(_SUCCESS)
   end subroutine setServices

   ! The variant whose import comes from the component's YAML.
   subroutine setServicesYamlImport(gridcomp, rc)
      type(ESMF_GridComp) :: gridcomp
      integer, intent(out) :: rc

      integer :: status

      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_RUN, run, phase_name='run', _RC)

      _RETURN(_SUCCESS)
   end subroutine setServicesYamlImport

   subroutine run(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gridcomp
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      type(OuterMetaComponent), pointer :: outer_meta
      type(CallbackCollectionIterator) :: iter
      type(CallbackMemberHandle) :: handle
      type(ESMF_State) :: cb_state
      type(ESMF_TimeInterval) :: time_step
      integer(ESMF_KIND_I8) :: advance_count
      real(ESMF_KIND_R8) :: dt_seconds
      real(REAL64) :: dt
      real(REAL64), allocatable :: realized_flux(:)
      character(len=ESMF_MAXSTR) :: invoker_name
      integer :: status

      call MAPL_GridCompGetOuterMeta(gridcomp, outer_meta, _RC)
      call ESMF_GridCompGet(gridcomp, name=invoker_name, _RC)
      call ESMF_ClockGet(clock, timeStep=time_step, advanceCount=advance_count, _RC)
      call ESMF_TimeIntervalGet(time_step, s_r8=dt_seconds, _RC)
      dt = real(dt_seconds, REAL64)

      iter = begin_callback_collection(outer_meta, MIXING_IMPORT_NAME, _RC)

      ! Reports every non-conforming Handler together, before any tracer is
      ! touched; later steps cannot change a State's attributes, and the
      ! framework checks each State once anyway.
      if (advance_count == 0) then
         call iter%check_all(_RC)
      end if

      call iter%advance()
      do while (.not. iter%done())
         handle = iter%current(_RC)
         call handle%execute(TURBULENT_MIXING_METHOD_GET, _RC)
         cb_state = handle%get_state(_RC)
         call run_turbulent_mixing_step(cb_state, dt, realized_flux=realized_flux, _RC)
         call handle%execute(TURBULENT_MIXING_METHOD_PUT, _RC)
         call append_record(trim(invoker_name), handle%get_member_qualified_name(), &
              int(advance_count), dt, realized_flux, _RC)
         call iter%advance()
      end do

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
   end subroutine run

   subroutine append_record(invoker_name, handler_name, step, dt, realized_flux, rc)
      character(*), intent(in) :: invoker_name
      character(*), intent(in) :: handler_name
      integer, intent(in) :: step
      real(REAL64), intent(in) :: dt
      real(REAL64), intent(in) :: realized_flux(:)
      integer, optional, intent(out) :: rc

      _ASSERT(num_records < MAX_RECORDS, 'TurbulentMixingTestInvoker: mixing log is full')
      num_records = num_records + 1
      mixing_log(num_records)%invoker_name = invoker_name
      mixing_log(num_records)%handler_name = handler_name
      mixing_log(num_records)%step = step
      mixing_log(num_records)%dt = dt
      if (size(realized_flux) > 0) mixing_log(num_records)%first_column_flux = realized_flux(1)

      _RETURN(_SUCCESS)
   end subroutine append_record

   subroutine reset_mixing_log()
      num_records = 0
   end subroutine reset_mixing_log

   function get_mixing_log() result(records)
      type(MixingRecord), allocatable :: records(:)

      allocate(records(num_records))
      records = mixing_log(1:num_records)
   end function get_mixing_log

end module mapl_TurbulentMixingTestInvoker_mod

subroutine setServicesTurbulentMixingTestInvoker(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_TurbulentMixingTestInvoker_mod, only: invoker_setServices => setServices
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call invoker_setServices(gridcomp, _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesTurbulentMixingTestInvoker

subroutine setServicesTurbulentMixingTestInvokerYaml(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_TurbulentMixingTestInvoker_mod, only: invoker_setServices => setServicesYamlImport
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call invoker_setServices(gridcomp, _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesTurbulentMixingTestInvokerYaml
