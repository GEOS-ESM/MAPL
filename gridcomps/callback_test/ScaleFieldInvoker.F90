#include "MAPL.h"

!------------------------------------------------------------------------------
! mapl_ScaleFieldInvoker_mod: a test-only Invoker of the scale_field
! contract. It declares the import SCALE_CB and, every Run, asks each
! Handler in the collection to apply its scaling. It never touches the
! field data; the Handler's attached method does the work.
!
! The Invoker executes every method its contract defines for every
! Handler, whether or not that Handler attached it: it cannot know
! whether the Handler's method is a hook doing real work or absent.
!
! The module-level counter of execute calls is for the test to read; the
! module sits in a shared library the test links, so the dlopen the
! framework does for the component finds the same module data.
!------------------------------------------------------------------------------
module mapl_ScaleFieldInvoker_mod
   use mapl_Generic_api, only: MAPL_GridCompSetEntryPoint, &
        MAPL_GridCompGetOuterMeta, MAPL_GridCompAddVarSpec
   use mapl_VariableSpec_mod, only: VariableSpec, make_VariableSpec
   use mapl_StateItem_mod, only: MAPL_STATEITEM_STATE
   use mapl_OuterMetaComponent_mod, only: OuterMetaComponent
   use mapl_GraphBuilder_mod, only: begin_callback_collection, &
        CallbackCollectionIterator, CallbackMemberHandle
   use mapl_ScaleFieldConstants_mod, only: SCALE_FIELD_INTERFACE_NAME, &
        SCALE_FIELD_METHOD_APPLY
   use mapl_ErrorHandling_mod
   use esmf
   implicit none(type, external)
   private

   public :: setServices
   public :: SCALE_IMPORT_NAME
   public :: get_apply_requests
   public :: reset_apply_requests

   character(*), parameter :: SCALE_IMPORT_NAME = 'SCALE_CB'

   integer, save :: num_apply_requests = 0

contains

   subroutine setServices(gridcomp, rc)
      type(ESMF_GridComp) :: gridcomp
      integer, intent(out) :: rc

      type(VariableSpec) :: import_spec
      integer :: status

      import_spec = make_VariableSpec(ESMF_STATEINTENT_IMPORT, &
           short_name=SCALE_IMPORT_NAME, itemtype=MAPL_STATEITEM_STATE, &
           callback_interface=SCALE_FIELD_INTERFACE_NAME, _RC)
      call MAPL_GridCompAddVarSpec(gridcomp, import_spec, _RC)
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_RUN, run, &
           phase_name='run', _RC)

      _RETURN(_SUCCESS)
   end subroutine setServices

   subroutine run(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gridcomp
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      type(OuterMetaComponent), pointer :: outer_meta
      type(CallbackCollectionIterator) :: iter
      type(CallbackMemberHandle) :: handle
      integer :: status

      call MAPL_GridCompGetOuterMeta(gridcomp, outer_meta, _RC)
      iter = begin_callback_collection(outer_meta, SCALE_IMPORT_NAME, _RC)

      call iter%advance()
      do while (.not. iter%done())
         handle = iter%current(_RC)
         call handle%execute(SCALE_FIELD_METHOD_APPLY, _RC)
         num_apply_requests = num_apply_requests + 1
         call iter%advance()
      end do

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
      _UNUSED_DUMMY(clock)
   end subroutine run

   integer function get_apply_requests() result(n)
      n = num_apply_requests
   end function get_apply_requests

   subroutine reset_apply_requests()
      num_apply_requests = 0
   end subroutine reset_apply_requests

end module mapl_ScaleFieldInvoker_mod

subroutine setServicesScaleFieldInvoker(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_ScaleFieldInvoker_mod, only: invoker_setServices => setServices
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call invoker_setServices(gridcomp, _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesScaleFieldInvoker
