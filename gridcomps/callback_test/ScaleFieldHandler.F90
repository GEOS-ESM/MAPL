#include "MAPL.h"

!------------------------------------------------------------------------------
! mapl_ScaleFieldHandler_mod: a test-only Handler of the scale_field
! contract, the "request a computation" pattern: the Handler attaches a
! method that does the work on its own field, and the Invoker only asks
! for it.
!
! The component's YAML declares an INTERNAL field and the export callback
! State SCALE_CB whose member "quantity" aliases it. The YAML section
! "scale_field_handler" holds what only Fortran can do: the field's
! name, its initial value, the factor this Handler sets (left out: the
! interface default applies), and whether it attaches "apply".
!
! apply reads the State's factor and multiplies quantity by it in place.
!------------------------------------------------------------------------------
module mapl_ScaleFieldHandler_mod
   use mapl_Generic_api, only: MAPL_GridCompSetEntryPoint, MAPL_GridCompGet, &
        MAPL_GridCompGetInternalState
   use mapl_StateAddMethod_mod, only: StateAddMethod
   use mapl_InfoUtilities_mod, only: MAPL_InfoSetShared
   use mapl_CallbackAttributeAccess_mod, only: MAPL_CallbackGetAttribute
   use mapl_ScaleFieldConstants_mod, only: SCALE_FIELD_INTERFACE_NAME, &
        SCALE_FIELD_ARGUMENT_QUANTITY, SCALE_FIELD_METHOD_APPLY, &
        SCALE_FIELD_ATTRIBUTE_FACTOR
   use mapl_ErrorHandling_mod
   use esmf
   implicit none(type, external)
   private

   public :: setServices
   public :: CALLBACK_STATE_NAME

   character(*), parameter :: CALLBACK_STATE_NAME = 'SCALE_CB'
   character(*), parameter :: HANDLER_SECTION = 'scale_field_handler'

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

   ! The callback State exists by now (the framework realizes it before the
   ! user initialize), and its member is the INTERNAL field itself.
   subroutine initialize(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gridcomp
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      type(ESMF_HConfig) :: hconfig, handler_cfg
      type(ESMF_State) :: internal_state, cb_state
      type(ESMF_Field) :: field
      real(ESMF_KIND_R8), pointer :: quantity(:,:)
      real(ESMF_KIND_R8) :: factor
      character(:), allocatable :: field_name
      logical :: is_present, attach
      integer :: status

      call MAPL_GridCompGet(gridcomp, hconfig=hconfig, _RC)
      call MAPL_GridCompGetInternalState(gridcomp, internal_state, _RC)
      handler_cfg = ESMF_HConfigCreateAt(hconfig, keyString=HANDLER_SECTION, &
           _RC)

      field_name = ESMF_HConfigAsString(handler_cfg, keyString='field', _RC)
      call ESMF_StateGet(internal_state, field_name, field, _RC)
      call ESMF_FieldGet(field, farrayPtr=quantity, _RC)
      quantity = ESMF_HConfigAsR8(handler_cfg, keyString='initial', _RC)

      call ESMF_StateGet(exportState, CALLBACK_STATE_NAME, cb_state, _RC)

      is_present = ESMF_HConfigIsDefined(handler_cfg, keyString='factor', _RC)
      if (is_present) then
         factor = ESMF_HConfigAsR8(handler_cfg, keyString='factor', _RC)
         call MAPL_InfoSetShared(cb_state, &
              SCALE_FIELD_INTERFACE_NAME // '/' &
                   // SCALE_FIELD_ATTRIBUTE_FACTOR, &
              factor, _RC)
      end if

      attach = .true.
      is_present = ESMF_HConfigIsDefined(handler_cfg, &
           keyString='attach_apply', _RC)
      if (is_present) then
         attach = ESMF_HConfigAsLogical(handler_cfg, keyString='attach_apply', &
              _RC)
      end if
      if (attach) then
         call StateAddMethod(cb_state, SCALE_FIELD_METHOD_APPLY, apply, _RC)
      end if

      call ESMF_HConfigDestroy(handler_cfg, _RC)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(clock)
   end subroutine initialize

   ! The Handler computes nothing of its own; the GCM still runs every child
   ! through the "run" phase.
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

   subroutine apply(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      type(ESMF_Field) :: field
      real(ESMF_KIND_R8), pointer :: quantity(:,:)
      real(ESMF_KIND_R8) :: factor
      integer :: status

      call MAPL_CallbackGetAttribute(state, SCALE_FIELD_ATTRIBUTE_FACTOR, &
           factor, _RC)
      call ESMF_StateGet(state, SCALE_FIELD_ARGUMENT_QUANTITY, field, _RC)
      call ESMF_FieldGet(field, farrayPtr=quantity, _RC)
      quantity = factor * quantity

      _RETURN(_SUCCESS)
   end subroutine apply

end module mapl_ScaleFieldHandler_mod

subroutine setServicesScaleFieldHandler(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_ScaleFieldHandler_mod, only: handler_setServices => setServices
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call handler_setServices(gridcomp, _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesScaleFieldHandler
