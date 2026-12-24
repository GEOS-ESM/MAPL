#include "MAPL.h"
! See external setservices procedures at end of file

! A provider of one plain STATE export (ST) or one plain FIELDBUNDLE export
! (FB), and a consumer of the same. The framework creates the item empty; the
! provider fills it in its run phase, as a user component does, and the
! consumer reads what it finds in its import. YAML cannot declare either
! class, so they are declared here with MAPL_GridCompAddSpec.
module ProtoStatePassthroughGridComp
   use mapl_Generic_mod
   use mapl_ErrorHandling_mod
   use mapl_VerticalStaggerLoc_mod
   use mapl_Generic_api, only: mapl_GridCompAddSpec, &
        mapl_GridCompSetEntryPoint
   use mapl_StateItem_mod, only: MAPL_STATEITEM_STATE, &
        MAPL_STATEITEM_FIELDBUNDLE
   use mapl_StateAddMethod_mod, only: StateAddMethod
   use esmf
   implicit none(type,external)
   private

   public :: setservices_provider_state
   public :: setservices_provider_bundle
   public :: setservices_consumer_state
   public :: setservices_consumer_bundle

   character(*), parameter :: MEMBER_NAME = 'M'
   character(*), parameter :: METHOD_LABEL = 'passthrough_method'
   integer, save :: method_calls = 0

contains

   subroutine setservices_provider_state(gc, rc)
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      call declare(gc, ESMF_STATEINTENT_EXPORT, 'ST', MAPL_STATEITEM_STATE, &
           provider_run_state, _RC)

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices_provider_state

   subroutine setservices_provider_bundle(gc, rc)
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      call declare(gc, ESMF_STATEINTENT_EXPORT, 'FB', &
           MAPL_STATEITEM_FIELDBUNDLE, provider_run_bundle, _RC)

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices_provider_bundle

   subroutine setservices_consumer_state(gc, rc)
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      call declare(gc, ESMF_STATEINTENT_IMPORT, 'ST', MAPL_STATEITEM_STATE, &
           consumer_run_state, _RC)

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices_consumer_state

   subroutine setservices_consumer_bundle(gc, rc)
      type(ESMF_GridComp) :: gc
      integer, intent(out) :: rc

      integer :: status

      call declare(gc, ESMF_STATEINTENT_IMPORT, 'FB', &
           MAPL_STATEITEM_FIELDBUNDLE, consumer_run_bundle, _RC)

      _RETURN(ESMF_SUCCESS)
   end subroutine setservices_consumer_bundle

   subroutine declare(gc, state_intent, short_name, itemtype, run, rc)
      type(ESMF_GridComp) :: gc
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: short_name
      type(ESMF_StateItem_Flag), intent(in) :: itemtype
      interface
         subroutine run(gc, importState, exportState, clock, rc)
            import :: ESMF_GridComp, ESMF_State, ESMF_Clock
            type(ESMF_GridComp) :: gc
            type(ESMF_State) :: importState
            type(ESMF_State) :: exportState
            type(ESMF_Clock) :: clock
            integer, intent(out) :: rc
         end subroutine run
      end interface
      integer, intent(out) :: rc

      integer :: status

      call mapl_GridCompSetEntryPoint(gc, ESMF_METHOD_RUN, run, &
           phase_name="run", _RC)
      if (itemtype == MAPL_STATEITEM_FIELDBUNDLE) then
         ! A bundle is gridded: legacy connects its geometry.
         call mapl_GridCompAddSpec(gc, short_name=short_name, &
              state_intent=state_intent, itemtype=itemtype, dims='xy', &
              vertical_stagger=VERTICAL_STAGGER_NONE, &
              standard_name='air_temperature', units='K', _RC)
      else
         call mapl_GridCompAddSpec(gc, short_name=short_name, &
              state_intent=state_intent, itemtype=itemtype, _RC)
      end if

      _RETURN(ESMF_SUCCESS)
   end subroutine declare

   ! Fills the empty State with a member and an attached method, once.
   subroutine provider_run_state(gc, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gc
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      integer :: status, n
      type(ESMF_State) :: st
      type(ESMF_Field) :: field

      call ESMF_StateGet(exportState, itemName='ST', nestedState=st, _RC)
      call ESMF_StateGet(st, itemCount=n, _RC)
      if (n == 0) then
         field = ESMF_FieldEmptyCreate(name=MEMBER_NAME, _RC)
         call ESMF_StateAdd(st, [field], _RC)
         call StateAddMethod(st, METHOD_LABEL, passthrough_method, _RC)
      end if

      _RETURN(ESMF_SUCCESS)
      _UNUSED_DUMMY(gc)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(clock)
   end subroutine provider_run_state

   ! Fills the empty bundle with a member, once.
   subroutine provider_run_bundle(gc, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gc
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      integer :: status, n
      type(ESMF_FieldBundle) :: bundle
      type(ESMF_Field) :: field

      call ESMF_StateGet(exportState, itemName='FB', fieldBundle=bundle, _RC)
      call ESMF_FieldBundleGet(bundle, fieldCount=n, _RC)
      if (n == 0) then
         field = ESMF_FieldEmptyCreate(name=MEMBER_NAME, _RC)
         call ESMF_FieldBundleAdd(bundle, [field], _RC)
      end if

      _RETURN(ESMF_SUCCESS)
      _UNUSED_DUMMY(gc)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(clock)
   end subroutine provider_run_bundle

   ! Fails unless the import is a State holding the provider's member and
   ! method.
   subroutine consumer_run_state(gc, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gc
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      integer :: status, user_rc
      type(ESMF_State) :: st
      type(ESMF_StateItem_Flag) :: item_kind

      call ESMF_StateGet(importState, itemName='ST', itemType=item_kind, _RC)
      _ASSERT(item_kind == ESMF_STATEITEM_STATE, 'import ST is not a State')
      call ESMF_StateGet(importState, itemName='ST', nestedState=st, _RC)
      call ESMF_StateGet(st, itemName=MEMBER_NAME, itemType=item_kind, _RC)
      _ASSERT(item_kind == ESMF_STATEITEM_FIELD, 'State member not visible')

      method_calls = 0
      call ESMF_MethodExecute(st, label=METHOD_LABEL, userRc=user_rc, _RC)
      _VERIFY(user_rc)
      _ASSERT(method_calls == 1, 'State method did not run')

      _RETURN(ESMF_SUCCESS)
      _UNUSED_DUMMY(gc)
      _UNUSED_DUMMY(exportState)
      _UNUSED_DUMMY(clock)
   end subroutine consumer_run_state

   ! Fails unless the import is a bundle holding the provider's member.
   subroutine consumer_run_bundle(gc, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gc
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      integer :: status, n
      type(ESMF_FieldBundle) :: bundle
      type(ESMF_StateItem_Flag) :: item_kind

      call ESMF_StateGet(importState, itemName='FB', itemType=item_kind, _RC)
      _ASSERT(item_kind == ESMF_STATEITEM_FIELDBUNDLE, 'import FB is not a bundle')
      call ESMF_StateGet(importState, itemName='FB', fieldBundle=bundle, _RC)
      call ESMF_FieldBundleGet(bundle, fieldCount=n, _RC)
      _ASSERT(n == 1, 'FieldBundle member not visible')

      _RETURN(ESMF_SUCCESS)
      _UNUSED_DUMMY(gc)
      _UNUSED_DUMMY(exportState)
      _UNUSED_DUMMY(clock)
   end subroutine consumer_run_bundle

   subroutine passthrough_method(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      method_calls = method_calls + 1
      rc = ESMF_SUCCESS
      _UNUSED_DUMMY(state)
   end subroutine passthrough_method

end module ProtoStatePassthroughGridComp

subroutine setServices_provider_state(gc, rc)
   use esmf, only: ESMF_GridComp
   use esmf, only: ESMF_SUCCESS
   use mapl_ErrorHandling_mod
   use ProtoStatePassthroughGridComp, only: inner => setservices_provider_state
   type(ESMF_GridComp) :: gc
   integer, intent(out) :: rc

   integer :: status

   call inner(gc, _RC)

   _RETURN(ESMF_SUCCESS)
end subroutine setServices_provider_state

subroutine setServices_provider_bundle(gc, rc)
   use esmf, only: ESMF_GridComp
   use esmf, only: ESMF_SUCCESS
   use mapl_ErrorHandling_mod
   use ProtoStatePassthroughGridComp, only: inner => setservices_provider_bundle
   type(ESMF_GridComp) :: gc
   integer, intent(out) :: rc

   integer :: status

   call inner(gc, _RC)

   _RETURN(ESMF_SUCCESS)
end subroutine setServices_provider_bundle

subroutine setServices_consumer_state(gc, rc)
   use esmf, only: ESMF_GridComp
   use esmf, only: ESMF_SUCCESS
   use mapl_ErrorHandling_mod
   use ProtoStatePassthroughGridComp, only: inner => setservices_consumer_state
   type(ESMF_GridComp) :: gc
   integer, intent(out) :: rc

   integer :: status

   call inner(gc, _RC)

   _RETURN(ESMF_SUCCESS)
end subroutine setServices_consumer_state

subroutine setServices_consumer_bundle(gc, rc)
   use esmf, only: ESMF_GridComp
   use esmf, only: ESMF_SUCCESS
   use mapl_ErrorHandling_mod
   use ProtoStatePassthroughGridComp, only: inner => setservices_consumer_bundle
   type(ESMF_GridComp) :: gc
   integer, intent(out) :: rc

   integer :: status

   call inner(gc, _RC)

   _RETURN(ESMF_SUCCESS)
end subroutine setServices_consumer_bundle

