#include "MAPL.h"

module mapl_CallbackMap_private_mod
   use mapl_ESMF_Interfaces_mod, only: I_CallBackMethod
   implicit none(type,external)
   private

   public :: CallbackMethodWrapper

   type :: CallbackMethodWrapper
      procedure(I_CallBackMethod), pointer, nopass :: userRoutine
   end type CallbackMethodWrapper

end module mapl_CallbackMap_private_mod

module mapl_CallbackMap_mod
   use mapl_CallbackMap_private_mod, only: CallbackMethodWrapper

#define Key __CHARACTER_DEFERRED
#define T CallbackMethodWrapper
#define Map CallbackMap
#define Pair CallbackPair
#define MapIterator CallbackMapIterator

#include "map/template.inc"

#undef MapIterator
#undef Pair
#undef Map
#undef T
#undef Key

end module mapl_CallbackMap_mod

module mapl_StateAddMethod_mod
   use ESMF, only: ESMF_State, ESMF_MethodAdd
   use ESMF, only: ESMF_Info, ESMF_InfoGetFromHost, ESMF_InfoIsPresent, ESMF_InfoSet, ESMF_InfoGet
   use ESMF, only: ESMF_KIND_I4, ESMF_SUCCESS
   use mapl_CallbackMap_mod
   use mapl_ESMF_Interfaces_mod, only: I_CallBackMethod
   use mapl_CallbackMap_private_mod, only: CallbackMethodWrapper
   use mapl_ErrorHandling_mod
   implicit none(type,external)
   private

   public :: StateAddMethod
   public :: MAPL_NOOP_METHOD
   public :: CallbackMap
   public :: CallbackMapIterator
   public :: CallbackMethodWrapper
   public :: get_callbacks
   public :: operator(/=)

   interface StateAddMethod
      procedure :: state_add_method
   end interface StateAddMethod

contains

   subroutine state_add_method(state, label, userRoutine, rc)
      type(ESMF_State), intent(inout) :: state
      character(len=*), intent(in) :: label
      procedure(I_CallBackMethod) :: userRoutine
      integer, optional, intent(out) :: rc

      integer :: status
      type(CallbackMap), pointer :: callbacks
      type(CallbackMethodWrapper) :: wrapper

      call get_callbacks(state, callbacks, _RC)
      wrapper%userRoutine => userRoutine
      call callbacks%insert(label, wrapper)
      call ESMF_MethodAdd(state, label=label, userRoutine=userRoutine, _RC)

      _RETURN(_SUCCESS)
   end subroutine state_add_method

   ! Attached by a Handler that has no work to do in a callback method;
   ! the Invoker still calls the method.
   subroutine MAPL_NOOP_METHOD(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      rc = ESMF_SUCCESS
      _UNUSED_DUMMY(state)
   end subroutine MAPL_NOOP_METHOD

   subroutine get_callbacks(state, callbacks, rc)
      type(ESMF_State), intent(inout) :: state
      type(CallbackMap), pointer, intent(out) :: callbacks
      integer, optional, intent(out) :: rc

      integer :: status
      integer(kind=ESMF_KIND_I4), allocatable :: valueList(:)
      logical :: isPresent
      type(ESMF_Info) :: infoh

      type :: CallbackMapWrapper
         type(CallbackMap), pointer :: map
      end type CallbackMapWrapper
      type(CallbackMapWrapper) :: wrapper

      call ESMF_InfoGetFromHost(state, infoh, _RC)
      isPresent = ESMF_InfoIsPresent(infoh, 'MAPL_CALLBACK_MAP', _RC)
      if (.not. isPresent) then ! create callback map for this state
         allocate(callbacks)
         wrapper%map => callbacks
         valueList = transfer(wrapper, [1])
         call ESMF_InfoSet(infoh, key='MAPL_CALLBACK_MAP', values=valueList, _RC)
      end if

      ! Ugly hack to decode ESMF attribute as a gFTL map
      valueList = transfer(wrapper, [1])
      call ESMF_InfoGet(infoh, key='MAPL_CALLBACK_MAP', values=valueList, _RC)
      wrapper = transfer(valueList, wrapper)
      callbacks => wrapper%map

      _RETURN(_SUCCESS)
   end subroutine get_callbacks

end module mapl_StateAddMethod_mod
