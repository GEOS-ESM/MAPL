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
   use ESMF, only: ESMF_State, ESMF_MethodAddReplace, ESMF_StateGet
   use ESMF, only: ESMF_Info, ESMF_InfoGetFromHost, ESMF_InfoIsPresent, ESMF_InfoSet, ESMF_InfoGet
   use ESMF, only: ESMF_KIND_I4, ESMF_MAXSTR
   use mapl_CallbackMap_mod
   use mapl_ESMF_Interfaces_mod, only: I_CallBackMethod
   use mapl_CallbackMap_private_mod, only: CallbackMethodWrapper
   use mapl_ErrorHandling_mod
   implicit none(type,external)
   private

   public :: StateAddMethod
   public :: MAPL_NOOP_METHOD
   public :: MAPL_NOT_IMPLEMENTED_METHOD
   public :: method_is_not_implemented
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
      call callbacks%set(label, wrapper)
      call ESMF_MethodAddReplace(state, label=label, &
           userRoutine=userRoutine, _RC)

      _RETURN(_SUCCESS)
   end subroutine state_add_method

   ! Attached by a Handler that has no work to do in a callback method;
   ! the Invoker still calls the method.
   subroutine MAPL_NOOP_METHOD(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      _UNUSED_DUMMY(state)
      _RETURN(_SUCCESS)
   end subroutine MAPL_NOOP_METHOD

   ! Default for every declared callback method; a Handler's attach replaces
   ! it, so it fails only when a method nobody implemented is called.
   subroutine MAPL_NOT_IMPLEMENTED_METHOD(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      integer :: status
      character(len=ESMF_MAXSTR) :: state_name
      character(:), allocatable :: msg

      call ESMF_StateGet(state, name=state_name, _RC)
      msg = "callback State '" // trim(state_name) // &
           "': the Handler did not attach an implementation of the method"
      _FAIL(msg)
   end subroutine MAPL_NOT_IMPLEMENTED_METHOD

   ! The default cannot know the label it was called under, so the Invoker
   ! identifies it before dispatch to name the method in its error.
   function method_is_not_implemented(state, label, rc) result(not_implemented)
      type(ESMF_State), intent(inout) :: state
      character(*), intent(in) :: label
      integer, optional, intent(out) :: rc
      logical :: not_implemented

      integer :: status
      type(CallbackMap), pointer :: callbacks
      type(CallbackMethodWrapper), pointer :: wrapper

      not_implemented = .false.
      call get_callbacks(state, callbacks, _RC)
      wrapper => callbacks%at(label)
      if (associated(wrapper)) then
         not_implemented = associated(wrapper%userRoutine, &
              MAPL_NOT_IMPLEMENTED_METHOD)
      end if

      _RETURN(_SUCCESS)
   end function method_is_not_implemented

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
