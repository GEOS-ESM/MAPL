#include "MAPL.h"

! Call a plain Python function from Fortran.
!
!    type(MAPL_PythonArgs) :: args
!    call args%add('u', u, rc=status)
!    call args%add('dtdt', dtdt, rc=status)
!    call MAPL_PythonCall('pyMLINC.core', 'run', args, comm=comm, rc=status)
!
! Arrays are shared with Python (no copy) and must stay allocated, at the same
! address, until the last MAPL_PythonCall that uses args. Scalars and strings
! are copied when added. With device='gpu', arrays are copied to the GPU
! (cupy) for the call and the writable ones copied back.

module mapl_PythonCall_mod

   use, intrinsic :: iso_c_binding, only: c_char, c_int32_t, c_int64_t, c_double, c_ptr
   use, intrinsic :: iso_c_binding, only: c_null_ptr, c_null_char, c_loc
   use, intrinsic :: iso_fortran_env, only: REAL32, REAL64, INT32, INT64
   use, intrinsic :: ieee_exceptions, only: ieee_flag_type, ieee_overflow
   use, intrinsic :: ieee_exceptions, only: ieee_invalid, ieee_divide_by_zero
   use, intrinsic :: ieee_exceptions, only: ieee_support_halting, ieee_get_halting_mode, ieee_set_halting_mode
   use mapl_ErrorHandling_mod
   use mapl_KeywordEnforcer_mod

   implicit none(type, external)
   private

   public :: MAPL_PythonArgs
   public :: MAPL_PythonCall
   public :: MAPL_PythonCheck

   ! These must match mapl_python_call.h and MAPL_PythonCall/dtypes.py.
   integer, parameter :: NAME_LEN = 64
   integer, parameter :: MAX_RANK = 4
   integer, parameter :: ERRMSG_LEN = 2048
   integer(c_int32_t), parameter :: DT_NONE = 0
   integer(c_int32_t), parameter :: DT_REAL32 = 1
   integer(c_int32_t), parameter :: DT_REAL64 = 2
   integer(c_int32_t), parameter :: DT_INT32 = 3
   integer(c_int32_t), parameter :: DT_INT64 = 4
   integer(c_int32_t), parameter :: DT_LOGICAL = 5
   integer(c_int32_t), parameter :: DT_STRING = 6
   integer(c_int32_t), parameter :: DEVICE_CPU = 0
   integer(c_int32_t), parameter :: DEVICE_GPU = 1
   ! Returned by mapl_python_initialize on success; see MAPL_PythonCall/_bridge.py.
   integer(c_int32_t), parameter :: INIT_OK = int(z'4D41504C', c_int32_t)

   type, bind(c) :: PythonArgC
      character(kind=c_char) :: name(NAME_LEN)
      integer(c_int32_t) :: dtype
      integer(c_int32_t) :: rank
      integer(c_int64_t) :: shape(MAX_RANK)
      type(c_ptr) :: data
      integer(c_int64_t) :: nbytes
      integer(c_int64_t) :: ival
      real(c_double) :: rval
   end type PythonArgC

   type, bind(c) :: PythonResultC
      integer(c_int32_t) :: dtype
      integer(c_int32_t) :: pad
      integer(c_int64_t) :: ival
      real(c_double) :: rval
   end type PythonResultC

   type :: PythonArg
      type(PythonArgC) :: c
      ! A string is kept here and its address is taken only at call time,
      ! because growing the item list copies the items.
      character(kind=c_char), allocatable :: chars(:)
   end type PythonArg

   type :: MAPL_PythonArgs
      private
      type(PythonArg), allocatable :: items(:)
      integer :: n = 0
   contains
      procedure :: clear
      procedure, private :: push
      procedure, private :: add_string
      procedure, private :: add_r32_0, add_r32_1, add_r32_2, add_r32_3, add_r32_4
      procedure, private :: add_r64_0, add_r64_1, add_r64_2, add_r64_3, add_r64_4
      procedure, private :: add_i32_0, add_i32_1, add_i32_2, add_i32_3, add_i32_4
      procedure, private :: add_i64_0, add_i64_1, add_i64_2, add_i64_3, add_i64_4
      procedure, private :: add_l_0, add_l_1, add_l_2, add_l_3, add_l_4
      generic :: add => add_r32_0, add_r32_1, add_r32_2, add_r32_3, add_r32_4, &
         add_r64_0, add_r64_1, add_r64_2, add_r64_3, add_r64_4, &
         add_i32_0, add_i32_1, add_i32_2, add_i32_3, add_i32_4, &
         add_i64_0, add_i64_1, add_i64_2, add_i64_3, add_i64_4, &
         add_l_0, add_l_1, add_l_2, add_l_3, add_l_4, &
         add_string
   end type MAPL_PythonArgs

   interface
      function c_python_initialize(errmsg, errmsg_len) result(status) bind(c, name='mapl_python_initialize')
         import :: c_char, c_int32_t
         character(kind=c_char), intent(inout) :: errmsg(*)
         integer(c_int32_t), value, intent(in) :: errmsg_len
         integer(c_int32_t) :: status
      end function c_python_initialize

      function c_python_call(module, func, nargs, args, has_comm, fcomm, res, check_only, &
           device, errmsg, errmsg_len) result(status) bind(c, name='mapl_python_call')
         import :: c_char, c_int32_t, PythonArgC, PythonResultC
         character(kind=c_char), intent(in) :: module(*)
         character(kind=c_char), intent(in) :: func(*)
         integer(c_int32_t), value, intent(in) :: nargs
         type(PythonArgC), intent(inout) :: args(*)
         integer(c_int32_t), value, intent(in) :: has_comm
         integer(c_int32_t), value, intent(in) :: fcomm
         type(PythonResultC), intent(inout) :: res
         integer(c_int32_t), value, intent(in) :: check_only
         integer(c_int32_t), value, intent(in) :: device
         character(kind=c_char), intent(inout) :: errmsg(*)
         integer(c_int32_t), value, intent(in) :: errmsg_len
         integer(c_int32_t) :: status
      end function c_python_call
   end interface

   logical, save :: python_initialized = .false.

contains

   ! Call func in module (imported once and cached) with the arguments in args,
   ! passed by keyword. comm (a Fortran MPI communicator) is passed as an mpi4py
   ! communicator named comm. result (int32, int64, real32, real64 or logical)
   ! receives the return value. fpe_off turns FPE halting off during the call.
   ! device ('cpu', the default, or 'gpu') is where Python receives the arrays.
   subroutine MAPL_PythonCall(module, func, args, unusable, comm, result, fpe_off, device, rc)
      character(*), intent(in) :: module
      character(*), intent(in) :: func
      type(MAPL_PythonArgs), target, intent(in) :: args
      class(KeywordEnforcer), optional, intent(in) :: unusable
      integer, optional, intent(in) :: comm
      class(*), optional, intent(inout) :: result
      logical, optional, intent(in) :: fpe_off
      character(*), optional, intent(in) :: device
      integer, optional, intent(out) :: rc

      integer :: status
      type(PythonResultC) :: c_result
      logical :: fpe_off_
      integer(c_int32_t) :: device_

      device_ = DEVICE_CPU
      if (present(device)) then
         select case (device)
         case ('cpu')
            device_ = DEVICE_CPU
         case ('gpu')
            device_ = DEVICE_GPU
         case default
            _FAIL('MAPL_PythonCall: device must be cpu or gpu, not '//trim(device))
         end select
      end if

      c_result%dtype = DT_NONE
      c_result%pad = 0
      c_result%ival = 0
      c_result%rval = 0
      if (present(result)) then
         select type (result)
         type is (integer(INT32))
            c_result%dtype = DT_INT32
         type is (integer(INT64))
            c_result%dtype = DT_INT64
         type is (real(REAL32))
            c_result%dtype = DT_REAL32
         type is (real(REAL64))
            c_result%dtype = DT_REAL64
         type is (logical)
            c_result%dtype = DT_LOGICAL
         class default
            _FAIL('MAPL_PythonCall: result must be an int32, int64, real32, real64 or logical scalar')
         end select
      end if

      fpe_off_ = .false.
      if (present(fpe_off)) fpe_off_ = fpe_off

      call invoke(module, func, args, check_only=.false., comm=comm, c_result=c_result, fpe_off=fpe_off_, &
           device=device_, _RC)

      if (present(result)) then
         select type (result)
         type is (integer(INT32))
            result = int(c_result%ival, INT32)
         type is (integer(INT64))
            result = int(c_result%ival, INT64)
         type is (real(REAL32))
            result = real(c_result%rval, REAL32)
         type is (real(REAL64))
            result = real(c_result%rval, REAL64)
         type is (logical)
            result = (c_result%ival /= 0)
         end select
      end if

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(unusable)
   end subroutine MAPL_PythonCall

   ! Import module and check args against the declaration of func
   ! (MAPL_PythonCall.mapl_function) without calling func. For a function
   ! without a declaration, only checks that it exists.
   subroutine MAPL_PythonCheck(module, func, args, rc)
      character(*), intent(in) :: module
      character(*), intent(in) :: func
      type(MAPL_PythonArgs), target, intent(in) :: args
      integer, optional, intent(out) :: rc

      integer :: status
      type(PythonResultC) :: c_result

      c_result%dtype = DT_NONE
      c_result%pad = 0
      c_result%ival = 0
      c_result%rval = 0
      call invoke(module, func, args, check_only=.true., c_result=c_result, fpe_off=.false., &
           device=DEVICE_CPU, _RC)
      _RETURN(_SUCCESS)
   end subroutine MAPL_PythonCheck

   subroutine invoke(module, func, args, check_only, c_result, fpe_off, device, comm, rc)
      character(*), intent(in) :: module
      character(*), intent(in) :: func
      type(MAPL_PythonArgs), target, intent(in) :: args
      logical, intent(in) :: check_only
      type(PythonResultC), intent(inout) :: c_result
      logical, intent(in) :: fpe_off
      integer(c_int32_t), intent(in) :: device
      integer, optional, intent(in) :: comm
      integer, optional, intent(out) :: rc

      integer :: status
      type(PythonArgC), allocatable, target :: c_args(:)
      character(kind=c_char) :: errmsg(ERRMSG_LEN)
      integer(c_int32_t) :: has_comm, fcomm, c_check_only
      logical :: saved_halting(3)
      integer :: i

      call python_initialize(_RC)

      allocate(c_args(args%n))
      do i = 1, args%n
         c_args(i) = args%items(i)%c
         if (c_args(i)%dtype == DT_STRING .and. c_args(i)%nbytes > 0) then
            c_args(i)%data = c_loc(args%items(i)%chars(1))
         end if
      end do

      has_comm = 0
      fcomm = 0
      if (present(comm)) then
         has_comm = 1
         fcomm = int(comm, c_int32_t)
      end if
      c_check_only = merge(1_c_int32_t, 0_c_int32_t, check_only)
      errmsg = c_null_char

      if (fpe_off) call halting_off(saved_halting)
      status = c_python_call(to_c(module), to_c(func), int(args%n, c_int32_t), c_args, &
           has_comm, fcomm, c_result, c_check_only, device, errmsg, int(ERRMSG_LEN, c_int32_t))
      if (fpe_off) call halting_restore(saved_halting)

      _ASSERT(status == 0, 'MAPL_PythonCall: '//from_c(errmsg))
      _RETURN(_SUCCESS)
   end subroutine invoke

   ! The first call into the cffi library starts the interpreter and imports
   ! numpy, which can raise floating-point exceptions, so halting is off here.
   subroutine python_initialize(rc)
      integer, optional, intent(out) :: rc

      integer :: status
      character(kind=c_char) :: errmsg(ERRMSG_LEN)
      logical :: saved_halting(3)

      _RETURN_IF(python_initialized)
      errmsg = c_null_char
      call halting_off(saved_halting)
      status = c_python_initialize(errmsg, int(ERRMSG_LEN, c_int32_t))
      call halting_restore(saved_halting)
      _ASSERT(status == INIT_OK, 'MAPL_PythonCall: could not start Python (see the traceback above): '//from_c(errmsg))
      python_initialized = .true.
      _RETURN(_SUCCESS)
   end subroutine python_initialize

   subroutine halting_off(saved)
      logical, intent(out) :: saved(3)
      type(ieee_flag_type), parameter :: FLAGS(3) = [ieee_overflow, ieee_invalid, ieee_divide_by_zero]
      integer :: i

      saved = .false.
      do i = 1, size(FLAGS)
         if (ieee_support_halting(FLAGS(i))) then
            call ieee_get_halting_mode(FLAGS(i), saved(i))
            call ieee_set_halting_mode(FLAGS(i), .false.)
         end if
      end do
   end subroutine halting_off

   subroutine halting_restore(saved)
      logical, intent(in) :: saved(3)
      type(ieee_flag_type), parameter :: FLAGS(3) = [ieee_overflow, ieee_invalid, ieee_divide_by_zero]
      integer :: i

      do i = 1, size(FLAGS)
         if (ieee_support_halting(FLAGS(i))) call ieee_set_halting_mode(FLAGS(i), saved(i))
      end do
   end subroutine halting_restore

   function to_c(str) result(c_str)
      character(*), intent(in) :: str
      character(kind=c_char) :: c_str(len_trim(str) + 1)
      integer :: i

      do i = 1, len_trim(str)
         c_str(i) = str(i:i)
      end do
      c_str(len_trim(str) + 1) = c_null_char
   end function to_c

   function from_c(c_str) result(str)
      character(kind=c_char), intent(in) :: c_str(:)
      character(:), allocatable :: str
      integer :: i, n

      n = size(c_str)
      do i = 1, size(c_str)
         if (c_str(i) == c_null_char) then
            n = i - 1
            exit
         end if
      end do
      allocate(character(n) :: str)
      do i = 1, n
         str(i:i) = c_str(i)
      end do
   end function from_c

   subroutine clear(this)
      class(MAPL_PythonArgs), intent(inout) :: this
      if (allocated(this%items)) deallocate(this%items)
      this%n = 0
   end subroutine clear

   subroutine push(this, name, dtype, rank, shape, unusable, ptr, nbytes, ival, rval, chars, rc)
      class(MAPL_PythonArgs), intent(inout) :: this
      character(*), intent(in) :: name
      integer(c_int32_t), intent(in) :: dtype
      integer, intent(in) :: rank
      integer(c_int64_t), intent(in) :: shape(:)
      class(KeywordEnforcer), optional, intent(in) :: unusable
      type(c_ptr), optional, intent(in) :: ptr
      integer(c_int64_t), optional, intent(in) :: nbytes
      integer(c_int64_t), optional, intent(in) :: ival
      real(c_double), optional, intent(in) :: rval
      character(kind=c_char), optional, intent(in) :: chars(:)
      integer, optional, intent(out) :: rc

      integer :: status, i
      type(PythonArg), allocatable :: tmp(:)
      type(PythonArg) :: item

      _ASSERT(len_trim(name) > 0, 'MAPL_PythonArgs%add: empty name')
      _ASSERT(len_trim(name) < NAME_LEN, 'MAPL_PythonArgs%add: name too long: '//trim(name))
      _ASSERT(trim(name) /= 'comm', 'MAPL_PythonArgs%add: comm is passed with MAPL_PythonCall(comm=...)')
      do i = 1, this%n
         _ASSERT(from_name(this%items(i)%c%name) /= trim(name), 'MAPL_PythonArgs%add: duplicate name: '//trim(name))
      end do

      item%c%name = c_null_char
      do i = 1, len_trim(name)
         item%c%name(i) = name(i:i)
      end do
      item%c%dtype = dtype
      item%c%rank = int(rank, c_int32_t)
      item%c%shape = 0
      item%c%shape(1:rank) = shape(1:rank)
      item%c%data = c_null_ptr
      if (present(ptr)) item%c%data = ptr
      item%c%nbytes = 0
      if (present(nbytes)) item%c%nbytes = nbytes
      item%c%ival = 0
      if (present(ival)) item%c%ival = ival
      item%c%rval = 0
      if (present(rval)) item%c%rval = rval
      if (present(chars)) item%chars = chars

      if (.not. allocated(this%items)) allocate(this%items(8))
      if (this%n == size(this%items)) then
         allocate(tmp(2*size(this%items)))
         tmp(1:this%n) = this%items(1:this%n)
         call move_alloc(tmp, this%items)
      end if
      this%n = this%n + 1
      this%items(this%n) = item

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(unusable)
   end subroutine push

   function from_name(c_name) result(str)
      character(kind=c_char), intent(in) :: c_name(NAME_LEN)
      character(:), allocatable :: str
      integer :: i, n

      n = NAME_LEN
      do i = 1, NAME_LEN
         if (c_name(i) == c_null_char) then
            n = i - 1
            exit
         end if
      end do
      allocate(character(n) :: str)
      do i = 1, n
         str(i:i) = c_name(i)
      end do
   end function from_name

   ! Python receives a str with trailing blanks removed.
   subroutine add_string(this, name, x, rc)
      class(MAPL_PythonArgs), intent(inout) :: this
      character(*), intent(in) :: name
      character(*), intent(in) :: x
      integer, optional, intent(out) :: rc

      integer :: status, i
      character(kind=c_char), allocatable :: chars(:)

      allocate(chars(len_trim(x)))
      do i = 1, len_trim(x)
         chars(i) = x(i:i)
      end do
      call this%push(name, DT_STRING, 0, [integer(c_int64_t) ::], nbytes=int(len_trim(x), c_int64_t), chars=chars, _RC)
      _RETURN(_SUCCESS)
   end subroutine add_string

   subroutine add_r32_0(this, name, x, rc)
      class(MAPL_PythonArgs), intent(inout) :: this
      character(*), intent(in) :: name
      real(kind=REAL32), intent(in) :: x
      integer, optional, intent(out) :: rc
      integer :: status
      call this%push(name, DT_REAL32, 0, [integer(c_int64_t) ::], rval=real(x, c_double), _RC)
      _RETURN(_SUCCESS)
   end subroutine add_r32_0

   subroutine add_r64_0(this, name, x, rc)
      class(MAPL_PythonArgs), intent(inout) :: this
      character(*), intent(in) :: name
      real(kind=REAL64), intent(in) :: x
      integer, optional, intent(out) :: rc
      integer :: status
      call this%push(name, DT_REAL64, 0, [integer(c_int64_t) ::], rval=real(x, c_double), _RC)
      _RETURN(_SUCCESS)
   end subroutine add_r64_0

   subroutine add_i32_0(this, name, x, rc)
      class(MAPL_PythonArgs), intent(inout) :: this
      character(*), intent(in) :: name
      integer(kind=INT32), intent(in) :: x
      integer, optional, intent(out) :: rc
      integer :: status
      call this%push(name, DT_INT32, 0, [integer(c_int64_t) ::], ival=int(x, c_int64_t), _RC)
      _RETURN(_SUCCESS)
   end subroutine add_i32_0

   subroutine add_i64_0(this, name, x, rc)
      class(MAPL_PythonArgs), intent(inout) :: this
      character(*), intent(in) :: name
      integer(kind=INT64), intent(in) :: x
      integer, optional, intent(out) :: rc
      integer :: status
      call this%push(name, DT_INT64, 0, [integer(c_int64_t) ::], ival=int(x, c_int64_t), _RC)
      _RETURN(_SUCCESS)
   end subroutine add_i64_0

   subroutine add_l_0(this, name, x, rc)
      class(MAPL_PythonArgs), intent(inout) :: this
      character(*), intent(in) :: name
      logical, intent(in) :: x
      integer, optional, intent(out) :: rc
      integer :: status
      call this%push(name, DT_LOGICAL, 0, [integer(c_int64_t) ::], ival=merge(1_c_int64_t, 0_c_int64_t, x), _RC)
      _RETURN(_SUCCESS)
   end subroutine add_l_0

#define _SUB add_r32_1
#define _TYPE real(kind=REAL32)
#define _DTYPE DT_REAL32
#define _RANK 1
#define _DIMS (:)
#define _FIRST (1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_r32_2
#define _TYPE real(kind=REAL32)
#define _DTYPE DT_REAL32
#define _RANK 2
#define _DIMS (:,:)
#define _FIRST (1,1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_r32_3
#define _TYPE real(kind=REAL32)
#define _DTYPE DT_REAL32
#define _RANK 3
#define _DIMS (:,:,:)
#define _FIRST (1,1,1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_r32_4
#define _TYPE real(kind=REAL32)
#define _DTYPE DT_REAL32
#define _RANK 4
#define _DIMS (:,:,:,:)
#define _FIRST (1,1,1,1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_r64_1
#define _TYPE real(kind=REAL64)
#define _DTYPE DT_REAL64
#define _RANK 1
#define _DIMS (:)
#define _FIRST (1)
#define _BITS 64
#include "PythonArgs_add_array.H"

#define _SUB add_r64_2
#define _TYPE real(kind=REAL64)
#define _DTYPE DT_REAL64
#define _RANK 2
#define _DIMS (:,:)
#define _FIRST (1,1)
#define _BITS 64
#include "PythonArgs_add_array.H"

#define _SUB add_r64_3
#define _TYPE real(kind=REAL64)
#define _DTYPE DT_REAL64
#define _RANK 3
#define _DIMS (:,:,:)
#define _FIRST (1,1,1)
#define _BITS 64
#include "PythonArgs_add_array.H"

#define _SUB add_r64_4
#define _TYPE real(kind=REAL64)
#define _DTYPE DT_REAL64
#define _RANK 4
#define _DIMS (:,:,:,:)
#define _FIRST (1,1,1,1)
#define _BITS 64
#include "PythonArgs_add_array.H"

#define _SUB add_i32_1
#define _TYPE integer(kind=INT32)
#define _DTYPE DT_INT32
#define _RANK 1
#define _DIMS (:)
#define _FIRST (1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_i32_2
#define _TYPE integer(kind=INT32)
#define _DTYPE DT_INT32
#define _RANK 2
#define _DIMS (:,:)
#define _FIRST (1,1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_i32_3
#define _TYPE integer(kind=INT32)
#define _DTYPE DT_INT32
#define _RANK 3
#define _DIMS (:,:,:)
#define _FIRST (1,1,1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_i32_4
#define _TYPE integer(kind=INT32)
#define _DTYPE DT_INT32
#define _RANK 4
#define _DIMS (:,:,:,:)
#define _FIRST (1,1,1,1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_i64_1
#define _TYPE integer(kind=INT64)
#define _DTYPE DT_INT64
#define _RANK 1
#define _DIMS (:)
#define _FIRST (1)
#define _BITS 64
#include "PythonArgs_add_array.H"

#define _SUB add_i64_2
#define _TYPE integer(kind=INT64)
#define _DTYPE DT_INT64
#define _RANK 2
#define _DIMS (:,:)
#define _FIRST (1,1)
#define _BITS 64
#include "PythonArgs_add_array.H"

#define _SUB add_i64_3
#define _TYPE integer(kind=INT64)
#define _DTYPE DT_INT64
#define _RANK 3
#define _DIMS (:,:,:)
#define _FIRST (1,1,1)
#define _BITS 64
#include "PythonArgs_add_array.H"

#define _SUB add_i64_4
#define _TYPE integer(kind=INT64)
#define _DTYPE DT_INT64
#define _RANK 4
#define _DIMS (:,:,:,:)
#define _FIRST (1,1,1,1)
#define _BITS 64
#include "PythonArgs_add_array.H"

#define _SUB add_l_1
#define _TYPE logical
#define _DTYPE DT_LOGICAL
#define _RANK 1
#define _DIMS (:)
#define _FIRST (1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_l_2
#define _TYPE logical
#define _DTYPE DT_LOGICAL
#define _RANK 2
#define _DIMS (:,:)
#define _FIRST (1,1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_l_3
#define _TYPE logical
#define _DTYPE DT_LOGICAL
#define _RANK 3
#define _DIMS (:,:,:)
#define _FIRST (1,1,1)
#define _BITS 32
#include "PythonArgs_add_array.H"

#define _SUB add_l_4
#define _TYPE logical
#define _DTYPE DT_LOGICAL
#define _RANK 4
#define _DIMS (:,:,:,:)
#define _FIRST (1,1,1,1)
#define _BITS 32
#include "PythonArgs_add_array.H"

end module mapl_PythonCall_mod
