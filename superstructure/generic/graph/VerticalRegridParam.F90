#include "MAPL.h"

!------------------------------------------------------------------------------
! VerticalRegridParam: how a consumer asks a vertical regrid to be done.
! Three choices (method, coordinate function, out-of-range treatment), each
! of which may be left unset; resolve fills the unset ones with defaults.
!
! Defaults: method linear; coordinate log for a linear regrid on a
! 'pressure' dimension, value otherwise; extrapolation undefined. A set
! value always wins. Conservative with log is refused (is_valid, check).
!
! Plain integer components only, so the type copies safely by value.
! Independent of the legacy layer: must not use the legacy Aspects (specs/),
! registry/, or the legacy transforms/.
!------------------------------------------------------------------------------
module mapl_VerticalRegridParam_mod
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: VerticalRegridParam
   public :: operator(==), operator(/=)

   public :: VERTICAL_METHOD_UNSET
   public :: VERTICAL_METHOD_LINEAR
   public :: VERTICAL_METHOD_CONSERVATIVE
   public :: VERTICAL_COORDINATE_UNSET
   public :: VERTICAL_COORDINATE_VALUE
   public :: VERTICAL_COORDINATE_LOG
   public :: VERTICAL_EXTRAPOLATION_UNSET
   public :: VERTICAL_EXTRAPOLATION_UNDEFINED
   public :: VERTICAL_EXTRAPOLATION_NEAREST

   public :: vertical_method_name
   public :: vertical_coordinate_name
   public :: vertical_extrapolation_name

   integer, parameter :: VERTICAL_METHOD_UNSET = 0
   integer, parameter :: VERTICAL_METHOD_LINEAR = 1
   integer, parameter :: VERTICAL_METHOD_CONSERVATIVE = 2

   integer, parameter :: VERTICAL_COORDINATE_UNSET = 0
   integer, parameter :: VERTICAL_COORDINATE_VALUE = 1
   integer, parameter :: VERTICAL_COORDINATE_LOG = 2

   integer, parameter :: VERTICAL_EXTRAPOLATION_UNSET = 0
   integer, parameter :: VERTICAL_EXTRAPOLATION_UNDEFINED = 1
   integer, parameter :: VERTICAL_EXTRAPOLATION_NEAREST = 2

   ! The physical dimension on which an unset coordinate defaults to log.
   character(*), parameter :: LOG_DEFAULT_DIMENSION = 'pressure'

   type :: VerticalRegridParam
      private
      integer :: method = VERTICAL_METHOD_UNSET
      integer :: coordinate = VERTICAL_COORDINATE_UNSET
      integer :: extrapolation = VERTICAL_EXTRAPOLATION_UNSET
   contains
      procedure :: get_method
      procedure :: get_coordinate
      procedure :: get_extrapolation
      procedure :: has_method
      procedure :: has_coordinate
      procedure :: has_extrapolation
      procedure :: is_unset
      procedure :: resolve
      procedure :: is_valid
      procedure :: check
      procedure :: to_string
   end type VerticalRegridParam

   interface VerticalRegridParam
      module procedure new_VerticalRegridParam
   end interface VerticalRegridParam

   interface operator(==)
      module procedure equal
   end interface operator(==)

   interface operator(/=)
      module procedure not_equal
   end interface operator(/=)

contains

   ! Cannot fail: an out-of-range code is kept and reported by check.
   pure function new_VerticalRegridParam(method, coordinate, extrapolation) &
        result(param)
      integer, optional, intent(in) :: method
      integer, optional, intent(in) :: coordinate
      integer, optional, intent(in) :: extrapolation
      type(VerticalRegridParam) :: param

      if (present(method)) param%method = method
      if (present(coordinate)) param%coordinate = coordinate
      if (present(extrapolation)) param%extrapolation = extrapolation
   end function new_VerticalRegridParam

   pure integer function get_method(this)
      class(VerticalRegridParam), intent(in) :: this
      get_method = this%method
   end function get_method

   pure integer function get_coordinate(this)
      class(VerticalRegridParam), intent(in) :: this
      get_coordinate = this%coordinate
   end function get_coordinate

   pure integer function get_extrapolation(this)
      class(VerticalRegridParam), intent(in) :: this
      get_extrapolation = this%extrapolation
   end function get_extrapolation

   pure logical function has_method(this)
      class(VerticalRegridParam), intent(in) :: this
      has_method = this%method /= VERTICAL_METHOD_UNSET
   end function has_method

   pure logical function has_coordinate(this)
      class(VerticalRegridParam), intent(in) :: this
      has_coordinate = this%coordinate /= VERTICAL_COORDINATE_UNSET
   end function has_coordinate

   pure logical function has_extrapolation(this)
      class(VerticalRegridParam), intent(in) :: this
      has_extrapolation = this%extrapolation /= VERTICAL_EXTRAPOLATION_UNSET
   end function has_extrapolation

   pure logical function is_unset(this)
      class(VerticalRegridParam), intent(in) :: this
      is_unset = .not. (this%has_method() .or. this%has_coordinate() &
           .or. this%has_extrapolation())
   end function is_unset

   ! Fills every unset choice; dimension is the physical dimension the regrid
   ! runs on (e.g. 'pressure'). The coordinate default depends on the
   ! resolved method, so an explicit conservative never defaults to log.
   pure function resolve(this, dimension) result(resolved)
      class(VerticalRegridParam), intent(in) :: this
      character(*), intent(in) :: dimension
      type(VerticalRegridParam) :: resolved

      resolved = this
      if (.not. resolved%has_method()) then
         resolved%method = VERTICAL_METHOD_LINEAR
      end if
      if (.not. resolved%has_coordinate()) then
         resolved%coordinate = VERTICAL_COORDINATE_VALUE
         if (resolved%method == VERTICAL_METHOD_LINEAR .and. &
              dimension == LOG_DEFAULT_DIMENSION) then
            resolved%coordinate = VERTICAL_COORDINATE_LOG
         end if
      end if
      if (.not. resolved%has_extrapolation()) then
         resolved%extrapolation = VERTICAL_EXTRAPOLATION_UNDEFINED
      end if
   end function resolve

   ! False for an unknown code or for conservative with log.
   pure logical function is_valid(this)
      class(VerticalRegridParam), intent(in) :: this

      is_valid = known_method(this%method) &
           .and. known_coordinate(this%coordinate) &
           .and. known_extrapolation(this%extrapolation)
      if (.not. is_valid) return
      is_valid = .not. (this%method == VERTICAL_METHOD_CONSERVATIVE .and. &
           this%coordinate == VERTICAL_COORDINATE_LOG)
   end function is_valid

   subroutine check(this, rc)
      class(VerticalRegridParam), intent(in) :: this
      integer, optional, intent(out) :: rc

      character(:), allocatable :: text

      if (.not. this%is_valid()) then
         text = 'invalid ' // this%to_string()
         if (this%method == VERTICAL_METHOD_CONSERVATIVE .and. &
              this%coordinate == VERTICAL_COORDINATE_LOG) then
            text = text // ': conservative regrid needs coordinate value'
         end if
         _FAIL(text)
      end if

      _RETURN(_SUCCESS)
   end subroutine check

   function to_string(this) result(s)
      class(VerticalRegridParam), intent(in) :: this
      character(:), allocatable :: s

      s = 'vertical_regrid{method=' // vertical_method_name(this%method) // &
           ', coordinate=' // vertical_coordinate_name(this%coordinate) // &
           ', extrapolation=' // &
           vertical_extrapolation_name(this%extrapolation) // '}'
   end function to_string

   function vertical_method_name(code) result(name)
      integer, intent(in) :: code
      character(:), allocatable :: name

      select case (code)
      case (VERTICAL_METHOD_UNSET)
         name = 'unset'
      case (VERTICAL_METHOD_LINEAR)
         name = 'linear'
      case (VERTICAL_METHOD_CONSERVATIVE)
         name = 'conservative'
      case default
         name = 'unknown'
      end select
   end function vertical_method_name

   function vertical_coordinate_name(code) result(name)
      integer, intent(in) :: code
      character(:), allocatable :: name

      select case (code)
      case (VERTICAL_COORDINATE_UNSET)
         name = 'unset'
      case (VERTICAL_COORDINATE_VALUE)
         name = 'value'
      case (VERTICAL_COORDINATE_LOG)
         name = 'log'
      case default
         name = 'unknown'
      end select
   end function vertical_coordinate_name

   function vertical_extrapolation_name(code) result(name)
      integer, intent(in) :: code
      character(:), allocatable :: name

      select case (code)
      case (VERTICAL_EXTRAPOLATION_UNSET)
         name = 'unset'
      case (VERTICAL_EXTRAPOLATION_UNDEFINED)
         name = 'undefined'
      case (VERTICAL_EXTRAPOLATION_NEAREST)
         name = 'nearest'
      case default
         name = 'unknown'
      end select
   end function vertical_extrapolation_name

   pure logical function known_method(code)
      integer, intent(in) :: code
      known_method = code >= VERTICAL_METHOD_UNSET .and. &
           code <= VERTICAL_METHOD_CONSERVATIVE
   end function known_method

   pure logical function known_coordinate(code)
      integer, intent(in) :: code
      known_coordinate = code >= VERTICAL_COORDINATE_UNSET .and. &
           code <= VERTICAL_COORDINATE_LOG
   end function known_coordinate

   pure logical function known_extrapolation(code)
      integer, intent(in) :: code
      known_extrapolation = code >= VERTICAL_EXTRAPOLATION_UNSET .and. &
           code <= VERTICAL_EXTRAPOLATION_NEAREST
   end function known_extrapolation

   pure logical function equal(a, b)
      type(VerticalRegridParam), intent(in) :: a, b
      equal = a%method == b%method .and. a%coordinate == b%coordinate &
           .and. a%extrapolation == b%extrapolation
   end function equal

   pure logical function not_equal(a, b)
      type(VerticalRegridParam), intent(in) :: a, b
      not_equal = .not. (a == b)
   end function not_equal

end module mapl_VerticalRegridParam_mod
