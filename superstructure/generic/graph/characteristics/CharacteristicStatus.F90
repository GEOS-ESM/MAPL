!------------------------------------------------------------------------------
! CharacteristicStatus: status value every StateItemCharacteristic
! (StateItemCharacteristic.F90) carries (docs/graph/characteristics.md).
!
! Six values only: INVALID (no meaningful value yet, the
! default-constructed state), SPECIFIED (fully resolved/authoritative),
! MIRRORED (not yet resolved, will be made to match a source once
! connected), UNCHECKED (connection allowed without reconciliation despite
! a known/possible mismatch - an explicit, dangerous opt-out that MUST
! remain diagnostically distinguishable from SPECIFIED/MIRRORED),
! DEFERRED (processing deferred to a known, later point - distinct from
! INVALID, which implies "not yet touched" with no known future resolution
! point; a default may fill it), and DELEGATED (the spec marked it
! `deferred`: only the value harvested from the created item may fill it,
! never a default). There is deliberately no ERROR/CONFLICT value: a reconciliation
! failure that detection/mutator code cannot resolve is reported as an
! ordinary rc/_FAIL error at the call site, not encoded as a status.
!
! Follows CharacteristicId.F90's own shape (wrapped integer, named
! parameter constants, operator(==)/operator(/=), to_string()) -
! deliberately independent of it (same rationale as
! StateItemCharacteristicKind: a different concept in the same directory).
!------------------------------------------------------------------------------
module mapl_CharacteristicStatus_mod
   implicit none(type, external)
   private

   public :: CharacteristicStatus
   public :: operator(==)
   public :: operator(/=)
   public :: CHARACTERISTIC_STATUS_INVALID
   public :: CHARACTERISTIC_STATUS_SPECIFIED
   public :: CHARACTERISTIC_STATUS_MIRRORED
   public :: CHARACTERISTIC_STATUS_UNCHECKED
   public :: CHARACTERISTIC_STATUS_DEFERRED
   public :: CHARACTERISTIC_STATUS_DELEGATED

   type :: CharacteristicStatus
      private
      integer :: value = 0
   contains
      procedure :: to_string => status_to_string
      procedure :: is_valid => status_is_valid
      procedure :: is_unresolved => status_is_unresolved
      procedure :: waits_for_provider => status_waits_for_provider
   end type CharacteristicStatus

   ! value=0 (the type's own default-initializer) is INVALID, so a
   ! default-constructed CharacteristicStatus() is invalid without any
   ! explicit constructor call - mirrors NodeRevision's own "distinct
   ! invalid default" precedent.
   type(CharacteristicStatus), parameter :: CHARACTERISTIC_STATUS_INVALID    = CharacteristicStatus(0)
   type(CharacteristicStatus), parameter :: CHARACTERISTIC_STATUS_SPECIFIED  = CharacteristicStatus(1)
   type(CharacteristicStatus), parameter :: CHARACTERISTIC_STATUS_MIRRORED   = CharacteristicStatus(2)
   type(CharacteristicStatus), parameter :: CHARACTERISTIC_STATUS_UNCHECKED  = CharacteristicStatus(3)
   type(CharacteristicStatus), parameter :: CHARACTERISTIC_STATUS_DEFERRED   = CharacteristicStatus(4)
   type(CharacteristicStatus), parameter :: CHARACTERISTIC_STATUS_DELEGATED = CharacteristicStatus(5)

   interface operator(==)
      module procedure status_equal
   end interface operator(==)

   interface operator(/=)
      module procedure status_not_equal
   end interface operator(/=)

contains

   pure logical function status_equal(left, right) result(equal)
      type(CharacteristicStatus), intent(in) :: left, right

      equal = left%value == right%value
   end function status_equal

   pure logical function status_not_equal(left, right) result(not_equal)
      type(CharacteristicStatus), intent(in) :: left, right

      not_equal = .not. (left == right)
   end function status_not_equal

   ! Every value except INVALID (the default-constructed state).
   pure logical function status_is_valid(this) result(valid)
      class(CharacteristicStatus), intent(in) :: this

      valid = this == CHARACTERISTIC_STATUS_SPECIFIED .or. &
           this == CHARACTERISTIC_STATUS_MIRRORED .or. &
           this == CHARACTERISTIC_STATUS_UNCHECKED .or. &
           this == CHARACTERISTIC_STATUS_DEFERRED .or. &
           this == CHARACTERISTIC_STATUS_DELEGATED
   end function status_is_valid

   ! No value yet, but one is expected: DEFERRED (a default or a harvested
   ! value may fill it) or DELEGATED (only a harvested value may).
   pure logical function status_is_unresolved(this) result(unresolved)
      class(CharacteristicStatus), intent(in) :: this

      unresolved = this == CHARACTERISTIC_STATUS_DEFERRED .or. &
           this == CHARACTERISTIC_STATUS_DELEGATED
   end function status_is_unresolved

   ! Only the value harvested from the created item may fill it.
   pure logical function status_waits_for_provider(this) result(waits)
      class(CharacteristicStatus), intent(in) :: this

      waits = this == CHARACTERISTIC_STATUS_DELEGATED
   end function status_waits_for_provider

   pure function status_to_string(this) result(name)
      class(CharacteristicStatus), intent(in) :: this
      character(:), allocatable :: name

      select case (this%value)
      case (0); name = 'INVALID'
      case (1); name = 'SPECIFIED'
      case (2); name = 'MIRRORED'
      case (3); name = 'UNCHECKED'
      case (4); name = 'DEFERRED'
      case (5); name = 'DELEGATED'
      case default; name = 'UNKNOWN'
      end select
   end function status_to_string

end module mapl_CharacteristicStatus_mod
