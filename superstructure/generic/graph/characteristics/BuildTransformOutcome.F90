!------------------------------------------------------------------------------
! BuildTransformOutcome: what StateItemCharacteristic%build_transform and
! build_return_transform report about a pair, apart from rc. rc is for
! genuine errors only; every outcome below comes back with rc = _SUCCESS.
!
! Three values: OK (a Transform was built), UNSUPPORTED (no Transform for
! this pair yet; `transformer` stays unallocated) and INCOMPATIBLE (the pair
! can never connect; `transformer` stays unallocated).
!
! Same shape as CharacteristicStatus.F90 (wrapped integer, named constants,
! operator(==)/operator(/=)), so an outcome cannot be mixed up with an rc.
!------------------------------------------------------------------------------
module mapl_BuildTransformOutcome_mod
   implicit none(type, external)
   private

   public :: BuildTransformOutcome
   public :: operator(==)
   public :: operator(/=)
   public :: BUILD_TRANSFORM_OK
   public :: BUILD_TRANSFORM_UNSUPPORTED
   public :: BUILD_TRANSFORM_INCOMPATIBLE

   type :: BuildTransformOutcome
      private
      integer :: value = 0
   contains
      procedure :: to_string => outcome_to_string
   end type BuildTransformOutcome

   ! value=0 (the type's own default-initializer) is OK, so an intent(out)
   ! outcome starts as OK and only a non-OK path assigns it.
   type(BuildTransformOutcome), parameter :: &
        BUILD_TRANSFORM_OK = BuildTransformOutcome(0), &
        BUILD_TRANSFORM_UNSUPPORTED = BuildTransformOutcome(1), &
        BUILD_TRANSFORM_INCOMPATIBLE = BuildTransformOutcome(2)

   interface operator(==)
      module procedure outcome_equal
   end interface operator(==)

   interface operator(/=)
      module procedure outcome_not_equal
   end interface operator(/=)

contains

   pure logical function outcome_equal(left, right) result(equal)
      type(BuildTransformOutcome), intent(in) :: left, right

      equal = left%value == right%value
   end function outcome_equal

   pure logical function outcome_not_equal(left, right) result(not_equal)
      type(BuildTransformOutcome), intent(in) :: left, right

      not_equal = .not. (left == right)
   end function outcome_not_equal

   pure function outcome_to_string(this) result(name)
      class(BuildTransformOutcome), intent(in) :: this
      character(:), allocatable :: name

      select case (this%value)
      case (0); name = 'OK'
      case (1); name = 'UNSUPPORTED'
      case (2); name = 'INCOMPATIBLE'
      case default; name = 'UNKNOWN'
      end select
   end function outcome_to_string

end module mapl_BuildTransformOutcome_mod
