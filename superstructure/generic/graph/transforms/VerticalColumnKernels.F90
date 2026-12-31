!------------------------------------------------------------------------------
! VerticalColumnKernels: pure single-column vertical regrid kernels shared by
! the vertical regrid Transforms. R4 and R8 values; coordinates are R8 (an R4
! coordinate is widened by the caller).
!
! Linear: compute_linear_weights maps each destination level to two source
! levels and weights, in the raw or the log coordinate; apply_linear_weights
! applies them with the undefined-neighbor rule (one bracketing value
! undefined: use the other; both undefined: undefined; a neighbor with zero
! weight is not used, so a target on an undefined level is undefined). A
! destination outside the source range is undefined, or with nearest takes
! the end value; either way it is counted so the caller can warn once.
!
! Conservative: conservative_column gives each destination layer the mean of
! the defined source values weighted by overlap length (layer edges on both
! sides); a layer with no defined overlap is undefined.
!
! Coordinates may increase or decrease, independently on each side, but must
! be strictly monotonic. The kernels report problems through a status code
! (VERTICAL_KERNEL_*), since a pure procedure cannot raise; the caller turns
! a nonzero status into an error with vertical_kernel_message.
!
! Independent of the legacy layer: must not use the legacy Aspects (specs/),
! registry/, or the legacy transforms/.
!------------------------------------------------------------------------------
module mapl_VerticalColumnKernels_mod
   use MAPL_Constants, only: MAPL_UNDEFINED_REAL, MAPL_UNDEFINED_REAL64
   use, intrinsic :: iso_fortran_env, only: REAL32, REAL64
   implicit none(type, external)
   private

   public :: compute_linear_weights
   public :: apply_linear_weights
   public :: linear_column
   public :: conservative_column
   public :: vertical_kernel_message

   public :: VERTICAL_KERNEL_SUCCESS
   public :: VERTICAL_KERNEL_EMPTY
   public :: VERTICAL_KERNEL_SIZE_MISMATCH
   public :: VERTICAL_KERNEL_NOT_MONOTONIC
   public :: VERTICAL_KERNEL_NONPOSITIVE_LOG

   integer, parameter :: VERTICAL_KERNEL_SUCCESS = 0
   integer, parameter :: VERTICAL_KERNEL_EMPTY = 1
   integer, parameter :: VERTICAL_KERNEL_SIZE_MISMATCH = 2
   integer, parameter :: VERTICAL_KERNEL_NOT_MONOTONIC = 3
   integer, parameter :: VERTICAL_KERNEL_NONPOSITIVE_LOG = 4

   ! Relative to the column span, so a destination equal to a source end
   ! level up to rounding (e.g. after a units conversion) is in range.
   real(REAL64), parameter :: RANGE_TOL = 1.0d-5

   interface apply_linear_weights
      module procedure apply_linear_weights_r4
      module procedure apply_linear_weights_r8
   end interface apply_linear_weights

   interface linear_column
      module procedure linear_column_r4
      module procedure linear_column_r8
   end interface linear_column

   interface conservative_column
      module procedure conservative_column_r4
      module procedure conservative_column_r8
   end interface conservative_column

contains

   ! Destination level j is w(1,j)*src(idx(1,j)) + w(2,j)*src(idx(2,j)), with
   ! idx(:,j) == 0 for an undefined result. idx and w are sized by the caller
   ! to (2, size(dst_coord)); src_coord(k) is the coordinate of source level k.
   pure subroutine compute_linear_weights(src_coord, dst_coord, use_log, &
        nearest, idx, w, num_out_of_range, status)
      real(REAL64), intent(in) :: src_coord(:)
      real(REAL64), intent(in) :: dst_coord(:)
      logical, intent(in) :: use_log
      logical, intent(in) :: nearest
      integer, intent(out) :: idx(:,:)
      real(REAL64), intent(out) :: w(:,:)
      integer, intent(out) :: num_out_of_range
      integer, intent(out) :: status

      real(REAL64), allocatable :: s(:), d(:)
      integer, allocatable :: perm(:)
      integer :: n, j, lo, k_lo, k_hi
      real(REAL64) :: tol, x, frac

      idx = 0
      w = 0
      num_out_of_range = 0
      n = size(src_coord)

      status = VERTICAL_KERNEL_EMPTY
      if (n == 0) return
      status = VERTICAL_KERNEL_SIZE_MISMATCH
      if (size(idx, 1) /= 2 .or. size(idx, 2) /= size(dst_coord)) return
      if (size(w, 1) /= 2 .or. size(w, 2) /= size(dst_coord)) return

      call transform_coordinate(src_coord, use_log, s, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) return
      call transform_coordinate(dst_coord, use_log, d, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) return

      ! Search on increasing values; perm maps back to source level indices.
      call increasing_order(s, perm, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) return
      s = s(perm)

      tol = RANGE_TOL * (s(n) - s(1)) + &
           10 * epsilon(1.0_REAL64) * max(abs(s(1)), abs(s(n)))

      do j = 1, size(d)
         x = d(j)
         if (x < s(1) - tol .or. x > s(n) + tol) then
            num_out_of_range = num_out_of_range + 1
            if (nearest) then
               k_lo = merge(1, n, x < s(1))
               idx(:, j) = perm(k_lo)
               w(1, j) = 1
            end if
            cycle
         end if
         if (n == 1) then
            idx(:, j) = perm(1)
            w(1, j) = 1
            cycle
         end if
         x = min(max(x, s(1)), s(n))
         lo = bracket(s, x)
         k_lo = perm(lo)
         k_hi = perm(lo + 1)
         frac = (x - s(lo)) / (s(lo + 1) - s(lo))
         idx(1, j) = k_lo
         idx(2, j) = k_hi
         w(1, j) = 1 - frac
         w(2, j) = frac
      end do

      status = VERTICAL_KERNEL_SUCCESS
   end subroutine compute_linear_weights

   pure subroutine apply_linear_weights_r4(idx, w, src, dst)
      integer, intent(in) :: idx(:,:)
      real(REAL64), intent(in) :: w(:,:)
      real(REAL32), intent(in) :: src(:)
      real(REAL32), intent(out) :: dst(:)

      integer :: j
      real(REAL64) :: v1, v2
      logical :: d1, d2

      do j = 1, size(dst)
         dst(j) = MAPL_UNDEFINED_REAL
         if (idx(1, j) == 0) cycle
         d1 = w(1, j) > 0 .and. defined_r4(src(idx(1, j)))
         d2 = w(2, j) > 0 .and. defined_r4(src(idx(2, j)))
         v1 = real(src(idx(1, j)), REAL64)
         v2 = real(src(idx(2, j)), REAL64)
         if (d1 .and. d2) then
            dst(j) = real(w(1, j) * v1 + w(2, j) * v2, REAL32)
         else if (d1) then
            dst(j) = src(idx(1, j))
         else if (d2) then
            dst(j) = src(idx(2, j))
         end if
      end do
   end subroutine apply_linear_weights_r4

   pure subroutine apply_linear_weights_r8(idx, w, src, dst)
      integer, intent(in) :: idx(:,:)
      real(REAL64), intent(in) :: w(:,:)
      real(REAL64), intent(in) :: src(:)
      real(REAL64), intent(out) :: dst(:)

      integer :: j
      logical :: d1, d2

      do j = 1, size(dst)
         dst(j) = MAPL_UNDEFINED_REAL64
         if (idx(1, j) == 0) cycle
         d1 = w(1, j) > 0 .and. defined_r8(src(idx(1, j)))
         d2 = w(2, j) > 0 .and. defined_r8(src(idx(2, j)))
         if (d1 .and. d2) then
            dst(j) = w(1, j) * src(idx(1, j)) + w(2, j) * src(idx(2, j))
         else if (d1) then
            dst(j) = src(idx(1, j))
         else if (d2) then
            dst(j) = src(idx(2, j))
         end if
      end do
   end subroutine apply_linear_weights_r8

   pure subroutine linear_column_r4(src_coord, src, dst_coord, use_log, &
        nearest, dst, num_out_of_range, status)
      real(REAL64), intent(in) :: src_coord(:)
      real(REAL32), intent(in) :: src(:)
      real(REAL64), intent(in) :: dst_coord(:)
      logical, intent(in) :: use_log, nearest
      real(REAL32), intent(out) :: dst(:)
      integer, intent(out) :: num_out_of_range
      integer, intent(out) :: status

      integer :: idx(2, size(dst_coord))
      real(REAL64) :: w(2, size(dst_coord))

      dst = MAPL_UNDEFINED_REAL
      num_out_of_range = 0
      status = VERTICAL_KERNEL_SIZE_MISMATCH
      if (size(src) /= size(src_coord) .or. size(dst) /= size(dst_coord)) &
           return
      call compute_linear_weights(src_coord, dst_coord, use_log, nearest, &
           idx, w, num_out_of_range, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) return
      call apply_linear_weights(idx, w, src, dst)
   end subroutine linear_column_r4

   pure subroutine linear_column_r8(src_coord, src, dst_coord, use_log, &
        nearest, dst, num_out_of_range, status)
      real(REAL64), intent(in) :: src_coord(:)
      real(REAL64), intent(in) :: src(:)
      real(REAL64), intent(in) :: dst_coord(:)
      logical, intent(in) :: use_log, nearest
      real(REAL64), intent(out) :: dst(:)
      integer, intent(out) :: num_out_of_range
      integer, intent(out) :: status

      integer :: idx(2, size(dst_coord))
      real(REAL64) :: w(2, size(dst_coord))

      dst = MAPL_UNDEFINED_REAL64
      num_out_of_range = 0
      status = VERTICAL_KERNEL_SIZE_MISMATCH
      if (size(src) /= size(src_coord) .or. size(dst) /= size(dst_coord)) &
           return
      call compute_linear_weights(src_coord, dst_coord, use_log, nearest, &
           idx, w, num_out_of_range, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) return
      call apply_linear_weights(idx, w, src, dst)
   end subroutine linear_column_r8

   ! src_edges has size(src) + 1 values, dst_edges size(dst) + 1; layer k
   ! lies between edges k and k+1.
   pure subroutine conservative_column_r4(src_edges, src, dst_edges, dst, &
        status)
      real(REAL64), intent(in) :: src_edges(:)
      real(REAL32), intent(in) :: src(:)
      real(REAL64), intent(in) :: dst_edges(:)
      real(REAL32), intent(out) :: dst(:)
      integer, intent(out) :: status

      real(REAL64), allocatable :: num(:), den(:)
      logical :: defined(size(src))
      integer :: k

      dst = MAPL_UNDEFINED_REAL
      do k = 1, size(src)
         defined(k) = defined_r4(src(k))
      end do
      call overlap_sums(src_edges, real(src, REAL64), defined, dst_edges, &
           size(dst), num, den, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) return
      where (den > 0) dst = real(num / den, REAL32)
   end subroutine conservative_column_r4

   pure subroutine conservative_column_r8(src_edges, src, dst_edges, dst, &
        status)
      real(REAL64), intent(in) :: src_edges(:)
      real(REAL64), intent(in) :: src(:)
      real(REAL64), intent(in) :: dst_edges(:)
      real(REAL64), intent(out) :: dst(:)
      integer, intent(out) :: status

      real(REAL64), allocatable :: num(:), den(:)
      logical :: defined(size(src))
      integer :: k

      dst = MAPL_UNDEFINED_REAL64
      do k = 1, size(src)
         defined(k) = defined_r8(src(k))
      end do
      call overlap_sums(src_edges, src, defined, dst_edges, size(dst), num, &
           den, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) return
      where (den > 0) dst = num / den
   end subroutine conservative_column_r8

   ! num(j) = sum of overlap*value and den(j) = sum of overlap over the
   ! defined source layers overlapping destination layer j. A two-pointer
   ! sweep on both columns in increasing order.
   pure subroutine overlap_sums(src_edges, src, defined, dst_edges, n_dst, &
        num, den, status)
      real(REAL64), intent(in) :: src_edges(:)
      real(REAL64), intent(in) :: src(:)
      logical, intent(in) :: defined(:)
      real(REAL64), intent(in) :: dst_edges(:)
      integer, intent(in) :: n_dst
      real(REAL64), allocatable, intent(out) :: num(:), den(:)
      integer, intent(out) :: status

      real(REAL64), allocatable :: se(:), de(:), sv(:)
      logical, allocatable :: sd(:)
      integer, allocatable :: sperm(:), dperm(:)
      integer :: n_src, j, jj, k, kk
      real(REAL64) :: lo, hi, overlap

      allocate(num(n_dst), source=0.0_REAL64)
      allocate(den(n_dst), source=0.0_REAL64)
      n_src = size(src)

      status = VERTICAL_KERNEL_EMPTY
      if (n_src == 0 .or. n_dst == 0) return
      status = VERTICAL_KERNEL_SIZE_MISMATCH
      if (size(src_edges) /= n_src + 1) return
      if (size(dst_edges) /= n_dst + 1) return

      call increasing_order(src_edges, sperm, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) return
      call increasing_order(dst_edges, dperm, status)
      if (status /= VERTICAL_KERNEL_SUCCESS) return
      se = src_edges(sperm)
      de = dst_edges(dperm)
      ! Reversed edges reverse the layers too.
      if (sperm(1) == 1) then
         sv = src
         sd = defined
      else
         sv = src(n_src:1:-1)
         sd = defined(n_src:1:-1)
      end if

      k = 1
      do jj = 1, n_dst
         j = merge(jj, n_dst + 1 - jj, dperm(1) == 1)
         lo = de(jj)
         hi = de(jj + 1)
         do while (k <= n_src)
            if (se(k + 1) > lo) exit
            k = k + 1
         end do
         do kk = k, n_src
            if (se(kk) >= hi) exit
            overlap = min(hi, se(kk + 1)) - max(lo, se(kk))
            if (overlap <= 0 .or. .not. sd(kk)) cycle
            num(j) = num(j) + overlap * sv(kk)
            den(j) = den(j) + overlap
         end do
      end do

      status = VERTICAL_KERNEL_SUCCESS
   end subroutine overlap_sums

   pure subroutine transform_coordinate(coord, use_log, t, status)
      real(REAL64), intent(in) :: coord(:)
      logical, intent(in) :: use_log
      real(REAL64), allocatable, intent(out) :: t(:)
      integer, intent(out) :: status

      t = coord
      status = VERTICAL_KERNEL_SUCCESS
      if (.not. use_log) return
      if (any(coord <= 0)) then
         status = VERTICAL_KERNEL_NONPOSITIVE_LOG
         return
      end if
      t = log(coord)
   end subroutine transform_coordinate

   ! perm is the identity for a strictly increasing x, the reversal for a
   ! strictly decreasing one; anything else is not monotonic.
   pure subroutine increasing_order(x, perm, status)
      real(REAL64), intent(in) :: x(:)
      integer, allocatable, intent(out) :: perm(:)
      integer, intent(out) :: status

      integer :: i, n

      n = size(x)
      allocate(perm(n))
      perm = [(i, i = 1, n)]
      status = VERTICAL_KERNEL_SUCCESS
      if (n < 2) return
      if (all(x(2:) > x(:n-1))) return
      if (all(x(2:) < x(:n-1))) then
         perm = perm(n:1:-1)
         return
      end if
      status = VERTICAL_KERNEL_NOT_MONOTONIC
   end subroutine increasing_order

   ! Largest lo in [1, size(s)-1] with s(lo) <= x, for increasing s and
   ! s(1) <= x <= s(size(s)).
   pure integer function bracket(s, x) result(lo)
      real(REAL64), intent(in) :: s(:)
      real(REAL64), intent(in) :: x

      integer :: hi, mid

      lo = 1
      hi = size(s)
      do while (hi - lo > 1)
         mid = (lo + hi) / 2
         if (s(mid) <= x) then
            lo = mid
         else
            hi = mid
         end if
      end do
   end function bracket

   pure logical function defined_r4(x)
      real(REAL32), intent(in) :: x
      defined_r4 = x /= MAPL_UNDEFINED_REAL
   end function defined_r4

   ! An R8 field may carry the R4 undefined value widened.
   pure logical function defined_r8(x)
      real(REAL64), intent(in) :: x
      defined_r8 = x /= MAPL_UNDEFINED_REAL64 .and. &
           x /= real(MAPL_UNDEFINED_REAL, REAL64)
   end function defined_r8

   function vertical_kernel_message(status) result(text)
      integer, intent(in) :: status
      character(:), allocatable :: text

      select case (status)
      case (VERTICAL_KERNEL_SUCCESS)
         text = 'success'
      case (VERTICAL_KERNEL_EMPTY)
         text = 'a column has no levels'
      case (VERTICAL_KERNEL_SIZE_MISMATCH)
         text = 'column sizes do not agree'
      case (VERTICAL_KERNEL_NOT_MONOTONIC)
         text = 'coordinate is not strictly monotonic'
      case (VERTICAL_KERNEL_NONPOSITIVE_LOG)
         text = 'log coordinate needs positive values'
      case default
         text = 'unknown vertical kernel status'
      end select
   end function vertical_kernel_message

end module mapl_VerticalColumnKernels_mod
