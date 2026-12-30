#include "MAPL.h"

! Fill lon/lat centre coordinates from a formatted ASCII file holding the
! global longitudes and then the global latitudes, each in degrees and
! written as one list-directed array in Fortran (column-major) order.
! This is the MAPL2 LLC ("mit.ascii") layout. Only centres are provided.
!
! Root reads and converts to radians, then broadcasts to all PETs, which
! copy their own tile. The read status is broadcast too so that a bad
! file fails on every PET instead of leaving the others in MPI_Bcast.

submodule (mapl_XYGeomSpec_mod) fill_coordinates_ascii_smod
   use mapl_ErrorHandling_mod
   use MAPL_Constants, only: MAPL_DEGREES_TO_RADIANS_R8
   use mapl_Comms_mod, only: am_i_root, ROOT_PROCESS_ID
   use esmf
   use mpi
   implicit none

contains

   module subroutine fill_coordinates_ascii(spec, grid, unusable, rc)
      use mapl_KeywordEnforcer_mod, only: KE => KeywordEnforcer
      type(XYGeomSpec), intent(in) :: spec
      type(ESMF_Grid),  intent(inout) :: grid
      class(KE), optional, intent(in) :: unusable
      integer, optional, intent(out) :: rc

      integer :: status, io_status, close_status, unit
      character(len=:), allocatable :: file_name
      integer :: im_world, jm_world
      integer :: i1, in, j1, jn
      integer :: cLBound(2), cUBound(2)
      integer :: comm
      real(ESMF_KIND_R8), pointer     :: fptr(:,:)
      real(ESMF_KIND_R8), allocatable :: x(:,:), y(:,:)
      type(ESMF_VM) :: vm

      im_world = spec%get_im_world()
      jm_world = spec%get_jm_world()

      call ESMF_VMGetCurrent(vm, _RC)
      call ESMF_VMGet(vm, mpiCommunicator=comm, _RC)

      allocate(x(im_world, jm_world), y(im_world, jm_world))

      file_name = spec%get_grid_file_name()
      io_status = 0
      if (am_i_root()) then
         open(newunit=unit, file=file_name, form='formatted', &
              status='old', action='read', iostat=io_status)
         if (io_status == 0) then
            read(unit, *, iostat=io_status) x
            if (io_status == 0) read(unit, *, iostat=io_status) y
            close(unit, iostat=close_status)
            if (io_status == 0) io_status = close_status
         end if
         if (io_status == 0) then
            x = x * MAPL_DEGREES_TO_RADIANS_R8
            y = y * MAPL_DEGREES_TO_RADIANS_R8
         end if
      end if

      call MPI_Bcast(io_status, 1, MPI_INTEGER, ROOT_PROCESS_ID, comm, status)
      _VERIFY(status)
      _ASSERT(io_status == 0, 'Cannot read ASCII coordinate file ' // file_name)

      call MPI_Bcast(x, im_world*jm_world, MPI_DOUBLE_PRECISION, &
           ROOT_PROCESS_ID, comm, status)
      _VERIFY(status)
      call MPI_Bcast(y, im_world*jm_world, MPI_DOUBLE_PRECISION, &
           ROOT_PROCESS_ID, comm, status)
      _VERIFY(status)

      call ESMF_GridGet(grid, localDE=0, staggerloc=ESMF_STAGGERLOC_CENTER, &
           exclusiveLBound=cLBound, exclusiveUBound=cUBound, _RC)
      i1 = cLBound(1) ;  in = cUBound(1)
      j1 = cLBound(2) ;  jn = cUBound(2)

      call ESMF_GridGetCoord(grid, coordDim=1, localDE=0, &
           staggerloc=ESMF_STAGGERLOC_CENTER, farrayPtr=fptr, _RC)
      fptr = x(i1:in, j1:jn)

      call ESMF_GridGetCoord(grid, coordDim=2, localDE=0, &
           staggerloc=ESMF_STAGGERLOC_CENTER, farrayPtr=fptr, _RC)
      fptr = y(i1:in, j1:jn)

      deallocate(x, y)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(unusable)
   end subroutine fill_coordinates_ascii

end submodule fill_coordinates_ascii_smod
