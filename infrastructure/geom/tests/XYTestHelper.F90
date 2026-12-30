#include "MAPL_ErrLog.h"

module mapl_XYTestHelper_mod
   use pfio
   use mapl_ErrorHandling_mod
   use, intrinsic :: iso_fortran_env, only: REAL64
   implicit none
   private

   public :: create_xy_file
   public :: create_xy_file_with_corners
   public :: create_xy_file_with_undef
   public :: create_xy_ascii_file
   public :: write_text_file
   public :: remove_file
   public :: ascii_test_lon
   public :: ascii_test_lat

contains

   ! Distinct, exactly representable test values in degrees so that a
   ! mis-ordered or mis-sliced read is caught.
   elemental function ascii_test_lon(i, j) result(lon)
      integer, intent(in) :: i, j
      real(REAL64) :: lon
      lon = -170.0_REAL64 + 20.0_REAL64 * (i - 1) + 0.25_REAL64 * j
   end function ascii_test_lon

   elemental function ascii_test_lat(i, j) result(lat)
      integer, intent(in) :: i, j
      real(REAL64) :: lat
      lat = -75.0_REAL64 + 30.0_REAL64 * (j - 1) + 0.0625_REAL64 * i
   end function ascii_test_lat

   ! Write a formatted ASCII coordinate file: all longitudes, then all
   ! latitudes, in degrees, column-major, several values per line. Call
   ! from one PET only.
   subroutine create_xy_ascii_file(filename, im, jm, rc)
      character(len=*), intent(in)  :: filename
      integer,          intent(in)  :: im, jm
      integer, optional, intent(out) :: rc

      integer :: i, j, unit, status
      real(REAL64), allocatable :: lons(:,:), lats(:,:)

      allocate(lons(im,jm), lats(im,jm), stat=status)
      _VERIFY(status)
      do j = 1, jm
         do i = 1, im
            lons(i,j) = ascii_test_lon(i, j)
            lats(i,j) = ascii_test_lat(i, j)
         end do
      end do

      open(newunit=unit, file=filename, form='formatted', &
           status='replace', action='write', iostat=status)
      _VERIFY(status)
      write(unit, '(4ES26.17)', iostat=status) lons
      if (status == 0) write(unit, '(4ES26.17)', iostat=status) lats
      _VERIFY(status)
      close(unit, iostat=status)
      _VERIFY(status)

      _RETURN(_SUCCESS)
   end subroutine create_xy_ascii_file

   subroutine write_text_file(filename, text, rc)
      character(len=*), intent(in) :: filename, text
      integer, optional, intent(out) :: rc
      integer :: unit, status

      open(newunit=unit, file=filename, form='formatted', &
           status='replace', action='write', iostat=status)
      _VERIFY(status)
      write(unit, '(a)', iostat=status) text
      _VERIFY(status)
      close(unit, iostat=status)
      _VERIFY(status)

      _RETURN(_SUCCESS)
   end subroutine write_text_file

   ! Remove the file if it exists; absent is not an error.
   subroutine remove_file(filename, rc)
      character(len=*), intent(in) :: filename
      integer, optional, intent(out) :: rc
      integer :: unit, status

      open(newunit=unit, file=filename, status='old', iostat=status)
      if (status == 0) then
         close(unit, status='delete', iostat=status)
         _VERIFY(status)
      end if

      _RETURN(_SUCCESS)
   end subroutine remove_file

   ! Create a simple regular XY grid file with 'lons' and 'lats' variables.
   ! Coordinates are in degrees; the factory converts to radians on read.
   ! Grid spans -180..180 in lon, -90..90 in lat.
   subroutine create_xy_file(filename, im, jm, rc)
      character(len=*), intent(in)  :: filename
      integer,          intent(in)  :: im, jm
      integer, optional, intent(out) :: rc

      integer :: status, i, j
      type(FileMetadata)       :: file_metadata
      type(NetCDF4_FileFormatter) :: formatter
      type(Variable)           :: var
      real(REAL64), allocatable :: lons(:,:), lats(:,:)
      real(REAL64) :: dlon, dlat

      dlon = 360.0_REAL64 / im
      dlat = 180.0_REAL64 / jm

      allocate(lons(im,jm), lats(im,jm))
      do j = 1, jm
         do i = 1, im
            lons(i,j) = -180.0_REAL64 + (i - 0.5_REAL64) * dlon
            lats(i,j) = -90.0_REAL64  + (j - 0.5_REAL64) * dlat
         end do
      end do

      file_metadata = FileMetadata()
      call file_metadata%add_dimension('Xdim', im)
      call file_metadata%add_dimension('Ydim', jm)
      call file_metadata%add_attribute('grid_type', Attribute('XY'))

      var = Variable(type=pFIO_REAL64, dimensions='Xdim,Ydim')
      call var%add_attribute('units', Attribute('degrees_east'))
      call file_metadata%add_variable('lons', var)

      var = Variable(type=pFIO_REAL64, dimensions='Xdim,Ydim')
      call var%add_attribute('units', Attribute('degrees_north'))
      call file_metadata%add_variable('lats', var)

      call formatter%create(file=filename, mode=pFIO_CLOBBER, rc=status)
      _VERIFY(status)
      call formatter%write(file_metadata, rc=status)
      _VERIFY(status)
      call formatter%put_var('lons', lons, rc=status)
      _VERIFY(status)
      call formatter%put_var('lats', lats, rc=status)
      _VERIFY(status)
      call formatter%close(rc=status)
      _VERIFY(status)

      _RETURN(_SUCCESS)
   end subroutine create_xy_file

   ! As above, but also writes corner_lons and corner_lats (im+1 x jm+1).
   subroutine create_xy_file_with_corners(filename, im, jm, rc)
      character(len=*), intent(in)  :: filename
      integer,          intent(in)  :: im, jm
      integer, optional, intent(out) :: rc

      integer :: status, i, j
      type(FileMetadata)        :: file_metadata
      type(NetCDF4_FileFormatter) :: formatter
      type(Variable)            :: var
      real(REAL64), allocatable :: lons(:,:), lats(:,:)
      real(REAL64), allocatable :: corner_lons(:,:), corner_lats(:,:)
      real(REAL64) :: dlon, dlat

      dlon = 360.0_REAL64 / im
      dlat = 180.0_REAL64 / jm

      allocate(lons(im,jm), lats(im,jm))
      allocate(corner_lons(im+1,jm+1), corner_lats(im+1,jm+1))

      do j = 1, jm
         do i = 1, im
            lons(i,j) = -180.0_REAL64 + (i - 0.5_REAL64) * dlon
            lats(i,j) = -90.0_REAL64  + (j - 0.5_REAL64) * dlat
         end do
      end do
      do j = 1, jm+1
         do i = 1, im+1
            corner_lons(i,j) = -180.0_REAL64 + (i - 1) * dlon
            corner_lats(i,j) = -90.0_REAL64  + (j - 1) * dlat
         end do
      end do

      file_metadata = FileMetadata()
      call file_metadata%add_dimension('Xdim',  im)
      call file_metadata%add_dimension('Ydim',  jm)
      call file_metadata%add_dimension('XCdim', im+1)
      call file_metadata%add_dimension('YCdim', jm+1)
      call file_metadata%add_attribute('grid_type', Attribute('XY'))

      var = Variable(type=pFIO_REAL64, dimensions='Xdim,Ydim')
      call var%add_attribute('units', Attribute('degrees_east'))
      call file_metadata%add_variable('lons', var)

      var = Variable(type=pFIO_REAL64, dimensions='Xdim,Ydim')
      call var%add_attribute('units', Attribute('degrees_north'))
      call file_metadata%add_variable('lats', var)

      var = Variable(type=pFIO_REAL64, dimensions='XCdim,YCdim')
      call var%add_attribute('units', Attribute('degrees_east'))
      call file_metadata%add_variable('corner_lons', var)

      var = Variable(type=pFIO_REAL64, dimensions='XCdim,YCdim')
      call var%add_attribute('units', Attribute('degrees_north'))
      call file_metadata%add_variable('corner_lats', var)

      call formatter%create(file=filename, mode=pFIO_CLOBBER, rc=status)
      _VERIFY(status)
      call formatter%write(file_metadata, rc=status)
      _VERIFY(status)
      call formatter%put_var('lons',        lons,        rc=status) ; _VERIFY(status)
      call formatter%put_var('lats',        lats,        rc=status) ; _VERIFY(status)
      call formatter%put_var('corner_lons', corner_lons, rc=status) ; _VERIFY(status)
      call formatter%put_var('corner_lats', corner_lats, rc=status) ; _VERIFY(status)
      call formatter%close(rc=status)
      _VERIFY(status)

      _RETURN(_SUCCESS)
   end subroutine create_xy_file_with_corners

   ! As create_xy_file but sets some lons/lats to MAPL_UNDEFINED_REAL64
   ! so that add_mask is exercised.
   subroutine create_xy_file_with_undef(filename, im, jm, rc)
      use mapl_InternalConstants_mod, only: MAPL_UNDEFINED_REAL64
      character(len=*), intent(in)  :: filename
      integer,          intent(in)  :: im, jm
      integer, optional, intent(out) :: rc

      integer :: status, i, j
      type(FileMetadata)        :: file_metadata
      type(NetCDF4_FileFormatter) :: formatter
      type(Variable)            :: var
      real(REAL64), allocatable :: lons(:,:), lats(:,:)
      real(REAL64) :: dlon, dlat

      dlon = 360.0_REAL64 / im
      dlat = 180.0_REAL64 / jm

      allocate(lons(im,jm), lats(im,jm))
      do j = 1, jm
         do i = 1, im
            lons(i,j) = -180.0_REAL64 + (i - 0.5_REAL64) * dlon
            lats(i,j) = -90.0_REAL64  + (j - 0.5_REAL64) * dlat
         end do
      end do
      ! Mark the first column as undefined (e.g. off-Earth-disk as in ABI)
      lons(1,:) = MAPL_UNDEFINED_REAL64
      lats(1,:) = MAPL_UNDEFINED_REAL64

      file_metadata = FileMetadata()
      call file_metadata%add_dimension('Xdim', im)
      call file_metadata%add_dimension('Ydim', jm)
      call file_metadata%add_attribute('grid_type', Attribute('XY'))

      var = Variable(type=pFIO_REAL64, dimensions='Xdim,Ydim')
      call var%add_attribute('units', Attribute('degrees_east'))
      call file_metadata%add_variable('lons', var)

      var = Variable(type=pFIO_REAL64, dimensions='Xdim,Ydim')
      call var%add_attribute('units', Attribute('degrees_north'))
      call file_metadata%add_variable('lats', var)

      call formatter%create(file=filename, mode=pFIO_CLOBBER, rc=status)
      _VERIFY(status)
      call formatter%write(file_metadata, rc=status)
      _VERIFY(status)
      call formatter%put_var('lons', lons, rc=status) ; _VERIFY(status)
      call formatter%put_var('lats', lats, rc=status) ; _VERIFY(status)
      call formatter%close(rc=status)
      _VERIFY(status)

      _RETURN(_SUCCESS)
   end subroutine create_xy_file_with_undef

end module mapl_XYTestHelper_mod
