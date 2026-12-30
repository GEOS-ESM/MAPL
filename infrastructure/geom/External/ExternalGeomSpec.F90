#include "MAPL.h"

! A GeomSpec for a geom that the caller built and owns. The spec holds only
! the ESMF handle: nothing here destroys the grid, so its lifetime stays with
! the caller. Register it with GeomManager%add_external_geom.
module mapl_ExternalGeomSpec_mod

   use mapl_GeomSpec_mod
   use mapl_ErrorHandling_mod
   use pfio_FileMetadataMod, only: FileMetadata
   use esmf, only: ESMF_KIND_R4, ESMF_KIND_R8
   use esmf, only: ESMF_Geom, ESMF_GeomGet, ESMF_GeomType_Flag
   use esmf, only: ESMF_Grid, ESMF_GridMatch, ESMF_GridMatch_Flag
   use esmf, only: ESMF_GridIsCreated
   use esmf, only: ESMF_GEOMTYPE_GRID, ESMF_GRIDMATCH_EXACT
   use esmf, only: operator(==), operator(>=)

   implicit none(type, external)
   private

   public :: ExternalGeomSpec
   public :: make_ExternalGeomSpec

   type, extends(GeomSpec) :: ExternalGeomSpec
      private
      type(ESMF_Geom) :: geom
   contains
      procedure :: equal_to
      procedure :: get_horz_ij_index_r4
      procedure :: get_horz_ij_index_r8
      procedure :: make_geom
      procedure :: make_file_metadata
      procedure :: make_gridded_dims
      procedure :: make_variable_attributes
   end type ExternalGeomSpec

contains

   ! Only grids are supported: ESMF_GridMatch is what decides identity.
   function make_ExternalGeomSpec(geom, rc) result(spec)
      type(ExternalGeomSpec) :: spec
      type(ESMF_Geom), intent(in) :: geom
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_GeomType_Flag) :: geomtype
      type(ESMF_Grid) :: grid

      call ESMF_GeomGet(geom, geomtype=geomtype, _RC)
      _ASSERT(geomtype == ESMF_GEOMTYPE_GRID, 'external geom is not a grid')
      call ESMF_GeomGet(geom, grid=grid, _RC)
      _ASSERT(ESMF_GridIsCreated(grid), 'external geom grid is not created')
      spec%geom = geom

      _RETURN(_SUCCESS)
   end function make_ExternalGeomSpec

   ! Two external specs are equal when ESMF_GridMatch reports EXACT, so one
   ! grid passed twice is one geom while different grids stay different.
   ! The match is not collective: lookups are not guaranteed to run on every
   ! PET of the current VM.
   logical function equal_to(a, b)
      class(ExternalGeomSpec), intent(in) :: a
      class(GeomSpec), intent(in) :: b

      integer :: status
      type(ESMF_Grid) :: grid_a, grid_b
      type(ESMF_GridMatch_Flag) :: match

      ! The == operator has no rc, so an ESMF error can only mean "not equal".
      equal_to = .false.
      select type (b)
      type is (ExternalGeomSpec)
         call ESMF_GeomGet(a%geom, grid=grid_a, rc=status)
         if (status /= 0) return
         call ESMF_GeomGet(b%geom, grid=grid_b, rc=status)
         if (status /= 0) return
         match = ESMF_GridMatch(grid_a, grid_b, rc=status)
         if (status /= 0) return
         equal_to = (match >= ESMF_GRIDMATCH_EXACT)
      end select
   end function equal_to

   subroutine get_horz_ij_index_r4(this, lon, lat, ii, jj, geom, rc)
      class(ExternalGeomSpec), intent(in) :: this
      real(kind=ESMF_KIND_R4), intent(in) :: lon(:)
      real(kind=ESMF_KIND_R4), intent(in) :: lat(:)
      integer, allocatable, intent(out) :: ii(:)
      integer, allocatable, intent(out) :: jj(:)
      type(ESMF_Geom), optional, intent(in) :: geom
      integer, optional, intent(out) :: rc

      integer :: status

      allocate(ii(1), jj(1), source=-1)
      _FAIL('get_horz_ij_index is not supported for ExternalGeomSpec')
      _UNUSED_DUMMY(this)
      _UNUSED_DUMMY(lon)
      _UNUSED_DUMMY(lat)
      _UNUSED_DUMMY(geom)
   end subroutine get_horz_ij_index_r4

   subroutine get_horz_ij_index_r8(this, lon, lat, ii, jj, geom, rc)
      class(ExternalGeomSpec), intent(in) :: this
      real(kind=ESMF_KIND_R8), intent(in) :: lon(:)
      real(kind=ESMF_KIND_R8), intent(in) :: lat(:)
      integer, allocatable, intent(out) :: ii(:)
      integer, allocatable, intent(out) :: jj(:)
      type(ESMF_Geom), optional, intent(in) :: geom
      integer, optional, intent(out) :: rc

      integer :: status

      allocate(ii(1), jj(1), source=-1)
      _FAIL('get_horz_ij_index is not supported for ExternalGeomSpec')
      _UNUSED_DUMMY(this)
      _UNUSED_DUMMY(lon)
      _UNUSED_DUMMY(lat)
      _UNUSED_DUMMY(geom)
   end subroutine get_horz_ij_index_r8

   function make_geom(this, rc) result(geom)
      type(ESMF_Geom) :: geom
      class(ExternalGeomSpec), intent(in) :: this
      integer, optional, intent(out) :: rc

      geom = this%geom

      _RETURN(_SUCCESS)
   end function make_geom

   ! Nothing is known about the names or layout of the caller's coordinates,
   ! so file output for an external geom is refused rather than guessed.
   function make_file_metadata(this, unusable, chunksizes, rc) &
        result(file_metadata)
      use mapl_KeywordEnforcer_mod
      type(FileMetadata) :: file_metadata
      class(ExternalGeomSpec), intent(in) :: this
      class(KeywordEnforcer), optional, intent(in) :: unusable
      integer, optional, intent(in) :: chunksizes(:)
      integer, optional, intent(out) :: rc

      integer :: status

      _FAIL('make_file_metadata is not supported for ExternalGeomSpec')
      _UNUSED_DUMMY(this)
      _UNUSED_DUMMY(unusable)
      _UNUSED_DUMMY(chunksizes)
   end function make_file_metadata

   function make_gridded_dims(this, rc) result(gridded_dims)
      use gFTL2_StringVector
      type(StringVector) :: gridded_dims
      class(ExternalGeomSpec), intent(in) :: this
      integer, optional, intent(out) :: rc

      integer :: status

      _FAIL('make_gridded_dims is not supported for ExternalGeomSpec')
      _UNUSED_DUMMY(this)
   end function make_gridded_dims

   function make_variable_attributes(this, rc) result(variable_attributes)
      use mapl_StringDictionary_mod
      type(StringDictionary) :: variable_attributes
      class(ExternalGeomSpec), intent(in) :: this
      integer, optional, intent(out) :: rc

      integer :: status

      _FAIL('make_variable_attributes is not supported for ExternalGeomSpec')
      _UNUSED_DUMMY(this)
   end function make_variable_attributes

end module mapl_ExternalGeomSpec_mod
