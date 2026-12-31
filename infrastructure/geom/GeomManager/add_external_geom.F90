#include "MAPL.h"

submodule (mapl_GeomManager_mod) add_external_geom_smod
   use mapl_ExternalGeomSpec_mod
   use mapl_GeomUtilities_mod, only: GeomGetId, GeomSetId

   implicit none

contains

   module function add_external_geom(this, geom, rc) result(mapl_geom)
      type(MaplGeom), pointer :: mapl_geom
      class(GeomManager), target, intent(inout) :: this
      type(ESMF_Geom), intent(in) :: geom
      integer, optional, intent(out) :: rc

      integer :: status
      type(ExternalGeomSpec) :: spec
      type(MaplGeom) :: new_mapl_geom
      type(ESMF_Geom) :: stamped
      type(GeomId) :: shared_id
      type(GeomSpecVectorIterator) :: iter
      logical :: registered

      mapl_geom => null() ! unless

      spec = make_ExternalGeomSpec(geom, _RC)

      ! A geom this manager already made must keep its id: stamping a
      ! second one would put the info out of step with the map key.
      mapl_geom => known_geom(this, geom, registered, _RC)
      _RETURN_IF(registered)

      associate (b => this%geom_specs%begin(), e => this%geom_specs%end())
        iter = find(first=b, last=e, value=spec)
        if (iter /= e) then
           mapl_geom => this%mapl_geoms%at(this%geom_ids%of(iter - b + 1), _RC)
           ! A separately built grid has no id yet; give it the shared one so
           ! get_mapl_geom(geom) works for it too.
           stamped = geom
           shared_id = mapl_geom%get_id()
           call GeomSetId(stamped, shared_id%get_value(), _RC)
           _RETURN(_SUCCESS)
        end if
      end associate

      ! MaplGeom is built here, not by make_mapl_geom: the spec has no
      ! file metadata to offer.
      new_mapl_geom = MaplGeom(spec=spec, geom=geom)
      mapl_geom => this%store_mapl_geom(spec, new_mapl_geom, _RC)

      _RETURN(_SUCCESS)
   end function add_external_geom

   function known_geom(this, geom, found, rc) result(mapl_geom)
      type(MaplGeom), pointer :: mapl_geom
      class(GeomManager), target, intent(inout) :: this
      type(ESMF_Geom), intent(in) :: geom
      logical, intent(out) :: found
      integer, optional, intent(out) :: rc

      integer :: status
      type(GeomId) :: id
      logical :: has_id
      type(ESMF_GeomType_Flag) :: geomtype
      type(ESMF_Grid) :: grid, known_grid
      type(ESMF_Geom) :: known
      type(ESMF_GridMatch_Flag) :: match

      found = .false.
      mapl_geom => null()

      id = GeomGetId(geom, isPresent=has_id, _RC)
      _RETURN_UNLESS(has_id)
      _RETURN_UNLESS(this%has_mapl_geom(id))

      ! Ids from another manager can coincide, so the grid must match too.
      call ESMF_GeomGet(geom, geomtype=geomtype, _RC)
      _RETURN_UNLESS(geomtype == ESMF_GEOMTYPE_GRID)
      mapl_geom => this%mapl_geoms%at(id%get_value(), _RC)
      known = mapl_geom%get_geom()
      call ESMF_GeomGet(known, geomtype=geomtype, _RC)
      if (geomtype == ESMF_GEOMTYPE_GRID) then
         call ESMF_GeomGet(geom, grid=grid, _RC)
         call ESMF_GeomGet(known, grid=known_grid, _RC)
         match = ESMF_GridMatch(grid, known_grid, _RC)
         found = (match >= ESMF_GRIDMATCH_EXACT)
      end if
      if (.not. found) mapl_geom => null()

      _RETURN(_SUCCESS)
   end function known_geom

end submodule add_external_geom_smod
