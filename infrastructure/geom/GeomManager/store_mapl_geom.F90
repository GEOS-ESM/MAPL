#include "MAPL.h"

submodule (mapl_GeomManager_mod) store_mapl_geom_smod

   implicit none

contains

   ! Shared tail of add_mapl_geom and add_external_geom: assign the next
   ! id, stamp it on the geom, and record spec, id and geom together.
   module function store_mapl_geom(this, geom_spec, new_mapl_geom, rc) &
        result(mapl_geom)
      type(MaplGeom), pointer :: mapl_geom
      class(GeomManager), target, intent(inout) :: this
      class(GeomSpec), intent(in) :: geom_spec
      type(MaplGeom), intent(inout) :: new_mapl_geom
      integer, optional, intent(out) :: rc

      integer :: status

      mapl_geom => null() ! unless

      associate (id => this%id_manager%get_next_geom_id())
         _ASSERT(id%get_value() <= MAX_ID, "Too many geoms created.")

         call new_mapl_geom%set_id(id, _RC)
         call this%geom_ids%push_back(id%get_value())
         call this%geom_specs%push_back(geom_spec)
         call this%mapl_geoms%insert(id%get_value(), new_mapl_geom)

         mapl_geom => this%mapl_geoms%of(id%get_value())
      end associate

      _RETURN(_SUCCESS)
   end function store_mapl_geom

end submodule store_mapl_geom_smod
