#include "MAPL.h"
 
module mapl_ComponentSpecParser_mod

   use mapl_ComponentSpec_mod
   use mapl_CheckpointControls_mod
   use mapl_ChildSpec_mod
   use mapl_ChildSpecMap_mod
   use mapl_UserSetServices_mod
   use mapl_ErrorHandling_mod
   use mapl_VariableSpec_mod
   use mapl_Connection_mod
   use mapl_ConnectionPt_mod
   use mapl_VirtualConnectionPt_mod
   use mapl_VariableSpecVector_mod
   use mapl_SimpleConnection_mod
   use mapl_MatchConnection_mod
   use mapl_ReexportConnection_mod
   use mapl_ConnectionVector_mod
   use mapl_VerticalStaggerLoc_mod
   use mapl_VerticalGrid_mod, only: VerticalGrid
   use mapl_UngriddedDims_mod
   use mapl_UngriddedDim_mod
   use mapl_GeometrySpec_mod
   use mapl_geom_api
   use mapl_StateItem_mod
   use mapl_ESMF_Utilities_mod
   use mapl_UserSetServices_mod
   use mapl_StateRegistry_mod
   use gftl2_StringVector, only: StringVector
   use esmf

   implicit none(type,external)
   private

   public :: MAPL_SECTION
   public :: parse_component_spec

   ! The following interfaces are public only for testing purposes.
   public :: parse_children
   public :: parse_child
   public :: parse_SetServices
   public :: parse_geometry_spec
   public :: parse_vertical_grid
   public :: parse_timespec
   public :: to_itemtype
   public :: parse_var_specs
   public :: parse_connections

   character(*), parameter :: MAPL_SECTION = 'mapl'
   character(*), parameter :: COMPONENT_GEOMETRY_SECTION = 'geometry'
   character(*), parameter :: COMPONENT_ESMF_GEOM_SECTION = 'esmf_geom'
   character(*), parameter :: COMPONENT_VERTICAL_GRID_SECTION = 'vertical_grid'
   character(*), parameter :: COMPONENT_VERTGEOM_SECTION = 'vert_geom'
   character(*), parameter :: COMPONENT_STATES_SECTION = 'states'
   character(*), parameter :: COMPONENT_IMPORT_STATE_SECTION = 'import'
   character(*), parameter :: COMPONENT_EXPORT_STATE_SECTION = 'export'
   character(*), parameter :: COMPONENT_INTERNAL_STATE_SECTION = 'internal'
   character(*), parameter :: COMPONENT_CONNECTIONS_SECTION = 'connections'
   character(*), parameter :: COMPONENT_CHILDREN_SECTION = 'children'
   character(*), parameter :: COMPONENT_SETSERVICES_SECTION = 'setServices'
   character(*), parameter :: COMPONENT_MISC_SECTION = 'misc'
   character(*), parameter :: COMPONENT_ACTIVATE_ALL_EXPORTS = 'activate_all_exports'
   character(*), parameter :: COMPONENT_ACTIVATE_ALL_IMPORTS = 'activate_all_imports'

   character(*), parameter :: COMPONENT_CHECKPOINT = 'checkpoint'
   character(*), parameter :: COMPONENT_RESTART = 'restart'
   character(*), parameter :: KEY_IMPORT = 'import'
   character(*), parameter :: KEY_EXPORT = 'export'
   character(*), parameter :: KEY_INTERNAL = 'internal'
   character(*), parameter :: KEY_BOOTSTRAP = 'bootstrap'

   character(*), parameter :: KEY_FILL_VALUE = 'fill_value'
   character(*), parameter :: KEY_UNGRIDDED_DIMS = 'ungridded_dims'
   character(*), parameter :: KEY_UNGRIDDED_DIM_NAME = 'dim_name'
   character(*), parameter :: KEY_UNGRIDDED_DIM_UNITS = 'dim_units'
   character(*), parameter :: KEY_UNGRIDDED_DIM_EXTENT = 'extent'
   character(*), parameter :: KEY_UNGRIDDED_DIM_COORDINATES = 'coordinates'
   character(*), parameter :: KEY_VERTICAL_STAGGER = 'vertical_dim_spec'
   character(*), parameter :: KEY_VERTICAL_ALIGNMENT = 'vertical_alignment'
   character(*), parameter :: KEY_GEOMETRY_MIRROR = 'geometry_mirror'
   character(*), parameter :: KEY_VERTICAL_GRID_MIRROR = 'vertical_grid_mirror'
   character(*), parameter :: KEY_TIMESTEP = 'timestep'
   character(*), parameter :: KEY_RUN_TIME_OFFSET = 'run_time_offset'

   !>
   ! Submodule declarations
   INTERFACE
      module subroutine parse_component_spec(hconfig, registry, &
           component_name, spec, rc)
         type(ESMF_HConfig), target, intent(inout) :: hconfig
         type(StateRegistry), target, intent(in) :: registry
         character(*), intent(in) :: component_name
         type(ComponentSpec), intent(out) :: spec
         integer, optional, intent(out) :: rc
      end subroutine parse_component_spec

      module function parse_geometry_spec(mapl_cfg, registry, component_name, &
           rc, declaring_component) result(geometry_spec)
         type(GeometrySpec) :: geometry_spec
         type(ESMF_HConfig), intent(in) :: mapl_cfg
         type(StateRegistry), target, intent(in) :: registry
         character(*), intent(in) :: component_name
         integer, optional, intent(out) :: rc
         character(*), optional, intent(in) :: declaring_component
      end function parse_geometry_spec

      module subroutine parse_vertical_grid(vertical_grid_cfg, registry, &
           component_name, vertical_grid, rc)
         type(ESMF_HConfig), intent(in) :: vertical_grid_cfg
         type(StateRegistry), target, intent(in) :: registry
         character(*), intent(in) :: component_name
         class(VerticalGrid), allocatable, intent(out) :: vertical_grid
         integer, optional, intent(out) :: rc
      end subroutine parse_vertical_grid

      module subroutine parse_var_specs(hconfig, registry, &
           component_name, var_specs, rc)
         type(ESMF_HConfig), intent(in) :: hconfig
         type(StateRegistry), target, intent(in) :: registry
         character(*), intent(in) :: component_name
         type(VariableSpecVector), intent(out) :: var_specs
         integer, optional, intent(out) :: rc
      end subroutine parse_var_specs

      module function parse_connections(hconfig, rc) result(connections)
         type(ConnectionVector) :: connections
         type(ESMF_HConfig), optional, intent(in) :: hconfig
         integer, optional, intent(out) :: rc
      end function parse_connections

      module function parse_setservices(config, rc) result(user_ss)
         type(DsoSetServices) :: user_ss
         type(ESMF_HConfig), target, intent(in) :: config
         integer, optional, intent(out) :: rc
      end function parse_setservices

      module function parse_children(hconfig, rc) result(children)
         type(ChildSpecMap) :: children
         type(ESMF_HConfig), intent(in) :: hconfig
         integer, optional, intent(out) :: rc
      end function parse_children

      module function parse_child(hconfig, rc) result(child)
         type(ChildSpec) :: child
         type(ESMF_HConfig), intent(in) :: hconfig
         integer, optional, intent(out) :: rc
      end function parse_child

      module subroutine parse_timespec(hconfig, timeStep, offset, rc)
         type(ESMF_HConfig), intent(in) :: hconfig
         type(ESMF_TimeInterval), allocatable, intent(out) :: timeStep
         type(ESMF_TimeInterval), allocatable, intent(out) :: offset
         integer, optional, intent(out) :: rc
      end subroutine parse_timespec

      module function to_itemtype(attributes, rc) result(itemtype)
         type(ESMF_StateItem_Flag) :: itemtype
         type(ESMF_HConfig), target, intent(in) :: attributes
         integer, optional, intent(out) :: rc
      end function to_itemtype

   END INTERFACE

end module mapl_ComponentSpecParser_mod
