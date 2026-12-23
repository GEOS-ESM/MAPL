#include "MAPL.h"

! Test-only helper module shared across multiple `.pf` files in this
! directory (mirrors the precedent set by
! superstructure/generic/graph/tests/IdGeneratorTestSupport.F90: plain
! Fortran module, not a pFUnit test file itself).
!
! Provides the fixtures the GraphBuilder and hierarchy tests share:
! `make_outer_meta` builds a top-level OuterMetaComponent without the
! SetServices/DSO machinery, and `make_var` builds a VariableSpec from a
! state intent and short name (`units` optional). See
! docs/graph/spec/20-implementation-roadmap.md sec 20.4.17.
module GraphBuilderTestSupport_mod
   use mapl_OuterMetaComponent_mod, only: OuterMetaComponent, attach_outer_meta, get_outer_meta
   use mapl_GriddedComponentDriver_mod, only: GriddedComponentDriver
   use mapl_VariableSpec_mod, only: VariableSpec
   use mapl_geom_api, only: mapl_new_GeomId
   use mapl_VerticalStaggerLoc_mod, only: VERTICAL_STAGGER_NONE
   use mapl_HierarchyRegistry_mod, only: set_hierarchy_graph_mode, &
        set_hierarchy_owns_user_states, set_hierarchy_materialize_extensions, &
        get_hierarchy_resources
   use mapl_HierarchyResources_mod, only: HierarchyResources
   use mapl_HierarchyId_mod, only: HierarchyId
   use mapl_ErrorHandling_mod
   use esmf
   implicit none
   private

   public :: make_outer_meta
   public :: TestHierarchySettings
   public :: test_settings
   public :: make_var
   public :: set_test_graph_mode
   public :: set_test_owns_user_states
   public :: set_test_materialize_extensions

   ! Graph settings a fixture applies to the hierarchy it creates, each one
   ! chosen on its own. An absent mode leaves the hierarchy's mode alone.
   type :: TestHierarchySettings
      character(:), allocatable :: mode
      logical :: owns = .false.
      logical :: materialize = .false.
   end type TestHierarchySettings

contains

   function test_settings(mode, owns, materialize) result(settings)
      character(*), optional, intent(in) :: mode
      logical, optional, intent(in) :: owns
      logical, optional, intent(in) :: materialize
      type(TestHierarchySettings) :: settings

      if (present(mode)) settings%mode = mode
      if (present(owns)) settings%owns = owns
      if (present(materialize)) settings%materialize = materialize
   end function test_settings

   ! Directly builds a top-level OuterMetaComponent, bypassing
   ! SetServices/DSO machinery.
   ! hconfig_content is the component's hconfig as YAML text; default {}.
   subroutine make_outer_meta(name, outer_gc, outer_meta, hconfig_content, &
        settings, rc)
      character(*), intent(in) :: name
      type(ESMF_GridComp), intent(out) :: outer_gc
      type(OuterMetaComponent), pointer, intent(out) :: outer_meta
      character(*), optional, intent(in) :: hconfig_content
      type(TestHierarchySettings), optional, intent(in) :: settings
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_GridComp) :: user_gc
      type(GriddedComponentDriver) :: user_gc_driver
      type(ESMF_HConfig) :: hconfig

      if (present(hconfig_content)) then
         hconfig = ESMF_HConfigCreate(content=hconfig_content, _RC)
      else
         hconfig = ESMF_HConfigCreate(content='{}', _RC)
      end if
      outer_gc = ESMF_GridCompCreate(name='['//trim(name)//']', _RC)
      user_gc = ESMF_GridCompCreate(name=name, _RC)
      user_gc_driver = GriddedComponentDriver(user_gc)

      call attach_outer_meta(outer_gc, _RC)
      outer_meta => get_outer_meta(outer_gc, _RC)
      ! Whole-object copy is safe here: this fixture bypasses
      ! SetServices, so component_spec never gets populated.
      outer_meta = OuterMetaComponent(outer_gc, user_gc_driver, hconfig=hconfig)
      call outer_meta%init_meta(_RC)
      if (present(settings)) then
         if (allocated(settings%mode)) then
            call set_test_graph_mode(outer_meta, settings%mode, _RC)
         end if
         call set_test_owns_user_states(outer_meta, settings%owns, _RC)
         call set_test_materialize_extensions( &
              outer_meta, settings%materialize, _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine make_outer_meta

   ! Changes the graph mode of meta's hierarchy only. The derived owns and
   ! materialize settings keep their current values, so a test can run in a
   ! mode with each setting chosen independently.
   subroutine set_test_graph_mode(meta, mode, rc)
      class(OuterMetaComponent), intent(in) :: meta
      character(*), intent(in) :: mode
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: owns, materialize
      type(HierarchyId) :: hid
      type(HierarchyResources), pointer :: resources

      hid = meta%get_hierarchy_id()
      resources => get_hierarchy_resources(hid)
      owns = resources%owns_user_states
      materialize = resources%materialize_extensions
      call set_hierarchy_graph_mode(hid, mode, _RC)
      call set_hierarchy_owns_user_states(hid, owns, _RC)
      call set_hierarchy_materialize_extensions( &
           hid, materialize, _RC)

      _RETURN(_SUCCESS)
   end subroutine set_test_graph_mode

   subroutine set_test_owns_user_states(meta, enabled, rc)
      class(OuterMetaComponent), intent(in) :: meta
      logical, intent(in) :: enabled
      integer, optional, intent(out) :: rc

      integer :: status
      type(HierarchyId) :: hid

      hid = meta%get_hierarchy_id()
      call set_hierarchy_owns_user_states(hid, enabled, _RC)

      _RETURN(_SUCCESS)
   end subroutine set_test_owns_user_states

   subroutine set_test_materialize_extensions(meta, enabled, rc)
      class(OuterMetaComponent), intent(in) :: meta
      logical, intent(in) :: enabled
      integer, optional, intent(out) :: rc

      integer :: status
      type(HierarchyId) :: hid

      hid = meta%get_hierarchy_id()
      call set_hierarchy_materialize_extensions(hid, enabled, _RC)

      _RETURN(_SUCCESS)
   end subroutine set_test_materialize_extensions

   function make_var(state_intent, short_name, units) result(var_spec)
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      character(*), intent(in) :: short_name
      character(*), optional, intent(in) :: units
      type(VariableSpec) :: var_spec

      var_spec%state_intent = state_intent
      var_spec%short_name = short_name
      ! An item with no geometry is DEFERRED and its connection waits for a
      ! value, so these fixtures share one identity to wire. Tests of the
      ! wait itself (test_deferred_geometry_connection_waits_then_wires and
      ! similar) build their own DEFERRED VariableSpec instead.
      var_spec%geom_id = mapl_new_GeomId(1)
      ! Likewise a vertical coordinate is DEFERRED unless the item is 2D.
      var_spec%vertical_stagger = VERTICAL_STAGGER_NONE
      if (present(units)) var_spec%units = units
   end function make_var

end module GraphBuilderTestSupport_mod
