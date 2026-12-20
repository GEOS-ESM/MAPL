#include "MAPL.h"

!------------------------------------------------------------------------------
! HierarchyRegistry: the one shared lookup point, keyed by HierarchyId, for
! HierarchyResources values. ComponentGraph and OuterMetaComponent resolve
! their hierarchy's HierarchyGraph through it. Follows
! mapl_CallbackInterfaceRegistry_mod's wrapper-procedure convention
! (narrower wrapper procedures that hide the singleton), but keyed by HierarchyId rather than a bare
! singleton. That gives independent hierarchies (e.g. separate pFUnit
! fixtures in one process) distinct HierarchyResources entries with no
! cross-hierarchy state bleed, and avoids threading a pointer through
! OuterMetaComponent's constructor/init_meta argument lists.
!
! A private module-level HierarchyIdHierarchyResourcesMap holds every live
! hierarchy's resources. Three public entry points:
!   - request_new_hierarchy(): mints a fresh HierarchyId, allocates a
!     default-initialized HierarchyResources entry, returns the id. Called
!     once by a hierarchy's root OuterMetaComponent at construction, and by
!     ComponentGraph's no-argument constructor (a standalone graph becomes
!     the root of its own one-component hierarchy).
!   - get_hierarchy_resources(id): the returned pointer is valid within one
!     routine and must not be stored in a module variable or a component. It
!     stays valid across inserts of other hierarchies and across releases of
!     other hierarchies: the backing gFTL map allocates each entry in its own
!     tree node and rebalances by moving node allocations, never by copying
!     values, so entry addresses are stable until that entry is erased. (A
!     pointer into the entry is stale after release_hierarchy of its id.)
!   - release_hierarchy(id): erases that one entry. Safe while other
!     hierarchies are live; only pointers into the released entry go stale.
!------------------------------------------------------------------------------
module mapl_HierarchyRegistry_mod
   use mapl_HierarchyId_mod, only: HierarchyId, HierarchyIdGenerator
   use mapl_HierarchyResources_mod, only: HierarchyResources
   use mapl_HierarchyIdHierarchyResourcesMap_mod, only: HierarchyIdHierarchyResourcesMap
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: request_new_hierarchy
   public :: get_hierarchy_resources
   public :: release_hierarchy

   type :: HierarchyRegistry
      private
      type(HierarchyIdHierarchyResourcesMap) :: hierarchies
      type(HierarchyIdGenerator) :: id_generator
   end type HierarchyRegistry

   ! The one shared instance. Not exposed outside this module - every
   ! external interaction goes through the wrapper procedures below.
   type(HierarchyRegistry), save, target :: the_registry

contains

   function get_registry() result(registry)
      type(HierarchyRegistry), pointer :: registry

      registry => the_registry
   end function get_registry

   ! Mints a fresh HierarchyId and inserts a default-initialized
   ! HierarchyResources entry for it, atomically.
   function request_new_hierarchy(rc) result(id)
      integer, optional, intent(out) :: rc
      type(HierarchyId) :: id

      type(HierarchyRegistry), pointer :: registry
      type(HierarchyResources) :: resources
      integer :: status

      registry => get_registry()

      id = registry%id_generator%next(status)
      _ASSERT(status == 0, 'HierarchyRegistry: HierarchyId generator exhausted')

      call resources%graph%initialize(_RC)
      call registry%hierarchies%insert(id, resources)

      _RETURN(_SUCCESS)
   end function request_new_hierarchy

   function get_hierarchy_resources(id) result(resources)
      type(HierarchyId), intent(in) :: id
      type(HierarchyResources), pointer :: resources

      type(HierarchyRegistry), pointer :: registry

      registry => get_registry()
      resources => registry%hierarchies%at(id)
   end function get_hierarchy_resources

   subroutine release_hierarchy(id, rc)
      type(HierarchyId), intent(in) :: id
      integer, optional, intent(out) :: rc

      type(HierarchyRegistry), pointer :: registry
      integer :: n_erased

      registry => get_registry()
      n_erased = int(registry%hierarchies%erase(id))

      _RETURN(_SUCCESS)
   end subroutine release_hierarchy

end module mapl_HierarchyRegistry_mod
