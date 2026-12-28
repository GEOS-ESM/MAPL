! The deferred markers the statistics components share: the realized
! values come from the field being reduced.
module mapl_StatisticsDeferred_mod
   use MAPL, only: MAPL_DeferredCharacteristics, MAPL_DEFERRED_UNGRIDDED_DIMS, MAPL_DEFERRED_TYPEKIND
   implicit none(type, external)
   private

   public :: typekind_deferred_set
   public :: internal_deferred_set

contains

   ! An export whose typekind follows the field being reduced.
   function typekind_deferred_set() result(set)
      type(MAPL_DeferredCharacteristics) :: set

      set = MAPL_DeferredCharacteristics([MAPL_DEFERRED_TYPEKIND])
   end function typekind_deferred_set

   ! An internal that takes ungridded dims and typekind from the field.
   function internal_deferred_set() result(set)
      type(MAPL_DeferredCharacteristics) :: set

      set = MAPL_DeferredCharacteristics([MAPL_DEFERRED_UNGRIDDED_DIMS, MAPL_DEFERRED_TYPEKIND])
   end function internal_deferred_set

end module mapl_StatisticsDeferred_mod
