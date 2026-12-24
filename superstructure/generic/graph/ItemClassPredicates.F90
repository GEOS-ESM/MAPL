! Predicates over a declared item class (ESMF_StateItem_Flag). Kept apart
! from the graph builder so any layer may ask them without depending on
! OuterComponent or StateRegistry.
module mapl_ItemClassPredicates_mod
   use esmf, only: ESMF_StateItem_Flag, operator(==)
   use mapl_StateItem_mod, only: MAPL_STATEITEM_FIELD, &
        MAPL_STATEITEM_VECTOR, MAPL_STATEITEM_BRACKET, &
        MAPL_STATEITEM_STATE, MAPL_STATEITEM_FIELDBUNDLE
   implicit none
   private

   public :: is_graph_creatable_class
   public :: is_graph_passthrough_class

contains

   ! The item classes the graph can create a payload for: a Field, or a
   ! bundle for a vector or bracket. Every other class (SERVICE, STATE, ...)
   ! is outside this set. Not pure: ESMF's == on ESMF_StateItem_Flag is impure.
   logical function is_graph_creatable_class(item_class) result(ok)
      type(ESMF_StateItem_Flag), intent(in) :: item_class

      ok = (item_class == MAPL_STATEITEM_FIELD) .or. &
           (item_class == MAPL_STATEITEM_VECTOR) .or. &
           (item_class == MAPL_STATEITEM_BRACKET)
   end function is_graph_creatable_class

   ! The classes the graph carries as an empty ESMF_State or ESMF_FieldBundle
   ! it never looks inside: a plain STATE or FIELDBUNDLE. A STATE that
   ! declares members or a callback interface is not plain; that needs the
   ! item, not the class (is_passthrough_node).
   logical function is_graph_passthrough_class(item_class) result(ok)
      type(ESMF_StateItem_Flag), intent(in) :: item_class

      ok = (item_class == MAPL_STATEITEM_STATE) .or. &
           (item_class == MAPL_STATEITEM_FIELDBUNDLE)
   end function is_graph_passthrough_class

end module mapl_ItemClassPredicates_mod
