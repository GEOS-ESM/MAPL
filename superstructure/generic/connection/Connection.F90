#include "MAPL.h"

module mapl_Connection_mod
   implicit none(type,external)
   private

   public :: Connection


   type, abstract :: Connection
   contains
      procedure(I_get), deferred :: get_source
      procedure(I_get), deferred :: get_destination
      procedure(I_activate), deferred :: activate
      procedure(I_connect), deferred :: connect
      procedure :: effective_source_name
      procedure :: is_pairwise
      procedure :: is_reexport
   end type Connection


   abstract interface

      function I_get(this) result(source)
         use mapl_ConnectionPt_mod
         import Connection
         type(ConnectionPt) :: source
         class(Connection), intent(in) :: this
      end function I_get

      subroutine I_activate(this, registry, rc)
         use mapl_StateRegistry_mod
         import Connection
         class(Connection), target, intent(in) :: this
         type(StateRegistry), target, intent(inout) :: registry
         integer, optional, intent(out) :: rc
      end subroutine I_activate

      subroutine I_connect(this, registry, rc)
         use mapl_StateRegistry_mod
         import Connection
         class(Connection), target, intent(inout) :: this
         type(StateRegistry), target, intent(inout) :: registry
         integer, optional, intent(out) :: rc
      end subroutine I_connect

   end interface

contains

   ! Name of the source item matched against a destination named
   ! dst_short_name. Default: same-name semantic (the destination's own name).
   function effective_source_name(this, dst_short_name) result(name)
      character(:), allocatable :: name
      class(Connection), intent(in) :: this
      character(*), intent(in) :: dst_short_name

      name = dst_short_name
      _UNUSED_DUMMY(this)
   end function effective_source_name

   ! True for connections that pair a source with matching destinations
   ! (simple and match connections).
   pure logical function is_pairwise(this)
      class(Connection), intent(in) :: this
      is_pairwise = .false.
   end function is_pairwise

   pure logical function is_reexport(this)
      class(Connection), intent(in) :: this
      is_reexport = .false.
   end function is_reexport


end module mapl_Connection_mod
