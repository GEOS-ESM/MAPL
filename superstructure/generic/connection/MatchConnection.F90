#include "MAPL.h"

module mapl_MatchConnection_mod
   use mapl_StateItemSpec_mod
   use mapl_Connection_mod
   use mapl_ConnectionPt_mod
   use mapl_StateRegistry_mod
   use mapl_SimpleConnection_mod
   use mapl_VirtualConnectionPt_mod
   use mapl_VirtualConnectionPtVector_mod
   use mapl_ActualConnectionPt_mod
   use mapl_ActualPtVec_Map_mod
   use mapl_ActualPtVector_mod
   use mapl_StateItemSpec_mod
   use mapl_KeywordEnforcer_mod
   use mapl_ErrorHandling_mod
   use esmf

   implicit none(type,external)
   private

   public :: MatchConnection

   type, extends(Connection) :: MatchConnection
      private
      type(ConnectionPt) :: source
      type(ConnectionPt) :: destination
      logical :: consumed
   contains
      procedure :: get_source
      procedure :: get_destination
      procedure :: activate
      procedure :: connect
      procedure :: is_pairwise
   end type MatchConnection

   interface MatchConnection
      module procedure :: new_MatchConnection
   end interface MatchConnection

contains

   function new_MatchConnection(source, destination) result(this)
      type(MatchConnection) :: this
      type(ConnectionPt), intent(in) :: source
      type(ConnectionPt), intent(in) :: destination

      this%source = source
      this%destination = destination
      this%consumed = .false.

   end function new_MatchConnection

   function get_source(this) result(source)
      type(ConnectionPt) :: source
      class(MatchConnection), intent(in) :: this
      source = this%source
   end function get_source

   function get_destination(this) result(destination)
      type(ConnectionPt) :: destination
      class(MatchConnection), intent(in) :: this
      destination = this%destination
   end function get_destination

   pure logical function is_pairwise(this)
      class(MatchConnection), intent(in) :: this
      is_pairwise = .true.
   end function is_pairwise

   recursive subroutine activate(this, registry, rc)
      class(MatchConnection), target, intent(in) :: this
      type(StateRegistry), target, intent(inout) :: registry
      integer, optional, intent(out) :: rc

      integer :: status
      type(ConnectionPt) :: src_pt, dst_pt
      type(StateRegistry), pointer :: src_registry, dst_registry
      type(VirtualConnectionPtVector), target :: src_v_pts, dst_v_pts
      type(VirtualConnectionPt), pointer :: dst_pattern, src_v_pt
      type(VirtualConnectionPt) :: src_pattern, dst_v_pt
      integer :: i, j
      type(ConnectionPt) :: s_pt, d_pt
      character(1000) :: message

      src_pt = this%get_source()
      dst_pt = this%get_destination()

      src_registry => registry%get_subregistry(src_pt, _RC)
      dst_registry => registry%get_subregistry(dst_pt, _RC)

      dst_v_pts = dst_registry%filter(dst_pt%v_pt)

      do i = 1, dst_v_pts%size()
         dst_pattern => dst_v_pts%of(i)

         ! Callbacks are wired by the graph alone.
         if (dst_registry%declares_callback(dst_pattern)) cycle

         src_pattern = VirtualConnectionPt(ESMF_STATEINTENT_EXPORT, &
              dst_pattern%get_esmf_name(), comp_name=dst_pattern%get_comp_name())

         src_v_pts = src_registry%filter(src_pattern)
         
         if (src_v_pts%size() == 0) then
            write(message,*) dst_pattern
            _FAIL('No matching source found for connection dest: ' // trim(message))
         end if
         do j = 1, src_v_pts%size()
            src_v_pt => src_v_pts%of(j)

            dst_v_pt = VirtualConnectionPt(ESMF_STATEINTENT_IMPORT, &
                 src_v_pt%get_esmf_name(), comp_name=src_v_pt%get_comp_name())

            s_pt = ConnectionPt(src_pt%component_name, src_v_pt)
            d_pt = ConnectionPt(dst_pt%component_name, dst_pattern)

            associate (c => SimpleConnection(s_pt, d_pt))
              call c%activate(registry, _RC)
            end associate

         end do
      end do

      _RETURN(_SUCCESS)
   end subroutine activate

   recursive subroutine connect(this, registry, rc)
      class(MatchConnection), target, intent(inout) :: this
      type(StateRegistry), target, intent(inout) :: registry
      integer, optional, intent(out) :: rc

      integer :: status

      type(ConnectionPt) :: src_pt, dst_pt
      type(StateRegistry), pointer :: src_registry, dst_registry
      type(VirtualConnectionPtVector), target :: src_v_pts, dst_v_pts
      type(VirtualConnectionPt), pointer :: dst_pattern, src_v_pt
      type(VirtualConnectionPt) :: src_pattern, dst_v_pt
      integer :: i, j
      type(ConnectionPt) :: s_pt, d_pt
      character(1000) :: message
      type(SimpleConnection) :: c

      _RETURN_IF(this%consumed)
      src_pt = this%get_source()
      dst_pt = this%get_destination()

      src_registry => registry%get_subregistry(src_pt, _RC)
      dst_registry => registry%get_subregistry(dst_pt, _RC)

      dst_v_pts = dst_registry%filter(dst_pt%v_pt)

      do i = 1, dst_v_pts%size()
         dst_pattern => dst_v_pts%of(i)

         ! Callbacks are wired by the graph alone.
         if (dst_registry%declares_callback(dst_pattern)) cycle

         src_pattern = VirtualConnectionPt(ESMF_STATEINTENT_EXPORT, &
              dst_pattern%get_esmf_name(), comp_name=dst_pattern%get_comp_name())

         src_v_pts = src_registry%filter(src_pattern)
         
         if (src_v_pts%size() == 0) then
            write(message,*) dst_pattern
            _FAIL('No matching source found for connection dest: ' // trim(message))
         end if
         do j = 1, src_v_pts%size()
            src_v_pt => src_v_pts%of(j)

            dst_v_pt = VirtualConnectionPt(ESMF_STATEINTENT_IMPORT, &
                 src_v_pt%get_esmf_name(), comp_name=src_v_pt%get_comp_name())

            s_pt = ConnectionPt(src_pt%component_name, src_v_pt)
            d_pt = ConnectionPt(dst_pt%component_name, dst_pattern)

            c = SimpleConnection(s_pt, d_pt)
            call c%connect(registry, _RC)

         end do
      end do
      this%consumed = .true.

      _RETURN(_SUCCESS)
   end subroutine connect


end module mapl_MatchConnection_mod
