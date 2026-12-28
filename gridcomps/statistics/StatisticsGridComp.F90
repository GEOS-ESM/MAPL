#include "MAPL.h"

module mapl_StatisticsGridComp_mod

   use MAPL
   use mapl_StatisticsDeferred_mod
   use ESMF
   ! local modules
   use mapl_HorizontalDimsSpec_mod, only: HORIZONTAL_DIMS_MIRROR
   use mapl_AbstractTimeStatistic_mod
   use mapl_StatisticsVector_mod
   use mapl_NullStatistic_mod
   use mapl_TimeAverage_mod
   use mapl_TimeMin_mod
   use mapl_TimeMax_mod
   use mapl_TimeAccumulate_mod
   use mapl_TimeVariance_mod
   use pflogger, only: Logger

   implicit none(type,external)
   private

   public :: setServices

   type :: Statistics ! private state
      integer :: item_count = 0
      type(StatisticsVector) :: items
   end type Statistics

   character(*), parameter :: PRIVATE_STATE = 'Statistics'

contains

   subroutine setServices(gridComp, rc)
      type(esmf_GridComp) :: gridComp
      integer, intent(out) :: rc

      integer :: status
      type(Statistics), pointer :: stats
      type(esmf_HConfig) :: hconfig, items_hconfig
      type(esmf_HConfigIter) :: iter, b, e
      type(mapl_CheckpointControls) :: restart_controls

      call mapl_GridCompSetEntryPoint(gridComp, ESMF_METHOD_INITIALIZE, realize_provided, phase_name='GENERIC::INIT_REALIZE_PROVIDED', _RC)
      call mapl_GridCompSetEntryPoint(gridComp, ESMF_METHOD_RUN, run, phase_name='run', _RC)

      ! Attach private state
      _SET_NAMED_PRIVATE_STATE(gridcomp, Statistics, PRIVATE_STATE)
      _GET_NAMED_PRIVATE_STATE(gridcomp, Statistics, PRIVATE_STATE, stats)

      call mapl_GridCompGet(gridcomp, hconfig=hconfig, _RC)

      items_hconfig = esmf_HConfigCreateAt(hconfig, keystring='stats', _RC)
      stats%item_count = esmf_HConfigGetSize(items_hconfig, _RC)

      b = esmf_HConfigIterBegin(items_hconfig)
      e = esmf_HConfigIterEnd(items_hconfig)
      iter = b
      do while (esmf_HConfigIterLoop(iter,b,e))
         call advertise_item(gridcomp, iter, _RC)
      enddo

      call esmf_HConfigdestroy(items_hconfig, _RC)

      call restart_controls%set_bootstrap(.true.)
      call restart_controls%set_internal(.true.)
      call MAPL_GridCompSet(gridcomp, restart_controls=restart_controls, _RC)

      _RETURN(_SUCCESS)
   end subroutine setServices

   subroutine advertise_item(gridcomp, iter, rc)
      type(esmf_GridComp), intent(inout) :: gridcomp
      type(esmf_HConfigIter), intent(in) :: iter
      integer, optional, intent(out) :: rc

      character(:), allocatable :: action, name, item_type_char
      type(esmf_StateItem_Flag) :: item_type
      integer :: status
      type(esmf_HConfig) :: hconfig
      integer(kind=kind(WELFORD)) :: algorithm

      hconfig = esmf_HConfigCreateAt(iter, _RC)
      action = esmf_HConfigAsString(hconfig, keystring='action', _RC)
      name = esmf_HConfigAsString(hconfig, keystring='name', _RC)
      item_type_char = esmf_HConfigAsString(hconfig, keystring='itemtype', _RC)
      if (item_type_char == 'field') then
         item_type = MAPL_STATEITEM_FIELD
      else if (item_type_char == 'vector') then
         item_type = MAPL_STATEITEM_VECTOR
      else
         _FAIL("unsupported ESMF_StateItem_Flag requested for statisitcis GC to handle")
      end if
      call MAPL_GridCompAddSpec(gridcomp, ESMF_STATEINTENT_IMPORT, name, typekind=MAPL_TYPEKIND_MIRROR, mirror_geom=.true., mirror_vgrid=.true., &
           horizontal_dims_spec=HORIZONTAL_DIMS_MIRROR, itemtype=item_type, _RC)
      select case (action)
      case ('average')
         call MAPL_GridCompAddSpec(gridcomp, ESMF_STATEINTENT_EXPORT, name, itemtype=item_type, &
              deferred=typekind_deferred_set(), _RC)
         call advertise_time_average_internal_fields(gridcomp, name, item_type, _RC)
      case ('min')
         call MAPL_GridCompAddSpec(gridcomp, ESMF_STATEINTENT_EXPORT, name, itemtype=item_type, &
              deferred=typekind_deferred_set(), _RC)
         call advertise_time_min_internal_fields(gridcomp, name, item_type, _RC)
      case ('max')
         call MAPL_GridCompAddSpec(gridcomp, ESMF_STATEINTENT_EXPORT, name, itemtype=item_type, &
              deferred=typekind_deferred_set(), _RC)
         call advertise_time_max_internal_fields(gridcomp, name, item_type, _RC)
      case ('accumulate')
         call MAPL_GridCompAddSpec(gridcomp, ESMF_STATEINTENT_EXPORT, name, itemtype=item_type, &
              deferred=typekind_deferred_set(), _RC)
         call advertise_time_accumulate_internal_fields(gridcomp, name, item_type, _RC)
      case ('variance')
         call MAPL_GridCompAddSpec(gridcomp, ESMF_STATEINTENT_EXPORT, name, itemtype=item_type, &
              deferred=typekind_deferred_set(), _RC)
         call get_variance_algorithm(hconfig, algorithm, _RC)
         call advertise_time_variance_internal_fields(gridcomp, name, item_type, algorithm, _RC)
      case default
         _FAIL('unsupported action: '//action)
      end select

      call esmf_HConfigDestroy(hconfig, _RC)

      _RETURN(_SUCCESS)
   end subroutine advertise_item

   subroutine get_variance_algorithm(hconfig, algorithm, rc)
      type(esmf_HConfig), intent(in) :: hconfig
      integer(kind=kind(WELFORD)), intent(out) :: algorithm
      integer, optional, intent(out) :: rc

      integer :: status
      character(:), allocatable :: algo_str

      algorithm = WELFORD
      if (esmf_HConfigIsDefined(hconfig, keystring='algorithm')) then
         algo_str = esmf_HConfigAsString(hconfig, keystring='algorithm', _RC)
         select case (algo_str)
         case ('welford')
            algorithm = WELFORD
         case ('shifted')
            algorithm = SHIFTED
         case default
            _FAIL('unsupported variance algorithm: '//algo_str)
         end select
      end if

      _RETURN(_SUCCESS)
   end subroutine get_variance_algorithm

   subroutine realize_provided(gridcomp, importState, exportState, clock, rc)

      type(esmf_GridComp) :: gridcomp
      type(esmf_State) :: importState
      type(esmf_State) :: exportState
      type(esmf_Clock) :: clock
      integer, intent(out) :: rc

      integer :: status
      type(esmf_HConfigIter) :: iter, b, e
      type(Statistics), pointer :: stats
      type(esmf_HConfig) :: hconfig, items_hconfig
      class(AbstractTimeStatistic), allocatable :: item

      _GET_NAMED_PRIVATE_STATE(gridcomp, Statistics, PRIVATE_STATE, stats)
      call mapl_GridCompGet(gridcomp, hconfig=hconfig, _RC)
      items_hconfig = esmf_HConfigCreateAt(hconfig, keystring='stats', _RC)

      b = esmf_HConfigIterBegin(items_hconfig)
      e = esmf_HConfigIterEnd(items_hconfig)
      iter = b
      do while (esmf_HConfigIterLoop(iter,b,e))
         call realize_item(iter, _RC)
      enddo

      call esmf_HConfigdestroy(items_hconfig, _RC)

      _RETURN(_SUCCESS)

   contains

      subroutine realize_item(iter, rc)
         type(esmf_HConfigIter), intent(in) :: iter
         integer, optional, intent(out) :: rc

         integer :: status
         character(:), allocatable :: name
         type(esmf_Field) :: f_in
         type(ESMF_FieldBundle) :: b_in
         type(MAPL_StateItemAllocation) :: allocation_status
         type(esmf_StateItem_Flag) :: itemtype

         name = esmf_HConfigAsString(iter, keystring='name', _RC)

         call mapl_StateGet(importState, itemName=name, itemtype=itemtype, _RC)
         _RETURN_IF(itemtype == ESMF_STATEITEM_NOTFOUND)

         if (itemtype == MAPL_STATEITEM_FIELD) then
            call mapl_StateGet(importState, itemName=name, field=f_in, _RC)
            call mapl_FieldGet(f_in, allocation_status=allocation_status, _RC)
         else if (itemtype == MAPL_STATEITEM_FIELDBUNDLE) then
            call ESMF_StateGet(importState, itemName=name, fieldbundle=b_in, _RC)
            call MAPL_FieldBundleGet(b_in, allocation_status=allocation_status, _RC)
         end if
         _RETURN_UNLESS(allocation_status == MAPL_STATEITEM_ALLOCATION_ALLOCATED)

         item = make_item(name, iter, clock, _RC)
         call stats%items%push_back(item)

         _RETURN(_SUCCESS)
      end subroutine realize_item

      function make_item(name, iter, clock, rc) result(stat)
         class(AbstractTimeStatistic), allocatable :: stat
         character(*), intent(in) :: name
         type(esmf_HConfigIter), intent(in) :: iter
         type(esmf_Clock), intent(in) :: clock
         integer, optional, intent(out) :: rc

         integer :: status
         character(:), allocatable :: action
         type(MAPL_SimpleAlarm) :: alarm

         stat = NullStatistic() ! just in case
         action = esmf_HConfigAsString(iter, keystring='action', _RC)
         alarm = make_alarm(clock, iter, _RC)

         select case (action)
         case ('average')
            deallocate(stat) ! gfortran workaround
            stat = make_average_stat(name, iter, alarm, _RC)
         case ('min')
            deallocate(stat) ! gfortran workaround
            stat = make_min_stat(name, iter, alarm, _RC)
         case ('max')
            deallocate(stat) ! gfortran workaround
            stat = make_max_stat(name, iter, alarm, _RC)
         case ('accumulate')
            deallocate(stat) ! gfortran workaround
            stat = make_accumulate_stat(name, iter, alarm, _RC)
         case ('variance')
            deallocate(stat) ! gfortran workaround
            stat = make_variance_stat(name, iter, alarm, _RC)
         case default
            _FAIL('unsupported statistics class: '//action)
         end select

         _RETURN(_SUCCESS)
      end function make_item

      function make_average_stat(name, iter, alarm, rc) result(average)
         type(TimeAverage) :: average
         character(*), intent(in) :: name
         type(esmf_HConfigIter), intent(in) :: iter
         type(MAPL_SimpleAlarm), intent(in) :: alarm
         integer, optional, intent(out) :: rc

         integer :: status
         type(esmf_Field) :: f_in, f_out
         type(ESMF_fieldBundle) :: b_in, b_out
         type(esmf_StateItem_Flag) :: itemtype

         call mapl_StateGet(importState, itemName=name, itemtype=itemtype, _RC)
         if (itemtype == MAPL_STATEITEM_FIELD) then
            call esmf_StateGet(importState, itemName=name, field=f_in, _RC)
            call esmf_StateGet(exportState, itemName=name, field=f_out, _RC)
            average = TimeAverage(gridcomp=gridcomp, f=f_in, avg_f=f_out, alarm=alarm, _RC)
         else if (itemtype == MAPL_STATEITEM_FIELDBUNDLE) then
            call esmf_StateGet(importState, itemName=name, fieldbundle=b_in, _RC)
            call esmf_StateGet(exportState, itemName=name, fieldbundle=b_out, _RC)
            average = TimeAverage(gridcomp=gridcomp, b=b_in, avg_b=b_out, alarm=alarm, _RC)
         end if


         _RETURN(_SUCCESS)
      end function make_average_stat

      function make_min_stat(name, iter, alarm, rc) result(min_stat)
         type(TimeMin) :: min_stat
         character(*), intent(in) :: name
         type(esmf_HConfigIter), intent(in) :: iter
         type(MAPL_SimpleAlarm), intent(in) :: alarm
         integer, optional, intent(out) :: rc

         integer :: status
         type(esmf_Field) :: f_in, f_out
         type(ESMF_fieldBundle) :: b_in, b_out
         type(esmf_StateItem_Flag) :: itemtype

         call mapl_StateGet(importState, itemName=name, itemtype=itemtype, _RC)
         if (itemtype == MAPL_STATEITEM_FIELD) then
            call esmf_StateGet(importState, itemName=name, field=f_in, _RC)
            call esmf_StateGet(exportState, itemName=name, field=f_out, _RC)
            min_stat = TimeMin(gridcomp=gridcomp, f=f_in, min_f=f_out, alarm=alarm, _RC)
         else if (itemtype == MAPL_STATEITEM_FIELDBUNDLE) then
            call esmf_StateGet(importState, itemName=name, fieldbundle=b_in, _RC)
            call esmf_StateGet(exportState, itemName=name, fieldbundle=b_out, _RC)
            min_stat = TimeMin(gridcomp=gridcomp, b=b_in, min_b=b_out, alarm=alarm, _RC)
         end if

         _RETURN(_SUCCESS)
      end function make_min_stat

      function make_max_stat(name, iter, alarm, rc) result(max_stat)
         type(TimeMax) :: max_stat
         character(*), intent(in) :: name
         type(esmf_HConfigIter), intent(in) :: iter
         type(MAPL_SimpleAlarm), intent(in) :: alarm
         integer, optional, intent(out) :: rc

         integer :: status
         type(esmf_Field) :: f_in, f_out
         type(ESMF_fieldBundle) :: b_in, b_out
         type(esmf_StateItem_Flag) :: itemtype

         call mapl_StateGet(importState, itemName=name, itemtype=itemtype, _RC)
         if (itemtype == MAPL_STATEITEM_FIELD) then
            call esmf_StateGet(importState, itemName=name, field=f_in, _RC)
            call esmf_StateGet(exportState, itemName=name, field=f_out, _RC)
            max_stat = TimeMax(gridcomp=gridcomp, f=f_in, max_f=f_out, alarm=alarm, _RC)
         else if (itemtype == MAPL_STATEITEM_FIELDBUNDLE) then
            call esmf_StateGet(importState, itemName=name, fieldbundle=b_in, _RC)
            call esmf_StateGet(exportState, itemName=name, fieldbundle=b_out, _RC)
            max_stat = TimeMax(gridcomp=gridcomp, b=b_in, max_b=b_out, alarm=alarm, _RC)
         end if

         _RETURN(_SUCCESS)
      end function make_max_stat


      function make_accumulate_stat(name, iter, alarm, rc) result(accum_stat)
         type(TimeAccumulate) :: accum_stat
         character(*), intent(in) :: name
         type(esmf_HConfigIter), intent(in) :: iter
         type(MAPL_SimpleAlarm), intent(in) :: alarm
         integer, optional, intent(out) :: rc

         integer :: status
         type(esmf_Field) :: f_in, f_out
         type(ESMF_fieldBundle) :: b_in, b_out
         type(esmf_StateItem_Flag) :: itemtype

         call mapl_StateGet(importState, itemName=name, itemtype=itemtype, _RC)
         if (itemtype == MAPL_STATEITEM_FIELD) then
            call esmf_StateGet(importState, itemName=name, field=f_in, _RC)
            call esmf_StateGet(exportState, itemName=name, field=f_out, _RC)
            accum_stat = TimeAccumulate(gridcomp=gridcomp, f=f_in, accum_f=f_out, alarm=alarm, _RC)
         else if (itemtype == MAPL_STATEITEM_FIELDBUNDLE) then
            call esmf_StateGet(importState, itemName=name, fieldbundle=b_in, _RC)
            call esmf_StateGet(exportState, itemName=name, fieldbundle=b_out, _RC)
            accum_stat = TimeAccumulate(gridcomp=gridcomp, b=b_in, accum_b=b_out, alarm=alarm, _RC)
         end if

         _RETURN(_SUCCESS)
         _UNUSED_DUMMY(iter)
      end function make_accumulate_stat

      function make_variance_stat(name, iter, alarm, rc) result(var_stat)
         type(TimeVariance) :: var_stat
         character(*), intent(in) :: name
         type(esmf_HConfigIter), intent(in) :: iter
         type(MAPL_SimpleAlarm), intent(in) :: alarm
         integer, optional, intent(out) :: rc

         integer :: status
         type(esmf_Field) :: f_in, f_out
         type(ESMF_fieldBundle) :: b_in, b_out
         type(esmf_StateItem_Flag) :: itemtype
         integer(kind=kind(WELFORD)) :: algorithm
         logical :: biased
         type(esmf_HConfig) :: iter_hconfig

         iter_hconfig = esmf_HConfigCreateAt(iter, _RC)
         call get_variance_algorithm(iter_hconfig, algorithm, _RC)
         call esmf_HConfigDestroy(iter_hconfig, _RC)

         biased = .false.
         if (esmf_HConfigIsDefined(iter, keystring='biased')) then
            biased = esmf_HConfigAsLogical(iter, keystring='biased', _RC)
         end if

         call mapl_StateGet(importState, itemName=name, itemtype=itemtype, _RC)
         if (itemtype == MAPL_STATEITEM_FIELD) then
            call esmf_StateGet(importState, itemName=name, field=f_in, _RC)
            call esmf_StateGet(exportState, itemName=name, field=f_out, _RC)
            var_stat = TimeVariance(gridcomp=gridcomp, f=f_in, var_f=f_out, alarm=alarm, &
                 algorithm=algorithm, biased=biased, _RC)
         else if (itemtype == MAPL_STATEITEM_FIELDBUNDLE) then
            call esmf_StateGet(importState, itemName=name, fieldbundle=b_in, _RC)
            call esmf_StateGet(exportState, itemName=name, fieldbundle=b_out, _RC)
            var_stat = TimeVariance(gridcomp=gridcomp, b=b_in, var_b=b_out, alarm=alarm, &
                 algorithm=algorithm, biased=biased, _RC)
         end if

         _RETURN(_SUCCESS)
      end function make_variance_stat

      function make_alarm(clock, iter, rc) result(alarm)
         type(MAPL_SimpleAlarm) :: alarm
         type(esmf_Clock), intent(in) :: clock
         type(esmf_HConfigIter), intent(in) :: iter
         integer, optional, intent(out) :: rc

         integer :: status
         type(esmf_TimeInterval) :: period
         type(esmf_Time) :: ringTime, currTime
         character(:), allocatable :: ref_datetime

         period = mapl_HConfigAsTimeInterval(iter, keystring='period', _RC)
         ref_datetime = esmf_HConfigAsString(iter, keystring='ref_datetime', _RC)

         call esmf_ClockGet(clock, currTime=currTime, _RC)
         ringTime = MAPL_SubTimeInDateTime(currTime, ref_datetime, _RC)

         alarm = MAPL_SimpleAlarm(initial_ring_time=ringTime, ring_interval=period, _RC)
         _RETURN(_SUCCESS)
      end function make_alarm

   end subroutine realize_provided

   subroutine run(gridcomp, importState, exportState, clock, rc)
      type(esmf_GridComp) :: gridcomp
      type(esmf_State) :: importState
      type(esmf_State) :: exportState
      type(esmf_Clock) :: clock
      integer, intent(out) :: rc

      type(Statistics), pointer :: stats
      class(AbstractTimeStatistic), pointer :: stat
      integer :: status

      type(StatisticsVectorIterator) :: iter

      _GET_NAMED_PRIVATE_STATE(gridcomp, Statistics, PRIVATE_STATE, stats)

      iter = stats%items%ftn_begin()
      associate (e => stats%items%ftn_end())
        do while (iter /= e)
           call iter%next()
           stat => iter%of()
           call stat%update(gridcomp, clock, _RC)
        end do
      end associate

      call set_stats_checkpoint(gridcomp, clock, _RC)
      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
   end subroutine run

   subroutine set_stats_checkpoint(gridcomp, clock, rc)
      type(esmf_GridComp) :: gridComp
      type(esmf_Clock) :: clock
      integer, intent(out) :: rc

      integer :: status
      type(esmf_State) :: state
      type(esmf_Time) :: currTime
      type(Statistics), pointer :: stats
      type(StatisticsVectorIterator) :: iter
      class(AbstractTimeStatistic), pointer :: stat
      type(MAPL_SimpleAlarm) :: alarm
      logical :: is_ringing, first_ringing
      logical :: first_item

      call MAPL_GridCompSetCheckpointControls(gridcomp, internal=.false., _RC)

      ! Verify all alarms share the same ringing status; skip write if all are ringing
      _GET_NAMED_PRIVATE_STATE(gridcomp, Statistics, PRIVATE_STATE, stats)

      call esmf_ClockGet(clock, currTime=currTime, _RC)

      first_item = .true.
      first_ringing = .false.
      iter = stats%items%ftn_begin()
      associate (e => stats%items%ftn_end())
        do while (iter /= e)
           call iter%next()
           stat => iter%of()
           alarm = stat%get_alarm()
           is_ringing = alarm%is_ringing(currTime, _RC)
           if (first_item) then
              first_ringing = is_ringing
              first_item = .false.
              cycle
           endif
           _ASSERT(is_ringing .eqv. first_ringing, 'Inconsistent alarm state: not all statistics alarms have the same ringing status')
        end do
      end associate

      if (first_ringing) then
         _RETURN(_SUCCESS)
      end if

      call MAPL_GridCompSetCheckpointControls(gridcomp, internal=.true., _RC)

      _RETURN(_SUCCESS)
   end subroutine set_stats_checkpoint

end module mapl_StatisticsGridComp_mod

subroutine setServices(gridComp, rc)
   use MAPL
   use mapl_StatisticsGridComp_mod, only: StatisticsSetServices => setServices
   use esmf, only: esmf_GridComp
   implicit none(type,external)
   type(esmf_GridComp), intent(inout) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call StatisticsSetServices(gridcomp, _RC)

   _RETURN(_SUCCESS)
end subroutine setServices
