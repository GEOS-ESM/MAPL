#include "MAPL.h"

module mapl_AbstractDataSetFileSelector_mod

   use ESMF
   use MAPL
   use mapl_DataSetBracket_mod
   use mapl_ExtDataConstants_mod

   implicit none(type,external)
   private

   public AbstractDataSetFileSelector
   public NUM_SEARCH_TRIES

   integer, parameter :: MAX_TRIALS = 10
   integer, parameter :: NUM_SEARCH_TRIES = 1

   type, abstract :: AbstractDataSetFileSelector
      character(:), allocatable :: file_template
      type(ESMF_TimeInterval)  :: file_frequency
      type(ESMF_Time) :: ref_time
      type(ESMF_Time), allocatable :: valid_range(:)
      type(ESMF_Time), allocatable :: last_updated
      type(ESMF_TimeInterval), allocatable :: timeStep
      integer :: collection_id
      logical :: single_file = .false.
   contains
      procedure :: find_any_file
      procedure :: compute_trial_time
      procedure :: set_last_update
      procedure :: detect_time_flow
      procedure :: get_dataset_metadata
      procedure :: get_file_template
      procedure :: get_valid_range_single_file
      procedure(I_update_file_bracket), deferred :: update_file_bracket
   end type AbstractDataSetFileSelector

   abstract interface
      subroutine I_update_file_bracket(this, bundle, current_time, bracket, rc)
         use ESMF, only: ESMF_Time, ESMF_FieldBundle
         use mapl_DataSetBracket_mod
         import AbstractDataSetFileSelector
         class(AbstractDataSetFileSelector), intent(inout) :: this
         type(ESMF_FieldBundle), intent(inout) :: bundle
         type(ESMF_Time), intent(in) :: current_time
         type(DataSetBracket), intent(inout) :: bracket
         integer, optional, intent(out) :: rc
      end subroutine I_update_file_bracket
   end interface

contains

   function find_any_file(this, current_time, rc) result(filename)
      character(len=:), allocatable :: filename
      class(AbstractDataSetFileSelector), intent(inout) :: this
      type(ESMF_Time), intent(in) :: current_time
      integer, optional, intent(out) :: rc

      integer :: status, i
      type(ESMF_Time) :: useable_time, start_time
      character(len=ESMF_MAXPATHLEN) :: trial_file
      logical :: file_found

      filename = file_not_found
      useable_time = current_time
      call mapl_fill_grads_template(trial_file, this%file_template, time=useable_time, _RC)
      inquire(file=trim(trial_file),exist=file_found)
      if (file_found) then
         filename = trial_file
         _RETURN(_SUCCESS)
      end if

      ! Snap to the file grid implied by ref_time and file_frequency before searching
      if (allocated(this%valid_range)) then
         start_time = this%valid_range(1)
      else
         start_time = current_time
      end if
      if (start_time <= this%ref_time) then
         useable_time = this%ref_time
      else
         useable_time = this%compute_trial_time(start_time, 0, _RC)
      end if

      call mapl_fill_grads_template(trial_file, this%file_template, time=useable_time, _RC)
      inquire(file=trim(trial_file),exist=file_found)
      if (file_found) then
         filename = trial_file
         _RETURN(_SUCCESS)
      end if

      if (.not. this%single_file) then
         do i=1, MAX_TRIALS
            useable_time = useable_time + this%file_frequency
            call mapl_fill_grads_template(trial_file, this%file_template, time=useable_time, _RC)
            inquire(file=trim(trial_file),exist=file_found)
            if (file_found) then
               filename = trial_file
               _RETURN(_SUCCESS)
            end if
         enddo
      end if

      _FAIL("could not find a file")
   end function find_any_file

   function get_dataset_metadata(this, current_time, rc) result(metadata)
      type(FileMetadataUtils), pointer :: metadata
      class(AbstractDataSetFileSelector), intent(inout) :: this
      type(ESMF_Time), intent(in) :: current_time
      integer, optional, intent(out) :: rc

      character(len=:), allocatable :: filename
      integer :: status
      type(mapl_DataCollection), pointer :: collection

      filename = this%find_any_file(current_time, _RC)
      collection => mapl_DataCollections%at(this%collection_id)
      metadata => collection%find(filename, _RC)

      _RETURN(_SUCCESS)
   end function get_dataset_metadata

   function compute_trial_time(this, target_time, shift, rc) result(trial_time)
      type(ESMF_Time) :: trial_time
      class(AbstractDataSetFileSelector), intent(inout) :: this
      type(ESMF_Time), intent(in) :: target_time
      integer, intent(in) :: shift
      integer, optional, intent(out) :: rc

      integer :: status, n
      integer(ESMF_KIND_I8) :: int_sec

      if (this%single_file) then
         trial_time = target_time
         _RETURN(_SUCCESS)
      end if

      call ESMF_TimeIntervalGet(this%file_frequency, s_i8=int_sec, _RC)
      if (int_sec == 0) then
         trial_time = this%ref_time
         do while(trial_time <= target_time)
            trial_time = trial_time + this%file_frequency
         enddo
         trial_time = trial_time - this%file_frequency + shift*this%file_frequency
      else
         n = (target_time-this%ref_time)/this%file_frequency
         trial_time = this%ref_time+(n+shift)*this%file_frequency
      end if

      _RETURN(_SUCCESS)
   end function compute_trial_time

   subroutine set_last_update(this, update_time, rc)
      class(AbstractDataSetFileSelector), intent(inout) :: this
      type(ESMF_Time), intent(in) :: update_time
      integer, optional, intent(out) :: rc

      this%last_updated = update_time

      _RETURN(_SUCCESS)
   end subroutine set_last_update

   function detect_time_flow(this, current_time, rc) result(time_jumped)
      logical :: time_jumped
      class(AbstractDataSetFileSelector), intent(inout) :: this
      type(ESMF_Time), intent(in) :: current_time
      integer, optional, intent(inout) :: rc

      integer :: status
      type(ESMF_TimeInterval) :: time_interval
      integer(ESMF_KIND_I8) :: f1, f2

      time_jumped = .false.
      _RETURN_UNLESS(allocated(this%last_updated) .and. allocated(this%timeStep))
      time_interval = current_time - this%last_updated
      call ESMF_TimeIntervalGet(time_interval, s_i8=f1, _RC)
      call ESMF_TimeIntervalGet(this%timeStep, s_i8=f2, _RC)
      time_jumped = abs(f1) > f2

      _RETURN(_SUCCESS)
   end function detect_time_flow

   subroutine get_file_template(this, file_template)
      class(AbstractDataSetFileSelector), intent(in) :: this
      character(len=:), allocatable :: file_template

      if (allocated(this%file_template)) file_template = this%file_template
   end subroutine get_file_template

   subroutine get_valid_range_single_file(this, rc)
      class(AbstractDataSetFileSelector), intent(inout) :: this
      integer, intent(out), optional :: rc

      type(mapl_DataCollection), pointer :: collection
      type(FileMetadataUtils), pointer :: metadata
      type(ESMF_Time), allocatable :: time_series(:)
      integer :: status

      allocate(this%valid_range(2), _STAT)
      collection => mapl_DataCollections%at(this%collection_id)
      metadata => collection%find(this%file_template)
      call metadata%get_time_info(timeVector=time_series, _RC)
      this%valid_range(1)=time_series(1)
      this%valid_range(2)=time_series(size(time_series))

      _RETURN(_SUCCESS)
   end subroutine get_valid_range_single_file

end module mapl_AbstractDataSetFileSelector_mod
