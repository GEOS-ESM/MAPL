#include "MAPL.h"

module mapl_HistoryCollectionGridComp_mod

   use MAPL
   use mapl_HistoryCollectionGridComp_private_mod
   use esmf
   use pFlogger, only: logger, logging

   implicit none(type,external)
   private

   public :: setServices

   ! Private state
   type :: HistoryCollectionGridComp
      type(ESMF_FieldBundle) :: output_bundle
      class(mapl_GeomPFIO), allocatable :: writer
      type(ESMF_Time) :: start_stop_times(2)
      type(ESMF_Time) :: initial_file_time
      type(ESMF_TimeInterval) :: timeStep
      type(ESMF_TimeInterval) :: time_offset
      character(len=:), allocatable :: accumulation_mode
      character(len=:), allocatable :: template
      character(len=:), allocatable :: current_file
      type(ESMF_Time), allocatable :: time_vector(:)
      real, allocatable :: real_time_vector(:)
      logical :: run_next_step
   end type HistoryCollectionGridComp

   character(len=*), parameter :: null_file = 'null_file'
   character(*), parameter :: PRIVATE_STATE = "HistoryCollection"

contains

   subroutine setServices(gridcomp, rc)
      type(ESMF_GridComp) :: gridcomp
      integer, intent(out) :: rc

      type(ESMF_HConfig) :: hconfig
      integer :: status

      ! Set entry points
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_INITIALIZE, init_geom, phase_name='GENERIC::INIT_GEOM_A', _RC)
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_INITIALIZE, init, _RC)
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_RUN, run, phase_name='run', _RC)

      ! Attach private state
      _SET_NAMED_PRIVATE_STATE(gridcomp, HistoryCollectionGridComp, PRIVATE_STATE)

      call MAPL_GridCompGet(gridcomp, hconfig=hconfig, _RC)
      call register_imports(gridcomp,hconfig,_RC)

      _RETURN(_SUCCESS)
   end subroutine setServices

   subroutine init(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp)   :: gridcomp
      type(ESMF_State)      :: importState
      type(ESMF_State)      :: exportState
      type(ESMF_Clock)      :: clock
      integer, intent(out)  :: rc

      integer :: status
      type(HistoryCollectionGridComp), pointer :: collection_gridcomp
      type(ESMF_HConfig) :: hconfig
      type(ESMF_Geom) :: geom
      logical :: has_server
      character(len=ESMF_MAXSTR) :: name
      character(len=:), allocatable :: server_name
      type(mapl_FileMetadata) :: metadata
      type(mapl_StringAttributeMap) :: provenance

      call MAPL_GridCompGet(gridcomp, hconfig=hconfig, _RC)
      call ESMF_GridCompGet(gridcomp, name=name, _RC)

      _GET_NAMED_PRIVATE_STATE(gridcomp, HistoryCollectionGridComp, PRIVATE_STATE, collection_gridcomp)
      collection_gridcomp%output_bundle = create_output_bundle(hconfig, importState, _RC)

      geom = MAPL_FieldBundleGetGeom(collection_gridcomp%output_bundle, _RC)
      provenance = mapl_get_provenance(hconfig, _RC)
      metadata = mapl_bundle_to_metadata(collection_gridcomp%output_bundle, geom, provenance=provenance, _RC)
      allocate(collection_gridcomp%writer, source=mapl_make_geom_pfio(metadata, rc=status))
      _VERIFY(STATUS)
      server_name = MAPL_DEFAULT_OUTPUT_SERVER
      has_server = ESMF_HConfigIsDefined(hconfig, keyString='server', _RC)
      if (has_server) server_name = ESMF_HConfigAsString(hconfig, keyString='server', _RC)
      call collection_gridcomp%writer%init_with_metadata(metadata, geom, output_server_name=server_name, _RC)

      collection_gridcomp%start_stop_times = set_start_stop_time(clock, hconfig, _RC)
      collection_gridcomp%timeStep = get_frequency(hconfig, _RC)
      collection_gridcomp%accumulation_mode = get_accumulation_mode(hconfig, _RC)
      collection_gridcomp%current_file = null_file
      collection_gridcomp%template = ESMF_HConfigAsString(hconfig, keyString='template', _RC)
      collection_gridcomp%run_next_step = ESMF_HConfigAsLogical(hconfig, keyString='run_next_step', _RC)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(exportState)
   end subroutine init

   subroutine init_geom(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp)   :: gridcomp
      type(ESMF_State)      :: importState
      type(ESMF_State)      :: exportState
      type(ESMF_Clock)      :: clock
      integer, intent(out)  :: rc

      integer :: status
      type(ESMF_HConfig) :: hconfig
      type(ESMF_Geom) :: geom
      class(MAPL_VerticalGrid), pointer :: vertical_grid
      logical :: has_geom, has_vertical_grid

      call MAPL_GridCompGet(gridcomp, hconfig=hconfig, _RC)
      has_geom = ESMF_HConfigIsDefined(hconfig, keystring='geom', _RC)
      if (has_geom) then
         geom = make_geom(hconfig)
         call MAPL_GridCompSetGeom(gridcomp, geom, _RC)
      end if
      has_vertical_grid = ESMF_HConfigIsDefined(hconfig, keyString='vertical_grid', _RC)
      if (has_vertical_grid) then
         vertical_grid => make_vertical_grid(hconfig, _RC)
         call MAPL_GridCompSetVerticalGrid(gridcomp, vertical_grid, _RC)
      end if

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
      _UNUSED_DUMMY(clock)
   end subroutine init_geom

   subroutine run(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp)   :: gridcomp
      type(ESMF_State)      :: importState
      type(ESMF_State)      :: exportState
      type(ESMF_Clock)      :: clock
      integer, intent(out)  :: rc

      integer :: status, time_index
      type(HistoryCollectionGridComp), pointer :: collection_gridcomp
      logical :: run_collection
      type(ESMF_Time) :: current_time, file_timestamp
      character(len=ESMF_MAXSTR) :: name
      character(len=128) :: current_file
      type(ESMF_Time), allocatable :: esmf_time_vector(:)
      class(logger), pointer :: lgr
      character(len=*), parameter :: isostring = '1999-12-31T23:29:59'
      character(len=len(isostring)) :: time_string

      _GET_NAMED_PRIVATE_STATE(gridcomp, HistoryCollectionGridComp, PRIVATE_STATE, collection_gridcomp)
      call ESMF_GridCompGet(gridcomp, name=name, _RC)
      lgr => logging%get_logger('HIST.'//name)

      if (collection_gridcomp%run_next_step) then
         call ESMF_ClockGetNextTime(clock, current_time, _RC)
      else
         call ESMF_ClockGet(clock, currTime=current_time, _RC)
      end if

      run_collection = (current_time >= collection_gridcomp%start_stop_times(1)) .and. &
                           (current_time <= collection_gridcomp%start_stop_times(2))

      _RETURN_UNLESS(run_collection)

      file_timestamp = compute_file_timestamp(collection_gridcomp%accumulation_mode, &
             current_time, collection_gridcomp%timeStep, _RC)
      call mapl_fill_grads_template_esmf(current_file, collection_gridcomp%template, collection_id=name, time=file_timestamp, _RC)

      if (trim(current_file) /= collection_gridcomp%current_file) then
         collection_gridcomp%current_file = current_file
         call collection_gridcomp%writer%update_time_on_server(file_timestamp, _RC)
         collection_gridcomp%initial_file_time = file_timestamp 
         if (allocated(collection_gridcomp%time_vector)) deallocate(collection_gridcomp%time_vector)
         allocate(collection_gridcomp%time_vector(0), _STAT)
      end if

      esmf_time_vector = append_to_time_vec(collection_gridcomp%time_vector, file_timestamp, _RC)
      deallocate(collection_gridcomp%time_vector)
      allocate(collection_gridcomp%time_vector, source=esmf_time_vector, _STAT)
      time_index = size(collection_gridcomp%time_vector)

      if (allocated(collection_gridcomp%real_time_vector))    deallocate(collection_gridcomp%real_time_vector)
      call get_real_time_vector(collection_gridcomp%initial_file_time, collection_gridcomp%time_vector, collection_gridcomp%real_time_vector, _RC)
      call collection_gridcomp%writer%stage_time_to_file(collection_gridcomp%current_file, collection_gridcomp%real_time_vector,  _RC)
      if (time_index == 1) then
         call collection_gridcomp%writer%stage_coordinates_to_file(collection_gridcomp%current_file, _RC)
      end if
      call collection_gridcomp%writer%stage_data_to_file(collection_gridcomp%output_bundle, collection_gridcomp%current_file, time_index, _RC)

      call ESMF_TimeGet(current_time, timeString=time_string, _RC)
      call lgr%info('History writing file '//collection_gridcomp%current_file//' at '//time_string)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
   end subroutine run

end module mapl_HistoryCollectionGridComp_mod
