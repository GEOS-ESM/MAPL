#include "MAPL.h"

module mapl_RestartHandler_mod

   use esmf
   use mapl_ErrorHandling_mod, only: MAPL_Verify, MAPL_Return, MAPL_Assert
   use mapl_SharedIO_mod, only: bundle_to_metadata
   use mapl_GeomPFIO_mod, only: GeomPFIO
   use mapl_GeomCategorizer_mod, only: make_geom_pfio
   use mapl_FieldInfo_mod, only: FieldInfoGetInternal, FieldInfoSetInternal
   use mapl_RestartModes_mod, only: RestartMode, operator(==), RESTART_SKIP
   use mapl_state_api, only: MAPL_StateGet
   use mapl_field_bundle_api, only: MAPL_FieldBundleFilter, MAPL_FieldBundleGetGeom, MAPL_FieldPredicate
   use mapl_DefaultServerNames_mod, only: MAPL_DEFAULT_INPUT_SERVER, MAPL_DEFAULT_OUTPUT_SERVER
   use pFIO, only: PFIO_READ, FileMetaData, NetCDF4_FileFormatter, StringAttributeMap
   use pFIO, only: get_client, ClientThread
   use pFlogger, only: logging, logger

   implicit none(type,external)
   private

   public :: RestartHandler

   type :: RestartHandler
      private
      type(ESMF_Time) :: current_time
      class(logger), pointer :: lgr => null()
      type(StringAttributeMap) :: provenance
   contains
      procedure, public :: write
      procedure, public :: read
      procedure, private :: write_bundle_
      procedure, private :: read_bundle_
      procedure, private :: bootstrap_missing_fields_
   end type RestartHandler

   ! Filter predicates: get_restart_bundle removes fields marked RESTART_SKIP
   ! on read, and fields that are not complete on write. RestartHandler%write
   ! also removes RESTART_SKIP fields (netCDF only).
   type, extends(MAPL_FieldPredicate) :: SkipRestartPredicate
   contains
      procedure :: remove => remove_skip_restart_
   end type SkipRestartPredicate

   type, extends(MAPL_FieldPredicate) :: IncompletePredicate
   contains
      procedure :: remove => remove_incomplete_
   end type IncompletePredicate

   ! Filter predicate for bootstrap_missing_fields_: removes (and marks as
   ! bootstrapped) a field that is not in the restart file.
   type, extends(MAPL_FieldPredicate) :: MissingFieldPredicate
      type(FileMetaData) :: metadata
      character(:), allocatable :: filename
      logical :: bootstrap
      class(logger), pointer :: lgr => null()
   contains
      procedure :: remove => remove_missing_field_
   end type MissingFieldPredicate

   ! Selects which fields of state are eligible for a given restart
   ! operation ('write' or 'read'), and returns them flattened into a
   ! single bundle. Shared by RestartHandler%write/%read (netCDF path)
   ! and by the in-memory checkpoint write/read (OuterMetaComponent).
   public :: get_restart_bundle

   interface RestartHandler
      procedure new_RestartHandler
   end interface RestartHandler

contains

   function new_RestartHandler(current_time, gridcomp_logger, provenance) result(restart_handler)
      type(ESMF_Time), intent(in) :: current_time
      class(logger), pointer, optional, intent(in) :: gridcomp_logger
      type(StringAttributeMap), optional, intent(in) :: provenance
      type(RestartHandler) :: restart_handler ! result

      restart_handler%current_time = current_time
      restart_handler%lgr => logging%get_logger('mapl.restart')
      if (present(gridcomp_logger)) restart_handler%lgr => gridcomp_logger
      if (present(provenance)) restart_handler%provenance = provenance
   end function new_RestartHandler

   subroutine write(this, state, filename, rc)
      class(RestartHandler), intent(inout) :: this
      type(ESMF_State), intent(in) :: state
      character(*), intent(in) :: filename
      integer, optional, intent(out) :: rc

      type(ESMF_FieldBundle) :: bundle
      integer :: item_count, status

      call ESMF_StateGet(state, itemCount=item_count, _RC)
      _RETURN_UNLESS(item_count>0)

      call get_restart_bundle(state, is_write=.true., bundle=bundle, _RC)
      ! netCDF checkpoints omit RESTART_SKIP fields; the in-memory
      ! checkpoint (which shares get_restart_bundle) keeps them.
      call MAPL_FieldBundleFilter(bundle, SkipRestartPredicate(), _RC)
      call this%write_bundle_(bundle, filename, _RC)
      call ESMF_FieldBundleDestroy(bundle, _RC)

      _RETURN(_SUCCESS)
   end subroutine write

   subroutine read(this, state, filename, bootstrap, rc)
      class(RestartHandler), intent(inout) :: this
      type(ESMF_State), intent(inout) :: state
      character(*), intent(in) :: filename
      logical, intent(in) :: bootstrap
      integer, optional, intent(out) :: rc

      logical :: file_exists
      type(ESMF_FieldBundle) :: bundle
      type(NetCDF4_FileFormatter) :: file_formatter
      type(FileMetaData) :: metadata
      integer :: item_count, field_count, status

      call ESMF_StateGet(state, itemCount=item_count, _RC)
      _RETURN_UNLESS(item_count>0)

      ! Drop the RESTART_SKIP fields. If none left, there is nothing to read
      call get_restart_bundle(state, is_write=.false., bundle=bundle, _RC)
      call ESMF_FieldBundleGet(bundle, fieldCount=field_count, _RC)
      if (field_count == 0) then
         call ESMF_FieldBundleDestroy(bundle, _RC)
         _RETURN(_SUCCESS)
      end if

      inquire(file=filename, exist=file_exists)
      if (file_exists) then
         call file_formatter%open(filename, PFIO_READ, _RC)
         metadata = file_formatter%read(_RC)
         call file_formatter%close(_RC)
      else
         _ASSERT(bootstrap, "Restart file " // trim(filename) // " does not exist")
         ! Empty metadata: every field is missing, and is bootstrapped.
         call this%lgr%warning("Restart file %a does not exist; bootstrapping its fields", trim(filename))
      end if

      call this%bootstrap_missing_fields_(bundle, filename, metadata, bootstrap, _RC)
      call this%read_bundle_(filename, metadata, bundle, _RC) ! no-op if metadata is empty
      call ESMF_FieldBundleDestroy(bundle, _RC)

      _RETURN(_SUCCESS)
   end subroutine read

   subroutine write_bundle_(this, bundle, filename, rc)
      class(RestartHandler), intent(in) :: this
      type(ESMF_FieldBundle), intent(inout) :: bundle
      character(len=*), intent(in) :: filename
      integer, optional, intent(out) :: rc

      type(FileMetaData) :: metadata
      class(GeomPFIO), allocatable :: writer
      type(ESMF_Geom) :: geom
      integer :: field_count, status
      class(ClientThread), pointer :: o_client
      real, allocatable :: time_vector(:)

      ! An empty bundle carries no geom to write against.
      call ESMF_FieldBundleGet(bundle, fieldCount=field_count, _RC)
      _RETURN_UNLESS(field_count>0)

      call this%lgr%info("Writing checkpoint: %a", filename)
      geom = MAPL_FieldBundleGetGeom(bundle, _RC)
      metadata = bundle_to_metadata(bundle, geom, provenance=this%provenance, _RC)
      allocate(writer, source=make_geom_pfio(metadata), _STAT)
      call writer%initialize(metadata, geom, _RC)
      call writer%update_time_on_server(this%current_time, _RC)
      allocate(time_vector(1))
      time_vector = 0.
      call writer%stage_time_to_file(filename, time_vector, _RC)
      call writer%stage_coordinates_to_file(filename, _RC)
      call writer%stage_data_to_file(bundle, filename, 1, _RC)
      o_client => get_client(MAPL_DEFAULT_OUTPUT_SERVER, _RC)
      call o_client%done_collective_stage(_RC)
      call o_client%post_wait_all(_RC)

      _RETURN(_SUCCESS)
   end subroutine write_bundle_

   subroutine read_bundle_(this, filename, metadata, bundle, rc)
      class(RestartHandler), intent(in) :: this
      character(len=*), intent(in) :: filename
      type(FileMetaData), intent(in) :: metadata
      type(ESMF_FieldBundle), intent(inout) :: bundle
      integer, optional, intent(out) :: rc

      class(GeomPFIO), allocatable :: reader
      type(ESMF_Geom) :: geom
      integer :: field_count, status
      class(ClientThread), pointer :: i_client

      ! An empty bundle carries no geom to read against.
      call ESMF_FieldBundleGet(bundle, fieldCount=field_count, _RC)
      _RETURN_UNLESS(field_count>0)

      call this%lgr%info("Reading restart: %a", trim(filename))
      geom = MAPL_FieldBundleGetGeom(bundle, _RC)
      allocate(reader, source=make_geom_pfio(metadata), _STAT)
      call reader%initialize(filename, geom, _RC)
      call reader%request_data_from_file(filename, bundle, _RC)
      i_client => get_client(MAPL_DEFAULT_INPUT_SERVER, _RC)
      call i_client%done_collective_prefetch(_RC)
      call i_client%wait_all(_RC)

      _RETURN(_SUCCESS)
   end subroutine read_bundle_

   ! Build the restart-eligible flattened bundle for a given state.
   ! Shared by RestartHandler%write/%read (netCDF path) and by the
   ! in-memory checkpoint write/read (OuterMetaComponent), so both
   ! paths use identical field-selection semantics:
   !  - write (is_write=.true.): drop fields that are not
   !    ESMF_FIELDSTATUS_COMPLETE.
   !  - read (is_write=.false.): drop fields marked RESTART_SKIP.
   subroutine get_restart_bundle(state, is_write, bundle, rc)
      type(ESMF_State), intent(in) :: state
      logical, intent(in) :: is_write
      type(ESMF_FieldBundle), intent(out) :: bundle
      integer, optional, intent(out) :: rc

      integer :: status

      call MAPL_StateGet(state, bundle, _RC)
      if (is_write) then
         call MAPL_FieldBundleFilter(bundle, IncompletePredicate(), _RC)
      else
         call MAPL_FieldBundleFilter(bundle, SkipRestartPredicate(), _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine get_restart_bundle

   ! Mark the fields missing from the file (metadata) as bootstrapped (not
   ! restarted; they keep their initial values) and remove them from the read
   ! bundle. A missing field is an error unless bootstrap is set.
   subroutine bootstrap_missing_fields_(this, bundle, filename, metadata, bootstrap, rc)
      class(RestartHandler), intent(in) :: this
      type(ESMF_FieldBundle), intent(inout) :: bundle
      character(len=*), intent(in) :: filename
      type(FileMetaData), intent(in) :: metadata
      logical, intent(in) :: bootstrap
      integer, optional, intent(out) :: rc

      type(MissingFieldPredicate) :: predicate
      integer :: status

      predicate%metadata = metadata
      predicate%filename = filename
      predicate%bootstrap = bootstrap
      predicate%lgr => this%lgr
      call MAPL_FieldBundleFilter(bundle, predicate, _RC)

      _RETURN(_SUCCESS)
   end subroutine bootstrap_missing_fields_

   function remove_missing_field_(this, field, rc) result(remove)
      class(MissingFieldPredicate), intent(in) :: this
      type(ESMF_Field), intent(in) :: field
      integer, optional, intent(out) :: rc
      logical :: remove

      character(len=ESMF_MAXSTR) :: field_name
      type(ESMF_Info) :: info
      integer :: status

      call ESMF_FieldGet(field, name=field_name, _RC)
      remove = .not. this%metadata%has_variable(trim(field_name), _RC)
      _RETURN_UNLESS(remove)

      _ASSERT(this%bootstrap, "Variable " // trim(field_name) // " not found in restart file " // this%filename)
      call this%lgr%warning("Bootstrapping %a: not found in restart file %a", trim(field_name), this%filename)
      call ESMF_InfoGetFromHost(field, info, _RC)
      call FieldInfoSetInternal(info, bootstrapped=.true., _RC)

      _RETURN(_SUCCESS)
   end function remove_missing_field_

   function remove_skip_restart_(this, field, rc) result(remove)
      class(SkipRestartPredicate), intent(in) :: this
      type(ESMF_Field), intent(in) :: field
      integer, optional, intent(out) :: rc
      logical :: remove

      type(ESMF_Info) :: info
      type(RestartMode) :: restart_mode
      integer :: alias_id, status

      call ESMF_InfoGetFromHost(field, info, _RC)
      call ESMF_NamedAliasGet(field, id=alias_id, _RC)
      call FieldInfoGetInternal(info, alias_id, restart_mode, _RC)
      remove = (restart_mode == RESTART_SKIP)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(this)
   end function remove_skip_restart_

   function remove_incomplete_(this, field, rc) result(remove)
      class(IncompletePredicate), intent(in) :: this
      type(ESMF_Field), intent(in) :: field
      integer, optional, intent(out) :: rc
      logical :: remove

      type(ESMF_FieldStatus_Flag) :: field_status
      integer :: status

      call ESMF_FieldGet(field, status=field_status, _RC)
      remove = (field_status /= ESMF_FIELDSTATUS_COMPLETE)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(this)
   end function remove_incomplete_

end module mapl_RestartHandler_mod
