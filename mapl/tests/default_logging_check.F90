! Runs MaplFramework%initialize with no pflogger_cfg_file and checks the
! default logging configuration compiled in from default_logging.yaml.
! Its own program, not a pFUnit test: the pFUnit driver has already
! initialized MAPL, and a second initialize in one process would register
! its servers and vertical-grid factories twice. Run on two ranks.
!
! Command line arguments:
!   1: the path of default_logging.yaml, which must equal the compiled-in text.
!   2: `default`, or a level name passed to initialize as `level_name`.
program default_logging_check
   use mapl_MaplFramework_mod, only: MaplFramework
   use mapl_DefaultLogging_mod, only: DEFAULT_LOGGING_YAML
   use mapl_FieldDictionaryConfig_mod, only: FIELD_DICTIONARY_LOGGER_NAME
   use pflogger, only: logging, Logger, AbstractHandler, name_to_level, &
        INFO, WARNING
   use esmf
   use mpi
   implicit none(type, external)

   character(*), parameter :: LOG_FILE = 'warnings_and_errors.log'
   character(*), parameter :: FIELD_MARKER = 'field-dictionary-marker'
   character(*), parameter :: OTHER_MARKER = 'other-logger-marker'

   type(MaplFramework) :: framework
   type(ESMF_HConfig) :: hconfig
   class(Logger), pointer :: root, lgr
   class(AbstractHandler), pointer :: console, file_handler
   character(len=512) :: yaml_path, level_arg
   integer :: rank, size_, expected_level, status

   call get_command_argument(1, yaml_path)
   call get_command_argument(2, level_arg)

   call ESMF_Initialize(rc=status, &
        defaultDefaultCalKind=ESMF_CALKIND_GREGORIAN)
   if (status /= 0) error stop 'default_logging_check: ESMF_Initialize failed'
   call MPI_Comm_rank(MPI_COMM_WORLD, rank, status)
   call MPI_Comm_size(MPI_COMM_WORLD, size_, status)
   if (size_ /= 2) error stop 'default_logging_check: needs two ranks'

   call check_embedded_text(trim(yaml_path))

   ! The log file is appended to, so start from none.
   if (rank == 0) call remove_log_file()
   call MPI_Barrier(MPI_COMM_WORLD, status)

   hconfig = ESMF_HConfigCreate(content='{mapl: {}}', rc=status)
   if (status /= 0) error stop 'default_logging_check: bad configuration'
   if (trim(level_arg) == 'default') then
      call framework%initialize(hconfig=hconfig, rc=status)
   else
      call framework%initialize(hconfig=hconfig, level_name=trim(level_arg), &
           rc=status)
   end if
   if (status /= 0) error stop 'default_logging_check: initialize failed'

   ! Rank 0 shows the requested level; the other ranks only warnings.
   if (rank /= 0) then
      expected_level = WARNING
   else if (trim(level_arg) == 'default') then
      expected_level = INFO
   else
      expected_level = name_to_level(trim(level_arg))
   end if

   root => logging%get_logger()
   console => logging%get_handler('console')
   file_handler => logging%get_handler('warnings_and_errors')
   if (.not. associated(console)) error stop 'no console handler'
   if (.not. associated(file_handler)) error stop 'no file handler'
   if (root%get_level() /= expected_level) error stop 'wrong root level'
   if (console%get_level() /= expected_level) error stop 'wrong console level'
   if (file_handler%get_level() /= WARNING) error stop 'wrong file level'

   lgr => logging%get_logger(FIELD_DICTIONARY_LOGGER_NAME)
   call lgr%warning(FIELD_MARKER)
   lgr => logging%get_logger('MAPL.other')
   call lgr%warning(OTHER_MARKER)

   ! Finalizing closes the log file, so every line has been written.
   call framework%finalize(rc=status)
   if (status /= 0) error stop 'default_logging_check: finalize failed'
   call MPI_Barrier(MPI_COMM_WORLD, status)

   if (rank == 0) then
      ! Only rank 0 logs field-dictionary warnings; every rank logs the other.
      if (count_in_log_file(FIELD_MARKER) /= 1) &
           error stop 'field-dictionary warning not logged once'
      if (count_in_log_file(OTHER_MARKER) /= size_) &
           error stop 'other warning not logged by every rank'
   end if

   call ESMF_Finalize(rc=status)

contains

   subroutine check_embedded_text(path)
      character(*), intent(in) :: path

      character(:), allocatable :: text
      integer :: unit, length, iostat

      open(newunit=unit, file=path, access='stream', form='unformatted', &
           status='old', action='read', iostat=iostat)
      if (iostat /= 0) error stop 'cannot open default_logging.yaml'
      inquire(unit=unit, size=length)
      allocate(character(length) :: text)
      read(unit) text
      close(unit)

      if (len(text) /= len(DEFAULT_LOGGING_YAML) .or. &
           text /= DEFAULT_LOGGING_YAML) &
           error stop 'compiled-in text differs from default_logging.yaml'
   end subroutine check_embedded_text

   subroutine remove_log_file()
      integer :: unit

      open(newunit=unit, file=LOG_FILE, status='unknown')
      close(unit, status='delete')
   end subroutine remove_log_file

   integer function count_in_log_file(marker) result(n)
      character(*), intent(in) :: marker

      character(len=1024) :: line
      integer :: unit, iostat

      n = 0
      open(newunit=unit, file=LOG_FILE, status='old', action='read', &
           iostat=iostat)
      if (iostat /= 0) error stop 'no warnings_and_errors.log'
      do
         read(unit, '(a)', iostat=iostat) line
         if (iostat /= 0) exit
         if (index(line, marker) > 0) n = n + 1
      end do
      close(unit)
   end function count_in_log_file

end program default_logging_check
