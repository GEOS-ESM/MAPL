#include "MAPL.h"

!------------------------------------------------------------------------------
! CallbackRegistrationLoader: reads a callback registration file (an
! ESMF HConfig mapping of interface name -> interface entry) and
! registers every entry into CallbackInterfaceRegistry, via
! load_callback_registration_file(path, found, rc).
! load_configured_callback_registration_file(mapl_hconfig, rc) takes the
! path from the mapl: key callback_interfaces, defaulting to
! ./callback_interfaces.yaml; only a configured path must exist.
!
! A missing file is not an error: found is set .false., rc is
! success, and the registry is marked "no file" (see
! mark_callback_registry_no_file) so a later lookup against an empty
! registry can tell that case apart from a file that loaded with no
! entries. A file that loads records its path and CRC-32 in the
! registry (mark_callback_registry_file_loaded) for the startup report.
! A found file is validated entry by entry: every entry is
! built (every declare_* call on a fresh CallbackInterface) before any
! entry is registered, so one bad entry leaves the registry untouched
! for the whole file. Loading stops at the first invalid entry.
!
! The "no file" and "file loaded" marks clear each other, so after a
! second call only the latest outcome is recorded. A found file that
! fails to load changes neither mark.
!
! An unknown key at any level (entry, argument, method-argument option
! map, attribute, call scalar, rule) is a load error naming the file,
! the interface and the offending key. Most other validation (legal
! names, weight consistency, rule legality, ...) is already done by
! the declare_* calls on CallbackInterface itself; this module does
! not repeat those checks, it only adds file and interface context: a
! failed declare_* call already raised one message (no file context),
! and this module raises a second one naming the file and interface,
! so every failure names both without this module re-deriving the
! content of the first message.
!
! Arguments are declared in two passes so that a weight_for argument
! may appear before or after the argument it weights in the file: pass
! one declares every argument without weight_for, pass two declares
! every argument with weight_for (which needs its target already
! declared).
!
! A rule trigger value (when: {attribute: value}) is passed to
! declare_rule as its YAML source text, unchanged, with one exception.
! A logical attribute value is normalized to the literal lowercase
! word declare_rule expects, because the HConfig bool tag can come
! from several spellings (yes/no/True/on/...), not just true/false. A
! canonical textual form for numeric comparison at rule-matching time
! (not yet built) is left for whoever builds that; it is not decided
! here.
!------------------------------------------------------------------------------
module mapl_CallbackRegistrationLoader_mod
   use mapl_CallbackInterface_mod, only: CallbackInterface, make_CallbackInterface
   use mapl_CallbackInterfaceRegistry_mod, only: register_callback_interface
   use mapl_CallbackInterfaceRegistry_mod, only: mark_callback_registry_no_file
   use mapl_CallbackInterfaceRegistry_mod, only: mark_callback_registry_file_loaded
   use mapl_CallbackInterfaceRegistry_mod, only: list_callback_interface_names
   use mapl_CallbackInterfaceId_mod, only: CallbackInterfaceId
   use mapl_CallbackValueType_mod, only: CallbackValueType
   use mapl_CallbackValueType_mod, only: CALLBACK_VALUE_INTEGER
   use mapl_CallbackValueType_mod, only: CALLBACK_VALUE_REAL
   use mapl_CallbackValueType_mod, only: CALLBACK_VALUE_LOGICAL
   use mapl_CallbackValueType_mod, only: CALLBACK_VALUE_STRING
   use ESMF, only: ESMF_HConfig, ESMF_HConfigCreate, ESMF_HConfigDestroy
   use ESMF, only: ESMF_HConfigIsDefined, ESMF_HConfigCreateAt, ESMF_HConfigCreateAtMapVal
   use ESMF, only: ESMF_HConfigIter, ESMF_HConfigIterBegin, ESMF_HConfigIterEnd
   use ESMF, only: ESMF_HConfigIterLoop, ESMF_HConfigAsStringMapKey, ESMF_HConfigGetSize
   use ESMF, only: ESMF_HConfigIsScalar
   use ESMF, only: ESMF_HConfigAsString, ESMF_HConfigAsI4
   use, intrinsic :: iso_fortran_env, only: INT32
   use mapl_CRC32_mod, only: CRC32File, CRC32Hex
   use mapl_ErrorHandling_mod
   implicit none(type, external)
   private

   public :: load_callback_registration_file
   public :: load_configured_callback_registration_file

   ! gfortran: undefined reference at link if private and used by a submodule.
   public :: check_no_unknown_keys
   public :: require_key
   public :: parse_value_type

   ! Key in the framework (mapl:) configuration naming the registration file.
   character(*), parameter :: CALLBACK_INTERFACES_KEY = 'callback_interfaces'
   character(*), parameter :: DEFAULT_CALLBACK_INTERFACES_PATH = './callback_interfaces.yaml'

   ! The core-schema bool tag ESMF_HConfigGetTag reports for a scalar
   ! spelled as a YAML bool (yes/no/True/on/...). Not public from
   ! ESMF_HConfigUtilities, so the literal tag string is repeated here.
   character(*), parameter :: TAG_BOOL = 'tag:yaml.org,2002:bool'

   integer, parameter :: MAX_KEY_LEN = 13
   character(MAX_KEY_LEN), parameter :: ENTRY_LEGAL_KEYS(8) = [ &
        'version      ', 'summary      ', 'description  ', 'arguments    ', &
        'methods      ', 'attributes   ', 'call_scalars ', 'rules        ']
   character(MAX_KEY_LEN), parameter :: ARGUMENT_LEGAL_KEYS(7) = [ &
        'kind         ', 'dims         ', 'optional     ', 'extensive    ', &
        'weight_for   ', 'units        ', 'description  ']
   character(MAX_KEY_LEN), parameter :: METHOD_ARG_LEGAL_KEYS(2) = [ &
        'access       ', 'put_flavour  ']
   character(MAX_KEY_LEN), parameter :: ATTRIBUTE_LEGAL_KEYS(7) = [ &
        'type         ', 'scope        ', 'host_argument', 'required     ', &
        'default      ', 'allowed      ', 'description  ']
   character(MAX_KEY_LEN), parameter :: CALL_SCALAR_LEGAL_KEYS(3) = [ &
        'type         ', 'written_by   ', 'description  ']
   character(MAX_KEY_LEN), parameter :: RULE_LEGAL_KEYS(2) = [ &
        'when         ', 'requires     ']

   ! Legal values for fields whose value is checked against a fixed
   ! set rather than against a key list, quoted verbatim into "unknown
   ! ..." error messages.
   character(*), parameter :: KIND_LEGAL_VALUES = 'field, bundle, state'
   character(*), parameter :: ACCESS_LEGAL_VALUES = 'in, out, inout'
   character(*), parameter :: SCOPE_LEGAL_VALUES = 'member, state'
   character(*), parameter :: VALUE_TYPE_LEGAL_VALUES = &
        'integer, real, logical, string (optionally prefixed with "list of ")'
   character(*), parameter :: CALL_SCALAR_TYPE_LEGAL_VALUES = &
        'integer, real, logical, string (lists are not supported)'
   character(*), parameter :: WRITER_LEGAL_VALUES = 'invoker, handler'

   ! One entry built from the file, kept until every entry in the file
   ! has built clean, so nothing is registered until then.
   type :: NamedCallbackInterface
      character(:), allocatable :: name
      type(CallbackInterface) :: iface
   end type NamedCallbackInterface

   interface
      module subroutine load_arguments(entry_cfg, iface, path, iface_name, rc)
         type(ESMF_HConfig), intent(in) :: entry_cfg
         type(CallbackInterface), intent(inout) :: iface
         character(*), intent(in) :: path, iface_name
         integer, optional, intent(out) :: rc
      end subroutine load_arguments

      module subroutine load_methods(entry_cfg, iface, path, iface_name, rc)
         type(ESMF_HConfig), intent(in) :: entry_cfg
         type(CallbackInterface), intent(inout) :: iface
         character(*), intent(in) :: path, iface_name
         integer, optional, intent(out) :: rc
      end subroutine load_methods

      module subroutine load_attributes(entry_cfg, iface, path, iface_name, rc)
         type(ESMF_HConfig), intent(in) :: entry_cfg
         type(CallbackInterface), intent(inout) :: iface
         character(*), intent(in) :: path, iface_name
         integer, optional, intent(out) :: rc
      end subroutine load_attributes

      module subroutine load_call_scalars(entry_cfg, iface, path, &
           iface_name, rc)
         type(ESMF_HConfig), intent(in) :: entry_cfg
         type(CallbackInterface), intent(inout) :: iface
         character(*), intent(in) :: path, iface_name
         integer, optional, intent(out) :: rc
      end subroutine load_call_scalars

      module subroutine load_rules(entry_cfg, iface, path, iface_name, rc)
         type(ESMF_HConfig), intent(in) :: entry_cfg
         type(CallbackInterface), intent(inout) :: iface
         character(*), intent(in) :: path, iface_name
         integer, optional, intent(out) :: rc
      end subroutine load_rules
   end interface

contains

   ! Loads path (an ESMF HConfig mapping of interface name -> entry). A
   ! missing file sets found .false., marks the registry "no file" (see
   ! mark_callback_registry_no_file), and returns success - not an
   ! error. A file that loads records its path and CRC-32 (see
   ! mark_callback_registry_file_loaded). Existence is checked with
   ! inquire before parsing, so a file that exists but fails to parse is
   ! a real error naming the file, never mistaken for "no file". A found
   ! file is validated whole before anything is registered; loading
   ! stops at the first invalid entry and nothing from the file is
   ! registered.
   subroutine load_callback_registration_file(path, found, rc)
      character(*), intent(in) :: path
      logical, intent(out) :: found
      integer, optional, intent(out) :: rc

      type(ESMF_HConfig) :: file_hconfig
      integer :: status
      integer(INT32) :: crc

      inquire(file=path, exist=found)
      if (.not. found) then
         call mark_callback_registry_no_file()
         _RETURN(_SUCCESS)
      end if

      file_hconfig = ESMF_HConfigCreate(filename=path, rc=status)
      if (status /= 0) then
         _FAIL(trim(path) // ': could not parse YAML')
      end if

      call process_all_entries(path, file_hconfig, _RC)
      call ESMF_HConfigDestroy(file_hconfig, _RC)

      crc = CRC32File(path, _RC)
      call mark_callback_registry_file_loaded(path, CRC32Hex(crc))

      _RETURN(_SUCCESS)
   end subroutine load_callback_registration_file

   ! Loads the file named by CALLBACK_INTERFACES_KEY in mapl_hconfig (the
   ! framework's mapl: section). A configured file that does not exist is
   ! an error. With no key, DEFAULT_CALLBACK_INTERFACES_PATH is loaded and
   ! may be missing (see load_callback_registration_file).
   subroutine load_configured_callback_registration_file(mapl_hconfig, rc)
      type(ESMF_HConfig), intent(in) :: mapl_hconfig
      integer, optional, intent(out) :: rc

      character(:), allocatable :: path, msg
      logical :: has_key, is_scalar, found
      integer :: status

      has_key = ESMF_HConfigIsDefined(mapl_hconfig, keyString=CALLBACK_INTERFACES_KEY, _RC)
      if (.not. has_key) then
         call load_callback_registration_file(DEFAULT_CALLBACK_INTERFACES_PATH, found, _RC)
         _RETURN(_SUCCESS)
      end if

      is_scalar = ESMF_HConfigIsScalar(mapl_hconfig, keyString=CALLBACK_INTERFACES_KEY, _RC)
      _ASSERT(is_scalar, 'mapl: ' // CALLBACK_INTERFACES_KEY // ' must be a file path')
      path = ESMF_HConfigAsString(mapl_hconfig, keyString=CALLBACK_INTERFACES_KEY, _RC)

      inquire(file=path, exist=found)
      msg = 'Callback registration file not found at configured path (mapl: ' // &
           CALLBACK_INTERFACES_KEY // '): "' // path // '"'
      _ASSERT(found, msg)

      call load_callback_registration_file(path, found, _RC)

      _RETURN(_SUCCESS)
   end subroutine load_configured_callback_registration_file

   ! Builds every entry (none registered yet); only once every entry
   ! has built clean are all of them registered.
   subroutine process_all_entries(path, file_hconfig, rc)
      character(*), intent(in) :: path
      type(ESMF_HConfig), intent(in) :: file_hconfig
      integer, optional, intent(out) :: rc

      type(NamedCallbackInterface), allocatable :: built(:)
      type(ESMF_HConfigIter) :: iter, b, e
      type(ESMF_HConfig) :: entry_cfg
      type(CallbackInterface) :: iface
      type(CallbackInterfaceId) :: id
      character(:), allocatable :: iface_name, msg
      character(:), allocatable :: already_registered(:)
      integer :: status, i, j, n

      ! Allocated to its final size up front and filled by index below,
      ! rather than appended to with built = [built, ...], which would
      ! deep-copy every already-built CallbackInterface (each carrying
      ! its own gFTL-backed maps) on every new entry.
      n = ESMF_HConfigGetSize(file_hconfig, _RC)
      allocate(built(n))

      b = ESMF_HConfigIterBegin(file_hconfig, _RC)
      e = ESMF_HConfigIterEnd(file_hconfig, _RC)
      iter = b
      i = 0
      do while (ESMF_HConfigIterLoop(iter, b, e, rc=status))
         _VERIFY(status)
         i = i + 1
         iface_name = ESMF_HConfigAsStringMapKey(iter, _RC)

         msg = trim(path) // ': interface ' // iface_name // &
              ': name must not contain "/"'
         _ASSERT(index(iface_name, '/') == 0, msg)

         entry_cfg = ESMF_HConfigCreateAtMapVal(iter, _RC)
         iface = build_one_interface(path, iface_name, entry_cfg, _RC)
         call ESMF_HConfigDestroy(entry_cfg, _RC)

         built(i) = NamedCallbackInterface(iface_name, iface)
      end do

      ! Every name this file would register is checked against the
      ! registry, and against the other names from this same file,
      ! before anything is registered - so a name already registered
      ! in code, or duplicated within this file, cannot register some
      ! of the interfaces in this file and leave the rest out. A frozen
      ! registry is not checked here: nothing has registered yet at
      ! this point, so the registration loop below still rejects every
      ! entry, all or nothing, the first time it calls
      ! register_callback_interface.
      already_registered = list_callback_interface_names()
      do i = 1, size(built)
         do j = 1, size(already_registered)
            if (trim(already_registered(j)) == built(i)%name) then
               msg = trim(path) // ': interface ' // built(i)%name // &
                    ': already registered'
               _FAIL(msg)
            end if
         end do
         do j = 1, i - 1
            if (built(j)%name == built(i)%name) then
               msg = trim(path) // ': interface ' // built(i)%name // &
                    ': declared more than once in this file'
               _FAIL(msg)
            end if
         end do
      end do

      do i = 1, size(built)
         call register_callback_interface(built(i)%name, built(i)%iface, &
              id, status)
         if (status /= 0) then
            msg = trim(path) // ': interface ' // built(i)%name // &
                 ': could not register interface'
            _FAIL(msg)
         end if
      end do

      _RETURN(_SUCCESS)
   end subroutine process_all_entries

   function build_one_interface(path, iface_name, entry_cfg, rc) &
        result(iface)
      character(*), intent(in) :: path
      character(*), intent(in) :: iface_name
      type(ESMF_HConfig), intent(in) :: entry_cfg
      integer, optional, intent(out) :: rc
      type(CallbackInterface) :: iface

      character(:), allocatable :: summary, description, msg
      logical :: has_description
      integer :: version, status

      call check_no_unknown_keys(entry_cfg, ENTRY_LEGAL_KEYS, path, &
           iface_name, 'entry', _RC)

      call require_key(entry_cfg, 'version', path, iface_name, _RC)
      version = ESMF_HConfigAsI4(entry_cfg, keyString='version', _RC)

      call require_key(entry_cfg, 'summary', path, iface_name, _RC)
      summary = ESMF_HConfigAsString(entry_cfg, keyString='summary', _RC)

      has_description = ESMF_HConfigIsDefined(entry_cfg, &
           keyString='description', _RC)
      if (has_description) then
         description = ESMF_HConfigAsString(entry_cfg, &
              keyString='description', _RC)
      end if

      iface = make_CallbackInterface(version, summary, &
           description=description, rc=status)
      if (status /= 0) then
         msg = trim(path) // ': interface ' // iface_name // &
              ': could not build interface'
         _FAIL(msg)
      end if

      call load_arguments(entry_cfg, iface, path, iface_name, _RC)

      call load_methods(entry_cfg, iface, path, iface_name, _RC)

      call load_attributes(entry_cfg, iface, path, iface_name, _RC)

      call load_call_scalars(entry_cfg, iface, path, iface_name, _RC)

      call load_rules(entry_cfg, iface, path, iface_name, _RC)

      _RETURN(_SUCCESS)
   end function build_one_interface

   ! Fails (one message naming the file, interface and key) unless
   ! hconfig is a mapping holding no key outside legal_keys.
   subroutine check_no_unknown_keys(hconfig, legal_keys, path, iface_name, &
        context, rc)
      type(ESMF_HConfig), intent(in) :: hconfig
      character(*), intent(in) :: legal_keys(:)
      character(*), intent(in) :: path
      character(*), intent(in) :: iface_name
      character(*), intent(in) :: context
      integer, optional, intent(out) :: rc

      type(ESMF_HConfigIter) :: iter, b, e
      character(:), allocatable :: key, msg
      logical :: is_legal
      integer :: status, i

      b = ESMF_HConfigIterBegin(hconfig, _RC)
      e = ESMF_HConfigIterEnd(hconfig, _RC)
      iter = b
      do while (ESMF_HConfigIterLoop(iter, b, e, rc=status))
         _VERIFY(status)
         key = ESMF_HConfigAsStringMapKey(iter, _RC)

         is_legal = .false.
         do i = 1, size(legal_keys)
            if (trim(legal_keys(i)) == key) is_legal = .true.
         end do

         if (.not. is_legal) then
            msg = trim(path) // ': interface ' // iface_name // ': ' // &
                 context // ': unknown key ' // key // &
                 '; legal keys: ' // join_keys(legal_keys)
            _FAIL(msg)
         end if
      end do

      _RETURN(_SUCCESS)
   end subroutine check_no_unknown_keys

   ! Joins a legal_keys array (trimming the padding of each entry) into
   ! one comma-separated string, for an error message.
   function join_keys(legal_keys) result(joined)
      character(*), intent(in) :: legal_keys(:)
      character(:), allocatable :: joined

      integer :: i

      joined = ''
      do i = 1, size(legal_keys)
         if (i > 1) joined = joined // ', '
         joined = joined // trim(legal_keys(i))
      end do
   end function join_keys

   ! Fails (naming the file, interface and key, plus context when given,
   ! e.g. which argument/method/attribute/call scalar/rule) unless key
   ! is defined on hconfig.
   subroutine require_key(hconfig, key, path, iface_name, rc, context)
      type(ESMF_HConfig), intent(in) :: hconfig
      character(*), intent(in) :: key
      character(*), intent(in) :: path
      character(*), intent(in) :: iface_name
      integer, optional, intent(out) :: rc
      character(*), optional, intent(in) :: context

      character(:), allocatable :: msg, where
      logical :: present_
      integer :: status

      present_ = ESMF_HConfigIsDefined(hconfig, keyString=key, _RC)
      where = ''
      if (present(context)) where = ': ' // context
      msg = trim(path) // ': interface ' // iface_name // where // &
           ': missing required key ' // key
      _ASSERT(present_, msg)

      _RETURN(_SUCCESS)
   end subroutine require_key

   ! type (integer|real|logical|string, optionally "list of <type>") and
   ! legal is .false. for anything else.
   subroutine parse_value_type(type_text, value_type, is_list, legal)
      character(*), intent(in) :: type_text
      type(CallbackValueType), intent(out) :: value_type
      logical, intent(out) :: is_list
      logical, intent(out) :: legal

      character(:), allocatable :: base
      character(*), parameter :: LIST_PREFIX = 'list of '

      legal = .true.
      is_list = .false.
      base = trim(type_text)
      if (len(base) > len(LIST_PREFIX)) then
         if (base(1:len(LIST_PREFIX)) == LIST_PREFIX) then
            is_list = .true.
            base = trim(base(len(LIST_PREFIX) + 1:))
         end if
      end if

      select case (base)
      case ('integer')
         value_type = CALLBACK_VALUE_INTEGER
      case ('real')
         value_type = CALLBACK_VALUE_REAL
      case ('logical')
         value_type = CALLBACK_VALUE_LOGICAL
      case ('string')
         value_type = CALLBACK_VALUE_STRING
      case default
         legal = .false.
      end select
   end subroutine parse_value_type

end module mapl_CallbackRegistrationLoader_mod
