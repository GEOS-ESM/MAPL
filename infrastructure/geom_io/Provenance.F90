#include "MAPL.h"

! Job-provenance: the flat key/value map under the `app_provenance`
! key of a component hconfig, written as global attributes of the NetCDF files
! (checkpoints and History collections) that MAPL produces.
module mapl_Provenance_mod

   use esmf
   use mapl_ErrorHandling_mod
   use pfio, only: Attribute, StringAttributeMap, StringAttributeMapIterator, FileMetadata
   use, intrinsic :: iso_fortran_env, only: INT32, INT64, REAL64

   implicit none(type,external)
   private

   public :: PROVENANCE_KEY
   public :: resolve_provenance
   public :: resolve_component_provenance
   public :: get_provenance
   public :: add_provenance

   character(*), parameter :: PROVENANCE_KEY = 'app_provenance'
   character(*), parameter :: KEY_FILE = 'file'
   character(*), parameter :: KEY_ATTRIBUTES = 'attributes'

   character(*), parameter :: TAG_INT = 'tag:yaml.org,2002:int'
   character(*), parameter :: TAG_FLOAT = 'tag:yaml.org,2002:float'
   character(*), parameter :: TAG_BOOL = 'tag:yaml.org,2002:bool'
   character(*), parameter :: TAG_NULL = 'tag:yaml.org,2002:null'
   integer, parameter :: MAX_VALUE_LENGTH = 256
   integer, parameter :: MAX_LIST_SIZE = 256
   integer(kind=INT64), parameter :: MAX_INT32 = int(huge(1_INT32), INT64)
   integer(kind=INT64), parameter :: MIN_INT32 = -MAX_INT32 - 1_INT64

contains

   ! Builds the flat key/value map from an provenance section of the
   ! form {file: <flat yaml file>, attributes: {...}}. At least one entry is
   ! required; inline attributes override pairs read from the file.
   function resolve_provenance(section, rc) result(flat)
      type(ESMF_HConfig) :: flat
      type(ESMF_HConfig), intent(in) :: section
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: is_map, has_file, has_attributes, file_exists
      character(:), allocatable :: filename, key
      type(ESMF_HConfig) :: file_cfg, attributes_cfg
      type(ESMF_HConfigIter) :: iter, iter_begin, iter_end

      is_map = ESMF_HConfigIsMap(section, _RC)
      _ASSERT(is_map, "'" // PROVENANCE_KEY // "' must be a mapping with 'file' and/or 'attributes'")

      iter_begin = ESMF_HConfigIterBegin(section, _RC)
      iter_end = ESMF_HConfigIterEnd(section, _RC)
      iter = iter_begin
      do while (ESMF_HConfigIterLoop(iter, iter_begin, iter_end, rc=status))
         _VERIFY(status)
         key = ESMF_HConfigAsStringMapKey(iter, _RC)
         _ASSERT(key == KEY_FILE .or. key == KEY_ATTRIBUTES, "unknown '" // PROVENANCE_KEY // "' entry '" // key // "'")
      end do

      has_file = ESMF_HConfigIsDefined(section, keyString=KEY_FILE, _RC)
      has_attributes = ESMF_HConfigIsDefined(section, keyString=KEY_ATTRIBUTES, _RC)
      _ASSERT(has_file .or. has_attributes, "'" // PROVENANCE_KEY // "' needs 'file' and/or 'attributes'")

      flat = ESMF_HConfigCreate(content='{}', _RC)

      if (has_attributes) then
         attributes_cfg = ESMF_HConfigCreateAt(section, keyString=KEY_ATTRIBUTES, _RC)
         call add_new_pairs_(flat, attributes_cfg, source=KEY_ATTRIBUTES, _RC)
         call ESMF_HConfigDestroy(attributes_cfg, _RC)
      end if

      if (has_file) then
         filename = ESMF_HConfigAsString(section, keyString=KEY_FILE, _RC)
         inquire(file=filename, exist=file_exists)
         _ASSERT(file_exists, "'" // PROVENANCE_KEY // "' file '" // filename // "' does not exist")
         file_cfg = ESMF_HConfigCreate(filename=filename, _RC)
         call add_new_pairs_(flat, file_cfg, source=filename, _RC)
         call ESMF_HConfigDestroy(file_cfg, _RC)
      end if

      _RETURN(_SUCCESS)
   end function resolve_provenance

   ! Replaces the provenance section of hconfig, as written in the component's
   ! own yaml, with its flat map. Pairs of the parent's flat map that the
   ! section does not set are added, so the component's own keys win.
   subroutine resolve_component_provenance(hconfig, parent_hconfig, rc)
      type(ESMF_HConfig), intent(inout) :: hconfig
      type(ESMF_HConfig), optional, intent(in) :: parent_hconfig
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: has_own, has_inherited
      type(ESMF_HConfig) :: section, flat, inherited

      has_own = ESMF_HConfigIsDefined(hconfig, keyString=PROVENANCE_KEY, _RC)
      _RETURN_UNLESS(has_own)

      section = ESMF_HConfigCreateAt(hconfig, keyString=PROVENANCE_KEY, _RC)
      flat = resolve_provenance(section, _RC)
      call ESMF_HConfigDestroy(section, _RC)

      if (present(parent_hconfig)) then
         has_inherited = ESMF_HConfigIsDefined(parent_hconfig, keyString=PROVENANCE_KEY, _RC)
         if (has_inherited) then
            inherited = ESMF_HConfigCreateAt(parent_hconfig, keyString=PROVENANCE_KEY, _RC)
            call add_new_pairs_(flat, inherited, source='inherited map', _RC)
            call ESMF_HConfigDestroy(inherited, _RC)
         end if
      end if

      call ESMF_HConfigRemove(hconfig, keyString=PROVENANCE_KEY, _RC)
      call ESMF_HConfigAdd(hconfig, content=flat, addKeyString=PROVENANCE_KEY, _RC)

      _RETURN(_SUCCESS)
   end subroutine resolve_component_provenance

   ! Copies the pairs of source_cfg into flat, skipping keys flat already has.
   subroutine add_new_pairs_(flat, source_cfg, source, rc)
      type(ESMF_HConfig), intent(inout) :: flat
      type(ESMF_HConfig), intent(in) :: source_cfg
      character(*), intent(in) :: source
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: is_map, is_defined
      character(:), allocatable :: key
      type(ESMF_HConfig) :: val
      type(ESMF_HConfigIter) :: iter, iter_begin, iter_end

      is_map = ESMF_HConfigIsMap(source_cfg, _RC)
      _ASSERT(is_map, "'" // PROVENANCE_KEY // "' " // source // " must be a mapping of key/value pairs")

      iter_begin = ESMF_HConfigIterBegin(source_cfg, _RC)
      iter_end = ESMF_HConfigIterEnd(source_cfg, _RC)
      iter = iter_begin
      do while (ESMF_HConfigIterLoop(iter, iter_begin, iter_end, rc=status))
         _VERIFY(status)
         key = ESMF_HConfigAsStringMapKey(iter, _RC)
         call validate_pair_(iter, key, source, _RC)
         is_defined = ESMF_HConfigIsDefined(flat, keyString=key, _RC)
         if (is_defined) cycle
         val = ESMF_HConfigCreateAtMapVal(iter, _RC)
         call ESMF_HConfigAdd(flat, content=val, addKeyString=key, _RC)
         call ESMF_HConfigDestroy(val, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine add_new_pairs_

   ! A key must be a CF-style name ([A-Za-z][A-Za-z0-9_]*); a leading
   ! underscore is reserved for NetCDF special attributes. A value is either a
   ! non-empty list of at most MAX_LIST_SIZE numbers, or a non-null scalar of at
   ! most MAX_VALUE_LENGTH characters without control characters.
   subroutine validate_pair_(iter, key, source, rc)
      type(ESMF_HConfigIter), intent(in) :: iter
      character(*), intent(in) :: key
      character(*), intent(in) :: source
      integer, optional, intent(out) :: rc

      integer :: status, i, code
      logical :: valid, is_scalar, is_sequence
      character(:), allocatable :: tag, value, prefix

      valid = len(key) > 0
      if (valid) valid = is_letter_(key(1:1))
      do i = 2, len(key)
         if (.not. valid) exit
         valid = is_letter_(key(i:i)) .or. is_digit_(key(i:i)) .or. key(i:i) == '_'
      end do
      _ASSERT(valid, "'" // PROVENANCE_KEY // "' key '" // key // "' in " // source // " is not a valid attribute name")

      prefix = "'" // PROVENANCE_KEY // "' value for '" // key // "' in " // source

      is_sequence = ESMF_HConfigIsSequenceMapVal(iter, _RC)
      if (is_sequence) then
         call validate_list_(iter, prefix, _RC)
         _RETURN(_SUCCESS)
      end if

      tag = ESMF_HConfigGetTagMapVal(iter, _RC)
      _ASSERT(tag /= TAG_NULL, prefix // " is null")

      is_scalar = ESMF_HConfigIsScalarMapVal(iter, _RC)
      _ASSERT(is_scalar, prefix // " must be a scalar or a list of numbers")

      value = ESMF_HConfigAsStringMapVal(iter, _RC)
      _ASSERT(len(value) <= MAX_VALUE_LENGTH, prefix // " is too long")
      do i = 1, len(value)
         code = iachar(value(i:i))
         _ASSERT(code >= 32 .and. code /= 127, prefix // " has a control character")
      end do

      _RETURN(_SUCCESS)
   end subroutine validate_pair_

   ! NetCDF writes 1-D numeric attributes but not arrays of strings.
   subroutine validate_list_(iter, prefix, rc)
      type(ESMF_HConfigIter), intent(in) :: iter
      character(*), intent(in) :: prefix
      integer, optional, intent(out) :: rc

      integer :: status, i, n
      logical :: is_scalar
      character(:), allocatable :: tag
      type(ESMF_HConfig) :: list

      list = ESMF_HConfigCreateAtMapVal(iter, _RC)
      n = ESMF_HConfigGetSize(list, _RC)
      _ASSERT(n > 0, prefix // " is an empty list")
      _ASSERT(n <= MAX_LIST_SIZE, prefix // " is too long a list")
      do i = 1, n
         is_scalar = ESMF_HConfigIsScalar(list, index=i, _RC)
         tag = ''
         if (is_scalar) tag = ESMF_HConfigGetTag(list, index=i, _RC)
         _ASSERT(tag == TAG_INT .or. tag == TAG_FLOAT, prefix // " must be a list of only integers or reals")
      end do
      call ESMF_HConfigDestroy(list, _RC)

      _RETURN(_SUCCESS)
   end subroutine validate_list_

   ! Integers become int32 (int64 if any is out of range); a list with any real
   ! becomes real64.
   function list_attribute_(iter, rc) result(attr)
      type(Attribute) :: attr
      type(ESMF_HConfigIter), intent(in) :: iter
      integer, optional, intent(out) :: rc

      integer :: status, i, n
      logical :: has_real
      character(:), allocatable :: tag
      type(ESMF_HConfig) :: list
      integer(kind=INT64), allocatable :: int_values(:)
      real(kind=REAL64), allocatable :: real_values(:)

      list = ESMF_HConfigCreateAtMapVal(iter, _RC)
      n = ESMF_HConfigGetSize(list, _RC)
      has_real = .false.
      do i = 1, n
         tag = ESMF_HConfigGetTag(list, index=i, _RC)
         has_real = has_real .or. tag == TAG_FLOAT
      end do

      if (has_real) then
         allocate(real_values(n))
         do i = 1, n
            real_values(i) = ESMF_HConfigAsR8(list, index=i, _RC)
         end do
         attr = Attribute(real_values)
      else
         allocate(int_values(n))
         do i = 1, n
            int_values(i) = ESMF_HConfigAsI8(list, index=i, _RC)
         end do
         if (all(int_values >= MIN_INT32 .and. int_values <= MAX_INT32)) then
            attr = Attribute(int(int_values, kind=INT32))
         else
            attr = Attribute(int_values)
         end if
      end if
      call ESMF_HConfigDestroy(list, _RC)

      _RETURN(_SUCCESS)
   end function list_attribute_

   logical function is_letter_(c)
      character(1), intent(in) :: c
      is_letter_ = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
   end function is_letter_

   logical function is_digit_(c)
      character(1), intent(in) :: c
      is_digit_ = c >= '0' .and. c <= '9'
   end function is_digit_

   ! Returns the provenance of hconfig as typed attributes (empty if
   ! the key is absent). YAML integers become int32 (int64 if out of range),
   ! floats real64, booleans the strings 'true'/'false'; every other scalar
   ! (including quoted numbers) is a string. Numeric lists become 1-D attributes.
   function get_provenance(hconfig, rc) result(attributes)
      type(StringAttributeMap) :: attributes
      type(ESMF_HConfig), intent(in) :: hconfig
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: has_key, is_map, is_sequence
      type(Attribute) :: list_attr
      type(ESMF_HConfig) :: metadata_cfg
      type(ESMF_HConfigIter) :: iter, iter_begin, iter_end
      character(:), allocatable :: key, tag, string_value
      logical :: logical_value
      integer(kind=INT64) :: int_value
      real(kind=REAL64) :: real_value

      has_key = ESMF_HConfigIsDefined(hconfig, keyString=PROVENANCE_KEY, _RC)
      _RETURN_UNLESS(has_key)

      metadata_cfg = ESMF_HConfigCreateAt(hconfig, keyString=PROVENANCE_KEY, _RC)
      is_map = ESMF_HConfigIsMap(metadata_cfg, _RC)
      _ASSERT(is_map, "'" // PROVENANCE_KEY // "' must be a mapping of key/value pairs")

      iter_begin = ESMF_HConfigIterBegin(metadata_cfg, _RC)
      iter_end = ESMF_HConfigIterEnd(metadata_cfg, _RC)
      iter = iter_begin
      do while (ESMF_HConfigIterLoop(iter, iter_begin, iter_end, rc=status))
         _VERIFY(status)
         key = ESMF_HConfigAsStringMapKey(iter, _RC)
         call validate_pair_(iter, key, PROVENANCE_KEY, _RC)

         is_sequence = ESMF_HConfigIsSequenceMapVal(iter, _RC)
         if (is_sequence) then
            list_attr = list_attribute_(iter, _RC)
            call attributes%insert(key, list_attr)
            cycle
         end if

         tag = ESMF_HConfigGetTagMapVal(iter, _RC)
         select case (tag)
         case (TAG_BOOL)
            ! NetCDF has no boolean type
            logical_value = ESMF_HConfigAsLogicalMapVal(iter, _RC)
            string_value = merge('true ', 'false', logical_value)
            call attributes%insert(key, Attribute(trim(string_value)))
         case (TAG_INT)
            int_value = ESMF_HConfigAsI8MapVal(iter, _RC)
            if (int_value >= MIN_INT32 .and. int_value <= MAX_INT32) then
               call attributes%insert(key, Attribute(int(int_value, kind=INT32)))
            else
               call attributes%insert(key, Attribute(int_value))
            end if
         case (TAG_FLOAT)
            real_value = ESMF_HConfigAsR8MapVal(iter, _RC)
            call attributes%insert(key, Attribute(real_value))
         case default
            string_value = ESMF_HConfigAsStringMapVal(iter, _RC)
            call attributes%insert(key, Attribute(string_value))
         end select
      end do

      call ESMF_HConfigDestroy(metadata_cfg, _RC)

      _RETURN(_SUCCESS)
   end function get_provenance

   ! Adds attributes as global attributes of metadata. A name that is
   ! already a global attribute (e.g. one set by the geom) is an error.
   subroutine add_provenance(metadata, attributes, rc)
      type(FileMetadata), intent(inout) :: metadata
      type(StringAttributeMap), target, intent(in) :: attributes
      integer, optional, intent(out) :: rc

      integer :: status
      type(StringAttributeMapIterator) :: iter
      character(:), pointer :: name
      type(Attribute), pointer :: attr
      character(:), allocatable :: message

      iter = attributes%begin()
      do while (iter /= attributes%end())
         name => iter%key()
         attr => iter%value()
         message = "'" // PROVENANCE_KEY // "' key '" // name // "' clashes with an existing global attribute"
         _ASSERT(.not. metadata%has_attribute(name), message)
         call metadata%add_attribute(name, attr, _RC)
         call iter%next()
      end do

      _RETURN(_SUCCESS)
   end subroutine add_provenance

end module mapl_Provenance_mod
