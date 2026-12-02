#include "MAPL.h"

! Job-provenance: the flat key/value map under the `provenance`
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
   public :: get_provenance
   public :: add_provenance

   character(*), parameter :: PROVENANCE_KEY = 'provenance'
   character(*), parameter :: KEY_FILE = 'file'
   character(*), parameter :: KEY_ATTRIBUTES = 'attributes'

   character(*), parameter :: TAG_INT = 'tag:yaml.org,2002:int'
   character(*), parameter :: TAG_FLOAT = 'tag:yaml.org,2002:float'
   character(*), parameter :: TAG_BOOL = 'tag:yaml.org,2002:bool'
   character(*), parameter :: TAG_NULL = 'tag:yaml.org,2002:null'
   integer, parameter :: MAX_VALUE_LENGTH = 256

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

   ! Copies the scalar pairs of source_cfg into flat, skipping keys flat already has.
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
   ! underscore is reserved for NetCDF special attributes. A value must not be
   ! null, contain control characters, or exceed MAX_VALUE_LENGTH characters.
   subroutine validate_pair_(iter, key, source, rc)
      type(ESMF_HConfigIter), intent(in) :: iter
      character(*), intent(in) :: key
      character(*), intent(in) :: source
      integer, optional, intent(out) :: rc

      integer :: status, i, code
      logical :: valid, is_scalar
      character(:), allocatable :: tag, value

      valid = len(key) > 0
      if (valid) valid = is_letter_(key(1:1))
      do i = 2, len(key)
         if (.not. valid) exit
         valid = is_letter_(key(i:i)) .or. is_digit_(key(i:i)) .or. key(i:i) == '_'
      end do
      _ASSERT(valid, "'" // PROVENANCE_KEY // "' key '" // key // "' in " // source // " is not a valid attribute name")

      tag = ESMF_HConfigGetTagMapVal(iter, _RC)
      _ASSERT(tag /= TAG_NULL, "'" // PROVENANCE_KEY // "' value for '" // key // "' in " // source // " is null")

      is_scalar = ESMF_HConfigIsScalarMapVal(iter, _RC)
      _ASSERT(is_scalar, "'" // PROVENANCE_KEY // "' value for '" // key // "' in " // source // " must be a scalar")

      value = ESMF_HConfigAsStringMapVal(iter, _RC)
      _ASSERT(len(value) <= MAX_VALUE_LENGTH, "'" // PROVENANCE_KEY // "' value for '" // key // "' in " // source // " is too long")
      do i = 1, len(value)
         code = iachar(value(i:i))
         _ASSERT(code >= 32 .and. code /= 127, "'" // PROVENANCE_KEY // "' value for '" // key // "' in " // source // " has a control character")
      end do

      _RETURN(_SUCCESS)
   end subroutine validate_pair_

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
   ! (including quoted numbers) is a string.
   function get_provenance(hconfig, rc) result(attributes)
      type(StringAttributeMap) :: attributes
      type(ESMF_HConfig), intent(in) :: hconfig
      integer, optional, intent(out) :: rc

      integer :: status
      logical :: has_key, is_map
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

         tag = ESMF_HConfigGetTagMapVal(iter, _RC)
         select case (tag)
         case (TAG_BOOL)
            ! NetCDF has no boolean type
            logical_value = ESMF_HConfigAsLogicalMapVal(iter, _RC)
            string_value = merge('true ', 'false', logical_value)
            call attributes%insert(key, Attribute(trim(string_value)))
         case (TAG_INT)
            int_value = ESMF_HConfigAsI8MapVal(iter, _RC)
            if (int_value >= -huge(1_INT32) .and. int_value <= huge(1_INT32)) then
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
