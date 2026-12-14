#include "MAPL_Generic.h"

!>
!### MODULE: `MAPL_ProvenanceMod`
!
! Provenance key/value pairs are read from the root resource file (AGCM.rc
! in GEOS) and written as global attributes of History and checkpoint
! files.  A pair is given as
!
!     PROVENANCE.experiment: e5303
!
! The attribute name is the part of the label after `PROVENANCE.`; the
! value is the rest of the line.  The type of the attribute follows the
! value:
!
! - quoted text: string (quotes removed)
! - one integer: int32 (int64 if outside the int32 range)
! - one real (has `.` or an exponent): real64
! - several blank-separated numbers: 1-D int32, int64 or real64 attribute
!   (real64 if any of them is a real)
! - anything else: string
!
module MAPL_ProvenanceMod
   use ESMF
   use MAPL_ExceptionHandling
   use pFIO_AttributeMod, only: Attribute
   use pFIO_StringAttributeMapMod
   use pFIO_FileMetadataMod, only: FileMetadata
   use, intrinsic :: iso_fortran_env, only: INT32, INT64, REAL64
   implicit none
   private

   public :: MAPL_ProvenanceRead
   public :: MAPL_ProvenanceAddToMetadata
   public :: MAPL_ProvenanceParseValue
   public :: PROVENANCE_PREFIX

   character(len=*), parameter :: PROVENANCE_PREFIX = 'PROVENANCE.'

   character, parameter :: EOL = achar(10)
   character, parameter :: EOB = achar(00)
   character, parameter :: BLK = achar(32)
   character, parameter :: SINGLE_QUOTE = "'"
   character, parameter :: DOUBLE_QUOTE = '"'
   character(len=*), parameter :: DIGITS = '0123456789'

   integer, parameter :: KIND_STRING = 0
   integer, parameter :: KIND_INTEGER = 1
   integer, parameter :: KIND_REAL = 2

contains

   ! Scan every line of an already loaded ESMF_Config for labels that start
   ! with PROVENANCE_PREFIX.  ESMF_Config has no label iterator and
   ! ESMF_ConfigGetAttribute returns only the first word of a string, so the
   ! buffer is read directly (as MAPL_ConfigSetAttribute does).
   subroutine MAPL_ProvenanceRead(config, provenance, rc)
      type(ESMF_Config), intent(in) :: config
      type(StringAttributeMap), intent(out) :: provenance
      integer, optional, intent(out) :: rc

      integer :: status
      integer :: n_buffer, line_start, line_length, colon
      character(len=:), allocatable :: line, name, value
      type(Attribute) :: attr

      n_buffer = config%cptr%nbuf
      line_start = 1
      do while (line_start <= n_buffer)
         line_length = scan(config%cptr%buffer(line_start:n_buffer), EOL//EOB) - 1
         if (line_length < 0) line_length = n_buffer - line_start + 1
         line = trim(adjustl(config%cptr%buffer(line_start:line_start+line_length-1)))
         line_start = line_start + line_length + 1

         if (index(line, PROVENANCE_PREFIX) /= 1) cycle

         colon = index(line, ':')
         _ASSERT(colon > 0, 'provenance label must end with ":": '//line)
         name = line(len(PROVENANCE_PREFIX)+1:colon-1)
         value = trim(adjustl(line(colon+1:)))

         _ASSERT(is_valid_name(name), 'invalid provenance attribute name "'//name//'"; must match [A-Za-z][A-Za-z0-9_]*')
         _ASSERT(len(value) > 0, 'provenance attribute "'//name//'" has an empty value')
         _ASSERT(provenance%count(name) == 0, 'provenance attribute "'//name//'" is defined more than once')

         attr = MAPL_ProvenanceParseValue(value, _RC)
         call provenance%insert(name, attr)
      end do

      _RETURN(_SUCCESS)
   end subroutine MAPL_ProvenanceRead

   ! Add the provenance pairs as global attributes; a name that is already
   ! a global attribute of the file is an error.
   subroutine MAPL_ProvenanceAddToMetadata(metadata, provenance, rc)
      type(FileMetadata), intent(inout) :: metadata
      type(StringAttributeMap), target, intent(in) :: provenance
      integer, optional, intent(out) :: rc

      integer :: status
      type(StringAttributeMapIterator) :: iter
      character(len=:), pointer :: name
      type(Attribute), pointer :: attr

      iter = provenance%begin()
      do while (iter /= provenance%end())
         name => iter%key()
         attr => iter%value()
         _ASSERT(.not. metadata%has_attribute(name), 'provenance attribute "'//name//'" clashes with an existing global attribute')
         call metadata%add_attribute(name, attr, _RC)
         call iter%next()
      end do

      _RETURN(_SUCCESS)
   end subroutine MAPL_ProvenanceAddToMetadata

   ! Make an attribute from the text of a value, following the rules in the
   ! module header.
   function MAPL_ProvenanceParseValue(text, rc) result(attr)
      type(Attribute) :: attr
      character(len=*), intent(in) :: text
      integer, optional, intent(out) :: rc

      integer :: status
      character(len=:), allocatable :: tokens(:)
      integer, allocatable :: kinds(:)
      integer(INT64), allocatable :: int_values(:)
      real(REAL64), allocatable :: real_values(:)
      integer :: i, n, iostat

      if (is_quoted(text)) then
         attr = Attribute(text(2:len(text)-1), _RC)
         _RETURN(_SUCCESS)
      end if

      call split_blanks(text, tokens)
      n = size(tokens)
      allocate(kinds(n))
      do i = 1, n
         kinds(i) = number_kind(trim(tokens(i)))
      end do

      if (any(kinds == KIND_STRING)) then
         attr = Attribute(text, _RC)
         _RETURN(_SUCCESS)
      end if

      if (all(kinds == KIND_INTEGER)) then
         allocate(int_values(n))
         do i = 1, n
            read(tokens(i), *, iostat=iostat) int_values(i)
            if (iostat /= 0) exit ! beyond int64: keep the text
         end do
         if (iostat /= 0) then
            attr = Attribute(text, _RC)
         else if (all(int_values >= -huge(0_INT32)-1 .and. int_values <= huge(0_INT32))) then
            if (n == 1) then
               attr = Attribute(int(int_values(1), kind=INT32), _RC)
            else
               attr = Attribute(int(int_values, kind=INT32), _RC)
            end if
         else
            if (n == 1) then
               attr = Attribute(int_values(1), _RC)
            else
               attr = Attribute(int_values, _RC)
            end if
         end if
         _RETURN(_SUCCESS)
      end if

      allocate(real_values(n))
      do i = 1, n
         read(tokens(i), *, iostat=iostat) real_values(i)
         if (iostat /= 0) exit
      end do
      if (iostat /= 0) then
         attr = Attribute(text, _RC)
      else if (n == 1) then
         attr = Attribute(real_values(1), _RC)
      else
         attr = Attribute(real_values, _RC)
      end if

      _RETURN(_SUCCESS)
   end function MAPL_ProvenanceParseValue

   ! KIND_INTEGER for [+-]digits, KIND_REAL for a decimal number with a
   ! point and/or an exponent, KIND_STRING otherwise.
   integer function number_kind(token)
      character(len=*), intent(in) :: token

      integer :: i, n, n_mantissa_digits
      logical :: has_point

      number_kind = KIND_STRING
      n = len(token)
      i = 1
      if (n == 0) return
      if (scan(token(1:1), '+-') == 1) i = 2

      has_point = .false.
      n_mantissa_digits = 0
      do while (i <= n)
         if (index(DIGITS, token(i:i)) > 0) then
            n_mantissa_digits = n_mantissa_digits + 1
         else if (token(i:i) == '.' .and. .not. has_point) then
            has_point = .true.
         else
            exit
         end if
         i = i + 1
      end do
      if (n_mantissa_digits == 0) return

      if (i > n) then
         number_kind = merge(KIND_REAL, KIND_INTEGER, has_point)
         return
      end if

      if (scan(token(i:i), 'eE') /= 1) return
      i = i + 1
      if (i <= n) then
         if (scan(token(i:i), '+-') == 1) i = i + 1
      end if
      if (i > n) return
      if (verify(token(i:n), DIGITS) /= 0) return
      number_kind = KIND_REAL
   end function number_kind

   subroutine split_blanks(text, tokens)
      character(len=*), intent(in) :: text
      character(len=:), allocatable, intent(out) :: tokens(:)

      integer :: i, n, start

      n = 0
      do i = 1, len(text)
         if (text(i:i) == BLK) cycle
         if (i == 1) then
            n = n + 1
         else if (text(i-1:i-1) == BLK) then
            n = n + 1
         end if
      end do

      allocate(character(len=len(text)) :: tokens(n))
      n = 0
      i = 1
      do while (i <= len(text))
         if (text(i:i) == BLK) then
            i = i + 1
            cycle
         end if
         start = i
         do while (i <= len(text))
            if (text(i:i) == BLK) exit
            i = i + 1
         end do
         n = n + 1
         tokens(n) = text(start:i-1)
      end do
   end subroutine split_blanks

   logical function is_quoted(text)
      character(len=*), intent(in) :: text

      integer :: n

      n = len(text)
      is_quoted = .false.
      if (n < 2) return
      if (text(1:1) /= SINGLE_QUOTE .and. text(1:1) /= DOUBLE_QUOTE) return
      is_quoted = (text(n:n) == text(1:1))
   end function is_quoted

   logical function is_valid_name(name)
      character(len=*), intent(in) :: name

      character(len=*), parameter :: LETTERS = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz'

      is_valid_name = .false.
      if (len(name) == 0) return
      if (verify(name(1:1), LETTERS) /= 0) return
      is_valid_name = (verify(name, LETTERS//DIGITS//'_') == 0)
   end function is_valid_name

end module MAPL_ProvenanceMod
