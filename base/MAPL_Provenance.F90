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
! value is the rest of the line, written as a string.
!
module MAPL_ProvenanceMod
   use ESMF
   use MAPL_ExceptionHandling
   use gFTL_StringStringMap
   use pFIO_FileMetadataMod, only: FileMetadata
   implicit none
   private

   public :: MAPL_ProvenanceRead
   public :: MAPL_ProvenanceAddToMetadata
   public :: PROVENANCE_PREFIX

   character(len=*), parameter :: PROVENANCE_PREFIX = 'PROVENANCE.'

   character, parameter :: EOL = achar(10)
   character, parameter :: EOB = achar(00)
   character, parameter :: SINGLE_QUOTE = "'"
   character, parameter :: DOUBLE_QUOTE = '"'

contains

   ! Scan every line of an already loaded ESMF_Config for labels that start
   ! with PROVENANCE_PREFIX.  ESMF_Config has no label iterator and
   ! ESMF_ConfigGetAttribute returns only the first word of a string, so the
   ! buffer is read directly (as MAPL_ConfigSetAttribute does).
   subroutine MAPL_ProvenanceRead(config, provenance, rc)
      type(ESMF_Config), intent(in) :: config
      type(StringStringMap), intent(out) :: provenance
      integer, optional, intent(out) :: rc

      integer :: n_buffer, line_start, line_length, colon
      character(len=:), allocatable :: line, name, value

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
         value = strip_quotes(trim(adjustl(line(colon+1:))))

         _ASSERT(is_valid_name(name), 'invalid provenance attribute name "'//name//'"; must match [A-Za-z][A-Za-z0-9_]*')
         _ASSERT(len(value) > 0, 'provenance attribute "'//name//'" has an empty value')
         _ASSERT(provenance%count(name) == 0, 'provenance attribute "'//name//'" is defined more than once')

         call provenance%insert(name, value)
      end do

      _RETURN(_SUCCESS)
   end subroutine MAPL_ProvenanceRead

   ! Add the provenance pairs as global attributes; a name that is already
   ! a global attribute of the file is an error.
   subroutine MAPL_ProvenanceAddToMetadata(metadata, provenance, rc)
      type(FileMetadata), intent(inout) :: metadata
      type(StringStringMap), target, intent(in) :: provenance
      integer, optional, intent(out) :: rc

      integer :: status
      type(StringStringMapIterator) :: iter
      character(len=:), pointer :: name, value

      iter = provenance%begin()
      do while (iter /= provenance%end())
         name => iter%key()
         value => iter%value()
         _ASSERT(.not. metadata%has_attribute(name), 'provenance attribute "'//name//'" clashes with an existing global attribute')
         call metadata%add_attribute(name, value, _RC)
         call iter%next()
      end do

      _RETURN(_SUCCESS)
   end subroutine MAPL_ProvenanceAddToMetadata

   logical function is_valid_name(name)
      character(len=*), intent(in) :: name

      character(len=*), parameter :: LETTERS = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz'
      character(len=*), parameter :: DIGITS = '0123456789'

      is_valid_name = .false.
      if (len(name) == 0) return
      if (verify(name(1:1), LETTERS) /= 0) return
      is_valid_name = (verify(name, LETTERS//DIGITS//'_') == 0)
   end function is_valid_name

   function strip_quotes(str) result(stripped)
      character(len=*), intent(in) :: str
      character(len=:), allocatable :: stripped

      integer :: n

      stripped = str
      n = len(str)
      if (n < 2) return
      if (str(1:1) /= SINGLE_QUOTE .and. str(1:1) /= DOUBLE_QUOTE) return
      if (str(n:n) /= str(1:1)) return
      stripped = str(2:n-1)
   end function strip_quotes

end module MAPL_ProvenanceMod
