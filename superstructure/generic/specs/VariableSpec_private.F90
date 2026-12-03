#include "MAPL.h"
module mapl_VariableSpec_private_mod

   use esmf, only: ESMF_KIND_R4, ESMF_RegridMethod_Flag
   use esmf, only: ESMF_StateItem_Flag, ESMF_StateIntent_Flag
   use esmf, only: ESMF_STATEITEM_FIELD, ESMF_STATEITEM_FIELDBUNDLE
   use esmf, only: ESMF_STATEINTENT_UNSPECIFIED, ESMF_STATEINTENT_EXPORT, ESMF_STATEINTENT_IMPORT
   use esmf, only: ESMF_STATEINTENT_INTERNAL
   use mapl_StateItem_mod, only: MAPL_STATEITEM_EXPRESSION, MAPL_STATEITEM_BRACKET
   use mapl_StateItem_mod, only: MAPL_STATEITEM_VECTORBRACKET, MAPL_STATEITEM_WILDCARD
   use esmf, only: operator(==), operator(/=)
   use mapl_EsmfRegridder_mod, only: EsmfRegridderParam
   use gFTL2_StringVector
   use mapl_ErrorHandling_mod

   implicit none(type, external)
   private
   public :: verify_short_name
   public :: verify_state_intent
   public :: verify_regrid
   public :: intent_rule_violation
   public :: deferred_intent_violation

contains

   ! The rules tying a spec's intent to its item type. A mirror is meaningful
   ! only where a connection can resolve it: on an IMPORT, or on an EXPRESSION
   ! export (which has no geometry or grid of its own). An EXPRESSION exists
   ! only as an export. A bracket (or vector bracket) is never an import; a
   ! wildcard is only an import. Returns the reason a spec breaks them, or ''
   ! if none. Both checks (make_VariableSpec, and make_characteristics for a
   ! hand-built spec) call this, so the rule is written once.
   function intent_rule_violation(state_intent, item_type, mirror) result(reason)
      character(:), allocatable :: reason
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      type(ESMF_StateItem_Flag), intent(in) :: item_type
      logical, intent(in) :: mirror

      logical :: is_expression, is_export, is_import

      is_expression = item_type == MAPL_STATEITEM_EXPRESSION
      is_export = state_intent == ESMF_STATEINTENT_EXPORT
      is_import = state_intent == ESMF_STATEINTENT_IMPORT

      reason = ''
      if (is_expression .and. .not. is_export) then
         reason = 'an expression is only valid on an export'
      else if (item_type == MAPL_STATEITEM_BRACKET .and. is_import) then
         reason = 'a bracket is not valid on an import'
      else if (item_type == MAPL_STATEITEM_VECTORBRACKET .and. is_import) then
         reason = 'a vector bracket is not valid on an import'
      else if (item_type == MAPL_STATEITEM_WILDCARD .and. .not. is_import) then
         reason = 'a wildcard is only valid on an import'
      else if (mirror .and. .not. (is_import .or. is_expression)) then
         reason = 'mirror is only valid on an import or an expression export'
      end if
   end function intent_rule_violation

   ! The explicit deferred marker says the component that owns the item
   ! records the value at realize time: the provider of an export, or the
   ! component itself for an internal. It has no meaning on an import (the
   ! connection supplies the value) or an expression (which mirrors).
   ! Returns the reason, or '' if none.
   function deferred_intent_violation(state_intent, item_type) result(reason)
      character(:), allocatable :: reason
      type(ESMF_StateIntent_Flag), intent(in) :: state_intent
      type(ESMF_StateItem_Flag), intent(in) :: item_type

      logical :: allowed_intent

      allowed_intent = state_intent == ESMF_STATEINTENT_EXPORT .or. &
           state_intent == ESMF_STATEINTENT_INTERNAL
      reason = ''
      if (.not. allowed_intent .or. item_type == MAPL_STATEITEM_EXPRESSION) then
         reason = 'deferred is only valid on a plain export or an ' // &
              'internal (not an import or an expression)'
      end if
   end function deferred_intent_violation

   function to_string(array) result(string)
      character, intent(in) :: array(:)
      character(len=size(array)) :: string
      integer :: i

      do i = 1, size(array)
         string(i:i) = array(i)
      end do

   end function to_string

   function get_ascii_range(bounds) result(range)
      character, allocatable :: range(:)
      character(len=2), intent(in) :: bounds
      integer :: ibounds(2)
      integer :: i

      ibounds = iachar([bounds(1:1), bounds(2:2)])
      range = [(achar(i), i=minval(ibounds), maxval(ibounds))]

   end function get_ascii_range

   function get_alpha() result(range)
      character(len=:), allocatable :: range

      range = to_string(get_ascii_range('AZ'))//to_string(get_ascii_range('az'))

   end function get_alpha

   function get_alphanumeric_() result(range)
       character(len=:), allocatable :: range

       range = get_alpha() // to_string(get_ascii_range('09')) // '_'

   end function get_alphanumeric_
   
   logical function is_all_alpha(s)
      character(len=*), intent(in) :: s
      
      is_all_alpha = verify(s, get_alpha()) == 0

   end function is_all_alpha

   logical function is_all_alphanumeric_(s)
      character(len=*), intent(in) :: s
      
      is_all_alphanumeric_ = verify(s, get_alphanumeric_()) == 0

   end function is_all_alphanumeric_

   logical function valid_identifier(s) result(res)
      character(len=*), intent(in) :: s

      res = .FALSE.
      if(len_trim(s) == 0) return
      if(verify(s, ' ') > 1) return
      
      res = is_all_alpha(trim(s(1:1))) .and. is_all_alphanumeric_(trim(s(2:)))

   end function valid_identifier

   logical function valid_regrid_member(param, method) result(res)
      type(EsmfRegridderParam), optional, intent(in) :: param
      type(ESMF_RegridMethod_Flag), optional, intent(in) :: method

      res = .TRUE.
      if(present(param)) res = .not. present(method)

   end function valid_regrid_member

   logical function valid_state_intent(val) result(res)
      type(ESMF_StateIntent_Flag), intent(in) :: val

      res = val /= ESMF_STATEINTENT_UNSPECIFIED

   end function valid_state_intent

   subroutine verify_short_name(v, rc)
      character(len=*), intent(in) :: v
      integer, optional, intent(out) :: rc

      character(len=*), parameter :: M='short_name must begin with a letter and include alphanumeric characters or _ only.'

      _ASSERT(valid_identifier(v), M)
      _RETURN(_SUCCESS)

   end subroutine verify_short_name

   subroutine verify_state_intent(v, rc)
      type(ESMF_StateIntent_Flag), intent(in) :: v
      integer, optional, intent(out) :: rc

      character(len=*), parameter :: M='The state intent is not an allowed flag value.'

      _ASSERT(valid_state_intent(v), M)
      _RETURN(_SUCCESS)

   end subroutine verify_state_intent

   subroutine verify_regrid(p, f, rc)
      type(EsmfRegridderParam), optional, intent(in) :: p
      type(ESMF_RegridMethod_Flag), optional, intent(in) :: f
      integer, optional, intent(out) :: rc

      character(len=*), parameter :: M='regrid_param and regrid_method are mutually exclusive.'
      
      _ASSERT(valid_regrid_member(p, f), M)
      _RETURN(_SUCCESS)

   end subroutine verify_regrid

end module mapl_VariableSpec_private_mod
