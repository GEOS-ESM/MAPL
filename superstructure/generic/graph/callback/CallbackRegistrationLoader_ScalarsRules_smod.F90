#include "MAPL.h"

submodule (mapl_CallbackRegistrationLoader_mod) &
     CallbackRegistrationLoader_ScalarsRules_smod
   use mapl_CallbackCallScalarSpec_mod, only: CallbackCallScalarWriter
   use mapl_CallbackCallScalarSpec_mod, only: CALLBACK_WRITER_INVOKER
   use mapl_CallbackCallScalarSpec_mod, only: CALLBACK_WRITER_HANDLER
   use ESMF, only: ESMF_HConfigAsLogical, ESMF_HConfigGetTag
   use ESMF, only: ESMF_HConfigAsStringSeq, ESMF_MAXSTR
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains

   module subroutine load_call_scalars(entry_cfg, iface, path, &
        iface_name, rc)
      type(ESMF_HConfig), intent(in) :: entry_cfg
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: path, iface_name
      integer, optional, intent(out) :: rc

      type(ESMF_HConfig) :: cs_cfg, one_cfg
      type(ESMF_HConfigIter) :: iter, b, e
      type(CallbackValueType) :: value_type
      type(CallbackCallScalarWriter) :: writer
      character(:), allocatable :: name, type_text, writer_text, msg
      logical :: has_call_scalars, is_list, type_legal, writer_legal
      integer :: status

      has_call_scalars = ESMF_HConfigIsDefined(entry_cfg, &
           keyString='call_scalars', _RC)
      _RETURN_UNLESS(has_call_scalars)

      cs_cfg = ESMF_HConfigCreateAt(entry_cfg, keyString='call_scalars', _RC)

      b = ESMF_HConfigIterBegin(cs_cfg, _RC)
      e = ESMF_HConfigIterEnd(cs_cfg, _RC)
      iter = b
      do while (ESMF_HConfigIterLoop(iter, b, e, rc=status))
         _VERIFY(status)
         name = ESMF_HConfigAsStringMapKey(iter, _RC)
         one_cfg = ESMF_HConfigCreateAtMapVal(iter, _RC)

         call check_no_unknown_keys(one_cfg, CALL_SCALAR_LEGAL_KEYS, path, &
              iface_name, 'call scalar ' // name, _RC)

         call require_key(one_cfg, 'type', path, iface_name, &
              context='call scalar ' // name, _RC)
         type_text = ESMF_HConfigAsString(one_cfg, keyString='type', _RC)
         call parse_value_type(type_text, value_type, is_list, type_legal)
         if (.not. type_legal .or. is_list) then
            msg = trim(path) // ': interface ' // iface_name // &
                 ': call scalar ' // name // ': unsupported type ' // &
                 type_text // '; legal types: ' // &
                 CALL_SCALAR_TYPE_LEGAL_VALUES
            _FAIL(msg)
         end if

         call require_key(one_cfg, 'written_by', path, iface_name, &
              context='call scalar ' // name, _RC)
         writer_text = ESMF_HConfigAsString(one_cfg, keyString='written_by', &
              _RC)
         writer_legal = .true.
         select case (trim(writer_text))
         case ('invoker')
            writer = CALLBACK_WRITER_INVOKER
         case ('handler')
            writer = CALLBACK_WRITER_HANDLER
         case default
            writer_legal = .false.
         end select
         if (.not. writer_legal) then
            msg = trim(path) // ': interface ' // iface_name // &
                 ': call scalar ' // name // ': unknown written_by ' // &
                 writer_text // '; legal values: ' // WRITER_LEGAL_VALUES
            _FAIL(msg)
         end if

         call iface%declare_call_scalar(name, value_type, writer, &
              rc=status)
         if (status /= 0) then
            msg = trim(path) // ': interface ' // iface_name // &
                 ': could not declare call scalar ' // name
            _FAIL(msg)
         end if

         call ESMF_HConfigDestroy(one_cfg, _RC)
      end do

      call ESMF_HConfigDestroy(cs_cfg, _RC)

      _RETURN(_SUCCESS)
   end subroutine load_call_scalars

   module subroutine load_rules(entry_cfg, iface, path, iface_name, rc)
      type(ESMF_HConfig), intent(in) :: entry_cfg
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: path, iface_name
      integer, optional, intent(out) :: rc

      type(ESMF_HConfig) :: rules_cfg, rule_cfg, when_cfg, value_cfg
      type(ESMF_HConfigIter) :: when_iter, wb, we
      character(:), allocatable :: attribute_name, value_text, msg
      character(ESMF_MAXSTR), allocatable :: requires(:)
      logical :: has_rules, looped
      integer :: n, i, when_size, status

      has_rules = ESMF_HConfigIsDefined(entry_cfg, keyString='rules', _RC)
      _RETURN_UNLESS(has_rules)

      rules_cfg = ESMF_HConfigCreateAt(entry_cfg, keyString='rules', _RC)
      n = ESMF_HConfigGetSize(rules_cfg, _RC)

      do i = 1, n
         rule_cfg = ESMF_HConfigCreateAt(rules_cfg, index=i, _RC)

         call check_no_unknown_keys(rule_cfg, RULE_LEGAL_KEYS, path, &
              iface_name, 'rule', _RC)

         call require_key(rule_cfg, 'when', path, iface_name, &
              context='rule', _RC)
         when_cfg = ESMF_HConfigCreateAt(rule_cfg, keyString='when', _RC)
         when_size = ESMF_HConfigGetSize(when_cfg, _RC)
         if (when_size /= 1) then
            msg = trim(path) // ': interface ' // iface_name // &
                 ': rule: when must have exactly one entry'
            _FAIL(msg)
         end if

         ! when_size == 1 above already guarantees the loop below finds
         ! exactly one entry; its status is still checked.
         wb = ESMF_HConfigIterBegin(when_cfg, _RC)
         we = ESMF_HConfigIterEnd(when_cfg, _RC)
         when_iter = wb
         looped = ESMF_HConfigIterLoop(when_iter, wb, we, rc=status)
         _VERIFY(status)
         attribute_name = ESMF_HConfigAsStringMapKey(when_iter, _RC)
         value_cfg = ESMF_HConfigCreateAtMapVal(when_iter, _RC)
         value_text = normalize_rule_value(value_cfg, _RC)
         call ESMF_HConfigDestroy(value_cfg, _RC)
         call ESMF_HConfigDestroy(when_cfg, _RC)

         call require_key(rule_cfg, 'requires', path, iface_name, &
              context='rule', _RC)
         requires = ESMF_HConfigAsStringSeq(rule_cfg, ESMF_MAXSTR, &
              keyString='requires', _RC)

         call iface%declare_rule(attribute_name, value_text, requires, &
              rc=status)
         if (status /= 0) then
            msg = trim(path) // ': interface ' // iface_name // &
                 ': could not declare rule on ' // attribute_name
            _FAIL(msg)
         end if

         call ESMF_HConfigDestroy(rule_cfg, _RC)
      end do

      call ESMF_HConfigDestroy(rules_cfg, _RC)

      _RETURN(_SUCCESS)
   end subroutine load_rules

   ! The rule trigger value as the YAML source text, unchanged, except
   ! logical, which is normalized to the literal lowercase true/false
   ! declare_rule expects (the HConfig bool tag can come from
   ! yes/no/True/on/... spellings). A canonical textual form for
   ! numeric comparison at rule-matching time (not yet built) is left
   ! for whoever builds that; it is not decided here.
   function normalize_rule_value(value_cfg, rc) result(text)
      type(ESMF_HConfig), intent(in) :: value_cfg
      integer, optional, intent(out) :: rc
      character(:), allocatable :: text

      character(:), allocatable :: tag
      logical :: as_logical
      integer :: status

      text = ''
      tag = ESMF_HConfigGetTag(value_cfg, _RC)

      select case (tag)
      case (TAG_BOOL)
         as_logical = ESMF_HConfigAsLogical(value_cfg, _RC)
         if (as_logical) then
            text = 'true'
         else
            text = 'false'
         end if
      case default
         text = ESMF_HConfigAsString(value_cfg, _RC)
      end select

      _RETURN(_SUCCESS)
   end function normalize_rule_value

end submodule CallbackRegistrationLoader_ScalarsRules_smod
