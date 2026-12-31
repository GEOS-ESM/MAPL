#include "MAPL.h"

submodule (mapl_CallbackRegistrationLoader_mod) &
     CallbackRegistrationLoader_Arguments_smod
   use mapl_StateItemFlag_mod, only: MAPL_StateItem_Flag
   use mapl_StateItemFlag_mod, only: MAPL_STATEITEM_FIELD
   use mapl_StateItemFlag_mod, only: MAPL_STATEITEM_FIELDBUNDLE
   use mapl_StateItemFlag_mod, only: MAPL_STATEITEM_STATE
   use mapl_CallbackArgumentSpec_mod, only: is_legal_dims, DIMS_LEGAL_VALUES
   use ESMF, only: ESMF_HConfigAsLogical
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains

   module subroutine load_arguments(entry_cfg, iface, path, iface_name, rc)
      type(ESMF_HConfig), intent(in) :: entry_cfg
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: path, iface_name
      integer, optional, intent(out) :: rc

      type(ESMF_HConfig) :: args_cfg
      integer :: status

      call require_key(entry_cfg, 'arguments', path, iface_name, _RC)

      args_cfg = ESMF_HConfigCreateAt(entry_cfg, keyString='arguments', _RC)

      ! Pass 1: arguments without weight_for; pass 2: arguments with
      ! weight_for, so the argument a weight names is always already
      ! declared, regardless of the order the file gives them in.
      call declare_arguments_pass(args_cfg, iface, path, iface_name, &
           .false., _RC)

      call declare_arguments_pass(args_cfg, iface, path, iface_name, &
           .true., _RC)

      call ESMF_HConfigDestroy(args_cfg, _RC)

      _RETURN(_SUCCESS)
   end subroutine load_arguments

   subroutine declare_arguments_pass(args_cfg, iface, path, iface_name, &
        weights_only, rc)
      type(ESMF_HConfig), intent(in) :: args_cfg
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: path, iface_name
      logical, intent(in) :: weights_only
      integer, optional, intent(out) :: rc

      type(ESMF_HConfigIter) :: iter, b, e
      type(ESMF_HConfig) :: one_cfg
      character(:), allocatable :: name
      logical :: has_weight
      integer :: status

      b = ESMF_HConfigIterBegin(args_cfg, _RC)
      e = ESMF_HConfigIterEnd(args_cfg, _RC)
      iter = b
      do while (ESMF_HConfigIterLoop(iter, b, e, rc=status))
         _VERIFY(status)
         name = ESMF_HConfigAsStringMapKey(iter, _RC)
         one_cfg = ESMF_HConfigCreateAtMapVal(iter, _RC)
         has_weight = ESMF_HConfigIsDefined(one_cfg, keyString='weight_for', &
              _RC)

         if (has_weight .eqv. weights_only) then
            call declare_one_argument(one_cfg, iface, path, iface_name, &
                 name, _RC)
         end if

         call ESMF_HConfigDestroy(one_cfg, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine declare_arguments_pass

   subroutine declare_one_argument(one_cfg, iface, path, iface_name, name, rc)
      type(ESMF_HConfig), intent(in) :: one_cfg
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: path, iface_name, name
      integer, optional, intent(out) :: rc

      type(MAPL_StateItem_Flag) :: expected_kind
      character(:), allocatable :: kind_text, dims, weight_for, units, msg
      logical, allocatable :: optional_value, extensive_value
      logical :: kind_legal, is_defined
      integer :: status

      call check_no_unknown_keys(one_cfg, ARGUMENT_LEGAL_KEYS, path, &
           iface_name, 'argument ' // name, _RC)

      kind_text = 'field'
      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='kind', _RC)
      if (is_defined) then
         kind_text = ESMF_HConfigAsString(one_cfg, keyString='kind', _RC)
      end if
      call parse_argument_kind(kind_text, expected_kind, kind_legal)
      if (.not. kind_legal) then
         msg = trim(path) // ': interface ' // iface_name // &
              ': argument ' // name // ': unknown kind ' // kind_text // &
              '; legal kinds: ' // KIND_LEGAL_VALUES
         _FAIL(msg)
      end if

      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='dims', _RC)
      if (is_defined) then
         dims = ESMF_HConfigAsString(one_cfg, keyString='dims', _RC)
         if (.not. is_legal_dims(dims)) then
            msg = trim(path) // ': interface ' // iface_name // &
                 ': argument ' // name // ': unknown dims ' // dims // &
                 '; legal dims: ' // DIMS_LEGAL_VALUES
            _FAIL(msg)
         end if
      end if

      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='optional', _RC)
      if (is_defined) then
         allocate(optional_value)
         optional_value = ESMF_HConfigAsLogical(one_cfg, &
              keyString='optional', _RC)
      end if

      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='extensive', _RC)
      if (is_defined) then
         allocate(extensive_value)
         extensive_value = ESMF_HConfigAsLogical(one_cfg, &
              keyString='extensive', _RC)
      end if

      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='weight_for', &
           _RC)
      if (is_defined) then
         weight_for = ESMF_HConfigAsString(one_cfg, keyString='weight_for', &
              _RC)
      end if

      ! Interface units: is always scalar; a leading '$' names a placeholder.
      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='units', _RC)
      if (is_defined) then
         units = ESMF_HConfigAsString(one_cfg, keyString='units', _RC)
      end if

      call iface%declare_argument(name, expected_kind, dims=dims, &
           optional=optional_value, extensive=extensive_value, &
           weight_for=weight_for, units=units, rc=status)
      if (status /= 0) then
         msg = trim(path) // ': interface ' // iface_name // &
              ': could not declare argument ' // name
         _FAIL(msg)
      end if

      _RETURN(_SUCCESS)
   end subroutine declare_one_argument

   subroutine parse_argument_kind(kind_text, expected_kind, legal)
      character(*), intent(in) :: kind_text
      type(MAPL_StateItem_Flag), intent(out) :: expected_kind
      logical, intent(out) :: legal

      legal = .true.
      select case (trim(kind_text))
      case ('field')
         expected_kind = MAPL_STATEITEM_FIELD
      case ('bundle')
         expected_kind = MAPL_STATEITEM_FIELDBUNDLE
      case ('state')
         expected_kind = MAPL_STATEITEM_STATE
      case default
         legal = .false.
      end select
   end subroutine parse_argument_kind

end submodule CallbackRegistrationLoader_Arguments_smod
