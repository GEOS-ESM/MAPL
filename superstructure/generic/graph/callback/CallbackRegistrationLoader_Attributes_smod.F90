#include "MAPL.h"

submodule (mapl_CallbackRegistrationLoader_mod) &
     CallbackRegistrationLoader_Attributes_smod
   use mapl_CallbackValueType_mod, only: operator(==)
   use mapl_CallbackAttributeSpec_mod, only: CallbackAttributeScope
   use mapl_CallbackAttributeSpec_mod, only: CALLBACK_SCOPE_MEMBER
   use mapl_CallbackAttributeSpec_mod, only: CALLBACK_SCOPE_STATE
   use ESMF, only: ESMF_HConfigAsLogical
   use ESMF, only: ESMF_HConfigAsI8, ESMF_HConfigAsR8
   use ESMF, only: ESMF_HConfigAsStringSeq, ESMF_HConfigAsI8Seq
   use ESMF, only: ESMF_HConfigAsR8Seq, ESMF_HConfigAsLogicalSeq
   use ESMF, only: ESMF_MAXSTR
   use, intrinsic :: iso_fortran_env, only: INT64, REAL64
   use mapl_ErrorHandling_mod
   implicit none(type, external)

   ! Everything read from one attribute entry, kept until the
   ! declare_attribute call. Components stay unallocated when the file
   ! does not give them, which passes them on as absent arguments.
   type :: AttributeFields
      type(CallbackValueType) :: value_type
      logical :: is_list = .false.
      type(CallbackAttributeScope), allocatable :: scope
      character(:), allocatable :: host_argument
      logical, allocatable :: required
      integer(INT64), allocatable :: default_i, default_i_list(:)
      integer(INT64), allocatable :: allowed_i(:)
      real(REAL64), allocatable :: default_r, default_r_list(:)
      logical, allocatable :: default_l, default_l_list(:)
      character(:), allocatable :: default_s
      character(ESMF_MAXSTR), allocatable :: default_s_list(:), allowed_s(:)
   end type AttributeFields

contains

   module subroutine load_attributes(entry_cfg, iface, path, iface_name, rc)
      type(ESMF_HConfig), intent(in) :: entry_cfg
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: path, iface_name
      integer, optional, intent(out) :: rc

      type(ESMF_HConfig) :: attrs_cfg, one_cfg
      type(ESMF_HConfigIter) :: iter, b, e
      character(:), allocatable :: name
      logical :: has_attributes
      integer :: status

      has_attributes = ESMF_HConfigIsDefined(entry_cfg, &
           keyString='attributes', _RC)
      _RETURN_UNLESS(has_attributes)

      attrs_cfg = ESMF_HConfigCreateAt(entry_cfg, keyString='attributes', _RC)

      b = ESMF_HConfigIterBegin(attrs_cfg, _RC)
      e = ESMF_HConfigIterEnd(attrs_cfg, _RC)
      iter = b
      do while (ESMF_HConfigIterLoop(iter, b, e, rc=status))
         _VERIFY(status)
         name = ESMF_HConfigAsStringMapKey(iter, _RC)
         one_cfg = ESMF_HConfigCreateAtMapVal(iter, _RC)

         call declare_one_attribute(one_cfg, iface, path, iface_name, name, &
              _RC)

         call ESMF_HConfigDestroy(one_cfg, _RC)
      end do

      call ESMF_HConfigDestroy(attrs_cfg, _RC)

      _RETURN(_SUCCESS)
   end subroutine load_attributes

   subroutine declare_one_attribute(one_cfg, iface, path, iface_name, name, &
        rc)
      type(ESMF_HConfig), intent(in) :: one_cfg
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: path, iface_name, name
      integer, optional, intent(out) :: rc

      type(AttributeFields) :: fields
      character(:), allocatable :: msg
      integer :: status

      call check_no_unknown_keys(one_cfg, ATTRIBUTE_LEGAL_KEYS, path, &
           iface_name, 'attribute ' // name, _RC)

      call read_attribute_type(one_cfg, path, iface_name, name, fields, _RC)
      call read_attribute_scope(one_cfg, path, iface_name, name, fields, _RC)
      call read_attribute_flags(one_cfg, fields, _RC)
      call read_attribute_default(one_cfg, fields, _RC)
      call read_attribute_allowed(one_cfg, fields, _RC)

      call declare_attribute_from_fields(iface, name, fields, status)
      if (status /= 0) then
         msg = trim(path) // ': interface ' // iface_name // &
              ': could not declare attribute ' // name
         _FAIL(msg)
      end if

      _RETURN(_SUCCESS)
   end subroutine declare_one_attribute

   subroutine read_attribute_type(one_cfg, path, iface_name, name, fields, rc)
      type(ESMF_HConfig), intent(in) :: one_cfg
      character(*), intent(in) :: path, iface_name, name
      type(AttributeFields), intent(inout) :: fields
      integer, optional, intent(out) :: rc

      character(:), allocatable :: type_text, msg
      logical :: type_legal
      integer :: status

      call require_key(one_cfg, 'type', path, iface_name, &
           context='attribute ' // name, _RC)
      type_text = ESMF_HConfigAsString(one_cfg, keyString='type', _RC)
      call parse_value_type(type_text, fields%value_type, fields%is_list, &
           type_legal)
      if (.not. type_legal) then
         msg = trim(path) // ': interface ' // iface_name // &
              ': attribute ' // name // ': unknown type ' // type_text // &
              '; legal types: ' // VALUE_TYPE_LEGAL_VALUES
         _FAIL(msg)
      end if

      _RETURN(_SUCCESS)
   end subroutine read_attribute_type

   subroutine read_attribute_scope(one_cfg, path, iface_name, name, fields, rc)
      type(ESMF_HConfig), intent(in) :: one_cfg
      character(*), intent(in) :: path, iface_name, name
      type(AttributeFields), intent(inout) :: fields
      integer, optional, intent(out) :: rc

      character(:), allocatable :: scope_text, msg
      logical :: is_defined
      integer :: status

      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='scope', _RC)
      if (is_defined) then
         scope_text = ESMF_HConfigAsString(one_cfg, keyString='scope', _RC)
         select case (trim(scope_text))
         case ('member')
            allocate(fields%scope, source=CALLBACK_SCOPE_MEMBER)
         case ('state')
            allocate(fields%scope, source=CALLBACK_SCOPE_STATE)
         case default
            msg = trim(path) // ': interface ' // iface_name // &
                 ': attribute ' // name // ': unknown scope ' // &
                 scope_text // '; legal scopes: ' // SCOPE_LEGAL_VALUES
            _FAIL(msg)
         end select
      end if

      _RETURN(_SUCCESS)
   end subroutine read_attribute_scope

   subroutine read_attribute_flags(one_cfg, fields, rc)
      type(ESMF_HConfig), intent(in) :: one_cfg
      type(AttributeFields), intent(inout) :: fields
      integer, optional, intent(out) :: rc

      logical :: is_defined
      integer :: status

      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='host_argument', &
           _RC)
      if (is_defined) then
         fields%host_argument = ESMF_HConfigAsString(one_cfg, &
              keyString='host_argument', _RC)
      end if

      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='required', _RC)
      if (is_defined) then
         allocate(fields%required)
         fields%required = ESMF_HConfigAsLogical(one_cfg, &
              keyString='required', _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine read_attribute_flags

   subroutine read_attribute_default(one_cfg, fields, rc)
      type(ESMF_HConfig), intent(in) :: one_cfg
      type(AttributeFields), intent(inout) :: fields
      integer, optional, intent(out) :: rc

      logical :: is_defined
      integer :: status

      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='default', _RC)
      if (is_defined) then
         if (fields%is_list) then
            call read_default_list(one_cfg, fields, _RC)
         else
            call read_default_scalar(one_cfg, fields, _RC)
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine read_attribute_default

   subroutine read_default_list(one_cfg, fields, rc)
      type(ESMF_HConfig), intent(in) :: one_cfg
      type(AttributeFields), intent(inout) :: fields
      integer, optional, intent(out) :: rc

      integer :: status

      if (fields%value_type == CALLBACK_VALUE_INTEGER) then
         fields%default_i_list = ESMF_HConfigAsI8Seq(one_cfg, &
              keyString='default', _RC)
      else if (fields%value_type == CALLBACK_VALUE_REAL) then
         fields%default_r_list = ESMF_HConfigAsR8Seq(one_cfg, &
              keyString='default', _RC)
      else if (fields%value_type == CALLBACK_VALUE_LOGICAL) then
         fields%default_l_list = ESMF_HConfigAsLogicalSeq(one_cfg, &
              keyString='default', _RC)
      else
         fields%default_s_list = ESMF_HConfigAsStringSeq(one_cfg, &
              ESMF_MAXSTR, keyString='default', _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine read_default_list

   subroutine read_default_scalar(one_cfg, fields, rc)
      type(ESMF_HConfig), intent(in) :: one_cfg
      type(AttributeFields), intent(inout) :: fields
      integer, optional, intent(out) :: rc

      integer :: status

      if (fields%value_type == CALLBACK_VALUE_INTEGER) then
         allocate(fields%default_i)
         fields%default_i = ESMF_HConfigAsI8(one_cfg, keyString='default', &
              _RC)
      else if (fields%value_type == CALLBACK_VALUE_REAL) then
         allocate(fields%default_r)
         fields%default_r = ESMF_HConfigAsR8(one_cfg, keyString='default', &
              _RC)
      else if (fields%value_type == CALLBACK_VALUE_LOGICAL) then
         allocate(fields%default_l)
         fields%default_l = ESMF_HConfigAsLogical(one_cfg, &
              keyString='default', _RC)
      else
         fields%default_s = ESMF_HConfigAsString(one_cfg, &
              keyString='default', _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine read_default_scalar

   subroutine read_attribute_allowed(one_cfg, fields, rc)
      type(ESMF_HConfig), intent(in) :: one_cfg
      type(AttributeFields), intent(inout) :: fields
      integer, optional, intent(out) :: rc

      logical :: is_defined
      integer :: status

      is_defined = ESMF_HConfigIsDefined(one_cfg, keyString='allowed', _RC)
      if (is_defined) then
         if (fields%value_type == CALLBACK_VALUE_INTEGER) then
            fields%allowed_i = ESMF_HConfigAsI8Seq(one_cfg, &
                 keyString='allowed', _RC)
         else
            fields%allowed_s = ESMF_HConfigAsStringSeq(one_cfg, &
                 ESMF_MAXSTR, keyString='allowed', _RC)
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine read_attribute_allowed

   ! The components move into local allocatables because ifx does not
   ! treat an unallocated allocatable component as an absent optional
   ! argument.
   subroutine declare_attribute_from_fields(iface, name, fields, status)
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: name
      type(AttributeFields), intent(inout) :: fields
      integer, intent(out) :: status

      type(CallbackAttributeScope), allocatable :: scope
      character(:), allocatable :: host_argument
      logical, allocatable :: required

      call move_alloc(fields%scope, scope)
      call move_alloc(fields%host_argument, host_argument)
      call move_alloc(fields%required, required)

      if (fields%value_type == CALLBACK_VALUE_INTEGER) then
         call declare_integer_attribute(iface, name, fields, scope, &
              host_argument, required, status)
      else if (fields%value_type == CALLBACK_VALUE_REAL) then
         call declare_real_attribute(iface, name, fields, scope, &
              host_argument, required, status)
      else if (fields%value_type == CALLBACK_VALUE_LOGICAL) then
         call declare_logical_attribute(iface, name, fields, scope, &
              host_argument, required, status)
      else
         call declare_string_attribute(iface, name, fields, scope, &
              host_argument, required, status)
      end if
   end subroutine declare_attribute_from_fields

   subroutine declare_integer_attribute(iface, name, fields, scope, &
        host_argument, required, status)
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: name
      type(AttributeFields), intent(inout) :: fields
      type(CallbackAttributeScope), allocatable, intent(in) :: scope
      character(:), allocatable, intent(in) :: host_argument
      logical, allocatable, intent(in) :: required
      integer, intent(out) :: status

      integer(INT64), allocatable :: default_i, default_i_list(:)
      integer(INT64), allocatable :: allowed_i(:)

      call move_alloc(fields%default_i, default_i)
      call move_alloc(fields%default_i_list, default_i_list)
      call move_alloc(fields%allowed_i, allowed_i)

      if (fields%is_list) then
         call iface%declare_attribute(name, fields%value_type, &
              is_list=fields%is_list, scope=scope, &
              host_argument=host_argument, required=required, &
              default_list=default_i_list, allowed_values=allowed_i, &
              rc=status)
      else
         call iface%declare_attribute(name, fields%value_type, &
              is_list=fields%is_list, scope=scope, &
              host_argument=host_argument, required=required, &
              default=default_i, allowed_values=allowed_i, rc=status)
      end if
   end subroutine declare_integer_attribute

   ! Real and logical attributes pass the string allowed set (unallocated
   ! unless the file gave one); declare_attribute rejects it for them.
   subroutine declare_real_attribute(iface, name, fields, scope, &
        host_argument, required, status)
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: name
      type(AttributeFields), intent(inout) :: fields
      type(CallbackAttributeScope), allocatable, intent(in) :: scope
      character(:), allocatable, intent(in) :: host_argument
      logical, allocatable, intent(in) :: required
      integer, intent(out) :: status

      real(REAL64), allocatable :: default_r, default_r_list(:)
      character(ESMF_MAXSTR), allocatable :: allowed_s(:)

      call move_alloc(fields%default_r, default_r)
      call move_alloc(fields%default_r_list, default_r_list)
      call move_alloc(fields%allowed_s, allowed_s)

      if (fields%is_list) then
         call iface%declare_attribute(name, fields%value_type, &
              is_list=fields%is_list, scope=scope, &
              host_argument=host_argument, required=required, &
              default_list=default_r_list, allowed_values=allowed_s, &
              rc=status)
      else
         call iface%declare_attribute(name, fields%value_type, &
              is_list=fields%is_list, scope=scope, &
              host_argument=host_argument, required=required, &
              default=default_r, allowed_values=allowed_s, rc=status)
      end if
   end subroutine declare_real_attribute

   subroutine declare_logical_attribute(iface, name, fields, scope, &
        host_argument, required, status)
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: name
      type(AttributeFields), intent(inout) :: fields
      type(CallbackAttributeScope), allocatable, intent(in) :: scope
      character(:), allocatable, intent(in) :: host_argument
      logical, allocatable, intent(in) :: required
      integer, intent(out) :: status

      logical, allocatable :: default_l, default_l_list(:)
      character(ESMF_MAXSTR), allocatable :: allowed_s(:)

      call move_alloc(fields%default_l, default_l)
      call move_alloc(fields%default_l_list, default_l_list)
      call move_alloc(fields%allowed_s, allowed_s)

      if (fields%is_list) then
         call iface%declare_attribute(name, fields%value_type, &
              is_list=fields%is_list, scope=scope, &
              host_argument=host_argument, required=required, &
              default_list=default_l_list, allowed_values=allowed_s, &
              rc=status)
      else
         call iface%declare_attribute(name, fields%value_type, &
              is_list=fields%is_list, scope=scope, &
              host_argument=host_argument, required=required, &
              default=default_l, allowed_values=allowed_s, rc=status)
      end if
   end subroutine declare_logical_attribute

   subroutine declare_string_attribute(iface, name, fields, scope, &
        host_argument, required, status)
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: name
      type(AttributeFields), intent(inout) :: fields
      type(CallbackAttributeScope), allocatable, intent(in) :: scope
      character(:), allocatable, intent(in) :: host_argument
      logical, allocatable, intent(in) :: required
      integer, intent(out) :: status

      character(:), allocatable :: default_s
      character(ESMF_MAXSTR), allocatable :: default_s_list(:), allowed_s(:)

      call move_alloc(fields%default_s, default_s)
      call move_alloc(fields%default_s_list, default_s_list)
      call move_alloc(fields%allowed_s, allowed_s)

      if (fields%is_list) then
         call iface%declare_attribute(name, fields%value_type, &
              is_list=fields%is_list, scope=scope, &
              host_argument=host_argument, required=required, &
              default_list=default_s_list, allowed_values=allowed_s, &
              rc=status)
      else
         call iface%declare_attribute(name, fields%value_type, &
              is_list=fields%is_list, scope=scope, &
              host_argument=host_argument, required=required, &
              default=default_s, allowed_values=allowed_s, rc=status)
      end if
   end subroutine declare_string_attribute

end submodule CallbackRegistrationLoader_Attributes_smod
