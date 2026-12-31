#include "MAPL.h"

submodule (mapl_CallbackRegistrationLoader_mod) &
     CallbackRegistrationLoader_Methods_smod
   use mapl_AccessSpec_mod, only: AccessSpec
   use mapl_AccessSpec_mod, only: MAPL_ACCESS_IN, MAPL_ACCESS_OUT
   use mapl_AccessSpec_mod, only: MAPL_ACCESS_INOUT
   use mapl_CallbackArgumentOptions_mod, only: CallbackArgumentOptions
   use mapl_ErrorHandling_mod
   implicit none(type, external)

contains

   module subroutine load_methods(entry_cfg, iface, path, iface_name, rc)
      type(ESMF_HConfig), intent(in) :: entry_cfg
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: path, iface_name
      integer, optional, intent(out) :: rc

      type(ESMF_HConfig) :: methods_cfg, method_cfg
      type(ESMF_HConfigIter) :: iter, b, e
      character(:), allocatable :: method_name, msg
      integer :: status, n

      call require_key(entry_cfg, 'methods', path, iface_name, _RC)

      methods_cfg = ESMF_HConfigCreateAt(entry_cfg, keyString='methods', _RC)
      n = ESMF_HConfigGetSize(methods_cfg, _RC)
      if (n < 1) then
         msg = trim(path) // ': interface ' // iface_name // &
              ': methods must declare at least one method'
         _FAIL(msg)
      end if

      b = ESMF_HConfigIterBegin(methods_cfg, _RC)
      e = ESMF_HConfigIterEnd(methods_cfg, _RC)
      iter = b
      do while (ESMF_HConfigIterLoop(iter, b, e, rc=status))
         _VERIFY(status)
         method_name = ESMF_HConfigAsStringMapKey(iter, _RC)
         method_cfg = ESMF_HConfigCreateAtMapVal(iter, _RC)

         call iface%declare_method(method_name, rc=status)
         if (status /= 0) then
            msg = trim(path) // ': interface ' // iface_name // &
                 ': could not declare method ' // method_name
            _FAIL(msg)
         end if

         call load_method_arguments(method_cfg, iface, path, iface_name, &
              method_name, _RC)

         call ESMF_HConfigDestroy(method_cfg, _RC)
      end do

      call ESMF_HConfigDestroy(methods_cfg, _RC)

      _RETURN(_SUCCESS)
   end subroutine load_methods

   subroutine load_method_arguments(method_cfg, iface, path, iface_name, &
        method_name, rc)
      type(ESMF_HConfig), intent(in) :: method_cfg
      type(CallbackInterface), intent(inout) :: iface
      character(*), intent(in) :: path, iface_name, method_name
      integer, optional, intent(out) :: rc

      type(ESMF_HConfigIter) :: iter, b, e
      type(ESMF_HConfig) :: val_cfg
      type(AccessSpec) :: access
      type(CallbackArgumentOptions) :: options
      character(:), allocatable :: arg_name, access_text, put_flavour_text, msg
      logical :: is_scalar, access_legal, has_options, has_put_flavour
      integer :: status

      b = ESMF_HConfigIterBegin(method_cfg, _RC)
      e = ESMF_HConfigIterEnd(method_cfg, _RC)
      iter = b
      do while (ESMF_HConfigIterLoop(iter, b, e, rc=status))
         _VERIFY(status)
         arg_name = ESMF_HConfigAsStringMapKey(iter, _RC)
         val_cfg = ESMF_HConfigCreateAtMapVal(iter, _RC)
         is_scalar = ESMF_HConfigIsScalar(val_cfg, _RC)
         has_options = .false.

         if (is_scalar) then
            access_text = ESMF_HConfigAsString(val_cfg, _RC)
         else
            call check_no_unknown_keys(val_cfg, METHOD_ARG_LEGAL_KEYS, &
                 path, iface_name, &
                 'method ' // method_name // ' argument ' // arg_name, &
                 _RC)

            call require_key(val_cfg, 'access', path, iface_name, &
                 context='method ' // method_name // ' argument ' // &
                 arg_name, _RC)
            access_text = ESMF_HConfigAsString(val_cfg, keyString='access', &
                 _RC)

            has_put_flavour = ESMF_HConfigIsDefined(val_cfg, &
                 keyString='put_flavour', _RC)
            if (has_put_flavour) then
               put_flavour_text = ESMF_HConfigAsString(val_cfg, &
                    keyString='put_flavour', _RC)
               call options%set_option('put_flavour', put_flavour_text, &
                    rc=status)
               if (status /= 0) then
                  msg = trim(path) // ': interface ' // iface_name // &
                       ': method ' // method_name // ': argument ' // &
                       arg_name // ': could not set put_flavour ' // &
                       put_flavour_text
                  _FAIL(msg)
               end if
               has_options = .true.
            end if
         end if

         call parse_access(access_text, access, access_legal)
         if (.not. access_legal) then
            msg = trim(path) // ': interface ' // iface_name // &
                 ': method ' // method_name // ': argument ' // arg_name // &
                 ': unknown access ' // access_text // &
                 '; legal access modes: ' // ACCESS_LEGAL_VALUES
            _FAIL(msg)
         end if

         if (has_options) then
            call iface%set_method_argument_access(method_name, arg_name, &
                 access, options=options, rc=status)
         else
            call iface%set_method_argument_access(method_name, arg_name, &
                 access, rc=status)
         end if
         if (status /= 0) then
            msg = trim(path) // ': interface ' // iface_name // &
                 ': method ' // method_name // &
                 ': could not set access for argument ' // arg_name
            _FAIL(msg)
         end if

         call ESMF_HConfigDestroy(val_cfg, _RC)
      end do

      _RETURN(_SUCCESS)
   end subroutine load_method_arguments

   subroutine parse_access(text, access, legal)
      character(*), intent(in) :: text
      type(AccessSpec), intent(out) :: access
      logical, intent(out) :: legal

      legal = .true.
      select case (trim(text))
      case ('in')
         access = MAPL_ACCESS_IN
      case ('out')
         access = MAPL_ACCESS_OUT
      case ('inout')
         access = MAPL_ACCESS_INOUT
      case default
         legal = .false.
      end select
   end subroutine parse_access

end submodule CallbackRegistrationLoader_Methods_smod
