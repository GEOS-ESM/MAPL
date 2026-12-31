#include "MAPL.h"

!------------------------------------------------------------------------------
! mapl_MockTracerOwner_mod: a test-only owner of one tracer that offers it
! to a turbulent_mixing Invoker. It touches only its own data.
!
! Everything shape-like is in the component's YAML: the INTERNAL tracer
! and air mass, and the export callback State (MIXING_CB unless the YAML
! section "tracer_owner" names another with callback_state) whose members
! alias those INTERNAL items. The graph matches a Handler to an Invoker's
! import by the callback interface, not by name. The YAML section
! "tracer_owner" holds what only Fortran
! can do at run time: the tracer's name, the callback attributes this owner
! sets (mix_like, and bottom_boundary when it differs from the interface
! default), the initial column profile, the air mass (one number for every
! layer, or one per layer; first_layer_mass_ramp r scales layer 1 by
! 1 + r*(i-1) along the first horizontal index), a constant source this
! owner adds to its own tracer on every Run (the part the owner computes itself;
! mixing is the callback's), a constant dry_deposition_velocity, and
! whether it attaches the get and put methods, and with put_noop true,
! attaches MAPL_NOOP_METHOD for put.
!
! An attribute left out of the YAML is not set, so a non-conforming owner
! is one with its mix_like missing or not allowed. extra_attribute_name
! and extra_attribute_value set one more string key in the member's
! interface namespace, for an owner whose key the interface does not declare.
!
! Counters of the attached methods are module-level for the test to read;
! the module sits in a shared library the test links, so the dlopen the
! framework does for the component finds the same module data.
!------------------------------------------------------------------------------
module mapl_MockTracerOwner_mod
   use mapl_Generic_api, only: MAPL_GridCompSetEntryPoint, MAPL_GridCompGet, &
        MAPL_GridCompGetInternalState
   use MAPL, only: MAPL_NOOP_METHOD
   use mapl_StateAddMethod_mod, only: StateAddMethod
   use mapl_InfoUtilities_mod, only: MAPL_InfoSetShared
   use mapl_TurbulentMixingConstants_mod, only: TURBULENT_MIXING_INTERFACE_NAME, &
        TURBULENT_MIXING_ARGUMENT_MIXED_QUANTITY, TURBULENT_MIXING_ATTRIBUTE_MIX_LIKE, &
        TURBULENT_MIXING_ATTRIBUTE_BOTTOM_BOUNDARY
   use mapl_ErrorHandling_mod
   use esmf
   implicit none(type, external)
   private

   public :: setServices
   public :: CALLBACK_STATE_NAME
   public :: AIR_MASS_NAME
   public :: get_method_calls
   public :: put_method_calls
   public :: reset_method_counters

   character(*), parameter :: CALLBACK_STATE_NAME = 'MIXING_CB'
   character(*), parameter :: AIR_MASS_NAME = 'AIRMASS'
   character(*), parameter :: OWNER_SECTION = 'tracer_owner'

   integer, save :: num_get_calls = 0
   integer, save :: num_put_calls = 0

contains

   subroutine setServices(gridcomp, rc)
      type(ESMF_GridComp) :: gridcomp
      integer, intent(out) :: rc

      integer :: status

      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_INITIALIZE, initialize, _RC)
      call MAPL_GridCompSetEntryPoint(gridcomp, ESMF_METHOD_RUN, run, phase_name='run', _RC)

      _RETURN(_SUCCESS)
   end subroutine setServices

   ! Fills the tracers, sets the attributes the interface asks the owner
   ! for, and attaches the methods. The callback States exist by now (the
   ! framework realizes them before the user initialize), and their
   ! members are the tracers themselves, so the profile written here is
   ! what the Invoker mixes.
   subroutine initialize(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gridcomp
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      type(ESMF_HConfig) :: hconfig, owner_cfg
      type(ESMF_State) :: internal_state, cb_state
      character(:), allocatable :: cb_name
      integer :: status

      call MAPL_GridCompGet(gridcomp, hconfig=hconfig, _RC)
      call MAPL_GridCompGetInternalState(gridcomp, internal_state, _RC)

      owner_cfg = ESMF_HConfigCreateAt(hconfig, keyString=OWNER_SECTION, _RC)
      call fill_air_mass(owner_cfg, internal_state, _RC)
      call get_callback_state_name(owner_cfg, cb_name, _RC)
      call ESMF_StateGet(exportState, cb_name, cb_state, _RC)
      call initialize_tracer(owner_cfg, internal_state, cb_state, _RC)
      call ESMF_HConfigDestroy(owner_cfg, _RC)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(clock)
   end subroutine initialize

   ! The export callback State's name: callback_state in the owner section,
   ! MIXING_CB when it is left out.
   subroutine get_callback_state_name(owner_cfg, name, rc)
      type(ESMF_HConfig), intent(in) :: owner_cfg
      character(:), allocatable, intent(out) :: name
      integer, optional, intent(out) :: rc

      logical :: is_present
      integer :: status

      name = CALLBACK_STATE_NAME
      is_present = ESMF_HConfigIsDefined(owner_cfg, keyString='callback_state', _RC)
      if (is_present) then
         name = ESMF_HConfigAsString(owner_cfg, keyString='callback_state', _RC)
      end if

      _RETURN(_SUCCESS)
   end subroutine get_callback_state_name

   subroutine fill_air_mass(owner_cfg, internal_state, rc)
      type(ESMF_HConfig), intent(in) :: owner_cfg
      type(ESMF_State), intent(in) :: internal_state
      integer, optional, intent(out) :: rc

      type(ESMF_Field) :: field
      real(ESMF_KIND_R8), pointer :: air_mass(:,:,:)
      real(ESMF_KIND_R8), allocatable :: per_layer(:)
      logical :: is_sequence, is_present
      real(ESMF_KIND_R8) :: ramp
      integer :: i, k, status

      call ESMF_StateGet(internal_state, AIR_MASS_NAME, field, _RC)
      call ESMF_FieldGet(field, farrayPtr=air_mass, _RC)
      is_sequence = ESMF_HConfigIsSequence(owner_cfg, keyString='air_mass', _RC)
      if (is_sequence) then
         per_layer = ESMF_HConfigAsR8Seq(owner_cfg, keyString='air_mass', _RC)
         _ASSERT(size(per_layer) == size(air_mass, 3), 'MockTracerOwner: air_mass list length is not the layer count')
         do k = 1, size(per_layer)
            air_mass(:,:,k) = per_layer(k)
         end do
      else
         air_mass = ESMF_HConfigAsR8(owner_cfg, keyString='air_mass', _RC)
      end if
      ! Layer 1 grows along the first horizontal index, so the layers' mass
      ! ratio differs from column to column.
      is_present = ESMF_HConfigIsDefined(owner_cfg, &
           keyString='first_layer_mass_ramp', _RC)
      if (is_present) then
         ramp = ESMF_HConfigAsR8(owner_cfg, keyString='first_layer_mass_ramp', &
              _RC)
         do i = 1, size(air_mass, 1)
            air_mass(i,:,1) = air_mass(i,:,1) * (1 + ramp * (i - 1))
         end do
      end if

      _RETURN(_SUCCESS)
   end subroutine fill_air_mass

   subroutine initialize_tracer(tracer_cfg, internal_state, cb_state, rc)
      type(ESMF_HConfig), intent(in) :: tracer_cfg
      type(ESMF_State), intent(in) :: internal_state
      type(ESMF_State), intent(inout) :: cb_state
      integer, optional, intent(out) :: rc

      type(ESMF_Field) :: field
      real(ESMF_KIND_R8), pointer :: tracer(:,:,:), deposition_velocity(:,:)
      real(ESMF_KIND_R8), allocatable :: profile(:)
      character(:), allocatable :: tracer_name, value, extra_name
      logical :: is_present, attach, put_noop
      integer :: k, status

      tracer_name = ESMF_HConfigAsString(tracer_cfg, keyString='tracer', _RC)
      call ESMF_StateGet(internal_state, tracer_name, field, _RC)
      call ESMF_FieldGet(field, farrayPtr=tracer, _RC)
      profile = ESMF_HConfigAsR8Seq(tracer_cfg, keyString='initial', _RC)
      _ASSERT(size(profile) == size(tracer, 3), 'MockTracerOwner: initial profile length is not the layer count')
      do k = 1, size(profile)
         tracer(:,:,k) = profile(k)
      end do

      is_present = ESMF_HConfigIsDefined(tracer_cfg, keyString='dry_deposition_velocity', _RC)
      if (is_present) then
         call ESMF_StateGet(internal_state, 'DDV_' // tracer_name, field, _RC)
         call ESMF_FieldGet(field, farrayPtr=deposition_velocity, _RC)
         deposition_velocity = ESMF_HConfigAsR8(tracer_cfg, keyString='dry_deposition_velocity', _RC)
      end if

      is_present = ESMF_HConfigIsDefined(tracer_cfg, keyString='mix_like', _RC)
      if (is_present) then
         value = ESMF_HConfigAsString(tracer_cfg, keyString='mix_like', _RC)
         call set_member_attribute(cb_state, TURBULENT_MIXING_ATTRIBUTE_MIX_LIKE, value, _RC)
      end if
      is_present = ESMF_HConfigIsDefined(tracer_cfg, keyString='bottom_boundary', _RC)
      if (is_present) then
         value = ESMF_HConfigAsString(tracer_cfg, keyString='bottom_boundary', _RC)
         call set_member_attribute(cb_state, TURBULENT_MIXING_ATTRIBUTE_BOTTOM_BOUNDARY, value, _RC)
      end if

      is_present = ESMF_HConfigIsDefined(tracer_cfg, keyString='extra_attribute_name', _RC)
      if (is_present) then
         extra_name = ESMF_HConfigAsString(tracer_cfg, keyString='extra_attribute_name', _RC)
         value = ESMF_HConfigAsString(tracer_cfg, keyString='extra_attribute_value', _RC)
         call set_member_attribute(cb_state, extra_name, value, _RC)
      end if

      is_present = ESMF_HConfigIsDefined(tracer_cfg, keyString='attach_methods', _RC)
      if (is_present) then
         attach = ESMF_HConfigAsLogical(tracer_cfg, keyString='attach_methods', _RC)
         if (attach) then
            call StateAddMethod(cb_state, 'get', get_method, _RC)
            is_present = ESMF_HConfigIsDefined(tracer_cfg, &
                 keyString='put_noop', _RC)
            put_noop = .false.
            if (is_present) then
               put_noop = ESMF_HConfigAsLogical(tracer_cfg, &
                    keyString='put_noop', _RC)
            end if
            if (put_noop) then
               call StateAddMethod(cb_state, 'put', MAPL_NOOP_METHOD, _RC)
            else
               call StateAddMethod(cb_state, 'put', put_method, _RC)
            end if
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine initialize_tracer

   ! The interface's attributes are member-scoped on mixed_quantity, so they
   ! live in that member's Info under "<interface>/<attribute>"; a key the
   ! interface does not declare goes in the same place.
   subroutine set_member_attribute(cb_state, attribute, value, rc)
      type(ESMF_State), intent(inout) :: cb_state
      character(*), intent(in) :: attribute
      character(*), intent(in) :: value
      integer, optional, intent(out) :: rc

      integer :: status

      call MAPL_InfoSetShared(cb_state, TURBULENT_MIXING_ARGUMENT_MIXED_QUANTITY, &
           TURBULENT_MIXING_INTERFACE_NAME // '/' // attribute, value, _RC)

      _RETURN(_SUCCESS)
   end subroutine set_member_attribute

   ! The owner's own process: a constant source added to every layer of
   ! its tracer. Mixing is not here; the Invoker's callback does it.
   subroutine run(gridcomp, importState, exportState, clock, rc)
      type(ESMF_GridComp) :: gridcomp
      type(ESMF_State) :: importState
      type(ESMF_State) :: exportState
      type(ESMF_Clock) :: clock
      integer, intent(out) :: rc

      type(ESMF_HConfig) :: hconfig, owner_cfg
      type(ESMF_State) :: internal_state
      type(ESMF_Field) :: field
      real(ESMF_KIND_R8), pointer :: tracer(:,:,:)
      character(:), allocatable :: tracer_name
      logical :: has_source
      integer :: status

      call MAPL_GridCompGet(gridcomp, hconfig=hconfig, _RC)
      call MAPL_GridCompGetInternalState(gridcomp, internal_state, _RC)

      owner_cfg = ESMF_HConfigCreateAt(hconfig, keyString=OWNER_SECTION, _RC)
      has_source = ESMF_HConfigIsDefined(owner_cfg, keyString='source', _RC)
      if (has_source) then
         tracer_name = ESMF_HConfigAsString(owner_cfg, keyString='tracer', _RC)
         call ESMF_StateGet(internal_state, tracer_name, field, _RC)
         call ESMF_FieldGet(field, farrayPtr=tracer, _RC)
         tracer = tracer + ESMF_HConfigAsR8(owner_cfg, keyString='source', _RC)
      end if
      call ESMF_HConfigDestroy(owner_cfg, _RC)

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(importState)
      _UNUSED_DUMMY(exportState)
      _UNUSED_DUMMY(clock)
   end subroutine run

   subroutine get_method(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      num_get_calls = num_get_calls + 1
      rc = ESMF_SUCCESS
      _UNUSED_DUMMY(state)
   end subroutine get_method

   subroutine put_method(state, rc)
      type(ESMF_State) :: state
      integer, intent(out) :: rc

      num_put_calls = num_put_calls + 1
      rc = ESMF_SUCCESS
      _UNUSED_DUMMY(state)
   end subroutine put_method

   integer function get_method_calls() result(n)
      n = num_get_calls
   end function get_method_calls

   integer function put_method_calls() result(n)
      n = num_put_calls
   end function put_method_calls

   subroutine reset_method_counters()
      num_get_calls = 0
      num_put_calls = 0
   end subroutine reset_method_counters

end module mapl_MockTracerOwner_mod

subroutine setServicesMockTracerOwner(gridcomp, rc)
   use esmf, only: ESMF_GridComp
   use mapl_ErrorHandling_mod
   use mapl_MockTracerOwner_mod, only: owner_setServices => setServices
   type(ESMF_GridComp) :: gridcomp
   integer, intent(out) :: rc

   integer :: status

   call owner_setServices(gridcomp, _RC)

   _RETURN(_SUCCESS)
end subroutine setServicesMockTracerOwner
