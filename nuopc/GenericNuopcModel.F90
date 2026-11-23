#include "MAPL.h"

! A NUOPC_Model that runs an ordinary MAPL component.
!
! The model is a cap, like CapDriver: it creates a generic MAPL component
! (outer "[name]" GridComp, its OuterMetaComponent and the user GridComp named
! in the hconfig), keeps its GriddedComponentDriver in private state, and
! drives it with MAPL phase indices from the NUOPC specializations. The model
! itself is not a generic GridComp and holds no MAPL meta object.
!
! NUOPC sets a model's internal clock only at IPDvXp07 (SetClock), after
! RealizeAccepted, and specializations do not see the clock the driver passes
! to earlier phases. So the MAPL SET_CLOCK phase runs in label_SetClock, after
! the MAPL structure is complete: MAPL components under NUOPC must not read
! their clock before INIT_USER.
!
! Every boundary field is offered "will provide", so the whole MAPL
! post-advertise sequence runs in label_RealizeProvided and the fields are
! realized there. Geometry is provided by the MAPL component; accepting a
! geometry from NUOPC is not supported yet.
module mapl_GenericNuopcModel_mod
   use esmf
   use NUOPC, only: NUOPC_CompDerive, NUOPC_CompSpecialize, NUOPC_CompGet
   use NUOPC, only: NUOPC_CompAttributeSet, NUOPC_GetStateMemberLists
   use NUOPC, only: NUOPC_SetTimestamp, NUOPC_IsAtTime
   use NUOPC_Model, only: modelSS => SetServices, NUOPC_ModelGet
   use NUOPC_Model, only: label_Advertise, label_ModifyAdvertised
   use NUOPC_Model, only: label_RealizeProvided, label_SetClock
   use NUOPC_Model, only: label_DataInitialize, label_CheckImport
   use NUOPC_Model, only: label_Advance, label_Finalize
   use mapl_generic_api, only: mapl_GridCompCreate, mapl_GenericSetServices
   use mapl_generic_api, only: MAPL_GridCompGetRegistry, MAPL_GridCompGetOuterMeta
   use mapl_component_api, only: MAPL_GriddedComponentDriver, MAPL_DriverInitializePhases
   use mapl_enums_api, only: MAPL_GENERIC_INIT_SET_CLOCK, MAPL_GENERIC_INIT_ADVERTISE
   use mapl_enums_api, only: MAPL_GENERIC_INIT_MODIFY_ADVERTISED
   use mapl_enums_api, only: MAPL_GENERIC_INIT_GEOM_A, MAPL_GENERIC_INIT_GEOM_B
   use mapl_enums_api, only: MAPL_GENERIC_INIT_REALIZE_PROVIDED, MAPL_GENERIC_INIT_ACCEPT_TRANSFER
   use mapl_enums_api, only: MAPL_GENERIC_INIT_REALIZE_ACCEPTED, MAPL_GENERIC_INIT_GRAPH_FREEZE
   use mapl_enums_api, only: MAPL_GENERIC_INIT_READ_RESTART, MAPL_GENERIC_INIT_USER
   use mapl_enums_api, only: MAPL_GENERIC_RUN_USER, MAPL_GENERIC_RUN_CLOCK_ADVANCE
   use mapl_OuterMetaComponent_mod, only: OuterMetaComponent
   use mapl_StateRegistry_mod, only: StateRegistry
   use mapl_MultiState_mod, only: MultiState
   use mapl_NuopcBoundary_mod, only: advertise_boundary, realize_boundary
   use mapl_NuopcBoundary_mod, only: BoundaryCopy, collect_import_copies, copy_imports
   use mapl_ErrorHandling_mod
   implicit none(type,external)
   private

   public :: SetServices

   type :: NuopcCap
      type(MAPL_GriddedComponentDriver) :: driver
      type(BoundaryCopy), allocatable :: import_copies(:)
   end type NuopcCap

   character(len=*), parameter :: CAP_PRIVATE_STATE = "MAPL::NuopcCap::private"

   ! Order of GENERIC_INIT_PHASE_SEQUENCE from GEOM_A through GRAPH_FREEZE,
   ! including the second realize/accept/realize pass. The geometry check
   ! runs after the first two.
   integer, parameter :: REALIZE_PHASES(*) = [ &
        MAPL_GENERIC_INIT_GEOM_A, &
        MAPL_GENERIC_INIT_GEOM_B, &
        MAPL_GENERIC_INIT_REALIZE_PROVIDED, &
        MAPL_GENERIC_INIT_ACCEPT_TRANSFER, &
        MAPL_GENERIC_INIT_REALIZE_ACCEPTED, &
        MAPL_GENERIC_INIT_REALIZE_PROVIDED, &
        MAPL_GENERIC_INIT_ACCEPT_TRANSFER, &
        MAPL_GENERIC_INIT_REALIZE_ACCEPTED, &
        MAPL_GENERIC_INIT_GRAPH_FREEZE]

contains

   subroutine SetServices(model, rc)
      type(ESMF_GridComp) :: model
      integer, intent(out) :: rc

      integer :: status, user_status
      type(NuopcCap), pointer :: cap
      type(ESMF_GridComp) :: mapl_gc
      type(ESMF_HConfig) :: hconfig
      character(len=ESMF_MAXSTR) :: name

      call NUOPC_CompDerive(model, modelSS, _RC)
      call NUOPC_CompGet(model, name=name, _RC)
      call ESMF_GridCompGet(model, hconfig=hconfig, _RC)

      ! No petlist: the MAPL component shares the model's VM.
      mapl_gc = mapl_GridCompCreate(trim(name), config=hconfig, _RC)
      call ESMF_GridCompSetServices(mapl_gc, mapl_GenericSetServices, _USERRC)

      _SET_NAMED_PRIVATE_STATE(model, NuopcCap, CAP_PRIVATE_STATE)
      cap => get_cap(model, _RC)
      ! The clock is set in label_SetClock, once NUOPC has one.
      cap%driver = MAPL_GriddedComponentDriver(mapl_gc)

      call NUOPC_CompSpecialize(model, specLabel=label_Advertise, specRoutine=advertise, _RC)
      call NUOPC_CompSpecialize(model, specLabel=label_ModifyAdvertised, specRoutine=modify_advertise, _RC)
      call NUOPC_CompSpecialize(model, specLabel=label_RealizeProvided, specRoutine=realize_provided, _RC)
      call NUOPC_CompSpecialize(model, specLabel=label_SetClock, specRoutine=set_clock, _RC)
      call NUOPC_CompSpecialize(model, specLabel=label_DataInitialize, specRoutine=data_initialize, _RC)
      call NUOPC_CompSpecialize(model, specLabel=label_CheckImport, specRoutine=check_import, _RC)
      call NUOPC_CompSpecialize(model, specLabel=label_Advance, specRoutine=advance, _RC)
      call NUOPC_CompSpecialize(model, specLabel=label_Finalize, specRoutine=finalize, _RC)

      _RETURN(_SUCCESS)
   end subroutine SetServices

   subroutine advertise(model, rc)
      type(ESMF_GridComp) :: model
      integer, intent(out) :: rc

      integer :: status
      type(NuopcCap), pointer :: cap
      type(ESMF_GridComp) :: mapl_gc
      type(StateRegistry), pointer :: registry
      type(ESMF_State) :: import_state, export_state
      character(len=ESMF_MAXSTR) :: name

      cap => get_cap(model, _RC)
      call cap%driver%initialize(phase_idx=MAPL_GENERIC_INIT_ADVERTISE, _RC)

      mapl_gc = cap%driver%get_gridcomp()
      call MAPL_GridCompGetRegistry(mapl_gc, registry=registry, _RC)
      call NUOPC_ModelGet(model, importState=import_state, exportState=export_state, _RC)
      call NUOPC_CompGet(model, name=name, _RC)
      call advertise_boundary(registry, import_state, ESMF_STATEINTENT_IMPORT, trim(name), _RC)
      call advertise_boundary(registry, export_state, ESMF_STATEINTENT_EXPORT, trim(name), _RC)

      _RETURN(_SUCCESS)
   end subroutine advertise

   subroutine modify_advertise(model, rc)
      type(ESMF_GridComp) :: model
      integer, intent(out) :: rc

      integer :: status
      type(NuopcCap), pointer :: cap

      cap => get_cap(model, _RC)
      call cap%driver%initialize(phase_idx=MAPL_GENERIC_INIT_MODIFY_ADVERTISED, _RC)

      _RETURN(_SUCCESS)
   end subroutine modify_advertise

   subroutine realize_provided(model, rc)
      type(ESMF_GridComp) :: model
      integer, intent(out) :: rc

      integer :: status
      type(NuopcCap), pointer :: cap
      type(ESMF_State) :: import_state, export_state
      type(MultiState) :: mapl_states
      type(ESMF_GridComp) :: mapl_gc
      type(StateRegistry), pointer :: registry

      cap => get_cap(model, _RC)

      call MAPL_DriverInitializePhases(cap%driver, phases=REALIZE_PHASES(1:2), _RC)
      call check_has_geom(cap, _RC)
      call MAPL_DriverInitializePhases(cap%driver, phases=REALIZE_PHASES(3:), _RC)

      call NUOPC_ModelGet(model, importState=import_state, exportState=export_state, _RC)
      mapl_states = cap%driver%get_states()
      call realize_boundary(import_state, mapl_states%importState, _RC)
      call realize_boundary(export_state, mapl_states%exportState, _RC)

      mapl_gc = cap%driver%get_gridcomp()
      call MAPL_GridCompGetRegistry(mapl_gc, registry=registry, _RC)
      call collect_import_copies(registry, cap%import_copies, _RC)

      _RETURN(_SUCCESS)
   end subroutine realize_provided

   ! NUOPC has just set the model's internal clock from the driver's.
   subroutine set_clock(model, rc)
      type(ESMF_GridComp) :: model
      integer, intent(out) :: rc

      integer :: status
      type(NuopcCap), pointer :: cap
      type(ESMF_Clock) :: model_clock, mapl_clock

      cap => get_cap(model, _RC)
      call NUOPC_ModelGet(model, modelClock=model_clock, _RC)
      mapl_clock = ESMF_ClockCreate(model_clock, _RC)
      call cap%driver%set_clock(mapl_clock)
      call cap%driver%initialize(phase_idx=MAPL_GENERIC_INIT_SET_CLOCK, _RC)

      _RETURN(_SUCCESS)
   end subroutine set_clock

   subroutine data_initialize(model, rc)
      type(ESMF_GridComp) :: model
      integer, intent(out) :: rc

      integer :: status
      type(NuopcCap), pointer :: cap
      type(ESMF_Clock) :: model_clock
      type(ESMF_State) :: export_state
      type(ESMF_Field), pointer :: export_fields(:)

      cap => get_cap(model, _RC)
      call cap%driver%initialize(phase_idx=MAPL_GENERIC_INIT_READ_RESTART, _RC)
      call copy_imports(cap%import_copies, _RC)
      call cap%driver%initialize(phase_idx=MAPL_GENERIC_INIT_USER, _RC)

      ! As NUOPC_ModelBase's default: stamp exports and report completion, so
      ! the driver's data-dependency loop can make progress.
      call NUOPC_ModelGet(model, modelClock=model_clock, exportState=export_state, _RC)
      export_fields => null()
      call NUOPC_GetStateMemberLists(export_state, fieldList=export_fields, _RC)
      if (associated(export_fields)) then
         call NUOPC_SetTimestamp(export_fields, model_clock, _RC)
         deallocate(export_fields)
      end if
      call NUOPC_CompAttributeSet(model, name="InitializeDataComplete", value="true", _RC)

      _RETURN(_SUCCESS)
   end subroutine data_initialize

   ! Replaces the NUOPC_ModelBase default: imports must be stamped at the
   ! model clock's current time, i.e. connectors run before the model.
   subroutine check_import(model, rc)
      type(ESMF_GridComp) :: model
      integer, intent(out) :: rc

      integer :: status
      type(ESMF_Clock) :: model_clock
      type(ESMF_State) :: import_state
      type(ESMF_Time) :: current_time
      logical :: all_at_time
      character(len=ESMF_MAXSTR) :: name

      call NUOPC_ModelGet(model, modelClock=model_clock, importState=import_state, _RC)
      call ESMF_ClockGet(model_clock, currTime=current_time, _RC)
      all_at_time = NUOPC_IsAtTime(import_state, current_time, _RC)
      call NUOPC_CompGet(model, name=name, _RC)
      _ASSERT(all_at_time, 'Import fields not at expected time for model <'//trim(name)//'>')

      _RETURN(_SUCCESS)
   end subroutine check_import

   ! One driver step of the MAPL component, as CapDriver does it. NUOPC
   ! advances the model clock itself afterwards.
   subroutine advance(model, rc)
      type(ESMF_GridComp) :: model
      integer, intent(out) :: rc

      integer :: status
      type(NuopcCap), pointer :: cap

      cap => get_cap(model, _RC)
      ! Only the first user run phase is run; NUOPC run phases are not yet
      ! mapped to MAPL user phases.
      call copy_imports(cap%import_copies, _RC)
      call cap%driver%run(phase_idx=MAPL_GENERIC_RUN_USER, _RC)
      call cap%driver%run(phase_idx=MAPL_GENERIC_RUN_CLOCK_ADVANCE, _RC)
      call cap%driver%clock_advance(_RC)

      _RETURN(_SUCCESS)
   end subroutine advance

   ! The MAPL component is finalized but not destroyed, as in CapDriver.
   subroutine finalize(model, rc)
      type(ESMF_GridComp) :: model
      integer, intent(out) :: rc

      integer :: status
      type(NuopcCap), pointer :: cap

      cap => get_cap(model, _RC)
      call cap%driver%finalize(_RC)

      _RETURN(_SUCCESS)
   end subroutine finalize

   ! Under NUOPC nothing above the MAPL component can supply a geometry yet.
   subroutine check_has_geom(cap, rc)
      type(NuopcCap), intent(inout) :: cap
      integer, optional, intent(out) :: rc

      integer :: status
      type(ESMF_GridComp) :: mapl_gc
      type(OuterMetaComponent), pointer :: outer_meta
      character(len=:), allocatable :: msg

      mapl_gc = cap%driver%get_gridcomp()
      call MAPL_GridCompGetOuterMeta(mapl_gc, outer_meta, _RC)
      msg = 'MAPL component <' // cap%driver%get_name() // '> has no geometry. Under ' // &
           'NUOPC it must declare one (mapl: geometry:); accepting a geometry from ' // &
           'NUOPC is not supported.'
      _ASSERT(outer_meta%has_geom(), msg)

      _RETURN(_SUCCESS)
   end subroutine check_has_geom

   function get_cap(model, rc) result(cap)
      type(NuopcCap), pointer :: cap
      type(ESMF_GridComp), intent(inout) :: model
      integer, optional, intent(out) :: rc

      integer :: status

      _GET_NAMED_PRIVATE_STATE(model, NuopcCap, CAP_PRIVATE_STATE, cap)

      _RETURN(_SUCCESS)
   end function get_cap

end module mapl_GenericNuopcModel_mod
