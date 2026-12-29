! Runs MaplFramework%initialize itself with a `mapl: graph_mode:` key and
! checks the three graph settings of a hierarchy created afterwards. Its own
! program, not a
! pFUnit test: the pFUnit driver has already initialized MAPL, and a second
! initialize in one process would register its servers and vertical-grid
! factories twice.
!
! Command line argument: none, registry, both or graph. `none` passes a
! configuration without the key.
program graph_mode_init_check
   use mapl_MaplFramework_mod, only: MaplFramework
   use mapl_GraphMode_mod, only: default_graph_mode, &
        GRAPH_MODE_REGISTRY, GRAPH_MODE_GRAPH, GRAPH_MODE_BOTH
   use mapl_HierarchyRegistry_mod, only: request_new_hierarchy, &
        get_hierarchy_resources, release_hierarchy
   use mapl_HierarchyResources_mod, only: HierarchyResources
   use mapl_HierarchyId_mod, only: HierarchyId
   use esmf
   implicit none(type, external)

   type(MaplFramework) :: framework
   type(ESMF_HConfig) :: hconfig
   type(HierarchyId) :: id
   type(HierarchyResources), pointer :: resources
   character(len=32) :: argument
   character(:), allocatable :: expected_mode
   logical :: expected_owns, expected_materialize
   integer :: status

   call get_command_argument(1, argument)
   select case (trim(argument))
   case ('none', 'registry')
      expected_mode = GRAPH_MODE_REGISTRY
      expected_owns = .false.
      expected_materialize = .false.
   case ('both')
      expected_mode = GRAPH_MODE_BOTH
      expected_owns = .false.
      expected_materialize = .true.
   case ('graph')
      expected_mode = GRAPH_MODE_GRAPH
      expected_owns = .true.
      expected_materialize = .true.
   case default
      error stop 'graph_mode_init_check: argument is not a mode'
   end select

   call ESMF_Initialize(rc=status, &
        defaultDefaultCalKind=ESMF_CALKIND_GREGORIAN)
   if (status /= 0) error stop 'graph_mode_init_check: ESMF_Initialize failed'

   if (trim(argument) == 'none') then
      hconfig = ESMF_HConfigCreate(content='{mapl: {}}', rc=status)
   else
      hconfig = ESMF_HConfigCreate( &
           content='{mapl: {graph_mode: ' // trim(argument) // '}}', rc=status)
   end if
   if (status /= 0) error stop 'graph_mode_init_check: bad configuration'

   ! The process starts in registry, so only initialize can change it.
   if (default_graph_mode() /= GRAPH_MODE_REGISTRY) &
        error stop 'graph_mode_init_check: not registry before initialize'

   call framework%initialize(hconfig=hconfig, rc=status)
   if (status /= 0) error stop 'graph_mode_init_check: initialize failed'

   id = request_new_hierarchy(rc=status)
   if (status /= 0) error stop 'graph_mode_init_check: no new hierarchy'
   resources => get_hierarchy_resources(id)
   if (resources%graph_mode /= expected_mode) &
        error stop 'graph_mode_init_check: wrong graph mode'
   if (resources%owns_user_states .neqv. expected_owns) &
        error stop 'graph_mode_init_check: wrong owns-user-states'
   if (resources%materialize_extensions .neqv. expected_materialize) &
        error stop 'graph_mode_init_check: wrong extension materialization'
   call release_hierarchy(id)

   call framework%finalize(rc=status)
   if (status /= 0) error stop 'graph_mode_init_check: finalize failed'
   call ESMF_Finalize(rc=status)
end program graph_mode_init_check
