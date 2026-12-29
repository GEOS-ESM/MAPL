! The set of characteristics a VariableSpec marks "deferred": the owning
! component records the value at realize time. See
! docs/graph/adding-a-characteristic.md for the checklist to add a new marker.
module mapl_DeferredCharacteristics_mod
   implicit none(type, external)
   private

   public :: DeferredCharacteristics
   public :: DEFERRED_UNGRIDDED_DIMS
   public :: DEFERRED_TYPEKIND
   public :: DEFERRED_VERTICAL_GRID
   public :: DEFERRED_VERTICAL_STAGGER
   public :: DEFERRED_VERTICAL_ALIGNMENT
   public :: NUM_DEFERRED_KINDS
   public :: deferred_key

   integer, parameter :: DEFERRED_UNGRIDDED_DIMS = 1
   integer, parameter :: DEFERRED_TYPEKIND = 2
   integer, parameter :: DEFERRED_VERTICAL_GRID = 3
   integer, parameter :: DEFERRED_VERTICAL_STAGGER = 4
   integer, parameter :: DEFERRED_VERTICAL_ALIGNMENT = 5
   integer, parameter :: NUM_DEFERRED_KINDS = 5

   type :: DeferredCharacteristics
      private
      logical :: marked(NUM_DEFERRED_KINDS) = .false.
   contains
      procedure :: mark
      procedure :: is_deferred
      procedure :: is_empty
   end type DeferredCharacteristics

   interface DeferredCharacteristics
      procedure :: construct
   end interface DeferredCharacteristics

contains

   ! The set holding exactly the given kinds; kinds out of range are ignored.
   pure function construct(kinds) result(set)
      type(DeferredCharacteristics) :: set
      integer, intent(in) :: kinds(:)

      integer :: i

      do i = 1, size(kinds)
         call set%mark(kinds(i))
      end do
   end function construct

   ! Kinds out of range are ignored.
   pure subroutine mark(this, kind)
      class(DeferredCharacteristics), intent(inout) :: this
      integer, intent(in) :: kind

      if (kind >= 1 .and. kind <= NUM_DEFERRED_KINDS) this%marked(kind) = .true.
   end subroutine mark

   pure logical function is_deferred(this, kind)
      class(DeferredCharacteristics), intent(in) :: this
      integer, intent(in) :: kind

      is_deferred = .false.
      if (kind >= 1 .and. kind <= NUM_DEFERRED_KINDS) is_deferred = this%marked(kind)
   end function is_deferred

   pure logical function is_empty(this)
      class(DeferredCharacteristics), intent(in) :: this

      is_empty = .not. any(this%marked)
   end function is_empty

   ! The YAML key a marker is reported under.
   function deferred_key(kind) result(key)
      character(:), allocatable :: key
      integer, intent(in) :: kind

      select case (kind)
      case (DEFERRED_UNGRIDDED_DIMS)
         key = 'ungridded_dims'
      case (DEFERRED_TYPEKIND)
         key = 'typekind'
      case (DEFERRED_VERTICAL_GRID)
         key = 'vertical_grid'
      case (DEFERRED_VERTICAL_STAGGER)
         key = 'vertical_dim_spec'
      case (DEFERRED_VERTICAL_ALIGNMENT)
         key = 'vertical_alignment'
      case default
         key = 'unknown'
      end select
   end function deferred_key

end module mapl_DeferredCharacteristics_mod
