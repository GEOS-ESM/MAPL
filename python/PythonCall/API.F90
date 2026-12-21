! Call a plain Python function from Fortran.
!
!    type(MAPL_PythonArgs) :: args
!    call MAPL_PythonAddArg(args, 'u', u, rc=status)
!    call MAPL_PythonAddArg(args, 'dtdt', dtdt, rc=status)
!    call MAPL_PythonCall('pyMLINC.core', 'run', args, comm=comm, rc=status)
!
! MAPL_PythonClearArgs(args) removes all arguments so args can be reused.
!
! Arrays are shared with Python (no copy) and must stay allocated, at the same
! address, until the last MAPL_PythonCall that uses args. Scalars and strings
! are copied when added. With device='gpu', arrays are copied to the GPU
! (cupy) for the call and the writable ones copied back.

module mapl_PythonCall_api

   use mapl_PythonCall_mod, only: MAPL_PythonArgs => PythonArgs
   use mapl_PythonCall_mod, only: MAPL_PythonAddArg => PythonAddArg
   use mapl_PythonCall_mod, only: MAPL_PythonClearArgs => PythonClearArgs
   use mapl_PythonCall_mod, only: MAPL_PythonCall => PythonCall
   use mapl_PythonCall_mod, only: MAPL_PythonCheck => PythonCheck

   implicit none
   private

   public :: MAPL_PythonArgs
   public :: MAPL_PythonAddArg
   public :: MAPL_PythonClearArgs
   public :: MAPL_PythonCall
   public :: MAPL_PythonCheck

end module mapl_PythonCall_api
