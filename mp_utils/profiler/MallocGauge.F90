#include "unused_dummy.H"

module mapl_MallocGauge_mod

   use, intrinsic :: iso_fortran_env, only: REAL64, INT64
#ifdef MAPL_HAVE_MALLINFO2
   use, intrinsic :: iso_c_binding, only : C_SIZE_T
#else
   use, intrinsic :: iso_c_binding, only : C_INT
#endif
   use mapl_AbstractGauge_mod

   implicit none
   private

   public :: MallocGauge

   type, extends(AbstractGauge) :: MallocGauge
      private
      integer(kind=INT64) :: baseline = 0
   contains
      procedure :: get_measurement
   end type MallocGauge

   interface MallocGauge
      module procedure :: new_MallocGauge
   end interface MallocGauge

! The two C interfaces return the same fields with different integer widths.
#if defined(MAPL_HAVE_MALLINFO2)
#define MALLINFO_KIND C_SIZE_T
#else
#define MALLINFO_KIND C_INT
#endif

   type, bind(C) :: mallinfo_t
      integer(MALLINFO_KIND) :: arena
      integer(MALLINFO_KIND) :: ordblks
      integer(MALLINFO_KIND) :: smblks
      integer(MALLINFO_KIND) :: hblks
      integer(MALLINFO_KIND) :: hblkhd
      integer(MALLINFO_KIND) :: usmblks
      integer(MALLINFO_KIND) :: fsmblks
      integer(MALLINFO_KIND) :: uordblks
      integer(MALLINFO_KIND) :: fordblks
      integer(MALLINFO_KIND) :: keepcost
   end type mallinfo_t

#if (defined(__INTEL_COMPILER) || defined(__GFORTRAN__)) && \
    (defined(MAPL_HAVE_MALLINFO2) || defined(MAPL_HAVE_MALLINFO))
#define MAPL_USE_MALLINFO
   interface
#ifdef MAPL_HAVE_MALLINFO2
      function mallinfo() result(info) bind(C,name="mallinfo2")
#else
      function mallinfo() result(info) bind(C,name="mallinfo")
#endif
         import mallinfo_t
         type(mallinfo_t) :: info
      end function mallinfo
   end interface
#endif

contains

   function new_MallocGauge() result(gauge)
      type (MallocGauge) :: gauge

      gauge%baseline = 0
   end function new_MallocGauge

   function get_measurement(this) result(mem_use)
      class (MallocGauge), intent(inout) :: this
      real(kind=REAL64) :: mem_use

      type(Mallinfo_t) :: info

      info = mallinfo()
      mem_use = info%uordblks

      _UNUSED_DUMMY(this)
   end function get_measurement

#ifndef MAPL_USE_MALLINFO
   function mallinfo() result(info)
      type(mallinfo_t) :: info
      info %uordblks = 0
   end function mallinfo
#endif
end module mapl_MallocGauge_mod

