#include "MAPL_ErrLog.h"
#include "unused_dummy.H"

! A writer group that writes one netCDF-4 file with collective parallel I/O.
module pFIO_NetCDF4ParallelWriterMod
   use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_loc, c_f_pointer
   use, intrinsic :: iso_fortran_env, only: REAL32, REAL64, INT32, INT64
   use mapl_KeywordEnforcer_mod
   use mapl_ErrorHandling_mod
   use pFIO_ConstantsMod
   use pFIO_UtilitiesMod
   use pFIO_CollectiveStageDataMessageMod
   use pFIO_AbstractMessageMod
   use pFIO_MessageVectorMod
   use pFIO_ForwardDataAndMessageMod
   use pFIO_FileMetadataMod
   use pFIO_NetCDF4_FileFormatterMod
   use pFIO_AbstractParallelWriterMod
   use gFTL_StringInteger64Map
   use mpi

   implicit none
   private

   public :: NetCDF4ParallelWriter

   type, extends(AbstractParallelWriter) :: NetCDF4ParallelWriter
   contains
      procedure :: is_available
      procedure :: write_collection
   end type NetCDF4ParallelWriter

contains

   logical function is_available(this)
      class(NetCDF4ParallelWriter), intent(in) :: this
      is_available = pfio_netcdf_has_parallel()
      _UNUSED_DUMMY(this)
   end function is_available

   ! Each member receives the blocks of the clients of the front ranks on its node.
   ! For each variable every member makes the same number of collective put calls (the
   ! largest number of blocks on any member); members with fewer blocks pad with
   ! zero-count calls.
   subroutine write_collection(this, file_done, rc)
      class(NetCDF4ParallelWriter), target, intent(inout) :: this
      character(len=*), intent(out) :: file_done
      integer, optional, intent(out) :: rc

      integer :: status, ierror, group_rank
      integer :: nlocal, nvar, nblock, i, j, k, v, b
      integer, allocatable :: nblocks(:), max_blocks(:), first(:), fill(:), blk_front(:), blk_msg(:)
      integer(kind=INT64), allocatable :: blk_offset(:)
      integer(kind=INT64) :: offset, nwords
      type (MessageVector) :: variables
      type (FileMetadata) :: fmd
      type (ForwardDataAndMessage), allocatable, target :: f_d_ms(:)
      type (StringInteger64Map) :: var_index
      class (AbstractMessage), pointer :: msg, block_msg
      type (NetCDF4_FileFormatter) :: formatter
      character(len=:), allocatable :: file_name
      logical :: f_exist
      real(kind=REAL64) :: t0, file_size
      type (c_ptr) :: address

      t0 = MPI_Wtime()
      call MPI_Comm_rank(this%comm, group_rank, ierror)
      _VERIFY(ierror)

      ! 1) file metadata and the ordered variable messages
      call this%receive_metadata(fmd, variables, _RC)

      nvar = variables%size()
      _ASSERT(nvar > 0, 'a writer group got a collection without variables')
      do v = 1, nvar
         msg => variables%at(v)
         select type (q => msg)
         type is (CollectiveStageDataMessage)
            call var_index%insert(i_to_string(q%request_id), int(v, INT64))
            if (v == 1) file_name = trim(q%file_name)
         class default
            _FAIL('a writer group got a message that is not collective stage data')
         end select
      end do

      ! 2) the blocks from the front ranks on this node
      call this%receive_local_blocks(f_d_ms, file_size, _RC)
      nlocal = size(f_d_ms)
      allocate(nblocks(nvar), source=0)
      do i = 1, nlocal
         do j = 1, f_d_ms(i)%msg_vec%size()
            call get_block(f_d_ms(i)%msg_vec%at(j), v, nwords, _RC)
            nblocks(v) = nblocks(v) + 1
         end do
      end do

      ! 3) index the blocks of each variable
      allocate(first(nvar+1))
      first(1) = 1
      do v = 1, nvar
         first(v+1) = first(v) + nblocks(v)
      end do
      nblock = first(nvar+1) - 1
      allocate(blk_front(nblock), blk_msg(nblock), blk_offset(nblock))
      fill = first(1:nvar)
      do i = 1, nlocal
         offset = 0
         do j = 1, f_d_ms(i)%msg_vec%size()
            call get_block(f_d_ms(i)%msg_vec%at(j), v, nwords, _RC)
            k = fill(v)
            blk_front(k) = i
            blk_msg(k) = j
            blk_offset(k) = offset
            fill(v) = k + 1
            offset = offset + nwords
         end do
      end do

      allocate(max_blocks(nvar))
      call MPI_Allreduce(nblocks, max_blocks, nvar, MPI_INTEGER, MPI_MAX, this%comm, ierror)
      _VERIFY(ierror)

      ! 4) write; one rank checks the file, so all agree even if the file system is slow to show it
      f_exist = .false.
      if (group_rank == 0) inquire(file=file_name, exist=f_exist)
      call MPI_Bcast(f_exist, 1, MPI_LOGICAL, 0, this%comm, ierror)
      _VERIFY(ierror)
      if (f_exist) then
         call formatter%open(file_name, pFIO_WRITE, comm=this%comm, collective=.true., _RC)
      else
         call formatter%create_par(file_name, mode=pFIO_NOCLOBBER, comm=this%comm, collective=.true., _RC)
         call formatter%write(fmd, _RC)
      end if

      do v = 1, nvar
         msg => variables%at(v)
         select type (q => msg)
         type is (CollectiveStageDataMessage)
            do k = 1, max_blocks(v)
               if (k > nblocks(v)) then
                  call put_slab(formatter, q, c_null_ptr, pad=.true., _RC)
                  cycle
               end if
               b = first(v) + k - 1
               i = blk_front(b)
               block_msg => f_d_ms(i)%msg_vec%at(blk_msg(b))
               address = c_null_ptr
               if (allocated(f_d_ms(i)%idata)) then
                  if (blk_offset(b) < size(f_d_ms(i)%idata, kind=INT64)) address = c_loc(f_d_ms(i)%idata(blk_offset(b)+1))
               end if
               select type (p => block_msg)
               type is (CollectiveStageDataMessage)
                  call put_slab(formatter, p, address, _RC)
               end select
            end do
         end select
      end do

      call formatter%close(_RC)

      do i = 1, nlocal
         call f_d_ms(i)%destroy(_RC)
      end do

      call this%finish(t0, file_size, file_name, file_done, _RC)

      _RETURN(_SUCCESS)
   contains

      ! The variable index of a block and its length in 4-byte words.
      subroutine get_block(block, var, words, rc)
         class (AbstractMessage), pointer, intent(in) :: block
         integer, intent(out) :: var
         integer(kind=INT64), intent(out) :: words
         integer, optional, intent(out) :: rc

         character(len=:), allocatable :: key

         var = 0
         words = 0
         select type (q => block)
         type is (CollectiveStageDataMessage)
            key = i_to_string(q%request_id)
            _ASSERT(var_index%count(key) > 0, 'variable '//q%var_name//' is not in the collection of the first client')
            var = int(var_index%at(key))
            words = word_size(q%type_kind) * product(int(q%count, INT64))
         class default
            _FAIL('a writer group got a message that is not collective stage data')
         end select
         _RETURN(_SUCCESS)
      end subroutine get_block

   end subroutine write_collection

   ! Writes one client's block at its place in the file; with pad, a zero-count call.
   subroutine put_slab(formatter, message, address, unusable, pad, rc)
      type (NetCDF4_FileFormatter), intent(inout) :: formatter
      type (CollectiveStageDataMessage), intent(in) :: message
      type (c_ptr), intent(in) :: address
      class (KeywordEnforcer), optional, intent(in) :: unusable
      logical, optional, intent(in) :: pad
      integer, optional, intent(out) :: rc

      integer :: status
      integer, allocatable :: start(:), count(:)
      integer(kind=INT64) :: n
      integer(kind=INT32), pointer :: i32(:)
      integer(kind=INT64), pointer :: i64(:)
      real(kind=REAL32),   pointer :: r32(:)
      real(kind=REAL64),   pointer :: r64(:)
      integer(kind=INT32), target, save :: no_i32(1)
      integer(kind=INT64), target, save :: no_i64(1)
      real(kind=REAL32),   target, save :: no_r32(1)
      real(kind=REAL64),   target, save :: no_r64(1)

      _ASSERT(size(message%count) > 0, 'scalar variable '//message%var_name//' cannot be written in parallel')
      start = message%global_start + message%start - 1
      count = message%count
      if (present(pad)) then
         if (pad) count = 0
      end if
      n = product(int(count, INT64))

      select case (message%type_kind)
      case (pFIO_INT32)
         i32 => no_i32
         if (n > 0) call c_f_pointer(address, i32, [n])
         call formatter%put_var(message%var_name, i32, start=start, count=count, _RC)
      case (pFIO_INT64)
         i64 => no_i64
         if (n > 0) call c_f_pointer(address, i64, [n])
         call formatter%put_var(message%var_name, i64, start=start, count=count, _RC)
      case (pFIO_REAL32)
         r32 => no_r32
         if (n > 0) call c_f_pointer(address, r32, [n])
         call formatter%put_var(message%var_name, r32, start=start, count=count, _RC)
      case (pFIO_REAL64)
         r64 => no_r64
         if (n > 0) call c_f_pointer(address, r64, [n])
         call formatter%put_var(message%var_name, r64, start=start, count=count, _RC)
      case default
         _FAIL('type of variable '//message%var_name//' is not supported in a parallel write')
      end select

      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(unusable)
   end subroutine put_slab

end module pFIO_NetCDF4ParallelWriterMod
