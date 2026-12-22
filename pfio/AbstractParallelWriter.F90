#include "MAPL_ErrLog.h"

! A writer group of the MultiLayerServer: one back-end writer on every server node that
! writes one collection together. Every server rank holds the group (members), so the
! front ranks can route blocks and the captain can dispatch; only the members join it
! (comm and the context needed to receive and write). Extensions define the file format.
module pFIO_AbstractParallelWriterMod
   use, intrinsic :: iso_fortran_env, only: REAL64
   use mapl_ErrorHandling_mod
   use pFIO_FileMetadataMod
   use pFIO_MessageVectorMod
   use pFIO_MessageVectorUtilMod
   use pFIO_ForwardDataAndMessageMod
   use mpi
   use pFlogger, only: logging, Logger

   implicit none
   private

   public :: AbstractParallelWriter

   type, abstract :: AbstractParallelWriter
      integer :: id = -1
      integer, allocatable :: members(:)       ! (0:nnodes-1), back-end rank of the member on each node
      integer :: comm = MPI_COMM_NULL          ! the members, ordered by node; MPI_COMM_NULL on other ranks
      integer :: server_comm = MPI_COMM_NULL
      integer :: my_server_rank = -1
      integer :: my_node = -1
      integer, allocatable :: front_ranks(:)   ! (1:nfront), server rank of every front rank
      integer, allocatable :: local_fronts(:)  ! front indices on my node
   contains
      procedure :: initialize
      procedure :: join
      procedure :: member
      procedure :: is_member
      procedure :: is_idle
      procedure :: claim
      procedure :: send_job
      procedure :: free
      procedure, non_overridable :: free_comm
      procedure :: receive_metadata
      procedure :: receive_local_blocks
      procedure :: finish
      procedure(I_is_available), deferred :: is_available
      procedure(I_write_collection), deferred :: write_collection
   end type AbstractParallelWriter

   abstract interface

      logical function I_is_available(this)
         import AbstractParallelWriter
         class(AbstractParallelWriter), intent(in) :: this
      end function I_is_available

      ! Called by every member; file_done is the file name on the group root, else blank.
      subroutine I_write_collection(this, file_done, rc)
         import AbstractParallelWriter
         class(AbstractParallelWriter), target, intent(inout) :: this
         character(len=*), intent(out) :: file_done
         integer, optional, intent(out) :: rc
      end subroutine I_write_collection

   end interface

   type :: ReceiveBuffer
      integer :: request
      integer, allocatable :: buffer(:)
   end type ReceiveBuffer

contains

   subroutine initialize(this, id, members)
      class(AbstractParallelWriter), intent(inout) :: this
      integer, intent(in) :: id
      integer, intent(in) :: members(:)

      this%id = id
      if (allocated(this%members)) deallocate(this%members)
      allocate(this%members(0:size(members)-1), source=members)
   end subroutine initialize

   ! On a member only: the group communicator and what the member needs to receive and write.
   subroutine join(this, comm, server_comm, my_server_rank, my_node, front_ranks, front_node)
      class(AbstractParallelWriter), intent(inout) :: this
      integer, intent(in) :: comm
      integer, intent(in) :: server_comm
      integer, intent(in) :: my_server_rank
      integer, intent(in) :: my_node
      integer, intent(in) :: front_ranks(:)
      integer, intent(in) :: front_node(:)

      integer :: f

      this%comm = comm
      this%server_comm = server_comm
      this%my_server_rank = my_server_rank
      this%my_node = my_node
      this%front_ranks = front_ranks
      this%local_fronts = pack([(f, f = 1, size(front_node))], front_node == my_node)
   end subroutine join

   integer function member(this, node)
      class(AbstractParallelWriter), intent(in) :: this
      integer, intent(in) :: node
      member = this%members(node)
   end function member

   logical function is_member(this)
      class(AbstractParallelWriter), intent(in) :: this
      is_member = this%comm /= MPI_COMM_NULL
   end function is_member

   ! busy is indexed by back-end rank.
   logical function is_idle(this, busy)
      class(AbstractParallelWriter), intent(in) :: this
      logical, intent(in) :: busy(0:)
      is_idle = .not. any(busy(this%members))
   end function is_idle

   subroutine claim(this, busy)
      class(AbstractParallelWriter), intent(in) :: this
      logical, intent(inout) :: busy(0:)
      busy(this%members) = .true.
   end subroutine claim

   subroutine send_job(this, job, back_comm, rc)
      class(AbstractParallelWriter), intent(in) :: this
      integer, intent(in) :: job(:)
      integer, intent(in) :: back_comm
      integer, optional, intent(out) :: rc

      integer :: n, b, ierr

      do n = 0, size(this%members)-1
         b = this%members(n)
         call MPI_send(job, size(job), MPI_INTEGER, b, b, back_comm, ierr)
         _VERIFY(ierr)
      enddo
      _RETURN(_SUCCESS)
   end subroutine send_job

   ! An extension that holds more resources overrides free and calls free_comm.
   subroutine free(this, rc)
      class(AbstractParallelWriter), intent(inout) :: this
      integer, optional, intent(out) :: rc

      integer :: status

      call this%free_comm(_RC)
      _RETURN(_SUCCESS)
   end subroutine free

   subroutine free_comm(this, rc)
      class(AbstractParallelWriter), intent(inout) :: this
      integer, optional, intent(out) :: rc

      integer :: ierr

      if (this%comm /= MPI_COMM_NULL) then
         call MPI_Comm_free(this%comm, ierr)
         _VERIFY(ierr)
      end if
      _RETURN(_SUCCESS)
   end subroutine free_comm

   ! The file metadata and the ordered variable messages, sent by the front root to the
   ! group root and broadcast to the other members.
   subroutine receive_metadata(this, fmd, variables, rc)
      class(AbstractParallelWriter), intent(in) :: this
      type(FileMetadata), intent(out) :: fmd
      type(MessageVector), intent(out) :: variables
      integer, optional, intent(out) :: rc

      integer :: status, ierror, group_rank, sizes(2)
      integer :: MPI_STAT(MPI_STATUS_SIZE)
      integer, allocatable :: fmd_buffer(:), msg_buffer(:)

      call MPI_Comm_rank(this%comm, group_rank, ierror)
      _VERIFY(ierror)
      if (group_rank == 0) then
         call MPI_Recv(sizes(1), 1, MPI_INTEGER, this%front_ranks(1), this%my_server_rank, this%server_comm, &
              MPI_STAT, ierror)
         _VERIFY(ierror)
         allocate(fmd_buffer(sizes(1)))
         call MPI_Recv(fmd_buffer, sizes(1), MPI_INTEGER, this%front_ranks(1), this%my_server_rank, this%server_comm, &
              MPI_STAT, ierror)
         _VERIFY(ierror)
         call MPI_Recv(sizes(2), 1, MPI_INTEGER, this%front_ranks(1), this%my_server_rank, this%server_comm, &
              MPI_STAT, ierror)
         _VERIFY(ierror)
         allocate(msg_buffer(sizes(2)))
         call MPI_Recv(msg_buffer, sizes(2), MPI_INTEGER, this%front_ranks(1), this%my_server_rank, this%server_comm, &
              MPI_STAT, ierror)
         _VERIFY(ierror)
      end if
      call MPI_Bcast(sizes, 2, MPI_INTEGER, 0, this%comm, ierror)
      _VERIFY(ierror)
      if (group_rank /= 0) allocate(fmd_buffer(sizes(1)), msg_buffer(sizes(2)))
      call MPI_Bcast(fmd_buffer, sizes(1), MPI_INTEGER, 0, this%comm, ierror)
      _VERIFY(ierror)
      call MPI_Bcast(msg_buffer, sizes(2), MPI_INTEGER, 0, this%comm, ierror)
      _VERIFY(ierror)
      call FileMetadata_deserialize(fmd_buffer, fmd, _RC)
      call deserialize_message_vector(msg_buffer, variables, _RC)
      _RETURN(_SUCCESS)
   end subroutine receive_metadata

   ! The blocks of the clients of the front ranks on this node, one element per local
   ! front rank; nwords counts the received 4-byte words.
   subroutine receive_local_blocks(this, f_d_ms, nwords, rc)
      class(AbstractParallelWriter), intent(in) :: this
      type(ForwardDataAndMessage), allocatable, intent(out) :: f_d_ms(:)
      real(kind=REAL64), intent(out) :: nwords
      integer, optional, intent(out) :: rc

      integer :: status, ierror, i, f, nlocal, msg_size
      integer :: MPI_STAT(MPI_STATUS_SIZE)
      type(ReceiveBuffer), allocatable :: buffers(:)

      nlocal = size(this%local_fronts)
      allocate(buffers(nlocal))
      do i = 1, nlocal
         f = this%local_fronts(i)
         call MPI_Recv(msg_size, 1, MPI_INTEGER, this%front_ranks(f), this%my_server_rank, this%server_comm, &
              MPI_STAT, ierror)
         _VERIFY(ierror)
         allocate(buffers(i)%buffer(msg_size))
         call MPI_Irecv(buffers(i)%buffer(1), msg_size, MPI_INTEGER, this%front_ranks(f), this%my_server_rank, &
              this%server_comm, buffers(i)%request, ierror)
         _VERIFY(ierror)
      end do

      allocate(f_d_ms(nlocal))
      nwords = 0.
      do i = 1, nlocal
         call MPI_Wait(buffers(i)%request, MPI_STAT, ierror)
         _VERIFY(ierror)
         f_d_ms(i) = ForwardDataAndMessage()
         call f_d_ms(i)%deserialize(buffers(i)%buffer, _RC)
         deallocate(buffers(i)%buffer)
         if (allocated(f_d_ms(i)%idata)) nwords = nwords + size(f_d_ms(i)%idata)
      end do
      _RETURN(_SUCCESS)
   end subroutine receive_local_blocks

   ! Collective over the members: sums the written words and logs the speed on the group root.
   subroutine finish(this, t0, nwords, file_name, file_done, rc)
      class(AbstractParallelWriter), intent(in) :: this
      real(kind=REAL64), intent(in) :: t0
      real(kind=REAL64), intent(in) :: nwords
      character(len=*), intent(in) :: file_name
      character(len=*), intent(out) :: file_done
      integer, optional, intent(out) :: rc

      integer :: ierror, group_rank, group_size
      real(kind=REAL64) :: file_size, time, speed
      class(Logger), pointer :: lgr

      call MPI_Comm_rank(this%comm, group_rank, ierror)
      _VERIFY(ierror)
      call MPI_Comm_size(this%comm, group_size, ierror)
      _VERIFY(ierror)
      file_size = nwords
      call MPI_Allreduce(MPI_IN_PLACE, file_size, 1, MPI_DOUBLE_PRECISION, MPI_SUM, this%comm, ierror)
      _VERIFY(ierror)
      file_done = ' '
      if (group_rank == 0) then
         file_done = file_name
         time = MPI_Wtime() - t0
         file_size = file_size*4./1024./1024. ! 4-byte words to MB
         speed = file_size/max(time, tiny(time))
         lgr => logging%get_logger('MAPL.pfio')
         call lgr%info(" Group writing time: %f9.3 s, speed: %f9.3 MB/s, size: %f9.3 MB," // &
              " by writer group %i0 of %i0 nodes, file: %a", time, speed, file_size, this%id, group_size, file_name)
      end if
      _RETURN(_SUCCESS)
   end subroutine finish

end module pFIO_AbstractParallelWriterMod
