#include "MAPL_ErrLog.h"
#include "unused_dummy.H"

module pFIO_MultiLayerServerMod
   use, intrinsic :: iso_c_binding, only: c_ptr
   use, intrinsic :: iso_c_binding, only: c_loc
   use, intrinsic :: iso_fortran_env, only: REAL64, INT64
   use, intrinsic :: iso_c_binding, only: c_f_pointer
   use mapl_Profiler_mod
   use mapl_ErrorHandling_mod
   use pFIO_ConstantsMod
   use pFIO_CollectiveStageDataMessageMod
   use pFIO_UtilitiesMod
   use pFIO_AbstractDirectoryServiceMod
   use pFIO_ServerThreadMod
   use pFIO_ServerThreadVectorMod
   use pFIO_AbstractSocketMod
   use pFIO_AbstractSocketVectorMod
   use pFIO_AbstractServerMod
   use gFTL_StringInteger64Map
   use pFIO_AbstractMessageMod
   use pFIO_AbstractCollectiveDataMessageMod
   use pFIO_AbstractDataMessageMod
   use pFIO_AbstractDataReferenceMod
   use pFIO_AbstractDataReferenceVectorMod
   use pFIO_ShmemReferenceMod
   use pFIO_RDMAReferenceMod
   use pFIO_LocalMemReferenceMod
   use pFIO_MessageVectorMod
   use pFIO_MessageVectorUtilMod
   use pFIO_ForwardDataAndMessageMod
   use pFIO_AbstractParallelWriterMod
   use pFIO_NetCDF4ParallelWriterMod
#ifdef PFIO_HAS_ADIOS2
   use pFIO_ADIOS2ParallelWriterMod
#endif
   use pFIO_HistoryCollectionMod
   use pFIO_HistoryCollectionVectorMod
   use pFIO_HistoryCollectionVectorUtilMod
   use pFIO_BaseServerMod
   use pFIO_IntArrayMod
   use pFIO_StringIntArrayMapMod
   use mapl_SplitCommunicator_mod
   use mapl_SimpleCommSplitter_mod
   use pFIO_MpiSocketMod
   use gFTL_IntegerVector
   use pFIO_AbstractRequestHandleMod
   use pFIO_FileMetadataMod
   use pFIO_IntegerMessageMapMod
   use gFTL2_StringSet
   use mpi
   use pFlogger, only: logging, Logger

   implicit none
   private

   public :: MultiLayerServer
   public :: DEFAULT_MAX_FORWARD_SIZE_MB
   public :: DEFAULT_PARALLEL_WRITER

   ! A collection whose data for one write exceeds this is written by a writer group
   ! (one writer per node) in parallel instead of by one back-end writer.
   integer, parameter :: DEFAULT_MAX_FORWARD_SIZE_MB = 4096
   ! File format of the writer groups: 'netcdf4' or 'adios2' (ADIOS2 BP5).
   character(len=*), parameter :: DEFAULT_PARALLEL_WRITER = 'netcdf4'

   integer, parameter :: ROUTE_UNDECIDED = 0
   integer, parameter :: ROUTE_FORWARD   = 1
   integer, parameter :: ROUTE_GROUP     = 2

   integer, parameter :: JOB_SINGLE = 1
   integer, parameter :: JOB_GROUP  = 2

   type :: vector_array
      integer :: request
      integer, allocatable :: buffer(:)
   end type

   type,extends (BaseServer) :: MultiLayerServer
      character(len=:), allocatable :: port_name
      integer :: front_Comm
      integer :: back_Comm
      integer :: server_Comm
      integer :: nwriter ! nback or number of back end
      integer :: nfront  ! number of front end
      logical :: I_am_front_root
      logical :: I_am_back_root
      integer, allocatable :: back_ranks(:)
      integer, allocatable :: front_ranks(:)
      class(vector_array), allocatable :: buffers(:)
      type(SimpleCommSplitter) :: splitter
      integer(kind=INT64) :: max_forward_bytes
      ! Indexed by collection id. Fixed at the first write so that one file is
      ! never written by both a single writer and a writer group.
      integer, allocatable :: route(:)
      ! Writer layout: slots 0..nwriter_per_node-nparallel-1 of every node write small
      ! collections (back-end rank 0, the captain, is slot 0 of its node and does not write);
      ! the last nparallel slots of every node form the writer groups, one member per node.
      integer :: nwriter_per_node
      integer :: nnodes
      integer :: nparallel
      integer :: my_node
      integer, allocatable :: back_node(:)        ! (0:nwriter-1)
      integer, allocatable :: back_slot(:)        ! (0:nwriter-1)
      integer, allocatable :: front_node(:)       ! (1:nfront)
      class(AbstractParallelWriter), allocatable :: parallel_writers(:) ! (0:nparallel-1), the writer groups
      integer :: my_writer                        ! the group this rank is a member of, or -1
      character(len=:), allocatable :: parallel_writer
   contains
      procedure :: start
      procedure :: start_back
      procedure :: get_communicator
      procedure :: receive_output_data
      procedure :: set_writer_layout
      procedure :: create_remote_win
      procedure :: put_dataToFile
      procedure :: clean_up
      procedure :: terminate_backend_server
   end type MultiLayerServer

   interface MultiLayerServer
      module procedure new_MultiLayerServer
   end interface MultiLayerServer

   integer, parameter :: FNAME_LEN = 512

contains

   ! nparallel_writers_per_node: writer slots per node used by writer groups; absent or
   ! negative picks 1 when that leaves a small-collection writer, else 0.
   ! nvirtual_nodes: lets a server on one node act as that many nodes (tests).
   ! parallel_writer: file format of the writer groups, see DEFAULT_PARALLEL_WRITER.
   function new_MultiLayerServer(server_comm, port_name, nwriter_per_node, with_profiler, max_forward_size_mb, &
        nparallel_writers_per_node, nvirtual_nodes, parallel_writer, rc) result(s)
      type (MultiLayerServer) :: s
      integer, intent(in) :: server_comm
      character(*), intent(in) :: port_name
      integer, intent (in) :: nwriter_per_node
      logical, optional, intent(in) :: with_profiler
      integer, optional, intent(in) :: max_forward_size_mb
      integer, optional, intent(in) :: nparallel_writers_per_node
      integer, optional, intent(in) :: nvirtual_nodes
      character(*), optional, intent(in) :: parallel_writer
      integer, optional, intent(out) :: rc

      integer :: s_rank, s_size
      integer :: ierror, status, local_rank
      type (SplitCommunicator)   ::  s_comm
      character(len=:), allocatable :: s_name
      integer :: MPI_STAT(MPI_STATUS_SIZE)
      type (MpiSocket), target :: dummy_socket
      integer :: nwriter
      integer, allocatable :: node_sizes(:)
      integer :: max_mb
      integer :: nnodes, nvnodes
      logical :: virtual_layout

      _ASSERT(nwriter_per_node >= 1, 'nwriter_per_node must be at least 1')
      nvnodes = 1
      if (present(nvirtual_nodes)) nvnodes = nvirtual_nodes
      _ASSERT(nvnodes >= 1, 'nvirtual_nodes must be at least 1')
      s%parallel_writer = DEFAULT_PARALLEL_WRITER
      if (present(parallel_writer)) then
         if (len_trim(parallel_writer) > 0) s%parallel_writer = trim(parallel_writer)
      end if

      max_mb = DEFAULT_MAX_FORWARD_SIZE_MB
      if (present(max_forward_size_mb)) max_mb = max_forward_size_mb
      _ASSERT(max_mb >= 0, 'max_forward_size_mb must not be negative')
      s%max_forward_bytes = int(max_mb, INT64) * 1024_INT64 * 1024_INT64
      allocate(s%route(0))

      s%server_comm = server_comm
      call MPI_Comm_size(s%server_comm, s_size , ierror)
      _VERIFY(ierror)
      s%splitter = SimpleCommsplitter(s%server_comm)
      node_sizes = s%splitter%get_node_sizes()

      ! if oserver size is smaller than one-node, than it means oserver and model coexist in one node
      _ASSERT(nvnodes == 1 .or. size(node_sizes) == 1, 'nvirtual_nodes is only for a server on one node')
      if (s_size < node_sizes(1) .or. nvnodes > 1) then
         virtual_layout = .true.
         nnodes = nvnodes
         _ASSERT(s_size > nwriter_per_node*nnodes, 'the server needs front-end ranks besides its writers')
         call s%splitter%add_group(npes = s_size - nwriter_per_node*nnodes, name="o_server_front", isolate_nodes=.false.)
         call s%splitter%add_group(npes = nwriter_per_node*nnodes,          name="o_server_back",  isolate_nodes=.false.)
      else
         virtual_layout = .false.
         nnodes = size(node_sizes)
         call s%splitter%add_group(npes_per_node = node_sizes(1)-nwriter_per_node, name="o_server_front", isolate_nodes=.false.)
         call s%splitter%add_group(npes_per_node = nwriter_per_node,               name="o_server_back",  isolate_nodes=.false.)
      endif

      s_comm = s%splitter%split(_RC)

      nwriter = nwriter_per_node*nnodes
      s%front_comm = MPI_COMM_NULL
      s%back_comm  = MPI_COMM_NULL
      s%nwriter    = nwriter
      s%nfront     = s_size - nwriter
      s%threads = ServerThreadVector()
      allocate(s%back_ranks(nwriter))
      allocate(s%front_ranks(s%nfront))
      call MPI_Comm_rank(s%server_comm, s_rank, ierror)
      _VERIFY(ierror)
      s_name = s_comm%get_name()
      s%I_am_front_root = .false.
      s%I_am_back_root = .false.
      if (index(s_name, 'o_server_front') /=0) then
         s%front_comm = s_comm%get_subcommunicator()
         call s%init(s%front_comm, s_name, with_profiler = with_profiler, _RC)
         s%port_name = trim(port_name)
         call MPI_Comm_rank(s%front_comm, local_rank, ierror)
         _VERIFY(ierror)
         if (s_rank == 0) then
           _ASSERT( local_rank == 0, "re-arrange the rank of the server_comm")
           s%I_am_front_root = .true.
           call MPI_recv(s%back_ranks, nwriter, MPI_INTEGER, MPI_ANY_SOURCE, 666, s%server_comm, MPI_STAT,ierror)
           _VERIFY(ierror)
         endif
         call MPI_Bcast(s%back_ranks, nwriter, MPI_INTEGER, 0, s%front_comm, ierror)
         _VERIFY(ierror)

         call MPI_AllGather(s_rank, 1, MPI_INTEGER, s%front_ranks, 1, MPI_INTEGER, s%front_comm, ierror)
         _VERIFY(ierror)
         if (local_rank ==0 ) then
            call MPI_Send(s%front_ranks, s_size-nwriter, MPI_INTEGER, s%back_ranks(1), 777, s%server_comm, ierror)
            _VERIFY(ierror)
         endif
         allocate(s%buffers(s%nwriter))
      endif

      if (index(s_name, 'o_server_back') /=0) then
         s%back_comm = s_comm%get_subcommunicator()
         call MPI_AllGather(s_rank, 1, MPI_INTEGER, s%back_ranks, 1, MPI_INTEGER, s%back_comm, ierror)
         _VERIFY(ierror)
         call MPI_Comm_rank(s%back_comm, local_rank, ierror)
         _VERIFY(ierror)
         if (local_rank ==0 ) then
            s%I_am_back_root = .true.
            call MPI_Send(s%back_ranks, nwriter, MPI_INTEGER, 0, 666, s%server_comm, ierror)
            _VERIFY(ierror)
         endif

         if (s_rank == s%back_ranks(1)) then
            _ASSERT( local_rank == 0, "re-arrange the rank of the server_comm")
            call MPI_recv(s%front_ranks, s%nfront, MPI_INTEGER, MPI_ANY_SOURCE, 777, s%server_comm, MPI_STAT,ierror)
            _VERIFY(ierror)
         endif

         call MPI_Bcast(s%front_ranks, s%nfront, MPI_INTEGER, 0, s%back_comm, ierror)
         _VERIFY(ierror)
         call s%set_status(1)
         call s%add_connection(dummy_socket)
         allocate(s%buffers(s%nfront))
         call s%init(s%back_comm, s_name, _RC)
      endif

      call s%set_writer_layout(nwriter_per_node, nnodes, virtual_layout, nparallel_writers_per_node, _RC)

      if (s_rank == 0) print*, "MultiServer Start: nfront, nwriter, writer groups", s%nfront, s%nwriter-1, s%nparallel
      _RETURN(_SUCCESS)
   end function new_MultiLayerServer

   ! Every server rank learns the node and slot of every writer, the node of every front
   ! rank, and the members of every writer group. Writer-group members join their group.
   subroutine set_writer_layout(this, nwriter_per_node, nnodes, virtual_layout, nparallel_writers_per_node, rc)
      class (MultiLayerServer), intent(inout) :: this
      integer, intent(in) :: nwriter_per_node
      integer, intent(in) :: nnodes
      logical, intent(in) :: virtual_layout
      integer, optional, intent(in) :: nparallel_writers_per_node
      integer, optional, intent(out) :: rc

      integer :: status, ierror, s_size, local_rank, my_node, b, f, n, g, color, nsmall, group_comm
      integer, allocatable :: node_of(:), per_node(:), members(:,:)
      logical :: explicit

      this%nwriter_per_node = nwriter_per_node
      this%nnodes = nnodes
      _ASSERT(this%nfront > 0, 'the server needs front-end ranks')

      if (virtual_layout) then
         if (this%front_comm /= MPI_COMM_NULL) then
            call MPI_Comm_rank(this%front_comm, local_rank, ierror)
            _VERIFY(ierror)
            my_node = (local_rank*nnodes)/this%nfront
         else
            call MPI_Comm_rank(this%back_comm, local_rank, ierror)
            _VERIFY(ierror)
            my_node = local_rank/nwriter_per_node
         end if
      else
         my_node = get_node_index(this%server_comm, _RC)
      end if
      this%my_node = my_node

      call MPI_Comm_size(this%server_comm, s_size, ierror)
      _VERIFY(ierror)
      allocate(node_of(0:s_size-1))
      call MPI_Allgather(my_node, 1, MPI_INTEGER, node_of, 1, MPI_INTEGER, this%server_comm, ierror)
      _VERIFY(ierror)

      allocate(this%back_node(0:this%nwriter-1), this%back_slot(0:this%nwriter-1))
      allocate(per_node(0:nnodes-1), source=0)
      do b = 0, this%nwriter-1
         n = node_of(this%back_ranks(b+1))
         _ASSERT(0 <= n .and. n < nnodes, 'a back-end writer is on an unexpected node')
         this%back_node(b) = n
         this%back_slot(b) = per_node(n)
         per_node(n) = per_node(n) + 1
      end do
      _ASSERT(all(per_node == nwriter_per_node), 'every server node needs nwriter_per_node back-end writers')
      allocate(this%front_node(this%nfront))
      do f = 1, this%nfront
         this%front_node(f) = node_of(this%front_ranks(f))
      end do
      _ASSERT(all(this%front_node >= 0 .and. this%front_node < nnodes), 'a front-end rank is on a node without writers')

      explicit = .false.
      if (present(nparallel_writers_per_node)) explicit = nparallel_writers_per_node >= 0
      if (explicit) then
         this%nparallel = nparallel_writers_per_node
         _ASSERT(this%nparallel < nwriter_per_node, 'nparallel_writers_per_node must be less than nwriter_per_node')
         ! The captain takes one small-collection slot and does not write.
         nsmall = (nwriter_per_node - this%nparallel)*nnodes - 1
         _ASSERT(this%nparallel == 0 .or. nsmall >= 1, 'nparallel_writers_per_node leaves no writer for small collections')
      else
         this%nparallel = 0
         if ((nwriter_per_node - 1)*nnodes - 1 >= 1) this%nparallel = 1
      end if

      allocate(members(0:this%nparallel-1, 0:nnodes-1), source=-1)
      do b = 0, this%nwriter-1
         g = this%back_slot(b) - (nwriter_per_node - this%nparallel)
         if (g >= 0) members(g, this%back_node(b)) = b
      end do

      select case (this%parallel_writer)
      case ('netcdf4')
         allocate(NetCDF4ParallelWriter :: this%parallel_writers(0:this%nparallel-1))
      case ('adios2')
#ifdef PFIO_HAS_ADIOS2
         allocate(ADIOS2ParallelWriter :: this%parallel_writers(0:this%nparallel-1))
#else
         _FAIL('parallel_writer adios2 needs MAPL built with ADIOS2')
#endif
      case default
         _FAIL('unknown parallel_writer '//this%parallel_writer//'; use netcdf4 or adios2')
      end select
      do g = 0, this%nparallel-1
         call this%parallel_writers(g)%initialize(g, members(g,:))
      end do

      this%my_writer = -1
      if (this%back_comm /= MPI_COMM_NULL) then
         call MPI_Comm_rank(this%back_comm, local_rank, ierror)
         _VERIFY(ierror)
         g = this%back_slot(local_rank) - (nwriter_per_node - this%nparallel)
         color = MPI_UNDEFINED
         if (g >= 0) color = g
         ! Ordered by node so that the member on node 0 is the group root.
         call MPI_Comm_split(this%back_comm, color, this%back_node(local_rank), group_comm, ierror)
         _VERIFY(ierror)
         if (g >= 0) then
            this%my_writer = g
            call this%parallel_writers(g)%join(group_comm, this%server_comm, this%back_ranks(local_rank+1), &
                 this%my_node, this%front_ranks, this%front_node)
         end if
      end if

      _RETURN(_SUCCESS)
   end subroutine set_writer_layout

   ! Index of the shared-memory node of the calling rank, counted in rank order of comm.
   integer function get_node_index(comm, rc) result(node)
      integer, intent(in) :: comm
      integer, optional, intent(out) :: rc

      integer :: node_comm, root_comm, node_rank, color, ierror

      node = 0
      call MPI_Comm_split_type(comm, MPI_COMM_TYPE_SHARED, 0, MPI_INFO_NULL, node_comm, ierror)
      _VERIFY(ierror)
      call MPI_Comm_rank(node_comm, node_rank, ierror)
      _VERIFY(ierror)
      color = MPI_UNDEFINED
      if (node_rank == 0) color = 0
      call MPI_Comm_split(comm, color, 0, root_comm, ierror)
      _VERIFY(ierror)
      if (node_rank == 0) then
         call MPI_Comm_rank(root_comm, node, ierror)
         _VERIFY(ierror)
         call MPI_Comm_free(root_comm, ierror)
         _VERIFY(ierror)
      end if
      call MPI_Bcast(node, 1, MPI_INTEGER, 0, node_comm, ierror)
      _VERIFY(ierror)
      call MPI_Comm_free(node_comm, ierror)
      _VERIFY(ierror)
      _RETURN(_SUCCESS)
   end function get_node_index

   subroutine start(this, rc)
      class (MultiLayerServer), target, intent(inout) :: this
      integer, optional, intent(out) :: rc
      integer :: status, g

      if ( this%front_comm /= MPI_COMM_NULL) then
         call start_front(_RC)
      endif

      if ( this%back_comm /= MPI_COMM_NULL) then
         call this%start_back(_RC)
      endif
      do g = 0, this%nparallel-1
         call this%parallel_writers(g)%free(_RC)
      enddo
      call this%splitter%free_sub_comm()
      _RETURN(_SUCCESS)
   contains

      subroutine start_front(rc)
         integer, optional, intent(out) :: rc

         class (ServerThread), pointer :: thread_ptr => null()
         integer :: i,client_size, status
         logical, allocatable :: mask(:)

         client_size = this%threads%size()

         allocate(this%serverthread_done_msgs(client_size))
         this%serverthread_done_msgs(:) = .false.

         allocate(mask(client_size))
         mask = .false.
         ! loop untill terminate
         do while (.true.)

            do i = 1,client_size

               if ( mask(i)) cycle

               thread_ptr=>this%threads%at(i)
               !handle the message
               call thread_ptr%run(_RC)
               !delete the thread object if it terminates
               if(thread_ptr%do_terminate()) then
                  mask(i) = .true.
               endif
            enddo

            if (all(mask)) exit

         enddo

         call this%threads%clear()
         call this%terminate_backend_server(_RC)

         call this%report_profile(_RC)

         deallocate(mask)
         _RETURN(_SUCCESS)
      end subroutine start_front

   end subroutine start

   subroutine create_remote_win(this, rc)
      class (MultiLayerServer), target, intent(inout) :: this
      integer, optional, intent(out) :: rc
      _RETURN(_SUCCESS)
      _UNUSED_DUMMY(this)
   end subroutine create_remote_win

   subroutine put_DataToFile(this, rc)
     class (MultiLayerServer),target, intent(inout) :: this
     integer, optional, intent(out) :: rc
     if (this%front_Comm == MPI_COMM_NULL) then
        _FAIL("hey backend does not call this")
     else
        _RETURN(_SUCCESS)
     endif
   end subroutine put_DataToFile

   subroutine clean_up(this, rc)
      class(MultiLayerServer), target, intent(inout) :: this
      integer, optional, intent(out) :: rc
      integer :: num_clients, n
      integer :: status
      class (ServerThread),pointer :: thread_ptr

      if (this%front_Comm == MPI_COMM_NULL) then
         _RETURN(_SUCCESS)
      endif

      if (associated(ioserver_profiler)) call ioserver_profiler%start("clean up")

      num_clients = this%threads%size()

      do n = 1, num_clients
         thread_ptr=>this%threads%at(n)
         call thread_ptr%clear_backlog()
         call thread_ptr%clear_hist_collections()
      enddo ! threads

      call this%clear_RequestHandle(_RC)
      call this%set_AllBacklogIsEmpty(.true.)
      this%serverthread_done_msgs(:) = .false.

      call this%prefetch_offset%clear()
      call this%stage_offset%clear()

      if (associated(ioserver_profiler)) call ioserver_profiler%stop("clean up")
      _RETURN(_SUCCESS)
   end subroutine clean_up

   integer function get_communicator(this) result(communicator)
      class (MultiLayerServer), intent(in) :: this

      communicator = this%front_comm

   end function get_communicator

  subroutine receive_output_data(this, rc)
     class (MultiLayerServer),target, intent(inout) :: this
     integer, optional, intent(out) :: rc

     integer :: i, client_num, status
     class (ServerThread),pointer :: thread_ptr

     type (MessageVectorIterator) :: iter
     type (StringInteger64MapIterator) :: request_iter
     class (AbstractMessage), pointer :: msg
     integer :: collection_counter, collection_total, collection_id, ierror
     integer :: MPI_STAT(MPI_STATUS_SIZE)
     integer :: msg_size, words, local_size, back_local_rank
     integer, allocatable :: buffer(:), msg_buffer(:)
     integer :: job(2), assigned
     type (IntegerVector) :: collection_ids
     type (ForwardDataAndMessage), allocatable :: f_d_ms(:)
     type (HistoryCollection), pointer :: hist_collection
     integer, pointer :: i_ptr(:)
     class (AbstractRequestHandle), pointer :: handle
     character(len=FNAME_LEN) :: FileName
     integer(kind=INT64), allocatable :: collection_bytes(:)

     if (associated(ioserver_profiler)) call ioserver_profiler%start("receive_data")
     client_num = this%threads%size()
     this%stage_offset = StringInteger64map()

     !(1) loop to get the total number of collection, and the size of one write of each
     collection_counter = 0
     collection_total   = 0

     thread_ptr=> this%threads%at(1)
     allocate(collection_bytes(thread_ptr%request_backlog%size()), source=0_INT64)
     iter   = thread_ptr%request_backlog%begin()
     do while (iter /= thread_ptr%request_backlog%end())
        msg => iter%get()
        select type (q=>msg)
        type is (CollectiveStageDataMessage)
           request_iter = this%stage_offset%find(i_to_string(q%collection_id))
           if ( request_iter == this%stage_offset%end()) then
              collection_total = collection_total + 1
              call this%stage_offset%insert(i_to_string(q%collection_id),int(collection_total, kind=INT64))
              call collection_ids%push_back(q%collection_id)
           endif
           collection_counter = this%stage_offset%at(i_to_string(q%collection_id))
           collection_bytes(collection_counter) = collection_bytes(collection_counter) + &
                4_INT64 * word_size(q%type_kind) * product(int(q%global_count, INT64))
        end select
        call iter%next()
     end do

     call decide_routes(_RC)

     ! pack the data and message for each collection id
     allocate(f_d_ms(collection_total))
     do i = 1, client_num
        thread_ptr=>this%threads%at(i)
        iter   = thread_ptr%request_backlog%begin()
        do while (iter /= thread_ptr%request_backlog%end())
           msg => iter%get()
           select type (q=>msg)
           class is (AbstractCollectiveDataMessage)
              if (associated(ioserver_profiler)) call ioserver_profiler%start("collection_"//i_to_string(q%collection_id))
              handle => thread_ptr%get_RequestHandle(q%request_id)
              call handle%wait()
              words = word_size(q%type_kind)
              local_size = product(q%count)*words
              if (local_size > 0 .or. this%I_am_front_root) then
                 collection_counter = this%stage_offset%at(i_to_string(q%collection_id))
                 call c_f_pointer(handle%data_reference%base_address, i_ptr, shape=[local_size])
                 call f_d_ms(collection_counter)%add_data_message(q, i_ptr)
              endif
              if (associated(ioserver_profiler)) call ioserver_profiler%stop("collection_"//i_to_string(q%collection_id))
           class default
              _FAIL( "yet to implemented")
           end select
           call iter%next()
        end do ! iter
     enddo ! client_num

     if (associated(ioserver_profiler)) call ioserver_profiler%stop("receive_data")
     if (associated(ioserver_profiler)) call ioserver_profiler%start("forward_data")
     ! serializes and send data_and_message to a single writer, or to the member of a
     ! writer group on this node
     do collection_counter = 1, collection_total
        job(2) = JOB_SINGLE
        if (this%route(collection_ids%at(collection_counter)) == ROUTE_GROUP) job(2) = JOB_GROUP
        ! root asks for an idle writer or group and sends extra file metadata
        if (this%I_am_front_root) then
           collection_id = collection_ids%at(collection_counter)
           job(1) = collection_id
           call Mpi_Send(job, 2, MPI_INTEGER, this%back_ranks(1), this%back_ranks(1), this%server_comm, ierror)
           _VERIFY(ierror)
           msg =>f_d_ms(collection_counter)%msg_vec%at(1) ! just pick first one. All messages should have the same filename
           select type (q=>msg)
           class is (AbstractCollectiveDataMessage)
              Filename = q%file_name
              call Mpi_Send(FileName, FNAME_LEN, MPI_CHARACTER, this%back_ranks(1), this%back_ranks(1), this%server_comm, ierror)
              _VERIFY(ierror)
           class default
              _FAIL( "yet to implemented")
           end select

           ! here thread_ptr can point to any thread
           hist_collection => thread_ptr%hist_collections%at(collection_id)
           call hist_collection%fmd%serialize(buffer)
           if (job(2) == JOB_GROUP) then
              call serialize_collection_messages(collection_id, msg_buffer, _RC)
           end if
        endif

        call Mpi_Bcast( collection_id, 1, MPI_INTEGER, 0, this%front_comm, ierror)
        _VERIFY(ierror)
        if (associated(ioserver_profiler)) call ioserver_profiler%start("collection_"//i_to_string(collection_id))

        if (this%I_am_front_root) then

           ! a back-end rank for a single job, a group number for a group job
           call Mpi_Recv(assigned, 1, MPI_INTEGER, this%back_ranks(1), &
                this%front_ranks(1), this%server_comm, MPI_STAT, ierror)
           _VERIFY(ierror)

           back_local_rank = assigned
           if (job(2) == JOB_GROUP) back_local_rank = this%parallel_writers(assigned)%member(0)
           msg_size= size(buffer)
           call Mpi_send(msg_size,1, MPI_INTEGER, this%back_ranks(back_local_rank+1), &
               this%back_ranks(back_local_rank+1), this%server_comm, ierror)
           _VERIFY(ierror)
           call Mpi_send(buffer,msg_size, MPI_INTEGER, this%back_ranks(back_local_rank+1), &
               this%back_ranks(back_local_rank+1), this%server_comm, ierror)
           _VERIFY(ierror)
           if (job(2) == JOB_GROUP) then
              msg_size= size(msg_buffer)
              call Mpi_send(msg_size,1, MPI_INTEGER, this%back_ranks(back_local_rank+1), &
                  this%back_ranks(back_local_rank+1), this%server_comm, ierror)
              _VERIFY(ierror)
              call Mpi_send(msg_buffer,msg_size, MPI_INTEGER, this%back_ranks(back_local_rank+1), &
                  this%back_ranks(back_local_rank+1), this%server_comm, ierror)
              _VERIFY(ierror)
           end if
        endif

        call Mpi_Bcast( assigned, 1, MPI_INTEGER, 0, this%front_comm, ierror)
        _VERIFY(ierror)
        back_local_rank = assigned
        if (job(2) == JOB_GROUP) back_local_rank = this%parallel_writers(assigned)%member(this%my_node)
        if (allocated(this%buffers(back_local_rank+1)%buffer)) then
           call MPI_Wait(this%buffers(back_local_rank+1)%request, MPI_STAT, ierror)
           _VERIFY(ierror)
        endif
        call f_d_ms(collection_counter)%serialize(this%buffers(back_local_rank+1)%buffer)
        call f_d_ms(collection_counter)%destroy(_RC)
        msg_size= size(this%buffers(back_local_rank+1)%buffer)
        call Mpi_send(msg_size,1, MPI_INTEGER, this%back_ranks(back_local_rank+1), &
             this%back_ranks(back_local_rank+1), this%server_comm, ierror)
        _VERIFY(ierror)
        call Mpi_Isend(this%buffers(back_local_rank+1)%buffer, msg_size, MPI_INTEGER, this%back_ranks(back_local_rank+1), &
            this%back_ranks(back_local_rank+1), this%server_comm, this%buffers(back_local_rank+1)%request,ierror)
        if (associated(ioserver_profiler)) call ioserver_profiler%stop("collection_"//i_to_string(collection_id))
     enddo
     if (associated(ioserver_profiler)) call ioserver_profiler%stop("forward_data")
     deallocate(f_d_ms)

     _RETURN(_SUCCESS)
   contains

     ! The messages of one collection from the first client, in backlog order. Every
     ! member of a writer group writes the variables in this order.
     subroutine serialize_collection_messages(id, msg_buffer, rc)
        integer, intent(in) :: id
        integer, allocatable, intent(inout) :: msg_buffer(:)
        integer, optional, intent(out) :: rc

        class (ServerThread), pointer :: first_thread
        type (MessageVectorIterator) :: m_iter
        class (AbstractMessage), pointer :: m
        type (MessageVector) :: messages

        first_thread => this%threads%at(1)
        m_iter = first_thread%request_backlog%begin()
        do while (m_iter /= first_thread%request_backlog%end())
           m => m_iter%get()
           select type (q => m)
           type is (CollectiveStageDataMessage)
              if (q%collection_id == id) call messages%push_back(q)
           end select
           call m_iter%next()
        end do
        ! serialize_message_vector does not set rc on success.
        call serialize_message_vector(messages, msg_buffer)
        _RETURN(_SUCCESS)
     end subroutine serialize_collection_messages

     ! Every front rank sees the same collections and sizes, so all reach the same decision.
     subroutine decide_routes(rc)
        integer, optional, intent(out) :: rc
        integer :: n, id, k
        integer :: size_mb, max_mb
        class(Logger), pointer :: lgr
        character(len=:), allocatable :: msg_text

        do n = 1, collection_total
           id = collection_ids%at(n)
           if (id > size(this%route)) this%route = [this%route, (ROUTE_UNDECIDED, k = size(this%route)+1, id)]
           if (this%route(id) /= ROUTE_UNDECIDED) cycle

           if (collection_bytes(n) <= this%max_forward_bytes) then
              this%route(id) = ROUTE_FORWARD
              cycle
           end if

           size_mb = int(collection_bytes(n) / (1024_INT64 * 1024_INT64))
           max_mb  = int(this%max_forward_bytes / (1024_INT64 * 1024_INT64))
           lgr => logging%get_logger('MAPL.pfio')
           if (this%nparallel == 0) then
              this%route(id) = ROUTE_FORWARD
              if (this%I_am_front_root) then
                 call lgr%warning(" Collection %i0 writes %i0 MB at a time, more than max_forward_size_mb = %i0," // &
                      " but the server has no writer groups; one writer writes it", id, size_mb, max_mb)
              end if
              cycle
           end if
           msg_text = 'collection '//i_to_string(id)//' ('//i_to_string(size_mb)// &
                ' MB) exceeds max_forward_size_mb, but the writer groups have no parallel I/O'
           _ASSERT(this%parallel_writers(0)%is_available(), msg_text)
           this%route(id) = ROUTE_GROUP
           if (this%I_am_front_root) then
              call lgr%info(" Collection %i0 writes %i0 MB at a time, more than max_forward_size_mb = %i0;" // &
                   " a writer group writes it in parallel", id, size_mb, max_mb)
           end if
        enddo
        _RETURN(_SUCCESS)
     end subroutine decide_routes

   end subroutine receive_output_data

   ! Back-end root is a captain that dispatches small collections to idle single writers
   ! and large ones to idle writer groups.
   subroutine start_back(this, rc)
     class (MultiLayerServer),target, intent(inout) :: this
     integer, optional, intent(out) :: rc
     integer, parameter :: stag = 6782

     integer :: status
     type (StringSet), target :: FilesBeingWritten

     allocate(this%serverthread_done_msgs(1))
     this%serverthread_done_msgs(:) = .false.

     if ( this%I_am_back_root ) then
        call start_back_captain(_RC)
     else
        call start_back_writers(_RC)
     endif

     _RETURN(_SUCCESS)

   contains

     subroutine start_back_captain(rc)
       integer, optional, intent(out) :: rc
       integer :: request(2)
       integer :: terminate, ierr, status
       integer :: MPI_STAT(MPI_STATUS_SIZE)
       character(len=FNAME_LEN)         :: FileName
       logical, allocatable :: busy(:)

       allocate(busy(0:this%nwriter-1), source=.false.)
       busy(0) = .true. ! the captain itself does not write

       do while (.true.)
         ! 1) captain node of back_comm is waiting command from front_comm: collection id and job type
         call MPI_recv( request, 2, MPI_INTEGER, &
              this%front_ranks(1), this%back_ranks(1), this%server_comm, &
              MPI_STAT, ierr)
         _VERIFY(ierr)
         if (request(1) == -1) exit

         call MPI_recv( FileName, FNAME_LEN , MPI_CHARACTER, &
              this%front_ranks(1), this%back_ranks(1), this%server_comm, &
              MPI_STAT, ierr)
         _VERIFY(ierr)
         ! 2) get an idle writer or group and notify front root
         call dispatch_work(request(1), request(2), FileName, busy, _RC)
       enddo ! while .true.

       ! terminate writers ( or soldiers) first
       call terminate_back_writers(busy, _RC)
       ! at the end , send done message to root of oserver
       ! this serves the syncronization with oserver
       terminate = -1
       call MPI_send(terminate, 1, MPI_INTEGER, 0, 0, this%server_comm, ierr)
       _VERIFY(ierr)
       _RETURN(_SUCCESS)
     end subroutine start_back_captain

     subroutine dispatch_work(collection_id, job_type, FileName, busy, rc)
       integer, intent(in) :: collection_id
       integer, intent(in) :: job_type
       character(*), intent(in) :: FileName
       logical, intent(inout) :: busy(0:)
       integer, optional, intent(out) :: rc

       integer :: job(2), assigned, ierr, status
       type (StringSetIterator) :: iter

       ! keep probing until an idle writer (or group) is found and the file is not being written
       assigned = -1
       do while (assigned < 0)
          call collect_idle_reports(busy, _RC)
          iter = FilesBeingWritten%find(FileName)
          if (iter /= FilesBeingWritten%end()) cycle
          if (job_type == JOB_GROUP) then
             assigned = idle_group(busy)
             if (assigned >= 0) call this%parallel_writers(assigned)%claim(busy)
          else
             assigned = idle_small_writer(busy)
             if (assigned >= 0) busy(assigned) = .true.
          end if
       enddo
       call FilesBeingWritten%insert(FileName)

       ! tell front root which writer (or group) is ready
       call MPI_send(assigned, 1, MPI_INTEGER, this%front_ranks(1), &
                     this%front_ranks(1), this%server_comm, ierr)
       _VERIFY(ierr)

       ! forward the job to the writer, or to every member of the group
       job = [collection_id, job_type]
       if (job_type == JOB_GROUP) then
          call this%parallel_writers(assigned)%send_job(job, this%back_comm, _RC)
       else
          call MPI_send(job, 2, MPI_INTEGER, assigned, assigned, this%back_comm, ierr)
          _VERIFY(ierr)
       end if
       _RETURN(_SUCCESS)
     end subroutine dispatch_work

     logical function is_small_writer(b)
       integer, intent(in) :: b
       is_small_writer = this%back_slot(b) < this%nwriter_per_node - this%nparallel
     end function is_small_writer

     ! An idle single writer on the node with the most idle single writers, or -1.
     integer function idle_small_writer(busy) result(writer)
       logical, intent(in) :: busy(0:)
       integer, allocatable :: idle_per_node(:)
       integer :: b, node

       allocate(idle_per_node(0:this%nnodes-1), source=0)
       do b = 1, this%nwriter-1
          if (is_small_writer(b) .and. .not. busy(b)) idle_per_node(this%back_node(b)) = idle_per_node(this%back_node(b)) + 1
       enddo
       writer = -1
       if (all(idle_per_node == 0)) return
       node = maxloc(idle_per_node, dim=1) - 1
       do b = 1, this%nwriter-1
          if (is_small_writer(b) .and. .not. busy(b) .and. this%back_node(b) == node) then
             writer = b
             return
          end if
       enddo
     end function idle_small_writer

     ! A writer group whose members are all idle, or -1.
     integer function idle_group(busy) result(group)
       logical, intent(in) :: busy(0:)
       integer :: g

       group = -1
       do g = 0, this%nparallel-1
          if (this%parallel_writers(g)%is_idle(busy)) then
             group = g
             return
          end if
       enddo
     end function idle_group

     subroutine collect_idle_reports(busy, rc)
       logical, intent(inout) :: busy(0:)
       integer, optional, intent(out) :: rc
       integer :: MPI_STAT(MPI_STATUS_SIZE)
       integer :: b, ierr, status
       logical :: flag

       do b = 1, this%nwriter-1
          flag = .false.
          call MPI_Iprobe(b, stag, this%back_comm, flag, MPI_STAT, ierr)
          _VERIFY(ierr)
          if (flag) then
             call receive_idle_report(b, busy, _RC)
          end if
       enddo
       _RETURN(_SUCCESS)
     end subroutine collect_idle_reports

     ! A writer reports its rank and the file it finished; a group member other than the
     ! group root reports a blank file name, as the root reports the file for the group.
     subroutine receive_idle_report(b, busy, rc)
       integer, intent(in) :: b
       logical, intent(inout) :: busy(0:)
       integer, optional, intent(out) :: rc
       integer :: MPI_STAT(MPI_STATUS_SIZE)
       integer :: idle_writer, ierr
       character(len=FNAME_LEN) :: FileDone
       type (StringSetIterator) :: iter

       call MPI_recv(idle_writer, 1, MPI_INTEGER, b, stag, this%back_comm, MPI_STAT, ierr)
       _VERIFY(ierr)
       _ASSERT(b == idle_writer, "local_rank and idle_writer should match")
       call MPI_recv(FileDone, FNAME_LEN, MPI_CHARACTER, b, stag+1, this%back_comm, MPI_STAT, ierr)
       _VERIFY(ierr)
       busy(b) = .false.
       if (len_trim(FileDone) > 0) then
          iter = FilesBeingWritten%find(FileDone)
          _ASSERT( iter /= FilesBeingWritten%end(), "FileDone should be in the set")
          iter = FilesBeingWritten%erase(iter)
       end if
       _RETURN(_SUCCESS)
     end subroutine receive_idle_report

     subroutine terminate_back_writers(busy, rc)
       logical, intent(inout) :: busy(0:)
       integer, optional, intent(out) :: rc
       integer :: b, ierr, status
       integer :: no_job(2)

       no_job = [-1, JOB_SINGLE]
       do b = 1, this%nwriter -1
          ! For a busy writer, wait for it to report idle, then send no_job
          if (busy(b)) then
             call receive_idle_report(b, busy, _RC)
          end if
          call MPI_send(no_job, 2, MPI_INTEGER, b, b, this%back_comm, ierr)
          _VERIFY(ierr)
       enddo
       _RETURN(_SUCCESS)
     end subroutine terminate_back_writers

     subroutine start_back_writers(rc)
       integer, optional, intent(out) :: rc
       integer :: collection_id, job(2)
       integer :: i, j
       integer :: msg_size, back_local_rank, status

       integer :: MPI_STAT(MPI_STATUS_SIZE), ierr
       class (AbstractMessage), pointer :: msg
       class(ServerThread), pointer :: thread_ptr
       integer, allocatable :: buffer_fmd(:)

       integer, pointer :: g_1d(:), l_1d(:), g_2d(:,:), l_2d(:,:), g_3d(:,:,:), l_3d(:,:,:)
       integer, pointer :: g_4d(:,:,:,:), l_4d(:,:,:,:), g_5d(:,:,:,:,:), l_5d(:,:,:,:,:)
       integer :: d_rank, request_id
       integer(kind=INT64) :: msize_word, s0, e0, s1, e1, s2, e2, s3, e3, s4, e4, s5, e5
       type (StringIntArrayMap), target :: vars_map
       type (StringIntArrayMapIterator) :: var_iter
       type (IntegerMessageMap), target  :: msg_map
       type (IntegerMessageMapIterator)  :: msg_iter

       integer, pointer :: x_ptr(:)
       integer , allocatable :: buffer_v(:)
       type (IntArray), pointer :: array_ptr
       type (IntArray) :: array_tmp
       type (c_ptr) :: address
       type (ForwardDataAndMessage), target :: f_d_m
       type (FileMetaData) :: fmd
       type(AdvancedMeter) :: file_timer
       real(kind=REAL64) :: time
       character(len=:), allocatable :: filename
       character(len=FNAME_LEN) :: FileDone
       real(kind=REAL64) :: file_size, speed

       class(Logger), pointer :: lgr
       back_local_rank = this%rank
       thread_ptr => this%threads%at(1)
       file_timer = AdvancedMeter(MpiTimerGauge())
       do while (.true.)

         ! 1) get collection id and job type from captain
         call MPI_recv( job, 2, MPI_INTEGER, &
               0, back_local_rank, this%back_comm, &
               MPI_STAT, ierr)
         _VERIFY(ierr)
         collection_id = job(1)
         if (collection_id == -1 ) exit ! exit when get terminate signal

         if (job(2) == JOB_GROUP) then
            call this%parallel_writers(this%my_writer)%write_collection(FileDone, _RC)
            call report_idle(FileDone, _RC)
            cycle
         end if
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! sync with create_remote_win from front_com
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

         do i = 1, this%nfront
            ! receive extra metadata from front root
            if (i == 1) then
               call MPI_recv( msg_size, 1, MPI_INTEGER,    &
                    this%front_ranks(i), this%back_ranks(back_local_rank+1), this%server_comm, &
                    MPI_STAT, ierr)
              _VERIFY(ierr)
               allocate(buffer_fmd(msg_size))
               call MPI_recv( buffer_fmd(1), msg_size, MPI_INTEGER, &
                   this%front_ranks(i), this%back_ranks(back_local_rank+1), this%server_comm, &
                   MPI_STAT, ierr)
              _VERIFY(ierr)
            endif

            call MPI_recv( msg_size, 1, MPI_INTEGER,    &
                   this%front_ranks(i), this%back_ranks(back_local_rank+1), this%server_comm, &
                   MPI_STAT, ierr)
              _VERIFY(ierr)
            if (allocated(this%buffers(i)%buffer)) deallocate (this%buffers(i)%buffer)
              allocate(this%buffers(i)%buffer(msg_size))
              call MPI_Irecv( this%buffers(i)%buffer(1), msg_size, MPI_INTEGER, &
                   this%front_ranks(i), this%back_ranks(back_local_rank+1), this%server_comm, this%buffers(i)%request, &
                   ierr)
              _VERIFY(ierr)
         enddo ! nfront

         ! re-org data
         vars_map = StringIntArrayMap()
         msg_map  = IntegerMessageMap()
         file_size = 0.

         do i = 1, this%nfront
            s0 = 1
            f_d_m = ForwardDataAndMessage()
            call MPI_Wait(this%buffers(i)%request, MPI_STAT, ierr)
            _VERIFY(ierr)
            call f_d_m%deserialize(this%buffers(i)%buffer)
            deallocate(this%buffers(i)%buffer)
            if (size(f_d_m%idata) ==0) cycle
            file_size = file_size + size(f_d_m%idata)

            do j = 1, f_d_m%msg_vec%size()
               msg => f_d_m%msg_vec%at(j)
               select type (q=>msg)
               type is (CollectiveStageDataMessage)
                  msize_word = word_size(q%type_kind)*product(int(q%global_count, INT64))
                  var_iter = vars_map%find(i_to_string(q%request_id))
                  if (var_iter == vars_map%end()) then
                     msize_word = word_size(q%type_kind)*product(int(q%global_count, INT64))
                     array_tmp = IntArray(msize_word)
                     call vars_map%insert(i_to_string(q%request_id),array_tmp)
                     var_iter = vars_map%find(i_to_string(q%request_id))
                     call msg_map%insert(q%request_id, q)
                  endif
                  array_ptr => var_iter%value()
                  x_ptr => array_ptr%get_values()
                  address = c_loc(x_ptr(1))
                  d_rank = size(q%global_count)
                  ! first dimension increases
                  q%global_count(1) = word_size(q%type_kind)*q%global_count(1)
                  q%count(1) = word_size(q%type_kind)*q%count(1)
                  q%start(1) = word_size(q%type_kind)*(q%start(1)-1)+1
                  select case (d_rank)
                  case (0)
                     _FAIL( "scalar ?? ")
                  case (1)
                     call c_f_pointer(address, g_1d, shape=q%global_count)
                     msize_word = product(q%count)
                     e0 = s0 + msize_word - 1
                     l_1d(1:q%count(1))=> f_d_m%idata(s0:e0)
                     s1 = q%start(1)
                     e1 = s1 + q%count(1) - 1
                     g_1d(s1:e1) = l_1d(:)
                     s0 = e0 + 1
                  case (2)
                     call c_f_pointer(address, g_2d, shape=q%global_count)
                     msize_word = product(q%count)
                     e0 = s0 + msize_word - 1
                     l_2d(1:q%count(1),1:q%count(2))=> f_d_m%idata(s0:e0)
                     s1 = q%start(1)
                     e1 = s1 + q%count(1) - 1

                     s2 = q%start(2)
                     e2 = s2 + q%count(2) - 1

                     g_2d(s1:e1,s2:e2) = l_2d(:,:)

                     s0 = e0 + 1

                  case (3)
                     call c_f_pointer(address, g_3d, shape=q%global_count)
                     msize_word = product(q%count)
                     e0 = s0 + msize_word - 1
                     l_3d(1:q%count(1),1:q%count(2),1:q%count(3))=> f_d_m%idata(s0:e0)
                     s1 = q%start(1)
                     e1 = s1 + q%count(1) - 1

                     s2 = q%start(2)
                     e2 = s2 + q%count(2) - 1

                     s3 = q%start(3)
                     e3 = s3 + q%count(3) - 1

                     g_3d(s1:e1,s2:e2,s3:e3) = l_3d(:,:,:)

                     s0 = e0 + 1
                  case (4)
                     call c_f_pointer(address, g_4d, shape=q%global_count)
                     msize_word = product(q%count)
                     e0 = s0 + msize_word - 1
                     l_4d(1:q%count(1),1:q%count(2),1:q%count(3),1:q%count(4))=> f_d_m%idata(s0:e0)
                     s1 = q%start(1)
                     e1 = s1 + q%count(1) - 1

                     s2 = q%start(2)
                     e2 = s2 + q%count(2) - 1

                     s3 = q%start(3)
                     e3 = s3 + q%count(3) - 1

                     s4 = q%start(4)
                     e4 = s4 + q%count(4) - 1

                     g_4d(s1:e1,s2:e2,s3:e3,s4:e4) = l_4d(:,:,:,:)

                     s0 = e0 + 1
                  case (5)
                     call c_f_pointer(address, g_5d, shape=q%global_count)
                     msize_word = product(q%count)
                     e0 = s0 + msize_word - 1
                     l_5d(1:q%count(1),1:q%count(2),1:q%count(3),1:q%count(4), 1:q%count(5))=> f_d_m%idata(s0:e0)
                     s1 = q%start(1)
                     e1 = s1 + q%count(1) - 1

                     s2 = q%start(2)
                     e2 = s2 + q%count(2) - 1

                     s3 = q%start(3)
                     e3 = s3 + q%count(3) - 1

                     s4 = q%start(4)
                     e4 = s4 + q%count(4) - 1

                     s5 = q%start(5)
                     e5 = s5 + q%count(5) - 1
                     g_5d(s1:e1,s2:e2,s3:e3,s4:e4,s5:e5) = l_5d(:,:,:,:,:)

                     s0 = e0 + 1
                  end select
                  ! return to its orignal value
                  q%global_count(1) = q%global_count(1)/word_size(q%type_kind)
                  q%count(1) = q%count(1)/word_size(q%type_kind)
                  q%start(1) = (q%start(1)-1)/word_size(q%type_kind)+1
               end select
             end do ! message vec size
             if(allocated(f_d_m%idata))deallocate(f_d_m%idata)
         enddo ! nfront

         call FileMetadata_deserialize(buffer_fmd, fmd)
         deallocate (buffer_fmd)

         call thread_ptr%hist_collections%push_back(HistoryCollection(fmd))

         msg_iter = msg_map%begin()
         do while (msg_iter /= msg_map%end())
            request_id = msg_iter%key()
            msg =>msg_iter%value()
            var_iter = vars_map%find(i_to_string(request_id))
            array_ptr =>var_iter%value()
            x_ptr => array_ptr%get_values()
            address = c_loc(x_ptr(1))
            select type (q=>msg)
            class is (AbstractDataMessage)
               filename =q%file_name
               call file_timer%start()
               call thread_ptr%put_dataToFile(q, address, _RC)
               call file_timer%stop()
            end select
            call msg_iter%next()
            call array_ptr%destroy(_RC)
            call vars_map%erase(var_iter)
         enddo
         msg_iter = msg_map%begin()
         do while (msg_iter /= msg_map%end())
            call msg_map%erase(msg_iter)
            msg_iter = msg_map%begin()
         enddo

         call thread_ptr%clear_hist_collections()
         call thread_ptr%hist_collections%clear()

         time = file_timer%get_total()
         file_size = file_size*4./1024./1024. ! 4-byte integer, unit is converted to MB
         speed = file_size/time
         lgr => logging%get_logger('MAPL.pfio')
         call lgr%info(" Writing time: %f9.3 s, speed: %f9.3 MB/s, size: %f9.3 MB, at server node: %i0~:%i0~, file: %a", time, speed, file_size, this%node_rank, this%innode_rank, filename)
         call file_timer%reset()


         FileDone = Filename
         call report_idle(FileDone, _RC)
       enddo
       _RETURN(_SUCCESS)
     end subroutine start_back_writers

     ! telling captain it is idle by sending its own rank, then the file it finished
     subroutine report_idle(FileDone, rc)
       character(len=FNAME_LEN), intent(in) :: FileDone
       integer, optional, intent(out) :: rc
       integer :: ierr

       call MPI_send(this%rank, 1, MPI_INTEGER, 0, stag, this%back_comm , ierr)
       _VERIFY(ierr)
       call MPI_send(FileDone, FNAME_LEN, MPI_CHARACTER, 0, stag+1, this%back_comm , ierr)
       _VERIFY(ierr)
       _RETURN(_SUCCESS)
     end subroutine report_idle

   end subroutine start_back

   subroutine terminate_backend_server(this, rc)
      class (MultiLayerServer), intent(inout) :: this
      integer, optional, intent(out) :: rc
      integer :: terminate, request(2)
      integer :: ierr, i
      integer :: MPI_STAT(MPI_STATUS_SIZE)

      terminate = -1
      ! starting from 2, no backend root
      do i = 2, this%nwriter
        if (allocated(this%buffers(i)%buffer)) then
           call MPI_Wait(this%buffers(i)%request, MPI_STAT, ierr)
           _VERIFY(ierr)
        endif
      enddo

      ! The front root rank sends termination signal to the back root
      ! The back root send terminate back for synchronization
      if (this%I_am_front_root) then
         request = [terminate, JOB_SINGLE]
         call MPI_send(request, 2, MPI_INTEGER, this%back_ranks(1), &
              this%back_ranks(1),  this%server_comm, ierr)
         _VERIFY(ierr)
         call MPI_recv(terminate, 1, MPI_INTEGER, this%back_ranks(1), &
              this%front_ranks(1), this%server_comm, MPI_STAT, ierr)
         _VERIFY(ierr)
      endif
      _RETURN(_SUCCESS)
   end subroutine terminate_backend_server

end module pFIO_MultiLayerServerMod

