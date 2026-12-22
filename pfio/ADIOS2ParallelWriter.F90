#include "MAPL_ErrLog.h"
#include "unused_dummy.H"

! A writer group that writes one ADIOS2 BP5 file per collection file; every write is one
! ADIOS2 step whose variables have the shape of one write (global_count). Attributes and
! the coordinate and constant variables are written in the step that creates the file.
module pFIO_ADIOS2ParallelWriterMod
   use, intrinsic :: iso_c_binding, only: c_ptr, c_f_pointer, c_loc
   use, intrinsic :: iso_fortran_env, only: INT16, INT32, INT64, REAL32, REAL64
   use mapl_ErrorHandling_mod
   use pFIO_ConstantsMod
   use pFIO_UtilitiesMod
   use pFIO_CollectiveStageDataMessageMod
   use pFIO_AbstractMessageMod
   use pFIO_MessageVectorMod
   use pFIO_ForwardDataAndMessageMod
   use pFIO_FileMetadataMod
   use pFIO_VariableMod
   use pFIO_CoordinateVariableMod
   use pFIO_UnlimitedEntityMod
   use pFIO_AttributeMod
   use pFIO_StringAttributeMapMod
   use pFIO_StringVariableMapMod
   use pFIO_AbstractParallelWriterMod
   use gFTL2_StringVector
   use gFTL_StringInteger64Map
   use adios2
   use mpi

   implicit none
   private

   public :: ADIOS2ParallelWriter

   character(len=*), parameter :: ENGINE_TYPE = 'BP5'
   ! A BP5 file is a directory that always holds this index.
   character(len=*), parameter :: BP5_INDEX = '/md.idx'

   type, extends(AbstractParallelWriter) :: ADIOS2ParallelWriter
      type(adios2_adios) :: adios
      integer :: nwrites = 0
   contains
      procedure :: is_available
      procedure :: write_collection
      procedure :: free
   end type ADIOS2ParallelWriter

contains

   logical function is_available(this)
      class(ADIOS2ParallelWriter), intent(in) :: this
      is_available = .true.
      _UNUSED_DUMMY(this)
   end function is_available

   subroutine free(this, rc)
      class(ADIOS2ParallelWriter), intent(inout) :: this
      integer, optional, intent(out) :: rc

      integer :: status, ierr

      if (this%adios%valid) then
         call adios2_finalize(this%adios, ierr)
         _VERIFY(ierr)
      end if
      call this%free_comm(_RC)
      _RETURN(_SUCCESS)
   end subroutine free

   subroutine write_collection(this, file_done, rc)
      class(ADIOS2ParallelWriter), target, intent(inout) :: this
      character(len=*), intent(out) :: file_done
      integer, optional, intent(out) :: rc

      integer :: status, ierr, group_rank, nvar, v, i, j, mode
      type (MessageVector) :: variables
      type (FileMetadata), target :: fmd
      type (ForwardDataAndMessage), allocatable, target :: f_d_ms(:)
      type (StringInteger64Map) :: var_index
      class (AbstractMessage), pointer :: msg
      type(adios2_io) :: io
      type(adios2_engine) :: engine
      type(adios2_variable), allocatable :: avars(:)
      character(len=:), allocatable :: file_name, io_name
      logical :: f_exist, removed
      real(kind=REAL64) :: t0, nwords

      t0 = MPI_Wtime()
      call MPI_Comm_rank(this%comm, group_rank, ierr)
      _VERIFY(ierr)
      if (.not. this%adios%valid) then
         call adios2_init(this%adios, this%comm, ierr)
         _VERIFY(ierr)
      end if

      call this%receive_metadata(fmd, variables, _RC)
      nvar = variables%size()
      _ASSERT(nvar > 0, 'a writer group got a collection without variables')
      do v = 1, nvar
         msg => variables%at(v)
         select type (q => msg)
         type is (CollectiveStageDataMessage)
            call var_index%insert(q%var_name, int(v, INT64))
            if (v == 1) file_name = trim(q%file_name)
         class default
            _FAIL('a writer group got a message that is not collective stage data')
         end select
      end do

      call this%receive_local_blocks(f_d_ms, nwords, _RC)

      ! one rank checks the file, so all agree even if the file system is slow to show it
      f_exist = .false.
      if (group_rank == 0) inquire(file=file_name//BP5_INDEX, exist=f_exist)
      call MPI_Bcast(f_exist, 1, MPI_LOGICAL, 0, this%comm, ierr)
      _VERIFY(ierr)

      ! a new io for every write, so variables of an earlier file do not clash
      this%nwrites = this%nwrites + 1
      io_name = 'pfio_group_'//i_to_string(this%id)//'_'//i_to_string(this%nwrites)
      call adios2_declare_io(io, this%adios, io_name, ierr)
      _VERIFY(ierr)
      call adios2_set_engine(io, ENGINE_TYPE, ierr)
      _VERIFY(ierr)

      allocate(avars(nvar))
      do v = 1, nvar
         msg => variables%at(v)
         select type (q => msg)
         type is (CollectiveStageDataMessage)
            _ASSERT(size(q%global_count) > 0, 'scalar variable '//q%var_name//' cannot be written in parallel')
            call define_array(avars(v), io, q%var_name, adios2_type_of(q%type_kind), q%global_count, _RC)
         end select
      end do
      if (.not. f_exist) call define_attributes(io, fmd, _RC)

      mode = adios2_mode_write
      if (f_exist) mode = adios2_mode_append
      call adios2_open(engine, io, file_name, mode, ierr)
      _VERIFY(ierr)
      call adios2_begin_step(engine, adios2_step_mode_append, ierr)
      _VERIFY(ierr)

      if (.not. f_exist) call put_fixed_variables(engine, io, fmd, var_index, group_rank == 0, _RC)

      do i = 1, size(f_d_ms)
         call put_blocks(engine, f_d_ms(i), _RC)
      end do

      ! deferred puts read the received blocks here, so they are destroyed only after
      call adios2_end_step(engine, ierr)
      _VERIFY(ierr)
      call adios2_close(engine, ierr)
      _VERIFY(ierr)
      call adios2_remove_io(removed, this%adios, io_name, ierr)
      _VERIFY(ierr)

      do i = 1, size(f_d_ms)
         call f_d_ms(i)%destroy(_RC)
      end do

      call this%finish(t0, nwords, file_name, file_done, _RC)
      _RETURN(_SUCCESS)

   contains

      ! The blocks one front rank received, in the order of its data buffer.
      subroutine put_blocks(engine, f_d_m, rc)
         type(adios2_engine), intent(in) :: engine
         type(ForwardDataAndMessage), target, intent(in) :: f_d_m
         integer, optional, intent(out) :: rc

         integer :: status, ierr, var, j
         integer(kind=INT64) :: offset, n, words
         class (AbstractMessage), pointer :: block

         offset = 0
         do j = 1, f_d_m%msg_vec%size()
            block => f_d_m%msg_vec%at(j)
            select type (q => block)
            type is (CollectiveStageDataMessage)
               _ASSERT(var_index%count(q%var_name) > 0, 'variable '//q%var_name//' is not in the collection of the first client')
               var = int(var_index%at(q%var_name))
               n = product(int(q%count, INT64))
               words = word_size(q%type_kind) * n
               if (n > 0) then
                  call adios2_set_selection(avars(var), size(q%count), int(q%start - 1, INT64), &
                       int(q%count, INT64), ierr)
                  _VERIFY(ierr)
                  call put_words(engine, avars(var), q%type_kind, c_loc(f_d_m%idata(offset+1)), n, _RC)
               end if
               offset = offset + words
            class default
               _FAIL('a writer group got a message that is not collective stage data')
            end select
         end do
         _RETURN(_SUCCESS)
      end subroutine put_blocks

   end subroutine write_collection

   integer function adios2_type_of(type_kind) result(adios2_type)
      integer, intent(in) :: type_kind

      select case (type_kind)
      case (pFIO_INT32)
         adios2_type = adios2_type_integer4
      case (pFIO_INT64)
         adios2_type = adios2_type_integer8
      case (pFIO_REAL32)
         adios2_type = adios2_type_real
      case (pFIO_REAL64)
         adios2_type = adios2_type_dp
      case default
         adios2_type = adios2_type_unknown
      end select
   end function adios2_type_of

   subroutine define_array(avar, io, name, adios2_type, shp, rc)
      type(adios2_variable), intent(out) :: avar
      type(adios2_io), intent(in) :: io
      character(len=*), intent(in) :: name
      integer, intent(in) :: adios2_type
      integer, intent(in) :: shp(:)
      integer, optional, intent(out) :: rc

      integer :: ierr

      _ASSERT(adios2_type /= adios2_type_unknown, 'type of variable '//name//' is not supported by ADIOS2')
      call adios2_define_variable(avar, io, name, adios2_type, size(shp), int(shp, INT64), &
           spread(0_INT64, 1, size(shp)), int(shp, INT64), .false., ierr)
      _VERIFY(ierr)
      _RETURN(_SUCCESS)
   end subroutine define_array

   ! A deferred put of n values of type_kind at address, which must stay valid until end_step.
   subroutine put_words(engine, avar, type_kind, address, n, rc)
      type(adios2_engine), intent(in) :: engine
      type(adios2_variable), intent(in) :: avar
      integer, intent(in) :: type_kind
      type(c_ptr), intent(in) :: address
      integer(kind=INT64), intent(in) :: n
      integer, optional, intent(out) :: rc

      integer :: ierr
      integer(kind=INT32), pointer :: i32(:)
      integer(kind=INT64), pointer :: i64(:)
      real(kind=REAL32),   pointer :: r32(:)
      real(kind=REAL64),   pointer :: r64(:)

      select case (type_kind)
      case (pFIO_INT32)
         call c_f_pointer(address, i32, [n])
         call adios2_put(engine, avar, i32, adios2_mode_deferred, ierr)
      case (pFIO_INT64)
         call c_f_pointer(address, i64, [n])
         call adios2_put(engine, avar, i64, adios2_mode_deferred, ierr)
      case (pFIO_REAL32)
         call c_f_pointer(address, r32, [n])
         call adios2_put(engine, avar, r32, adios2_mode_deferred, ierr)
      case (pFIO_REAL64)
         call c_f_pointer(address, r64, [n])
         call adios2_put(engine, avar, r64, adios2_mode_deferred, ierr)
      case default
         _FAIL('a variable type is not supported by ADIOS2')
      end select
      _VERIFY(ierr)
      _RETURN(_SUCCESS)
   end subroutine put_words

   ! Global attributes, the attributes of every variable, and each variable's netCDF
   ! dimension names (attribute "dimensions", comma separated).
   subroutine define_attributes(io, fmd, rc)
      type(adios2_io), intent(in) :: io
      type(FileMetadata), target, intent(in) :: fmd
      integer, optional, intent(out) :: rc

      integer :: status, ierr
      type(StringVariableMap), pointer :: vars
      type(StringVariableMapIterator) :: var_iter
      class(Variable), pointer :: var
      type(StringVector), pointer :: dims
      type(StringVectorIterator) :: dim_iter
      character(len=:), allocatable :: dim_list
      type(adios2_attribute) :: attr

      call define_attribute_map(io, fmd%get_attributes(), '', _RC)

      vars => fmd%get_variables()
      var_iter = vars%ftn_begin()
      do while (var_iter /= vars%ftn_end())
         call var_iter%next()
         var => var_iter%second()
         call define_attribute_map(io, var%get_attributes(), var_iter%first(), _RC)
         dims => var%get_dimensions()
         dim_list = ''
         dim_iter = dims%begin()
         do while (dim_iter /= dims%end())
            if (len(dim_list) > 0) dim_list = dim_list//','
            dim_list = dim_list//dim_iter%of()
            call dim_iter%next()
         end do
         if (len(dim_list) > 0) then
            call adios2_define_attribute(attr, io, attribute_name('dimensions', var_iter%first()), dim_list, ierr)
            _VERIFY(ierr)
         end if
      end do
      _RETURN(_SUCCESS)
   end subroutine define_attributes

   ! var_name is blank for global attributes.
   subroutine define_attribute_map(io, attributes, var_name, rc)
      type(adios2_io), intent(in) :: io
      type(StringAttributeMap), pointer, intent(in) :: attributes
      character(len=*), intent(in) :: var_name
      integer, optional, intent(out) :: rc

      integer :: ierr
      type(StringAttributeMapIterator) :: iter
      type(Attribute), pointer :: p_attribute
      character(len=:), pointer :: attr_name
      integer, allocatable :: shp(:)
      class(*), pointer :: value, values(:)
      type(adios2_attribute) :: attr

      iter = attributes%begin()
      do while (iter /= attributes%end())
         attr_name => iter%key()
         p_attribute => iter%value()
         shp = p_attribute%get_shape()
         ierr = 0
         if (size(shp) == 0) then
            value => p_attribute%get_value()
            _ASSERT(associated(value), 'attribute '//attr_name//' has no value')
            select type (q => value)
            type is (integer(INT16))
               call define_0d(attr, io, attr_name, var_name, int(q, INT32), ierr)
            type is (integer(INT32))
               call define_0d(attr, io, attr_name, var_name, q, ierr)
            type is (integer(INT64))
               call define_0d(attr, io, attr_name, var_name, q, ierr)
            type is (real(REAL32))
               call define_0d(attr, io, attr_name, var_name, q, ierr)
            type is (real(REAL64))
               call define_0d(attr, io, attr_name, var_name, q, ierr)
            type is (character(len=*))
               call define_0d(attr, io, attr_name, var_name, q, ierr)
            type is (StringWrap)
               call define_0d(attr, io, attr_name, var_name, q%value, ierr)
            class default
               _FAIL('attribute '//attr_name//' has a type ADIOS2 does not support')
            end select
         else
            values => p_attribute%get_values()
            _ASSERT(associated(values), 'attribute '//attr_name//' has no values')
            select type (q => values)
            type is (integer(INT16))
               call define_1d(attr, io, attr_name, var_name, int(q, INT32), ierr)
            type is (integer(INT32))
               call define_1d(attr, io, attr_name, var_name, q, ierr)
            type is (integer(INT64))
               call define_1d(attr, io, attr_name, var_name, q, ierr)
            type is (real(REAL32))
               call define_1d(attr, io, attr_name, var_name, q, ierr)
            type is (real(REAL64))
               call define_1d(attr, io, attr_name, var_name, q, ierr)
            class default
               _FAIL('attribute '//attr_name//' has a type ADIOS2 does not support')
            end select
         end if
         _VERIFY(ierr)
         call iter%next()
      end do
      _RETURN(_SUCCESS)
   end subroutine define_attribute_map

   ! The name ADIOS2 gives a variable attribute (separator '/'). The attribute is not
   ! attached to the variable, as ADIOS2 needs the variable defined first and a variable
   ! of the metadata may have no data in this file.
   function attribute_name(name, var_name) result(full_name)
      character(len=*), intent(in) :: name, var_name
      character(len=:), allocatable :: full_name

      full_name = name
      if (len(var_name) > 0) full_name = var_name//'/'//name
   end function attribute_name

   subroutine define_0d(attr, io, name, var_name, value, ierr)
      type(adios2_attribute), intent(out) :: attr
      type(adios2_io), intent(in) :: io
      character(len=*), intent(in) :: name, var_name
      class(*), intent(in) :: value
      integer, intent(out) :: ierr

      character(len=:), allocatable :: full_name

      full_name = attribute_name(name, var_name)
      ierr = 0
      select type (value)
      type is (integer(INT32))
         call adios2_define_attribute(attr, io, full_name, value, ierr)
      type is (integer(INT64))
         call adios2_define_attribute(attr, io, full_name, value, ierr)
      type is (real(REAL32))
         call adios2_define_attribute(attr, io, full_name, value, ierr)
      type is (real(REAL64))
         call adios2_define_attribute(attr, io, full_name, value, ierr)
      type is (character(len=*))
         call adios2_define_attribute(attr, io, full_name, value, ierr)
      class default
         ierr = 1
      end select
   end subroutine define_0d

   subroutine define_1d(attr, io, name, var_name, values, ierr)
      type(adios2_attribute), intent(out) :: attr
      type(adios2_io), intent(in) :: io
      character(len=*), intent(in) :: name, var_name
      class(*), intent(in) :: values(:)
      integer, intent(out) :: ierr

      character(len=:), allocatable :: full_name

      full_name = attribute_name(name, var_name)
      ierr = 0
      select type (values)
      type is (integer(INT32))
         call adios2_define_attribute(attr, io, full_name, values, size(values), ierr)
      type is (integer(INT64))
         call adios2_define_attribute(attr, io, full_name, values, size(values), ierr)
      type is (real(REAL32))
         call adios2_define_attribute(attr, io, full_name, values, size(values), ierr)
      type is (real(REAL64))
         call adios2_define_attribute(attr, io, full_name, values, size(values), ierr)
      class default
         ierr = 1
      end select
   end subroutine define_1d

   ! The coordinate data and constant values in the metadata of variables no client sends.
   ! Every member defines them; only the group root puts them.
   subroutine put_fixed_variables(engine, io, fmd, sent, i_put, rc)
      type(adios2_engine), intent(in) :: engine
      type(adios2_io), intent(in) :: io
      type(FileMetadata), target, intent(in) :: fmd
      type(StringInteger64Map), intent(in) :: sent
      logical, intent(in) :: i_put
      integer, optional, intent(out) :: rc

      integer :: status
      type(StringVariableMap), pointer :: vars
      type(StringVariableMapIterator) :: var_iter
      class(Variable), pointer :: var
      type(UnlimitedEntity), pointer :: const_value
      class(*), pointer :: values(:)
      integer, allocatable :: shp(:)

      vars => fmd%get_variables()
      var_iter = vars%ftn_begin()
      do while (var_iter /= vars%ftn_end())
         call var_iter%next()
         var => var_iter%second()
         values => null()
         if (sent%count(var_iter%first()) > 0) cycle
         select type (var)
         class is (CoordinateVariable)
            values => var%get_coordinate_data()
            if (associated(values)) shp = [size(values)]
         class default
            const_value => var%get_const_value()
            if (.not. const_value%is_empty()) then
               values => const_value%get_values()
               shp = const_value%get_shape()
            end if
         end select
         if (associated(values)) then
            if (size(values) > 0) call put_fixed(var_iter%first(), values, shp, _RC)
         end if
      end do
      _RETURN(_SUCCESS)

   contains

      subroutine put_fixed(name, values, shp, rc)
         character(len=*), intent(in) :: name
         class(*), target, intent(in) :: values(:)
         integer, intent(in) :: shp(:)
         integer, optional, intent(out) :: rc

         integer :: status, ierr, adios2_type
         type(adios2_variable) :: avar
         integer(kind=INT32), allocatable :: i32_from_i16(:)

         select type (values)
         type is (integer(INT16))
            adios2_type = adios2_type_integer4
         type is (integer(INT32))
            adios2_type = adios2_type_integer4
         type is (integer(INT64))
            adios2_type = adios2_type_integer8
         type is (real(REAL32))
            adios2_type = adios2_type_real
         type is (real(REAL64))
            adios2_type = adios2_type_dp
         class default
            _FAIL('variable '//name//' has a type ADIOS2 does not support')
         end select

         if (size(shp) == 0) then
            call adios2_define_variable(avar, io, name, adios2_type, ierr)
         else
            call define_array(avar, io, name, adios2_type, shp, _RC)
            ierr = 0
         end if
         _VERIFY(ierr)
         if (.not. i_put) then
            _RETURN(_SUCCESS)
         end if

         ! sync: values of a scalar or a converted copy need not outlive this call
         select type (values)
         type is (integer(INT16))
            i32_from_i16 = int(values, INT32)
            call put_any(avar, i32_from_i16, size(shp) == 0, ierr)
         class default
            call put_any(avar, values, size(shp) == 0, ierr)
         end select
         _VERIFY(ierr)
         _RETURN(_SUCCESS)
      end subroutine put_fixed

      subroutine put_any(avar, values, scalar, ierr)
         type(adios2_variable), intent(in) :: avar
         class(*), intent(in) :: values(:)
         logical, intent(in) :: scalar
         integer, intent(out) :: ierr

         select type (values)
         type is (integer(INT32))
            if (scalar) then
               call adios2_put(engine, avar, values(1), adios2_mode_sync, ierr)
            else
               call adios2_put(engine, avar, values, adios2_mode_sync, ierr)
            end if
         type is (integer(INT64))
            if (scalar) then
               call adios2_put(engine, avar, values(1), adios2_mode_sync, ierr)
            else
               call adios2_put(engine, avar, values, adios2_mode_sync, ierr)
            end if
         type is (real(REAL32))
            if (scalar) then
               call adios2_put(engine, avar, values(1), adios2_mode_sync, ierr)
            else
               call adios2_put(engine, avar, values, adios2_mode_sync, ierr)
            end if
         type is (real(REAL64))
            if (scalar) then
               call adios2_put(engine, avar, values(1), adios2_mode_sync, ierr)
            else
               call adios2_put(engine, avar, values, adios2_mode_sync, ierr)
            end if
         class default
            ierr = 1
         end select
      end subroutine put_any

   end subroutine put_fixed_variables

end module pFIO_ADIOS2ParallelWriterMod
