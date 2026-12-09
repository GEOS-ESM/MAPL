! Template for one array specific of PythonAddArg, included once per
! kind and rank from PythonCall.F90, which defines the macros undefined at the end.

   subroutine _SUB(args, name, x, rc)
      type(PythonArgs), intent(inout) :: args
      character(*), intent(in) :: name
      ! intent(inout) rejects an expression, whose temporary would not outlive add.
      _TYPE, target, intent(inout) :: x _DIMS
      integer, optional, intent(out) :: rc

      integer :: status
      type(c_ptr) :: ptr

      _ASSERT(is_contiguous(x), 'MAPL_PythonAddArg: '//trim(name)//' is not contiguous')
      _ASSERT(storage_size(x) == _BITS, 'MAPL_PythonAddArg: '//trim(name)//' has an unexpected storage size')
      ptr = c_null_ptr
      if (size(x) > 0) ptr = c_loc(x _FIRST)
      call push(args, name, _DTYPE, _RANK, int(shape(x), c_int64_t), ptr=ptr, _RC)
      _RETURN(_SUCCESS)
   end subroutine _SUB

#undef _SUB
#undef _TYPE
#undef _DTYPE
#undef _RANK
#undef _DIMS
#undef _FIRST
#undef _BITS
