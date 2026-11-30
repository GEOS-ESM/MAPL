! Template for one array specific of MAPL_PythonArgs%add, included once per
! kind and rank from PythonCall.F90, which defines the macros undefined at the end.

   subroutine _SUB(this, name, x, rc)
      class(MAPL_PythonArgs), intent(inout) :: this
      character(*), intent(in) :: name
      ! intent(inout) rejects an expression, whose temporary would not outlive add.
      _TYPE, target, intent(inout) :: x _DIMS
      integer, optional, intent(out) :: rc

      integer :: status
      type(c_ptr) :: ptr

      _ASSERT(is_contiguous(x), 'MAPL_PythonArgs%add: '//trim(name)//' is not contiguous')
      _ASSERT(storage_size(x) == _BITS, 'MAPL_PythonArgs%add: '//trim(name)//' has an unexpected storage size')
      ptr = c_null_ptr
      if (size(x) > 0) ptr = c_loc(x _FIRST)
      call this%push(name, _DTYPE, _RANK, int(shape(x), c_int64_t), ptr=ptr, _RC)
      _RETURN(_SUCCESS)
   end subroutine _SUB

#undef _SUB
#undef _TYPE
#undef _DTYPE
#undef _RANK
#undef _DIMS
#undef _FIRST
#undef _BITS
