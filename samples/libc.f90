! libc.f90 - functions of the C library: a string, a real number by value, and qsort, which calls a function in Fortran
!   enfor -linux samples/libc.f90 -o libc      (Windows: enfor samples\libc.f90, with msvcrt.dll)
program libc
  use, intrinsic :: iso_c_binding
  implicit none
  interface
    integer(c_int) function puts(s) bind(c, name='puts')
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: s(*)
    end function puts
    real(c_double) function c_cos(x) bind(c, name='cos')
      import :: c_double
      real(c_double), value :: x
    end function c_cos
    integer(c_size_t) function strlen(s) bind(c, name='strlen')
      import :: c_size_t, c_char
      character(kind=c_char), intent(in) :: s(*)
    end function strlen
    subroutine qsort(a, n, size, compare) bind(c, name='qsort')
      import :: c_int, c_size_t, c_funptr
      integer(c_int), intent(inout) :: a(*)
      integer(c_size_t), value :: n, size
      type(c_funptr), value :: compare
    end subroutine qsort
  end interface
  integer(c_int) :: v(8) = [5, 3, 8, 1, 9, 2, 7, 4]
  integer(c_int) :: r
  write(*,*) c_cos(0.5d0), strlen('hello' // c_null_char)
  call qsort(v, 8_c_size_t, 4_c_size_t, c_funloc(up))
  write(*,*) v
  r = puts('from C' // c_null_char)
contains
  integer(c_int) function up(a, b) bind(c)
    integer(c_int), intent(in) :: a, b
    up = a - b
  end function up
end program libc
