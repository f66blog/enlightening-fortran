! functions of Windows and of the C library: enfor x72_winapi.f90 user32.dll
module win
  use, intrinsic :: iso_c_binding
  implicit none
  type, bind(c) :: rect
    integer(c_long) :: left, top, right, bottom
  end type rect
  type, bind(c) :: large
    integer(c_long_long) :: v
  end type large
  abstract interface
    integer(c_int) function compare_i(a, b) bind(c)
      import :: c_ptr, c_int
      type(c_ptr), value :: a, b
    end function compare_i
    integer(c_int) function abs_i(a) bind(c)
      import :: c_int
      integer(c_int), value :: a
    end function abs_i
  end interface
  interface
    function GetTickCount() bind(c, name='GetTickCount') result(r)
      import :: c_long
      integer(c_long) :: r
    end function GetTickCount
    function QueryPerformanceFrequency(f) bind(c, name='QueryPerformanceFrequency') result(r)
      import :: c_int, large
      type(large), intent(out) :: f
      integer(c_int) :: r
    end function QueryPerformanceFrequency
    function SetRect(r, a, b, c, d) bind(c, name='SetRect') result(ok)
      import :: c_int, rect
      type(rect), intent(out) :: r
      integer(c_int), value :: a, b, c, d
      integer(c_int) :: ok
    end function SetRect
    function InflateRect(r, a, b) bind(c, name='InflateRect') result(ok)
      import :: c_int, rect
      type(rect), intent(inout) :: r
      integer(c_int), value :: a, b
      integer(c_int) :: ok
    end function InflateRect
    function lstrlen(s) bind(c, name='lstrlenA') result(n)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: s(*)
      integer(c_int) :: n
    end function lstrlen
    function GetWindowsDirectory(s, n) bind(c, name='GetWindowsDirectoryA') result(r)
      import :: c_char, c_int
      character(kind=c_char), intent(out) :: s(*)
      integer(c_int), value :: n
      integer(c_int) :: r
    end function GetWindowsDirectory
    subroutine qsort(a, n, size, compar) bind(c)
      import :: c_ptr, c_size_t, compare_i
      type(c_ptr), value :: a
      integer(c_size_t), value :: n, size
      procedure(compare_i) :: compar
    end subroutine qsort
    function printf2(form, i, x) bind(c, name='printf') result(r)
      import :: c_char, c_int, c_double
      character(kind=c_char), intent(in) :: form(*)
      integer(c_int), value :: i
      real(c_double), value :: x
      integer(c_int) :: r
    end function printf2
    function LoadLibrary(name) bind(c, name='LoadLibraryA') result(h)
      import :: c_char, c_ptr
      character(kind=c_char), intent(in) :: name(*)
      type(c_ptr) :: h
    end function LoadLibrary
    function GetProcAddress(h, name) bind(c, name='GetProcAddress') result(f)
      import :: c_char, c_ptr, c_funptr
      type(c_ptr), value :: h
      character(kind=c_char), intent(in) :: name(*)
      type(c_funptr) :: f
    end function GetProcAddress
    type(c_ptr) function getenv(name) bind(c)
      import :: c_ptr, c_char
      character(kind=c_char), intent(in) :: name(*)
    end function getenv
  end interface
contains
  integer(c_int) function by_value(a, b) bind(c)
    type(c_ptr), value :: a, b
    real(c_double), pointer :: x, y
    call c_f_pointer(a, x)
    call c_f_pointer(b, y)
    by_value = merge(1, merge(-1, 0, x < y), x > y)
  end function by_value

  subroutine sorted(a)                     ! C may change registers that belong to the variables of the caller
    integer(c_int), intent(inout), target :: a(:)
    call qsort(c_loc(a), size(a, kind=c_size_t), 4_c_size_t, by_integer)
    if (GetTickCount() == -1) a(1) = lstrlen('abc' // c_null_char)
  end subroutine sorted

  integer(c_int) function by_integer(a, b) bind(c)
    type(c_ptr), value :: a, b
    integer(c_int), pointer :: x, y
    call c_f_pointer(a, x)
    call c_f_pointer(b, y)
    by_integer = x - y
  end function by_integer
end module win
program x72
  use win
  implicit none
  type(rect) :: r
  type(large) :: f
  integer :: i, j, a, b, c, d, e, list(4)
  real(c_double), target :: x(1000)
  character(kind=c_char, len=100) :: dir
  procedure(abs_i), pointer :: iabs_c
  type(c_ptr) :: h
  i = GetTickCount()
  print *, i /= 0, QueryPerformanceFrequency(f), f%v > 0
  i = SetRect(r, 10, 20, 30, 40)
  i = InflateRect(r, 5, 6)
  print *, r
  print *, lstrlen(c_char_'hello' // c_null_char)
  i = GetWindowsDirectory(dir, len(dir))
  print *, i, dir(1:i)
  call random_number(x)
  call qsort(c_loc(x), size(x, kind=c_size_t), c_sizeof(x(1)), by_value)
  print *, all(x(1:999) <= x(2:1000))
  h = LoadLibrary('msvcrt.dll' // c_null_char)
  call c_f_procpointer(GetProcAddress(h, 'abs' // c_null_char), iabs_c)
  print *, c_associated(h), iabs_c(-5)
  a = 1; b = 2; c = 3; d = 4; e = 5
  do j = 1, 5
    do i = 1, 20
      list = [mod(i * 7, 11), e, mod(d, 13), c]
      call sorted(list)
      a = mod(a + list(1), 1000); b = b + list(4); c = mod(c + d, 50); d = mod(d + e + a, 1000); e = mod(e + i, 30)
    end do
  end do
  print *, a, b, c, d, e, i, j
  flush(6)
  i = printf2('%d %.3f' // c_new_line // c_null_char, 42, 3.14159d0)
end program x72
