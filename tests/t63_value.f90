! the attribute value
module mv
  implicit none
  type point
    real :: x = 1, y = 2
  end type
  type list
    integer, allocatable :: a(:)
    character(len=:), allocatable :: s
  end type
  abstract interface
    integer function f_i(n)
      integer, value :: n
    end function
  end interface
  integer :: calls = 0
contains
  integer function factorial(n) result(r)
    integer, value :: n
    r = 1
    do while (n > 1)
      r = r * n
      n = n - 1
    end do
  end function
  pure real function norm(p, scale) result(r)
    type(point), value :: p
    real, value, intent(in) :: scale
    p%x = p%x * scale
    p%y = p%y * scale
    r = p%x**2 + p%y**2
  end function
  subroutine change(n, m, k)
    integer, value :: n
    integer, intent(inout) :: m
    integer(8), value :: k
    m = m + 1
    n = n + 10
    k = k * 2
    print *, n, m, k
  end subroutine
  recursive integer function ack(m, n) result(r)
    integer, value :: m, n
    do while (m > 0)
      if (n == 0) then
        n = 1
      else
        n = ack(m, n - 1)
      end if
      m = m - 1
    end do
    r = n + 1
  end function
  subroutine lists(l, c, v, z, b)
    type(list), value :: l
    character(len=3), value :: c
    integer, intent(inout) :: v(3)
    complex, value :: z
    logical, value :: b
    l%a = [l%a, 99]
    l%s = l%s // '!'
    c(1:1) = 'X'
    v(2) = -v(2)
    z = z * 2
    b = .not. b
    print *, l%a, l%s, c, v, z, b
  end subroutine
  elemental real(8) function horner(x, c) result(r)
    real(8), value :: x
    real(8), intent(in) :: c
    x = x * x
    r = 1 + x * (c + x)
  end function
  subroutine work(n, k)
    integer, value :: n
    integer, intent(in) :: k
    real :: a(n), b(n, k)
    n = 0
    a = 1
    b = 2
    print *, size(a), shape(b), sum(a) + sum(b), n
  end subroutine
  integer function apply(f, n)
    procedure(f_i) :: f
    integer, value :: n
    n = n + 1
    apply = f(n) + n
  end function
  integer function twice(n)
    integer, value :: n
    calls = calls + 1
    n = 2 * n
    twice = n
  end function
end module
program p
  use mv
  implicit none
  integer :: i, m
  type(point) :: q
  type(list) :: l
  character(len=3) :: c
  integer :: v(3)
  complex :: z
  logical :: b
  real(8) :: xs(7), ys(7)
  i = 5
  m = 5
  print *, factorial(i), i, factorial(3 + 1)
  print *, norm(q, 2.0), q, norm(scale=1.0, p=point(3.0, 4.0))
  call change(i, i, 3_8)
  print *, i
  call change(m, i, int(m, kind=8))
  print *, i, m, ack(2, 3)
  l%a = [1, 2]
  l%s = 'abc'
  c = 'abc'
  v = [1, 2, 3]
  z = (1.0, 2.0)
  b = .true.
  call lists(l, c, v, z, b)
  call lists(list([7], 'q'), 'def', v, z + 1, i > 1000)
  print *, l%a, l%s, c, v, z, b
  xs = [(i * 0.5d0, i = 1, 7)]
  ys = horner(xs, 2.0d0)
  print *, ys
  do i = 1, 7
    ys(i) = horner(xs(i), ys(i)) + xs(i)
  end do
  print *, ys, xs
  call work(4, 3)
  call work(m, 2)
  m = 3
  print *, apply(twice, m), m, calls
  m = 0
  do i = 1, 10
    m = m + twice(i) + factorial(mod(i, 5))
  end do
  print *, i, m
end program
