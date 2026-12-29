! arrays returned by functions: bounds, shapes, aliases, components
module makers
  implicit none
  type :: box
    integer, allocatable :: a(:)
    character(len=:), allocatable :: s
  end type box
contains
  function iota(n) result(r)
    integer, intent(in) :: n
    integer, allocatable :: r(:)
    integer :: i
    allocate(r(-1:n-2))
    r = [(i, i = 1, n)]
  end function iota
  function automatic(n, m) result(r)
    integer, intent(in) :: n, m
    integer :: r(n, m)
    integer :: i, j
    do j = 1, m
      r(:, j) = [(10 * i + j, i = 1, n)]
    end do
  end function automatic
  function reversed(a) result(r)
    integer, intent(in) :: a(:)
    integer, allocatable :: r(:)
    r = a(size(a):1:-1)
  end function reversed
  function boxes(n) result(r)
    integer, intent(in) :: n
    type(box), allocatable :: r(:)
    integer :: i
    allocate(r(n))
    do i = 1, n
      r(i)%a = iota(i)
      r(i)%s = repeat('x', i)
    end do
  end function boxes
  function names(n) result(r)
    integer, intent(in) :: n
    character(len=4) :: r(n)
    r = 'name'
    r(n) = 'last'
  end function names
end module makers

program t39_move
  use makers
  implicit none
  integer, allocatable :: v(:), m(:, :)
  integer, allocatable, target :: t(:)
  integer, pointer :: p(:)
  real, allocatable :: x(:)
  type(box), allocatable :: b(:)
  type(box) :: one
  character(len=4), allocatable :: c(:)
  v = iota(5)
  print *, lbound(v), ubound(v), v
  deallocate(v)
  allocate(v(0:3))
  v = iota(4)
  print *, lbound(v), ubound(v), v
  v = iota(6)
  print *, lbound(v), ubound(v), v, v(6)
  v = reversed(v)
  print *, v
  v = reversed(v(2:4))
  print *, v, size(v)
  x = iota(3)
  print *, x
  m = automatic(2, 3)
  print *, shape(m), m
  m = automatic(3, 2)
  print *, shape(m), m(3, 2)
  allocate(t(3))
  t = 0
  p => t
  t = iota(3)
  print *, p, associated(p, t)
  b = boxes(3)
  b = boxes(2)
  print *, size(b), b(2)%a, b(2)%s, lbound(b(2)%a)
  one%a = iota(2)
  one%a = reversed(one%a)
  print *, one%a
  c = names(3)
  print *, c
end program t39_move
