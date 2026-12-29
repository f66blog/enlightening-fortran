! derived types as arguments and results in arrays, sections and loops
module m
  implicit none
  type :: item
    integer :: id = 0
    character(len=4) :: tag = '-'
    real :: w(2) = [0.5, 0.25]
  end type item
  type :: bag
    type(item), allocatable :: it(:)
    integer, allocatable :: n(:)
  end type bag
contains
  function items(n) result(r)
    integer, intent(in) :: n
    type(item) :: r(n)
    integer :: i
    do i = 2, n
      r(i) = item(i, 'x', [real :: i, i + 1])
    end do
  end function items
  function bags(n) result(r)
    integer, intent(in) :: n
    type(bag), allocatable :: r(:)
    integer :: i
    allocate(r(n))
    do i = 1, n
      r(i)%it = items(i)
      r(i)%n = [i, i * i]
    end do
  end function bags
  integer function weigh(b)
    type(bag), intent(in) :: b
    weigh = 0
    if (allocated(b%n)) weigh = sum(b%n)
    if (allocated(b%it)) weigh = weigh + 100 * size(b%it)
  end function weigh
  subroutine old(a, n)
    integer, intent(in) :: n
    type(item), intent(inout) :: a(n)
    a%id = a%id + 1000
    a(n)%tag = 'last'
  end subroutine old
  subroutine shape_of(a)
    type(item), intent(inout) :: a(:)
    integer :: i
    do i = 1, size(a)
      a(i)%w = a(i)%w * 2
      a(i)%w(1) = a(i)%w(2) + sum(a(i)%w)
    end do
    print *, a%id, a%tag
  end subroutine shape_of
  subroutine clear(b, k)
    type(bag), intent(out) :: b
    type(item), intent(out) :: k(:)
    print *, allocated(b%it), k(1)%id, k(size(k))%tag
  end subroutine clear
end module m
program t11
  use m
  implicit none
  type(item) :: a(6), b(2, 3), one
  type(item), parameter :: std = item(5, 'std'), tab(2) = [item(1), item(2, w=[1.0, 2.0])]
  type(bag) :: g, h
  type(bag), allocatable :: bb(:)
  integer :: i, k
  a = items(6)
  print *, a%id, a%tag, a(3)
  call old(a(1:6:2), 3)
  print *, a%id, a%tag
  call shape_of(a(6:2:-2))
  call shape_of(a)
  print *, (a(i)%w, i = 1, 6)
  b = reshape(a, [2, 3])
  b(:, 2) = std
  b(1, :)%id = [7, 8, 9]
  one = b(1, 3)
  one%w(2:) = -1
  print *, b%id, b%tag, one, std%id, tab%id, tab(2)%w
  a(2:3) = tab
  a(4) = item(tag='kw', id=44)
  print *, a(2:4)
  bb = bags(3)
  print *, size(bb), (weigh(bb(i)), i = 1, 3), bb(3)%it%id, bb(2)%n
  g = bb(3)
  g%it(1) = item(99, 'new')
  g%it = [g%it(1), g%it, std]
  g%n(1) = g%n(2) - 1
  h = g
  h%it%id = 0
  print *, g%it%id, g%it%tag, h%it(1), weigh(g), weigh(bag(n=[5, 6])), weigh(bag())
  call clear(g, a(1:4:3))
  print *, a%id, weigh(g), weigh(h)
  k = 0
  do i = 1, 300
    bb = bags(mod(i, 4))
    bb = [bb, bags(2), h]
    k = k + size(bb) + weigh(bb(size(bb))) + weigh(bag(items(3), [i]))
    where ([(mod(size(bb), 2) == 0, k = k, k + 5)]) a = std
  end do
  print *, k, a(1)%id
  print *, pack(a%id, a%id > 4), merge(a%id, -a%id, a%tag == 'std'), count(a%tag == 'std')
end program t11
