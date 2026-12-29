! class arrays and class(*) where gfortran 13 gives wrong results; prints "all ok"
module m46
  implicit none
  integer :: freed = 0
  type :: item
    integer :: k = 1
    integer, allocatable :: data(:)
  contains
    final :: item_final
    procedure :: value => item_value
  end type item
  type, extends(item) :: wide
    real(8) :: w(3) = 0
    class(*), allocatable :: any
  contains
    procedure :: value => wide_value
  end type wide
  type :: node
    class(*), allocatable :: value
    class(item), allocatable :: many(:)
    type(node), allocatable :: next
  end type node
contains
  impure elemental subroutine item_final(x)
    type(item), intent(inout) :: x
    freed = freed + 1
  end subroutine item_final
  pure integer function item_value(self)
    class(item), intent(in) :: self
    item_value = self%k
  end function item_value
  pure integer function wide_value(self)
    class(wide), intent(in) :: self
    wide_value = self%k + nint(sum(self%w))
  end function wide_value
  integer function low(a)
    class(item), intent(in) :: a(0:)
    integer :: i
    low = 0
    do i = lbound(a, dim=1), ubound(a, dim=1)
      low = low * 10 + a(i)%value()
    end do
  end function low
  integer function text_size(x)
    class(*), intent(in) :: x(:)
    text_size = -1
    select type (x)
    type is (character(len=*))
      if (size(x) == 2) text_size = len(x)
      if (x(1) /= 'ab' .or. x(2) /= 'cd') text_size = -2
    end select
  end function text_size
  subroutine work(n, bad)
    integer, intent(in) :: n
    integer, intent(out) :: bad
    class(item), allocatable :: a(:), b(:), g(:, :), one
    class(*), allocatable :: x, y, z(:)
    class(item), pointer :: p(:)
    type(node), allocatable :: list, copy
    type(node) :: nodes(2)
    type(wide) :: w
    character(len=:), allocatable :: s
    integer :: i
    logical :: same
    bad = 0
    allocate (wide :: a(2:4))
    do i = 2, 4
      a(i)%k = i
      a(i)%data = [i, i]
    end do
    if (low(a) /= 234 .or. low(a(4:2:-1)) /= 432 .or. low(a(3:3)) /= 3) bad = bad + 1
    if (lbound(a, dim=1) /= 2) bad = bad + 1
    select type (a)
    type is (wide)
      a(3)%w = [1, 1, 1]
      a(3)%any = 'inside'
      if (lbound(a, dim=1) /= 2) bad = bad + 1
    class default
      bad = bad + 1
    end select
    if (low(a) /= 264) bad = bad + 1
    b = a                                  ! deep copy
    a(2)%data(1) = 99
    if (b(2)%data(1) /= 2 .or. low(b) /= 264 .or. size(b) /= 3) bad = bad + 1
    b = a(4:2:-1)
    if (low(b) /= 462 .or. lbound(b, dim=1) /= 2) bad = bad + 1        ! the shape is the same
    b = b(3:4)
    if (low(b) /= 62 .or. lbound(b, dim=1) /= 1) bad = bad + 1
    w%k = 7
    b = w
    if (low(b) /= 77 .or. .not. same_type_as(b, w)) bad = bad + 1
    b = [item(k=5), item(k=6)]
    if (low(b) /= 56 .or. same_type_as(b, w)) bad = bad + 1
    b(2)%data = [1, 2, 3]
    b = b([2, 1, 2])
    if (low(b) /= 656 .or. size(b(3)%data) /= 3) bad = bad + 1
    allocate (g(2, 2), source=a(3))
    associate (r => g(2, :), e => g(1, 2))
      r%k = [8, 9]
      e%k = 0
      if (size(r) /= 2 .or. r(2)%value() /= 12) bad = bad + 1
    end associate
    allocate (one, source=g(2, 1))
    if (one%value() /= 11 .or. g(1, 2)%value() /= 3) bad = bad + 1
    allocate (wide :: p(n))
    p(n)%k = 3
    same = same_type_as(p, w) .and. low(p(n:)) == 3
    deallocate (p)
    if (.not. same) bad = bad + 1
    ! class(*)
    s = repeat('ab', n)
    x = s
    s = 'changed'
    y = x
    call move_alloc(y, x)
    select type (x)
    type is (character(*))
      if (len(x) /= 2 * n .or. x(1:2) /= 'ab') bad = bad + 1
    class default
      bad = bad + 1
    end select
    if (allocated(y)) bad = bad + 1
    x = w
    allocate (y, source=x)
    z = [1.5, 2.5]
    z = ['ab', 'cd']
    if (text_size(z) /= 2 .or. text_size(z(2:1:-1)) /= -2) bad = bad + 1
    deallocate (z)
    allocate (z(3), source='xyz')
    select type (z)
    type is (character(*))
      z(2) = 'new'
      if (z(1) // z(2) // z(3) /= 'xyznewxyz') bad = bad + 1
    end select
    ! copies of objects with class(*) and class arrays inside
    do i = 1, 3
      block
        type(node), allocatable :: t
        allocate (t)
        if (i == 1) t%value = i
        if (i == 2) t%value = 'two'
        if (i == 3) t%value = w
        allocate (t%many(i), source=a(2))
        call move_alloc(list, t%next)
        call move_alloc(t, list)
      end block
    end do
    copy = list
    deallocate (list)
    if (size(copy%many) /= 3 .or. size(copy%next%next%many) /= 1) bad = bad + 1
    if (low(copy%many) /= 222 .or. copy%many(3)%data(1) /= 99) bad = bad + 1
    select type (v => copy%next%value)
    type is (character(*))
      if (v /= 'two') bad = bad + 1
    class default
      bad = bad + 1
    end select
    nodes(1) = copy
    nodes(2) = nodes(1)
    nodes(1) = node()
    if (allocated(nodes(1)%many) .or. low(nodes(2)%many) /= 222) bad = bad + 1
  end subroutine work
end module m46

program s46
  use m46
  implicit none
  class(item), allocatable :: a(:)
  class(*), allocatable :: x(:)
  integer :: bad, i
  do i = 1, 3
    call work(i, bad)
    if (bad /= 0) print *, 'wrong:', i, bad
  end do
  freed = 0
  allocate (wide :: a(5))
  deallocate (a)
  if (freed /= 5) print *, 'final', freed
  allocate (a(2))
  freed = 0
  a = [item(k=2), item(k=3), item(k=4)]
  if (freed /= 2) print *, 'final of the old value', freed
  freed = 0
  a = [item(k=2), item(k=3), item(k=4)]
  if (freed /= 3) print *, 'final of the old value', freed
  allocate (item :: x(4))
  freed = 0
  x = [1, 2]
  if (freed /= 4) print *, 'final of class(*)', freed
  if (bad == 0) print *, 'all ok'
end program s46
