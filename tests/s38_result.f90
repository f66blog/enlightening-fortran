! results of allocatable functions: moved if there is nothing to finalize, finalized otherwise;
! an object that is assigned a value of its own type keeps its place
module m38
  implicit none
  type, abstract :: shape
    integer :: id = 0
  contains
    procedure(area_of), deferred :: area
  end type shape
  type, extends(shape) :: square
    integer :: a = 1
    integer, allocatable :: big(:)
  contains
    procedure :: area => square_area
  end type square
  type, extends(shape) :: disk
    integer :: r = 1
  contains
    procedure :: area => disk_area
    final :: end_disk
  end type disk
  type :: plain
    integer, allocatable :: v(:)
  end type plain
  abstract interface
    integer function area_of(self)
      import :: shape
      class(shape), intent(in) :: self
    end function area_of
  end interface
  integer :: ends = 0
  integer, pointer :: inside => null()
contains
  integer function square_area(self)
    class(square), intent(in) :: self
    square_area = self%a**2
  end function square_area
  integer function disk_area(self)
    class(disk), intent(in) :: self
    disk_area = 3 * self%r**2
  end function disk_area
  subroutine end_disk(x)
    type(disk), intent(inout) :: x
    ends = ends + 1
    x%r = -1
  end subroutine end_disk
  function new_shape(kind, n) result(s)
    character(len=*), intent(in) :: kind
    integer, intent(in) :: n
    class(shape), allocatable, target :: s
    select case (kind)
    case ('square'); allocate(s, source=square(a=n, big=[1, 2, n]))
    case ('disk');   allocate(s, source=disk(r=n))
    end select
    s%id = 7
    inside => s%id                         ! where the result was built
  end function new_shape
  function new_plain(n) result(p)
    integer, intent(in) :: n
    type(plain), allocatable :: p
    integer :: i
    allocate(p)
    p%v = [(i, i = 1, n)]
  end function new_plain
  integer function twice(s)
    class(shape), intent(in) :: s
    twice = 2 * s%area()
  end function twice
  integer function length(p)
    type(plain), intent(in) :: p
    length = size(p%v)
  end function length
end module m38

program s38
  use m38
  implicit none
  class(shape), allocatable, target :: s
  class(shape), allocatable :: t
  type(plain) :: p
  type(plain), allocatable :: q
  integer, pointer :: at
  integer :: i, k
  s = new_shape('square', 3)
  if (s%area() /= 9 .or. s%id /= 7) print *, 'wrong: 1'
  if (.not. associated(inside, s%id)) print *, 'wrong: 2, the result was copied'
  at => s%id
  s = new_shape('square', 4)               ! same type: same place
  if (s%area() /= 16 .or. .not. associated(at, s%id)) print *, 'wrong: 3'
  s = square(5, 5)
  if (s%area() /= 25 .or. .not. associated(at, s%id)) print *, 'wrong: 4'
  if (ends /= 0) print *, 'wrong: 5', ends
  s = new_shape('disk', 2)                 ! only the result is finalized
  if (s%area() /= 12 .or. ends /= 1) print *, 'wrong: 6', s%area(), ends
  s = new_shape('disk', 3)                 ! the old value and the result
  if (s%area() /= 27 .or. ends /= 3) print *, 'wrong: 7', s%area(), ends
  s = new_shape('square', 2)               ! the old value only
  if (s%area() /= 4 .or. ends /= 4) print *, 'wrong: 8', s%area(), ends
  if (twice(new_shape('disk', 1)) /= 6 .or. ends /= 5) print *, 'wrong: 9', ends
  if (twice(new_shape('square', 1)) /= 2 .or. ends /= 5) print *, 'wrong: 10', ends
  allocate(t, source=new_shape('disk', 5))
  if (t%area() /= 75 .or. ends /= 6) print *, 'wrong: 11', ends
  deallocate(t)
  if (ends /= 7) print *, 'wrong: 12', ends
  associate (u => new_shape('disk', 2))
    if (u%area() /= 12 .or. ends /= 7) print *, 'wrong: 13', ends
    select type (u)
    type is (disk)
      if (u%r /= 2) print *, 'wrong: 14'
    class default
      print *, 'wrong: 15'
    end select
  end associate
  if (ends /= 8) print *, 'wrong: 16', ends
  p = new_plain(4)
  q = new_plain(5)
  if (size(p%v) + sum(q%v) + length(new_plain(6)) /= 25) print *, 'wrong: 17'
  k = 0
  do i = 1, 3000
    s = new_shape('square', i)
    t = new_shape(merge('square', 'disk  ', mod(i, 3) == 0), 1)
    p = new_plain(100)
    k = k + size(p%v) + t%area()
  end do
  if (k /= 300000 + 1000 + 6000) print *, 'wrong: 18', k
  print *, 'all ok'
end program s38
