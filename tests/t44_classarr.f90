! arrays of class(...): arguments, allocatable, pointers, components, select type
module m44
  implicit none
  type, abstract :: shape
    character(len=6) :: name = 'shape'
  contains
    procedure(area_i), deferred :: area
    procedure :: scale => scale_none
    procedure :: label
  end type shape
  abstract interface
    pure function area_i(self) result(a)
      import :: shape
      class(shape), intent(in) :: self
      real(8) :: a
    end function area_i
  end interface
  type, extends(shape) :: square
    real(8) :: side = 1
  contains
    procedure :: area => area_square
    procedure :: scale => scale_square
  end type square
  type, extends(square) :: box
    real(8) :: depth(2) = [2d0, 3d0]
    character(len=:), allocatable :: note
  contains
    procedure :: area => area_box
  end type box
  type :: point
    integer :: x = 1, y = 2
  contains
    procedure :: norm => norm_point
  end type point
  type, extends(point) :: point3
    integer :: z = 3
  contains
    procedure :: norm => norm_point3
  end type point3
  type :: bag
    integer :: n = 0
    class(point), allocatable :: items(:)
    class(point), pointer :: view(:) => null()
  end type bag
contains
  pure function area_square(self) result(a)
    class(square), intent(in) :: self
    real(8) :: a
    a = self%side**2
  end function area_square
  pure function area_box(self) result(a)
    class(box), intent(in) :: self
    real(8) :: a
    a = self%side**2 * sum(self%depth)
  end function area_box
  subroutine scale_none(self, f)
    class(shape), intent(inout) :: self
    real(8), intent(in) :: f
    if (f < 0) self%name = 'neg'
  end subroutine scale_none
  subroutine scale_square(self, f)
    class(square), intent(inout) :: self
    real(8), intent(in) :: f
    self%side = self%side * f
  end subroutine scale_square
  elemental function label(self) result(c)
    class(shape), intent(in) :: self
    character(len=1) :: c
    c = self%name(1:1)
  end function label
  elemental integer function norm_point(self)
    class(point), intent(in) :: self
    norm_point = abs(self%x) + abs(self%y)
  end function norm_point
  elemental integer function norm_point3(self)
    class(point3), intent(in) :: self
    norm_point3 = abs(self%x) + abs(self%y) + abs(self%z)
  end function norm_point3
  real(8) function total(a)
    class(shape), intent(in) :: a(:)
    integer :: i
    total = 0
    do i = 1, size(a)
      total = total + a(i)%area()
    end do
  end function total
  subroutine grow(a, f)
    class(shape), intent(inout) :: a(:)
    real(8), intent(in) :: f
    integer :: i
    do i = 1, size(a)
      call a(i)%scale(f)
    end do
  end subroutine grow
  subroutine show(p)
    class(point), intent(in) :: p(:)
    integer :: i
    select type (p)
    type is (point)
      print *, 'point', size(p), p%x, p%y
    type is (point3)
      print *, 'point3', size(p), p%x, p%z, (p(i)%z, i = 1, size(p))
    class default
      print *, 'other'
    end select
  end subroutine show
  subroutine show2(p)
    class(point), intent(in) :: p(:, :)
    print *, shape_of(p), p%x, p(2, :)%y, p%norm()
  end subroutine show2
  pure function shape_of(p) result(s)
    class(point), intent(in) :: p(:, :)
    integer :: s(2)
    s = [size(p, dim=1), size(p, dim=2)]
  end function shape_of
  subroutine reset(p)
    class(point), intent(out) :: p(:)
    p(1)%x = 100
  end subroutine reset
  subroutine make(p, n, third)
    class(point), allocatable, intent(out) :: p(:)
    integer, intent(in) :: n
    logical, intent(in) :: third
    integer :: i
    if (third) then
      allocate (point3 :: p(n))
    else
      allocate (p(n))
    end if
    do i = 1, n
      p(i)%x = i * 10
    end do
  end subroutine make
  subroutine plain(p)
    type(point), intent(inout) :: p(:)
    p%x = p%x + 1
  end subroutine plain
  subroutine explicit(n, p)
    integer, intent(in) :: n
    type(point), intent(inout) :: p(n)
    p%y = p%y * 2
  end subroutine explicit
end module m44

program t44
  use m44
  implicit none
  type(square) :: s(3)
  type(box) :: b(2)
  class(shape), allocatable :: a(:), c(:)
  class(point), allocatable :: p(:), q(:), g(:, :), one
  class(point), pointer :: v(:)
  type(point3), target :: t3(4)
  type(point), target :: t2(3)
  type(bag) :: bags(2), copy
  integer :: i
  s%side = [1, 2, 3]
  b(2)%side = 4
  print *, total(s), total(b), total(s(3:1:-2))
  call grow(s, 2d0)
  print *, s%side, total(s)
  allocate (box :: a(3))
  a%name = 'boxes'
  call grow(a, 3d0)
  print *, lbound(a), ubound(a), total(a), a(3)%area(), a%label()
  allocate (c, source=a)
  call grow(c(1:2), 2d0)
  print *, total(a), total(c), total(c(3:1:-1)), same_type_as(a, c), size(c)
  deallocate (c)
  allocate (c(2), source=s(2))
  print *, total(c), c%name, same_type_as(c, s), extends_type_of(a, c)
  deallocate (c)
  allocate (c(3), mold=b(1))
  print *, total(c)
  ! arguments
  call show(t2)
  call show(t3(1:4:2))
  call make(p, 3, .true.)
  call show(p)
  call make(p, 2, .false.)
  call show(p)
  p = t3
  call show(p)
  p(2)%x = 77
  q = p(4:1:-1)
  call show(q)
  p = p(2:3)
  call show(p)
  p = [point(5, 6), point(7, 8)]
  call show(p)
  p = p([2, 1, 2])
  call show(p)
  p(2:3)%y = [40, 50]
  call plain(p)
  call explicit(2, p(1:3:2))
  call show(p)
  call reset(p)
  call show(p)
  q = t3
  call reset(q)
  call show(q)
  call plain(q(::2))
  print *, q%x, q%norm(), sum(q%y), maxval(q%norm())
  ! rank 2, elements, associate
  allocate (g(2, 3), source=t3(1))
  g(2, :)%x = [4, 5, 6]
  call show2(g)
  call show2(g(:, 3:1:-2))
  allocate (one, source=g(2, 2))
  print *, one%x, one%norm()
  associate (e => g(2, 3), r => g(2, :))
    e%x = -9
    print *, e%norm()
    call show(g(2, :))
  end associate
  select type (e => g(1, 1))
  type is (point3)
    e%z = 1000
  end select
  print *, g%norm()
  select type (g)
  class is (point3)
    g(:, 1)%z = 0
    g%x = g%x + g%z
  end select
  print *, g%x
  ! pointers
  v => t2
  v%x = [1, 2, 3]
  call show(v)
  v => t3(2:4)
  v(1)%x = 50
  call show(v)
  v(0:) => t3(::3)
  print *, lbound(v), v%x, t3%x, associated(v), associated(v, t3)
  allocate (point3 :: v(2))
  call show(v)
  deallocate (v)
  ! components
  allocate (point3 :: bags(1)%items(2))
  bags(1)%items(2)%x = 8
  bags(1)%view => t2
  bags(2) = bags(1)
  bags(2)%items(1)%x = 9
  copy = bags(2)
  bags(2)%items = t2
  call show(bags(1)%items)
  call show(bags(2)%items)
  call show(copy%items)
  call show(copy%view)
  call move_alloc(copy%items, p)
  call show(p)
  print *, allocated(copy%items), allocated(p)
end program t44
