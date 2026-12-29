! procedures expanded at the call: constructors, setters and getters, small functions
module m_inline
  implicit none
  private
  public :: point, segment, table, counter, step_counter, watched, shape, square, disc
  public :: operator(+), operator(*), assignment(=), clip, first_over, swap, split, power
  public :: optional_sum, log_lines, area_sum, events, tag
  type :: point
    private
    real(8) :: x = 1, y = 2
    integer :: tag = 3
  contains
    procedure :: get_x, get_y, set_x, move
    procedure :: norm2 => point_norm2
  end type point
  type :: segment
    type(point) :: a, b
  end type segment
  type :: table
    integer :: n = 0
    real(8), allocatable :: v(:)
  contains
    procedure :: at
  end type table
  type :: counter
    integer, private :: c = 0
  contains
    procedure :: next
    procedure :: value => counter_value
  end type counter
  type, extends(counter) :: step_counter
    integer :: step = 10
  contains
    procedure :: next => step_next
  end type step_counter
  type :: watched
    integer :: id = 0
  contains
    final :: watched_end
  end type watched
  type, abstract :: shape
  contains
    procedure(area_i), deferred :: area
  end type shape
  type, extends(shape) :: square
    real(8) :: s = 1
  contains
    procedure :: area => square_area
  end type square
  type, extends(shape) :: disc
    real(8) :: r = 1
  contains
    procedure :: area => disc_area
  end type disc
  abstract interface
    pure real(8) function area_i(self)
      import :: shape
      class(shape), intent(in) :: self
    end function area_i
  end interface
  interface point
    module procedure new_point
  end interface point
  interface table
    module procedure new_table
  end interface table
  interface watched
    module procedure new_watched
  end interface watched
  interface operator(+)
    module procedure add
  end interface operator(+)
  interface operator(*)
    module procedure scale
  end interface operator(*)
  interface assignment(=)
    module procedure point_from_real
  end interface assignment(=)
  integer :: events = 0
contains
  pure type(point) function new_point(x, y, tag) result(r)
    real(8), intent(in) :: x, y
    integer, intent(in), optional :: tag
    r%x = x
    r%y = y
    if (present(tag)) r%tag = tag
  end function new_point
  pure real(8) function get_x(self)
    class(point), intent(in) :: self
    get_x = self%x
  end function get_x
  pure real(8) function get_y(self)
    class(point), intent(in) :: self
    get_y = self%y
  end function get_y
  pure subroutine set_x(self, x)
    class(point), intent(inout) :: self
    real(8), intent(in) :: x
    self%x = x
  end subroutine set_x
  pure subroutine move(self, dx, dy)
    class(point), intent(inout) :: self
    real(8), intent(in) :: dx
    real(8), intent(in), optional :: dy
    call self%set_x(self%get_x() + dx)
    if (present(dy)) self%y = self%y + dy
  end subroutine move
  pure real(8) function point_norm2(self) result(r)
    class(point), intent(in) :: self
    r = self%x**2 + self%y**2
  end function point_norm2
  pure integer function tag(p)
    type(point), intent(in) :: p
    tag = p%tag
  end function tag
  pure type(point) function add(a, b) result(r)
    type(point), intent(in) :: a, b
    r = point(a%x + b%x, a%y + b%y, a%tag + b%tag)
  end function add
  pure type(point) function scale(f, a) result(r)
    real(8), intent(in) :: f
    type(point), intent(in) :: a
    r%x = f * a%x
    r%y = f * a%y
  end function scale
  pure subroutine point_from_real(p, x)
    type(point), intent(out) :: p
    real(8), intent(in) :: x
    p%x = x
  end subroutine point_from_real
  type(table) function new_table(n, start) result(r)
    integer, intent(in) :: n
    real(8), intent(in), optional :: start
    integer :: i
    r%n = n
    allocate (r%v(n))
    do i = 1, n
      r%v(i) = i
      if (present(start)) r%v(i) = r%v(i) + start
    end do
  end function new_table
  pure real(8) function at(self, i)
    class(table), intent(in) :: self
    integer, intent(in) :: i
    at = 0
    if (i < 1 .or. i > self%n) return
    at = self%v(i)
  end function at
  subroutine next(self)
    class(counter), intent(inout) :: self
    self%c = self%c + 1
  end subroutine next
  subroutine step_next(self)
    class(step_counter), intent(inout) :: self
    integer :: i
    do i = 1, self%step
      call self%counter%next()
    end do
  end subroutine step_next
  integer function counter_value(self)
    class(counter), intent(in) :: self
    counter_value = self%c
  end function counter_value
  type(watched) function new_watched(id) result(r)
    integer, intent(in) :: id
    r%id = id
  end function new_watched
  subroutine watched_end(self)
    type(watched), intent(inout) :: self
    events = events + 1
    self%id = -1
  end subroutine watched_end
  pure real(8) function square_area(self)
    class(square), intent(in) :: self
    square_area = self%s**2
  end function square_area
  pure real(8) function disc_area(self)
    class(disc), intent(in) :: self
    disc_area = 3 * self%r**2
  end function disc_area
  real(8) function area_sum(a, b)
    class(shape), intent(in) :: a, b
    area_sum = a%area() + b%area()
  end function area_sum
  pure integer function clip(i, lo, hi)
    integer, intent(in) :: i, lo, hi
    clip = i
    if (i < lo) then
      clip = lo
      return
    end if
    if (i > hi) clip = hi
  end function clip
  pure integer function first_over(limit) result(i)
    integer, intent(in) :: limit
    integer :: total
    total = 0
    search: do i = 1, 100
      if (mod(i, 3) == 0) cycle search
      total = total + i
      if (total > limit) exit search
    end do search
  end function first_over
  pure subroutine swap(a, b)
    integer, intent(inout) :: a, b
    integer :: t
    t = a
    a = b
    b = t
  end subroutine swap
  pure subroutine split(x, whole, part)
    real(8), intent(in) :: x
    integer, intent(out) :: whole
    real(8), intent(out) :: part
    whole = int(x)
    part = x - whole
  end subroutine split
  pure recursive real(8) function power(x, n) result(r)
    real(8), intent(in) :: x
    integer, intent(in) :: n
    if (n == 0) then
      r = 1
    else
      r = x * power(x, n - 1)
    end if
  end function power
  pure integer function optional_sum(a, b, c) result(r)
    integer, intent(in) :: a
    integer, intent(in), optional :: b, c
    r = a
    if (present(b)) r = r + 10 * b
    if (present(c)) r = r + 100 * c
  end function optional_sum
  integer function log_lines(n)
    integer, intent(in) :: n
    integer, save :: calls = 0
    calls = calls + n
    log_lines = calls
  end function log_lines
end module m_inline
program t52
  use m_inline
  implicit none
  call points()
  call small()
  call tables()
  call classes()
  call finals()
contains
  subroutine show(name, p)
    character(len=*), intent(in) :: name
    type(point), intent(in) :: p
    print '(a,t12,2f12.5,i6)', name, p%get_x(), p%get_y(), tag(p)
  end subroutine show
  subroutine points()
    type(point) :: p, q, list(4)
    type(segment) :: s
    real(8) :: x
    integer :: i
    call show('default', p)
    p = point(3.0d0, 4.0d0)
    call show('constructed', p)
    p = point(p%get_y(), p%get_x(), tag=tag(p) + 5)     ! the target is an argument
    call show('swapped', p)
    q = p + 2.0d0 * p + p
    call show('sum', q)
    q = q + q
    call show('q + q', q)
    call q%set_x(q%get_x() / 3)
    call q%move(1.0d0)
    call q%move(dy=0.5d0, dx=q%get_x())
    call show('moved', q)
    q = 7.0d0
    call show('assigned', q)
    s = segment(p + q, point(1.5d0, 2.5d0, 9))
    s = segment(s%b, s%a)
    call show('s%a', s%a)
    call show('s%b', s%b)
    do i = 1, 4
      list(i) = point(real(i, kind=8), 0.0d0, i)
      if (i > 1) list(i) = list(i) + list(i - 1)
      call list(i)%move(0.25d0, real(i, kind=8))
    end do
    do i = 1, 4
      call show('list', list(i))
    end do
    list(2:3) = list(4) + list(1)
    call show('list(3)', list(3))
    x = 0
    do i = 1, 1000
      p = point(0.5d0 * p%get_x() + 1, 0.25d0 * p%get_y())
      call p%set_x(p%get_x() + 0.125d0)
      x = x + p%norm2()
    end do
    print '(a,f16.8)', 'total', x
  end subroutine points
  subroutine small()
    integer :: i, j, n, a(5)
    real(8) :: x
    a = [5, -3, 12, 7, 0]
    do i = 1, 5
      a(i) = clip(a(i), 0, clip(i * 4, 6, 10))
    end do
    print '(a,5i5)', 'clip', a
    n = 0
    do i = 1, 40
      n = n + first_over(i)
    end do
    print *, 'first_over', n, first_over(0)
    i = 2
    call swap(i, a(i))
    print *, 'swap', i, a
    j = 1
    call swap(a(1), a(5))
    call swap(j, i)
    print *, 'swap', i, j, a
    x = 6.75d0
    call split(x, n, x)
    print *, 'split', n, x
    print *, 'power', power(1.5d0, 7)
    print *, 'optional', optional_sum(1), optional_sum(1, 2), optional_sum(1, c=3), optional_sum(1, 2, 3)
    do i = 1, 5
      n = log_lines(i)
    end do
    print *, 'calls', n, log_lines(0)
  end subroutine small
  subroutine tables()
    type(table) :: t, u
    integer :: i
    real(8) :: s
    s = 0
    do i = 1, 20
      t = table(i)
      s = s + t%at(i) + t%at(i + 1)
      u = table(t%n, t%at(2))
      t = table(size(u%v), u%at(1))
      s = s + sum(t%v) + size(u%v)
    end do
    print *, 'tables', s, t%n, size(t%v)
  end subroutine tables
  subroutine twice(c)
    class(counter), intent(inout) :: c
    call c%next()
    call c%next()
  end subroutine twice
  subroutine classes()
    type(counter) :: a
    type(step_counter) :: b
    class(shape), allocatable :: s
    integer :: i
    do i = 1, 3
      call a%next()
      call b%next()
      call twice(a)
      call twice(b)
    end do
    print *, 'counters', a%value(), b%value()
    print *, 'areas', area_sum(square(2.0d0), disc(3.0d0)), area_sum(disc(1.0d0), disc(2.0d0))
    allocate (s, source=square(5.0d0))
    print *, 'area', s%area()
    deallocate (s)
    allocate (s, source=disc(5.0d0))
    print *, 'area', s%area()
  end subroutine classes
  subroutine finals()
    type(watched) :: w
    integer :: i
    do i = 1, 3
      w = watched(i)
    end do
    print *, 'finals', w%id, events > 0
  end subroutine finals
end program t52
