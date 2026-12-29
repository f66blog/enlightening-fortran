! derived types: components, constructors, defaults, allocatable components, nesting
module shapes
  implicit none
  private
  integer, parameter, public :: dp = kind(1.0d0)
  type, public :: point
    real(dp) :: x = 0.0_dp, y = 0.0_dp
  end type point
  type, public :: segment
    type(point) :: a, b
    character(len=6) :: label = 'none'
    integer :: tag(3) = [7, 8, 9]
    logical :: ok = .true.
  end type segment
  type, public :: polygon
    integer :: n = 0
    type(point), allocatable :: p(:)
    character(len=10) :: name
  end type polygon
  type, public :: tree
    integer :: value = -1
    type(tree), allocatable :: child(:)
  end type tree
  type, public :: counter
    private
    integer :: hits = 100
    integer, public :: step = 1
  end type counter
  type(point), parameter, public :: origin = point(), unit(2) = [point(1, 0), point(y=1.0_dp)]
  type(segment), public, save :: shared = segment(point(1, 2), point(3, 4), 'shared')
  public :: length, regular, area, bump, get, build, total, show_tree, midpoint, shift, depth
contains
  elemental real(dp) function length(s)
    type(segment), intent(in) :: s
    length = sqrt((s%a%x - s%b%x)**2 + (s%a%y - s%b%y)**2)
  end function length
  elemental function midpoint(s) result(m)
    type(segment), intent(in) :: s
    type(point) :: m
    m%x = (s%a%x + s%b%x) / 2
    m%y = (s%a%y + s%b%y) / 2
  end function midpoint
  elemental subroutine shift(p, dx)
    type(point), intent(inout) :: p
    real(dp), intent(in) :: dx
    p%x = p%x + dx
  end subroutine shift
  function regular(n, name) result(g)
    integer, intent(in) :: n
    character(len=*), intent(in) :: name
    type(polygon) :: g
    integer :: i
    g%n = n
    g%name = name
    allocate(g%p(n))
    do i = 1, n
      g%p(i) = point(real(i, kind=dp)**2, real(n - i, kind=dp))
    end do
  end function regular
  pure real(dp) function area(g)
    type(polygon), intent(in) :: g
    integer :: i, j
    area = 0
    do i = 1, g%n
      j = mod(i, g%n) + 1
      area = area + g%p(i)%x * g%p(j)%y - g%p(j)%x * g%p(i)%y
    end do
    area = abs(area) / 2
  end function area
  subroutine bump(c)
    type(counter), intent(inout) :: c
    c%hits = c%hits + c%step
  end subroutine bump
  integer function get(c)
    type(counter), intent(in) :: c
    get = c%hits
  end function get
  recursive subroutine build(t, level, value)
    type(tree), intent(out) :: t
    integer, intent(in) :: level, value
    integer :: i
    t%value = value
    if (level == 0) return
    allocate(t%child(2))
    do i = 1, 2
      call build(t%child(i), level - 1, 10 * value + i)
    end do
  end subroutine build
  recursive integer function total(t) result(s)
    type(tree), intent(in) :: t
    integer :: i
    s = t%value
    if (allocated(t%child)) then
      do i = 1, size(t%child)
        s = s + total(t%child(i))
      end do
    end if
  end function total
  recursive integer function depth(t) result(d)
    type(tree), intent(in) :: t
    integer :: i
    d = 1
    if (.not. allocated(t%child)) return
    do i = 1, size(t%child)
      d = max(d, 1 + depth(t%child(i)))
    end do
  end function depth
  subroutine show_tree(t)
    type(tree), intent(in) :: t
    print *, t%value, t%child(1)%value, t%child(2)%child(1)%value, t%child%value, size(t%child(1)%child)
  end subroutine show_tree
end module shapes

program t10
  use shapes
  implicit none
  type(point) :: p, q, line(5)
  type(segment) :: s, t, list(3)
  type(polygon) :: g, h
  type(polygon), allocatable :: many(:)
  type(counter) :: c, cc(2)
  type(tree) :: root
  type(segment), allocatable :: dyn(:)
  type :: matrix
    integer :: m(2, 3) = 5
    type(point) :: c(2)
    integer, allocatable :: idx(:), two(:,:)
    character(len=3) :: names(2) = 'abc'
  end type matrix
  type(matrix) :: mm, m2, ma(2)
  integer :: i, j
  integer, allocatable :: work(:)
  print *, p, s, origin, unit, shared
  p = point(3.0_dp, 4.0_dp)
  q = p
  q%x = q%x + 1
  p%y = -p%y
  print *, p, q, p%x * q%y, unit(1)%x, origin%y
  s%a = p
  s%b = point(y=2)
  s%label = 'seg 1 is long'
  s%tag(2) = s%tag(1) + s%tag(3)
  s%tag(1:3:2) = s%tag(3:1:-2) * 10
  t = s
  t%ok = .not. s%ok
  t%tag = t%tag + s%tag
  print *, s, t, length(s), midpoint(t)
  do i = 1, 5
    line(i) = point(i, i * i)
  end do
  line(2:4) = line(1:3)
  print *, line, sum(line%x), maxval(line%y), line(5:1:-2)%x
  line%x = line%y + line%x
  line(1:2)%y = [100.0_dp, 200.0_dp]
  line%y = line(5:1:-1)%y
  print *, line
  call shift(line, 0.5_dp)
  call shift(line(2), 1000.0_dp)
  print *, line%x
  list = segment(point(0, 0), point(3, 4))
  list(2)%b%x = 0
  list(3)%tag(i-4:) = [1, 2]
  list(3)%a = list(2)%b
  print *, length(list), list(3)%tag, list%ok, list(2:3)%label, list%b%y
  print *, midpoint(list)
  g = regular(5, 'penta')
  h = g
  h%p(1)%x = 50
  h%name = 'changed'
  print *, area(g), area(h), g%p(1)%x, g%name, h%name, h%n, size(h%p), area(regular(4, 'q'))
  h%p = h%p([1, 3, 5])
  h%p = [h%p, point(9, 9)]
  print *, size(h%p), h%p
  allocate(many(3))
  print *, many%n, allocated(many(2)%p)
  many(1) = g
  many(3) = regular(3, 'tri')
  many(2) = many(1)
  many(1)%p(2) = point(-1, -1)
  many = many([3, 1, 2])
  print *, many%n, area(many(1)), many(2)%p(2), many(3)%p(2), many(3)%name
  many = [many, regular(2, 'two'), g]
  print *, size(many), many%n, many%name
  many = many(4:5)
  print *, size(many), many(1)%p, many(2)%p%x
  deallocate(many(1)%p)
  print *, allocated(many(1)%p), allocated(many(2)%p)
  call bump(c)
  c%step = 5
  call bump(c)
  print *, get(c), c%step, get(cc(2)), cc%step
  call build(root, 3, 1)
  print *, total(root), depth(root)
  call show_tree(root)
  mm%m(2, :) = [1, 2, 3]
  mm%c%x = 6
  mm%idx = [(i * i, i = 1, 4)]
  allocate(mm%two(2, 2), source=8)
  mm%two(1, 1) = sum(mm%m)
  m2 = mm
  m2%idx(2) = -4
  m2%names(2) = 'xy'
  ma(2) = m2
  ma(1)%idx = [ma(2)%idx, m2%m(:, 1)]
  print *, mm%m, mm%c, mm%idx, mm%two, mm%names
  print *, m2%m(1, 3), m2%idx, ma(1)%idx, ma(2)%two(:, 1), ma(2)%names, size(ma(1)%idx), ubound(ma(2)%two, dim=2)
  do i = 1, 2
    do j = 1, 2
      ma(i)%m(j, j) = ma(i)%m(j, j) * 100 + ma(3-i)%m(j, 3)
    end do
    ma(i)%c(i)%y = i
  end do
  print *, ma(1)%m, ma(2)%m, ma(1)%c, ma(2)%c(2)
  call move_alloc(ma(1)%idx, work)
  print *, work, allocated(ma(1)%idx)
  allocate(dyn(2:4))
  dyn(3)%a%x = 1.5_dp
  dyn(4) = shared
  print *, dyn%a%x, dyn%label, length(dyn), lbound(dyn), dyn(4)
  print *, segment(point(1, 1), point(4, 5), tag=[1, 1, 1])
  if (any(dyn%ok .and. dyn%a%x > 1)) print *, 'found'
end program t10
