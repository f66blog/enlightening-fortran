! generic names, defined operators and defined assignment
module vectors
  implicit none
  private
  integer, parameter, public :: dp = kind(1.0d0)
  type, public :: vec
    real(dp) :: x = 0, y = 0
  end type vec
  interface vec                                   ! same name as the type
    module procedure from_polar
    module procedure from_array
  end interface vec
  interface operator(+)
    module procedure add_vec
  end interface
  interface operator(-)
    procedure :: sub_vec, neg_vec
  end interface operator(-)
  interface operator(*)
    module procedure dot, scale_left, scale_right
  end interface operator(*)
  interface operator(==)
    module procedure same
  end interface
  interface operator(.cross.)
    module procedure cross
  end interface
  interface operator(.norm.)
    module procedure norm
  end interface
  interface assignment(=)
    module procedure vec_from_real, vec_from_text, real_from_vec
  end interface
  interface abs
    module procedure norm
  end interface abs
  interface show
    module procedure show_vec, show_int, show_ints, show_named
  end interface show
  public :: operator(+), operator(-), operator(*), operator(==), operator(.cross.), operator(.norm.)
  public :: assignment(=), abs, show
contains
  type(vec) function from_polar(r, angle, degrees)
    real(dp), intent(in) :: r, angle
    logical, intent(in) :: degrees
    real(dp) :: a
    a = angle
    if (degrees) a = angle * acos(-1.0_dp) / 180
    from_polar%x = r * cos(a)
    from_polar%y = r * sin(a)
  end function from_polar
  type(vec) function from_array(v)
    real(dp), intent(in) :: v(:)
    from_array%x = v(1)
    from_array%y = v(2)
  end function from_array
  elemental type(vec) function add_vec(a, b)
    type(vec), intent(in) :: a, b
    add_vec%x = a%x + b%x
    add_vec%y = a%y + b%y
  end function add_vec
  elemental type(vec) function sub_vec(a, b)
    type(vec), intent(in) :: a, b
    sub_vec%x = a%x - b%x
    sub_vec%y = a%y - b%y
  end function sub_vec
  elemental type(vec) function neg_vec(a)
    type(vec), intent(in) :: a
    neg_vec%x = -a%x
    neg_vec%y = -a%y
  end function neg_vec
  elemental real(dp) function dot(a, b)
    type(vec), intent(in) :: a, b
    dot = a%x * b%x + a%y * b%y
  end function dot
  elemental type(vec) function scale_left(s, a)
    real(dp), intent(in) :: s
    type(vec), intent(in) :: a
    scale_left%x = s * a%x
    scale_left%y = s * a%y
  end function scale_left
  elemental type(vec) function scale_right(a, s)
    type(vec), intent(in) :: a
    real(dp), intent(in) :: s
    scale_right%x = s * a%x
    scale_right%y = s * a%y
  end function scale_right
  elemental logical function same(a, b)
    type(vec), intent(in) :: a, b
    same = abs(a - b) < 1.0e-9_dp
  end function same
  elemental real(dp) function cross(a, b)
    type(vec), intent(in) :: a, b
    cross = a%x * b%y - a%y * b%x
  end function cross
  elemental real(dp) function norm(a)
    type(vec), intent(in) :: a
    norm = sqrt(a%x**2 + a%y**2)
  end function norm
  elemental subroutine vec_from_real(a, r)
    type(vec), intent(out) :: a
    real(dp), intent(in) :: r
    a%x = r
    a%y = r
  end subroutine vec_from_real
  subroutine vec_from_text(a, s)
    type(vec), intent(out) :: a
    character(len=*), intent(in) :: s
    read(s, *) a%x, a%y
  end subroutine vec_from_text
  subroutine real_from_vec(r, a)
    real(dp), intent(out) :: r
    type(vec), intent(in) :: a
    r = abs(a)
  end subroutine real_from_vec
  subroutine show_vec(v, unit)
    type(vec), intent(in) :: v
    integer, intent(in), optional :: unit
    if (present(unit)) write(unit, '(a)', advance='no') 'unit: '
    print '(a,f0.3,a,f0.3,a)', '<', v%x, ', ', v%y, '>'
  end subroutine show_vec
  subroutine show_int(i)
    integer, intent(in) :: i
    print '(a,i0)', 'integer ', i
  end subroutine show_int
  subroutine show_ints(i)
    integer, intent(in) :: i(:)
    print '(a,*(1x,i0))', 'integers', i
  end subroutine show_ints
  subroutine show_named(text, v)
    character(len=*), intent(in) :: text
    type(vec), intent(in) :: v
    print '(2a)', text, ':'
    call show(v)
  end subroutine show_named
end module vectors

module more
  use vectors, only: vec, dp, show, operator(+), operator(*), length => abs, operator(.times.) => operator(.cross.)
  implicit none
  interface show
    module procedure show_real
  end interface show
  interface operator(+)
    module procedure append
  end interface operator(+)
  interface swap
    module procedure swap, swap_vec
  end interface swap
contains
  subroutine show_real(x)
    real(dp), intent(in) :: x
    print '(a,f0.4)', 'real ', x
  end subroutine show_real
  function append(s, i) result(r)
    character(len=*), intent(in) :: s
    integer, intent(in) :: i
    character(len=:), allocatable :: r
    character(len=12) :: t
    write(t, '(i0)') i
    r = s // trim(t)
  end function append
  subroutine swap(a, b)
    integer, intent(inout) :: a, b
    integer :: t
    t = a
    a = b
    b = t
  end subroutine swap
  subroutine swap_vec(a, b)
    type(vec), intent(inout) :: a, b
    type(vec) :: t
    t = a
    a = b
    b = t
  end subroutine swap_vec
  real(dp) function area(a, b)
    type(vec), intent(in) :: a, b
    area = length(a) * length(b) + (a .times. b)
  end function area
end module more

program t24
  use vectors
  use more, only: show, swap, area, operator(+)
  implicit none
  type(vec) :: a, b, c, v(3), w(3)
  real(dp) :: r, d(3)
  integer :: i, j
  a = vec(3.0_dp, 4.0_dp)
  b = vec(2.0_dp, 90.0_dp, .true.)
  c = vec([1.0_dp, 1.0_dp])
  call show(a)
  call show(b + c, unit=6)
  call show('sum', a + b * 2.0_dp - 0.5_dp * c)
  call show(-(a - b))
  call show(7)
  call show([1, 2, 3])
  call show(a * b)
  print *, a .cross. b, .norm. a, abs(-a), abs(-2.5_dp), abs(-3), a == b, a == a
  print *, b + a .cross. c * 2.0_dp
  c = '1.5 -2.5'
  call show(c)
  c = 0.25_dp
  call show(c)
  r = a
  print *, r
  v = 1.0_dp
  v(2) = a
  do i = 1, 3
    w(i) = vec(real(i, kind=dp), 0.0_dp)
  end do
  v = v + w * 2.0_dp
  call show(v(1))
  call show(v(2) + v(3))
  d = v * w
  print *, d, v == w
  d = abs(v)
  print *, d, any(v == a)
  i = 1
  j = 2
  call swap(i, j)
  call swap(a, b)
  print *, i, j, area(a, b), 'number ' + 42 + 7
  call show(a)
end program t24
