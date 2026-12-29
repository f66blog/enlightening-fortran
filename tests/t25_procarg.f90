! procedures as arguments
module numerics
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: item
    integer :: key = 0
    character(len=8) :: name = ' '
  end type item
  abstract interface
    pure real(dp) function func(x)
      import :: dp
      real(dp), intent(in) :: x
    end function func
    subroutine visitor(i, value)
      import :: dp
      integer, intent(in) :: i
      real(dp), intent(inout) :: value
    end subroutine visitor
    logical function before(a, b)
      import
      type(item), intent(in) :: a, b
    end function before
    function maker(n) result(r)
      integer, intent(in) :: n
      character(len=:), allocatable :: r
    end function maker
  end interface
  interface apply
    module procedure apply_func, apply_visitor
  end interface apply
contains
  real(dp) function simpson(f, a, b, n) result(s)
    procedure(func) :: f
    real(dp), intent(in) :: a, b
    integer, intent(in) :: n
    integer :: i
    real(dp) :: h
    h = (b - a) / n
    s = f(a) + f(b)
    do i = 1, n - 1
      s = s + merge(4, 2, mod(i, 2) == 1) * f(a + i * h)
    end do
    s = s * h / 3
  end function simpson
  subroutine newton(f, df, x)
    interface
      pure real(dp) function f(x)
        import :: dp
        real(dp), intent(in) :: x
      end function f
    end interface
    procedure(func) :: df
    real(dp), intent(inout) :: x
    integer :: k
    do k = 1, 50
      x = x - f(x) / df(x)
      if (abs(f(x)) < 1.0e-13_dp) exit
    end do
  end subroutine newton
  subroutine walk(v, visit)
    real(dp), intent(inout) :: v(:)
    procedure(visitor) :: visit
    integer :: i
    do i = 1, size(v)
      call visit(i, v(i))
    end do
  end subroutine walk
  subroutine walk_twice(v, visit)                     ! passes its argument on
    real(dp), intent(inout) :: v(:)
    procedure(visitor) :: visit
    call walk(v, visit)
    call walk(v(1:1), visit)
  end subroutine walk_twice
  recursive subroutine sort(a, less)
    type(item), intent(inout) :: a(:)
    procedure(before) :: less
    type(item) :: t
    integer :: i, j
    if (size(a) < 2) return
    j = 1
    do i = 2, size(a)
      if (less(a(i), a(1))) then
        j = j + 1
        t = a(i)
        a(i) = a(j)
        a(j) = t
      end if
    end do
    t = a(1)
    a(1) = a(j)
    a(j) = t
    call sort(a(:j-1), less)
    call sort(a(j+1:), less)
  end subroutine sort
  subroutine build(m, n)
    procedure(maker) :: m
    integer, intent(in) :: n
    integer :: i
    do i = 1, n
      print *, i, '[' // m(i) // ']', len(m(i))
    end do
  end subroutine build
  real(dp) function apply_func(f, x) result(r)
    procedure(func) :: f
    real(dp), intent(in) :: x
    r = f(x)
  end function apply_func
  real(dp) function apply_visitor(f, i, x) result(r)
    procedure(visitor) :: f
    integer, intent(in) :: i
    real(dp), intent(in) :: x
    r = x
    call f(i, r)
  end function apply_visitor
  pure real(dp) function square(x)
    real(dp), intent(in) :: x
    square = x * x
  end function square
  logical function by_key(a, b)
    type(item), intent(in) :: a, b
    by_key = a%key < b%key
  end function by_key
  logical function by_name(a, b)
    type(item), intent(in) :: a, b
    by_name = a%name < b%name
  end function by_name
  function stars(n) result(r)
    integer, intent(in) :: n
    character(len=:), allocatable :: r
    r = repeat('*', n)
  end function stars
end module numerics

program t25
  use numerics
  implicit none
  real(dp) :: v(4), x, power
  integer :: count
  type(item) :: list(5)
  print '(f12.8)', simpson(square, 0.0_dp, 3.0_dp, 10)
  power = 3
  print '(f12.8)', simpson(cubic, 0.0_dp, 2.0_dp, 10)          ! internal procedure
  power = 1
  print '(f12.8)', simpson(cubic, 0.0_dp, 2.0_dp, 10)
  x = 1
  call newton(f=poly, df=dpoly, x=x)
  print '(f12.8)', x
  v = [1, 2, 3, 4]
  count = 0
  call walk(v, visit=scale)
  call walk_twice(v, scale)
  print '(4f10.2,i4)', v, count
  list%key = [3, 1, 5, 2, 4]
  list%name = [character(len=8) :: 'gamma', 'zeta', 'alpha', 'beta', 'delta']
  call sort(list, by_key)
  print '(5(i2,1x,a))', list
  call sort(list, by_name)
  print '(5(i2,1x,a))', list
  call build(stars, 3)
  print '(3f8.2)', apply(square, 5.0_dp), apply(scale, 2, 5.0_dp), nested(2)
contains
  pure real(dp) function cubic(x)
    real(dp), intent(in) :: x
    cubic = x**power
  end function cubic
  pure real(dp) function poly(x)
    real(dp), intent(in) :: x
    poly = x**2 - 2
  end function poly
  pure real(dp) function dpoly(x)
    real(dp), intent(in) :: x
    dpoly = 2 * x
  end function dpoly
  subroutine scale(i, value)
    integer, intent(in) :: i
    real(dp), intent(inout) :: value
    value = value * (i + 1)
    count = count + 1
  end subroutine scale
  recursive real(dp) function nested(n) result(r)
    integer, intent(in) :: n
    r = apply(square, real(n, kind=dp))
    if (n > 0) r = r + nested(n - 1) + simpson(cubic, 0.0_dp, 1.0_dp, 2)
  end function nested
end program t25
