! array expressions, sections, constructors, transformational functions
module util
  implicit none
  integer, parameter :: dp = kind(1.0d0)
contains
  elemental real(dp) function sq(x)
    real(dp), intent(in) :: x
    sq = x * x + 1
  end function sq
  elemental subroutine swap(a, b)
    integer, intent(inout) :: a, b
    integer :: t
    t = a
    a = b
    b = t
  end subroutine swap
  pure function linspace(a, b, n) result(x)
    real(dp), intent(in) :: a, b
    integer, intent(in) :: n
    real(dp) :: x(n)
    integer :: i
    x = [(a + (b - a) * (i - 1) / (n - 1), i = 1, n)]
  end function linspace
  function primes(n) result(p)
    integer, intent(in) :: n
    integer, allocatable :: p(:)
    logical :: is(2:n)
    integer :: i
    is = .true.
    do i = 2, n
      if (is(i)) is(i*i:n:i) = .false.
    end do
    p = pack([(i, i = 2, n)], is)
  end function primes
  recursive function qsort(a) result(r)
    integer, intent(in) :: a(:)
    integer :: r(size(a))
    if (size(a) <= 1) then
      r = a
    else
      r = [qsort(pack(a(2:), a(2:) < a(1))), a(1), qsort(pack(a(2:), a(2:) >= a(1)))]
    end if
  end function qsort
  subroutine show(a)
    integer, intent(in) :: a(:)
    print *, size(a), a
  end subroutine show
  subroutine explicit(a, n)
    integer, intent(in) :: n
    integer, intent(inout) :: a(n)
    a = a + 100
    a(1) = 0
  end subroutine explicit
  subroutine strided(a)
    integer, intent(inout) :: a(:,:)
    a = -a
    a(1, :) = a(2, :) + 1
    call show(a(:, 2))
  end subroutine strided
  function identity(n)
    integer, intent(in) :: n
    integer :: identity(n, n)
    integer :: i
    identity = 0
    do i = 1, n
      identity(i, i) = 1
    end do
  end function identity
end module util

program t08
  use util
  implicit none
  integer :: i0
  integer, parameter :: c3(3) = [3, 1, 2], m0(2,3) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
  integer, parameter :: squares(*) = [(i0 * i0, i0 = 1, 6)], k2 = squares(3) + c3(1)
  character(len=*), parameter :: day(3) = ['Mon', 'Tue', 'Wed']
  integer :: a(10), b(10), m(4, 5), q(3, 3), i, j, idx(4), v(6)
  real(dp) :: x(5), y(5), h(3, 3), z(3), s
  real :: r4(4)
  integer, allocatable :: d(:), e(:,:), f(:)
  logical :: l(10)
  character(len=4) :: w(3)
  a = [(i, i = 1, 10)]
  b = a * a - 3
  print *, b, a + b, 2 * a(1:3) + 1
  a(2:10) = a(1:9)
  print *, a
  a = [(i, i = 1, 10)]
  a(1:9) = a(2:10)
  print *, a
  a = a(10:1:-1)
  print *, a, a(::3), a(8:2:-2)
  a(1:5) = a(6:10) + a(1:5)
  print *, a
  a = a / a(1) + a(2)
  print *, a
  m = reshape([(i, i = 1, 20)], [4, 5])
  print *, m(2, :), m(:, 3), m(1:4:3, 2:4)
  m(2:3, 2:4) = 0
  print *, m
  m(:, 1) = m(:, 5)
  m(1, :) = [5, 4, 3, 2, 1]
  print *, m, sum(m), sum(m, dim=1), sum(m, dim=2), maxval(m), minval(m(:, 2)), product(m(1, :))
  print *, maxval(m, dim=1), minval(m, dim=2), count(m > 5), count(m > 5, dim=1), any(m == 4), all(m >= 0), all(m > 0, dim=2)
  idx = [3, 1, 4, 1]
  v = [10, 20, 30, 40, 50, 60]
  print *, v(idx), v([6, 5]), m(idx, 2)
  v(idx(1:3)) = [-1, -2, -3]
  print *, v
  v([2, 5]) = v([5, 2])
  print *, v
  x = [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp]
  y = sqrt(x) + sq(x) * 0.5_dp - x**2 / (x + 1)
  print *, y, dot_product(x, y), sum(x * y), norm2(x), sum(x, mask=x > 2.5_dp), maxval(y, mask=y < 10)
  print *, max(x, 3.0_dp), merge(x, -x, x > 2), abs(x - 3), nint(y), real(y), mod(int(x), 2) == 0
  r4 = 0.1
  r4(2:3) = r4(2:3) * [2.0, 3.0]
  print *, r4, sum(r4)
  q = transpose(reshape([1, 2, 3, 4, 5, 6, 7, 8, 9], [3, 3]))
  print *, q
  q = transpose(q)
  print *, q, matmul(q, q), matmul(q, [1, 0, -1]), matmul([1, 1, 1], q)
  h = matmul(real(q, kind=dp), identity(3) * 0.5_dp)
  z = matmul(h, [1.0_dp, 2.0_dp, 3.0_dp])
  print *, h, z
  print *, spread([1, 2, 3], dim=1, ncopies=2), spread([1, 2, 3], dim=2, ncopies=2), spread(7, dim=1, ncopies=3)
  d = [1, 2, 3]
  d = [d, 4, d(2:3)]
  print *, d, size(d)
  d = d(2:4)
  print *, d, lbound(d), ubound(d), shape(m)
  allocate(e(0:1, 2:3))
  e = 5
  e(0, :) = [1, 2]
  print *, e, lbound(e), ubound(e), shape(e)
  e = m(1:3, 1:2)
  print *, shape(e), e
  print *, primes(50), size(primes(100)), sum(primes(100))
  print *, qsort([5, 3, 9, 1, 5, 7, 2, 8, 0, -4])
  print *, linspace(0.0_dp, 1.0_dp, 5), sum(linspace(1.0_dp, 2.0_dp, 11))
  call show(a(1:10:4))
  call show(pack(a, mod(a, 2) == 0))
  call show([1, 2, 3] + v(1:3))
  call show(m(2, :))
  call explicit(a(2:10:2), 5)
  print *, a
  call explicit(m(:, 2), 4)
  print *, m(:, 2)
  call strided(m(1:4:2, 1:5:2))
  print *, m
  call swap(a(1:3), a(8:10))
  print *, a
  l = a > 50
  print *, l, count(l), .not. l(1:3), l(1:2) .and. l(3:4)
  where (a > 50)
    b = 1
  elsewhere (a < 0)
    b = -1
    a = -a
  elsewhere
    b = 0
  end where
  print *, b, a
  where (b == 0) b = a * 2
  print *, b
  print *, maxloc(x), minloc(x, dim=1), maxloc(b, dim=1), minloc(b, mask=b > 1), maxloc(b, dim=1, mask=b < 50)
  w = ['ab  ', 'cde ', 'fghi']
  print *, w, w == 'cde', w(3:1:-1), day, day(2)
  w(1:2) = 'zz'
  print *, w, c3, m0(2, :), squares, k2
  do i = 1, 3
    print *, (m0(j, i) * [1, 10], j = 1, 2)
  end do
  s = 0
  do i = 1, 3
    s = s + sum(h(:, i) * z) / sum([(real(j, kind=dp), j = 1, i)])
  end do
  print *, s, size(a(2:9:3)), size([a, b]), size(m(:, 2:3), dim=2)
  allocate(f(3), source=c3 * 2)
  print *, f, f(c3)
  f = [integer ::]
  print *, size(f), sum(f), product(f), any(f > 0), all(f > 0)
  print *, reshape(a, [2, 5]), sum(reshape(a, [5, 2]), dim=1)
  if (all(a(1:3) == a([1, 2, 3])) .and. .not. any(a /= a)) print *, 'consistent'
  print *, sum([(i * [1, 2], i = 1, 3)]), [real(dp) :: 1, 2.5, 3], (/ 1, 2 /) * 3
end program t08
