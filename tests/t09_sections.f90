program s1
  implicit none
  integer, parameter :: n = 9
  integer :: a(n), b(n), c(n,n), i, j, k, seed, p(n), lo, hi, st, bad, want(n)
  real :: r(n,n), t(n,n), u(n)
  integer, allocatable :: g(:,:), v(:)
  character(len=3) :: names(5)
  seed = 7
  bad = 0
  ! random overlapping sections against an explicit copy
  do k = 1, 3000
    do i = 1, n
      a(i) = rnd(100)
      p(i) = i
    end do
    b = a
    lo = 1 + rnd(n)
    hi = 1 + rnd(n)
    st = 1 + rnd(3)
    if (rnd(2) == 0) then
      i = lo; lo = hi; hi = i
      st = -st
    end if
    want = b
    j = 0
    do i = lo, hi, st
      j = j + 1
    end do
    do i = 1, j
      want(i) = b(lo + (i - 1) * st) + want(i)
    end do
    a(1:j) = a(lo:hi:st) + a(1:j)
    if (any(a /= want)) bad = bad + 1
    if (size(a(lo:hi:st)) /= j) bad = bad + 1
  end do
  print *, 'bad', bad
  do j = 1, n
    c(:, j) = [(i * 10 + j, i = 1, n)]
  end do
  c(2:5, 2:5) = c(1:4, 3:6)
  c = transpose(c)
  c(:, 1) = c(1, :)
  print *, c
  r = real(c) / 7
  t = matmul(r, transpose(r))
  u = sum(r * t, dim=1) / maxval(t, dim=2)
  print *, sum(abs(u)) > 0, all(abs(t - transpose(t)) <= 0.0)
  allocate(g(3, 4), v(4))
  g = 1
  v = sum(g, dim=1)
  g(2, :) = v
  g = g + spread([10, 20, 30], dim=2, ncopies=4)
  print *, g, sum(sum(g, dim=1)), maxval(sum(g, dim=2))
  g = g(3:1:-1, [2, 4])
  print *, shape(g), g
  names = 'x'
  names(2:4:2) = ['abc', 'def']
  names(1) = names(2)
  names(3:5) = names(2:4)
  print *, names, count(names == 'abc')
  v = [v, v]
  v = v([1, 2]) * [(i, i = 1, 2)]
  print *, v, size(v), f(v), f(v * 2), g2(3)
  print *, (sum(c(i, 1:i)), i = 1, 4), [f([1, 2]), f([3])]
  where (r > 5.0) r = -r
  print *, count(r < 0), minval(r) < -5
contains
  integer function rnd(m)
    integer, intent(in) :: m
    seed = modulo(seed * 1103 + 12345, 1048576)
    rnd = modulo(seed / 16, m)
  end function rnd
  integer function f(x)
    integer, intent(in) :: x(:)
    f = sum(x) + size(x) * n
  end function f
  function g2(m) result(y)
    integer, intent(in) :: m
    integer :: y(m, 2)
    y(:, 1) = [(i * m, i = 1, m)]
    y(:, 2) = y(m:1:-1, 1) + v(1)
  end function g2
end program s1
