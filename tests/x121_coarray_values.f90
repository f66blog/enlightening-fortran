! coarrays in all sorts of expressions: every image prints the same as the program without [*], also with -check
program x121_coarray_values
  implicit none
  type :: pt
    real(8) :: x = 1, y = 2
    integer :: k = 3
    character(len=4) :: c = 'abcd'
  end type pt
  real :: t(4)[*], u(6)
  real(8) :: d[*], e(3)[*]
  complex(8) :: z(2)[*], zz
  integer(8) :: l(3)[*], m
  integer :: i[*], j(3)[*], k, n
  type(pt) :: p(2)[*], q
  character(len=5) :: s[*], r(2)[*]
  logical :: f[*], g(2)[*]
  t = [1, 2, 3, 4]; d = 5; e = [1d0, 2d0, 3d0]; z = [(1d0, 2d0), (3d0, 4d0)]; l = [1, 2, 3]; i = 2; j = [3, 1, 2]
  s = 'hello'; r = ['first', 'secon']; f = .true.; g = [.true., .false.]
  k = 2
  u(1) = t(k) * t(3) + t(4) / t(1) - t(k+1)**2
  u(2) = (t(k) + t(1)) * (t(3) - t(4)) / (t(j(1)) + t(j(2)))
  u(3) = real(d * e(i) + e(3) * (d - e(1)))
  u(4) = max(t(1), t(4), t(2)) + sqrt(t(4)) + abs(-t(k))
  u(5) = sum(t * t(1:4)) + dot_product(e, e)
  u(6) = merge(t(1), t(2), t(1) > t(2))
  print *, u
  zz = z(1) * z(2) + z(k) / z(1) - conjg(z(1))
  print *, zz, abs(z(2)), real(z(1)) + aimag(z(2))
  m = l(1) + l(2) * l(3) - l(k) / l(1) + int(i, kind=8) * l(j(3))
  n = i + j(1) * j(2) - j(k) / i + mod(j(3) + 7, i + 1) + ishft(i, j(2))
  print *, m, n, i * (i + 1) * (i - 5), j(j(j(1)))
  p(1)%x = p(2)%y + p(1)%x * p(2)%k
  p(2) = p(1)
  q = p(2)
  p(1)%c(2:3) = s(1:2)
  print *, q%x, q%y, q%k, q%c, p(1)%c, p(2)%x + p(1)%y
  print *, s // r(1) // r(k)(2:4), len_trim(s // r(2)), s < r(1), index(s, r(1)(5:5))
  f = f .and. g(1) .or. g(2)
  g(k) = .not. f .eqv. g(1)
  print *, f, g, f .neqv. g(2)
  associate (x => t(k), y => t(3), w => e, v => p(2)%x)
    x = x * y + t(1) * x
    w = w * x + w(2) * y
    v = v + w(1) * v
    print *, x, y, w, v, x * y + w(1) * w(2)
  end associate
  i = i + 1
  j(i) = j(i) + i * j(1)
  e(i) = e(i) * d + e(1)
  do k = i, 1, -1
    l(k) = l(k) + j(k) * 2
    if (t(k) > d .and. e(k) < 100 .or. l(k) == 9) t(k) = t(k) - 1
  end do
  select case (j(2))
  case (1)
    print *, 'one', fun(t(1), j(2), e), i, j, e, l, t
  end select
  t(1:3) = t(2:4) * t(1) + d
  print *, t, count(t > t(2)), maxloc(t), matmul(reshape(e(1:2), [1, 2]), reshape(e(2:3), [2, 1]))
contains
  real function fun(a, b, c)
    real, intent(in) :: a
    integer, intent(inout) :: b
    real(8), intent(in) :: c(3)
    b = b + 1
    fun = a * b + real(c(2))
  end function fun
end program x121_coarray_values
