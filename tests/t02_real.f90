program t02
  use, intrinsic :: iso_fortran_env, only: dp => real64, sp => real32
  implicit none
  integer :: i, j, seed
  real(dp) :: x, y, z, s
  real(sp) :: a, b, c, t
  seed = 12345
  s = 0
  t = 0
  do i = 1, 400
    call rnd(seed, x)
    call rnd(seed, y)
    x = (x - 0.5_dp) * 10.0_dp ** mod(i, 40)
    y = (y - 0.3_dp) / 3.0_dp ** mod(i, 25)
    print *, x, y, x + y, x * y, x / y, sqrt(abs(x)), x**3, x**(-2)
    a = real(x); b = real(y); c = a * b - a / b + b
    print *, a, b, c, a*b+1.0, sqrt(abs(a)), b**5, a - b*3, (a+b)*(a-b)
    s = s + x * y - x / (abs(y) + 1.0_dp)
    t = t + c * 0.1
    print *, s, t, x < y, a >= b, x == x, min(x, y), max(a, b), sign(x, y), mod(x, y), abs(a)
    j = nint(y * 1000)
    print *, j, int(y*100), floor(y*10), ceiling(y*10), real(j) / 3, j * 1.5_dp, floor(-0.5), nint(-2.5), nint(2.5)
  end do
  print *, huge(x), tiny(x), epsilon(x), huge(a), tiny(a), epsilon(a)
  x = tiny(x) / 1024
  a = tiny(a)
  a = a / 1024
  print *, x, a, x * 3, a * 3
  x = 0
  print *, 1 / x, -1 / x, -x, 0.5, 0.25, 0.1, 0.099999999, 999999999.0, 99999999.6_dp, 1.0e-10
  a = 0.5
  do i = 1, 40
    a = a * 0.5
    print *, a, 1 - a, real(a, kind=dp), 1 - real(a, kind=dp)
  end do
  z = 0.1_dp + 0.2_dp
  print *, z, z == 0.3_dp, 1.0/3.0, 2.0_dp/3, 1d0, 1.5e3, 5e-324_dp, 1.7976931348623157e308_dp
contains
  subroutine rnd(k, r)
    integer, intent(inout) :: k
    real(dp), intent(out) :: r
    k = modulo(k * 1103 + 12345, 1048576)
    r = real(k, kind=dp) / 1048576 + 1.0_dp / 7 ** 5
  end subroutine rnd
end program t02
