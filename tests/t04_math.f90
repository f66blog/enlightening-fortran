program t04
  implicit none
  integer, parameter :: dp = selected_real_kind(15, 307)
  real(dp), parameter :: pi = 4 * atan(1.0_dp)
  real(dp) :: x, y
  integer :: i
  print *, pi, exp(1.0_dp), log(2.0_dp), sin(pi/6)
  do i = 1, 300
    x = (i - 150) * 0.0371_dp
    y = i * 0.173_dp
    print *, x, sin(x), cos(x), tan(x), atan(x), exp(x), sinh(x), cosh(x), tanh(x)
    print *, log(y), log10(y), y**x, y**0.5_dp, atan2(x, y), asin(x/6), acos(x/6), exp(x*100), y**2.5
    print *, real(sin(x)), sin(real(x)), exp(real(x)), log(real(y)), real(y)**0.3, atan(real(x), 2.0)
  end do
  x = 800
  print *, exp(x), exp(-x), 0.0_dp**2.0_dp, 2.0_dp**0.5_dp, 9.0**0.5, 3.0_dp**4.0_dp
end program t04
