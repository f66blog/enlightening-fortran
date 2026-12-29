! elementary functions: identities, special values, and calls in the middle of expressions
program t50_functions
  implicit none
  real(8) :: x, y, inf, nan, worst(8), v(6)
  real(4) :: s
  integer :: i, j
  worst = 0
  do i = -400, 400
    x = i * 0.0317d0
    worst(1) = max(worst(1), abs(sin(x)**2 + cos(x)**2 - 1))
    worst(2) = max(worst(2), abs(log(exp(x)) - x))
    worst(3) = max(worst(3), abs(atan2(sin(x), cos(x)) - modulo(x + acos(-1.0d0), 2 * acos(-1.0d0)) + acos(-1.0d0)))
    worst(4) = max(worst(4), abs(sin(asin(x / 13)) - x / 13))
    worst(5) = max(worst(5), abs(cos(acos(x / 13)) - x / 13))
    worst(6) = max(worst(6), abs(tanh(x) - sinh(x) / cosh(x)))
    worst(7) = max(worst(7), abs(exp(x)**0.5d0 / exp(x / 2) - 1))
    worst(8) = max(worst(8), abs(tan(atan(x)) / (x + 1.0d-30) - 1) * min(1, abs(i)))
  end do
  print *, worst < 5.0d-14
  ! values that stay in registers during the calls
  x = 0.75d0
  y = (x + 1) * (exp(x) - (sin(x) + (cos(x) * (x - log(x) * (x + atan(x) / (tanh(x) + x**1.5d0))))))
  print '(f20.12)', y
  s = 0.3
  print '(3f12.6)', sin(s) + s * exp(-s), s**0.7, log10(s)
  ! large arguments: pi/2 needs many digits
  print '(3f18.12)', sin(1.0d22), cos(1.0d15), tan(1.0d300)
  print '(3f18.12)', sin(355.0d0) * 1.0d4, cos(6381956970095103.0d0 * 2.0d0**797) * 1.0d18
  y = 10
  print '(4es22.14)', y**(-300.0d0), 1.0000001d0**1.0d7, 0.999d0**(-3.5d5), 2.0d0**0.5d0
  y = -745
  print '(4f20.14)', log10(1.0d15), log(1.0d0 + 2.0d0**(-40)) * 1.0d12, exp(y) * 1.0d300 * 1.0d23, log(exp(y))
  inf = huge(x)
  inf = inf * 10
  nan = inf - inf
  v = [0.0d0, -0.0d0, inf, -inf, nan, 1.0d0]
  do i = 1, 6
    print '(7f10.5)', exp(v(i)), atan(v(i)), tanh(v(i)), sinh(v(i)), cosh(v(i)), sin(v(i)), tan(v(i))
    do j = 1, 4
      if (i /= 5 .and. (v(i) /= 0 .or. j > 2)) write (*, '(3f10.5)', advance='no') atan2(v(i), v(j)), abs(cmplx(v(i), v(j), kind=8))
    end do
    print *
  end do
  print '(5f10.5)', log(0.0d0 * x), log(-x), asin(2 * x), acos(-1.0d0), v(1)**0.0d0
  do i = -3, 3, 2
    do j = -2, 2, 4
      print '(4f16.10)', mod(i * 7.3d0, j * 1.1d0), modulo(i * 7.3d0, j * 1.1d0), mod(i * 1.0d30, j * 0.7d0), &
        modulo(real(i * 7.3), j * 1.1)
    end do
  end do
  print '(4f16.10)', real(log((0.6d0, 0.8d0))) * 1.0d10, sqrt((3.0d0, -4.0d0)), exp((1.0d0, 2.0d0))
end program t50_functions
