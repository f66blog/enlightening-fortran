! t57 - intrinsic procedures of Fortran 2018 beyond the basic ones, see lib/f_intrinsics.f90
module m57
  implicit none
  private
  public :: erf, poly, density, scale
  type, public :: poly
    real(8) :: c = 2
  end type poly
  interface erf                                            ! one more specific function
    module procedure erf_poly
  end interface erf
contains
  elemental real(8) function erf_poly(p)
    type(poly), intent(in) :: p
    erf_poly = erf(p%c) + 10
  end function erf_poly
  pure real(8) function density(x, k)
    real(8), intent(in) :: x, k
    density = x**(k - 1) * exp(-x) / gamma(k)
  end function density
  integer function scale(i)                                ! hides the intrinsic function
    integer, intent(in) :: i
    scale = 100 * i
  end function scale
end module m57

program t57
  use, intrinsic :: iso_fortran_env, only: real64, int64, numeric_storage_size, character_storage_size
  use m57
  implicit none
  real(8), parameter :: g = gamma(0.5d0), e = erf(1.0d0), h = hypot(3.0d0, 4.0d0), j = bessel_jn(2, 1.5d0)
  integer, parameter :: bits = popcnt(255) + leadz(1) + trailz(8), mask = maskr(5), low = ibits(1000, 3, 4)
  integer, parameter :: lens(digits(1)) = 1
  call functions()
  call special()
  call bit_functions()
  call model()
  call reductions()
  call shifts()
  call inquiry()
  call keywords()
contains
  subroutine functions()
    real(8) :: x(6) = [0.1d0, 0.45d0, 0.8d0, 1.7d0, 4.4d0, 11.5d0], y(6), s
    real :: r(3) = [0.3, 1.6, 7.5]
    integer :: i
    print '(a)', 'functions'
    print '(6es16.8)', asinh(x), asinh(-x), acosh(1 + x), atanh(x / 12), erf(x), erf(-x), erfc(x), erfc(-x)
    print '(6es16.8)', erfc_scaled(x), erfc_scaled(-x / 2), gamma(x), gamma(-x), gamma(15 * x), log_gamma(x), log_gamma(-x)
    print '(6es16.8)', log_gamma(1.0d3 * x), hypot(x, 1.0d0), hypot(2.0d0, x)
    print '(6f12.8)', bessel_j0(x), bessel_j1(x), bessel_y0(x), bessel_y1(x), bessel_jn(3, x), bessel_jn(0, 5, 2.5d0)
    print '(6es16.8)', bessel_yn(3, x)
    print '(3es14.5)', asinh(r), acosh(r + 1), atanh(r / 8), erf(r), erfc(r), gamma(r), log_gamma(r), hypot(r, 1.0), bessel_j0(r)
    print '(5f12.8)', g, e, h, j, density(2.0d0, 3.5d0)
    print '(2f12.8, i5)', erf(poly()), erf(0.5d0), scale(3)
    s = 0
    do i = 1, 6
      y(i) = hypot(x(i), x(7-i)) + gamma(x(i)) * erf(x(i))
      s = s + log_gamma(x(i))
    end do
    print '(6es16.8)', y
    print '(es16.8)', s
    where (x > 1) y = asinh(x)
    do concurrent (i = 1:3)
      y(i) = atanh(x(i))
    end do
    print '(6es16.8)', y
  end subroutine functions

  subroutine special()
    real(8) :: big, inf, nan, z
    integer :: i
    z = 0
    big = huge(big)
    inf = big * 10
    nan = inf - inf
    print '(a)', 'special'
    print '(8es11.3)', asinh([z, inf, -inf, nan]), acosh([1.0d0, inf, 0.9d0, nan]), atanh([1.0d0, -1.0d0, 1.1d0, nan])
    print '(8es11.3)', erf([z, inf, -inf, nan]), erfc([inf, -inf, nan, 26.0d0]), erfc_scaled([z, inf, nan, -20.0d0])
    print '(8es11.3)', gamma([z, -z, -1.0d0, inf]), gamma([171.62d0, 171.63d0, -170.5d0, nan])
    print '(8es11.3)', log_gamma([z, -1.0d0, inf, 1.0d0]), log_gamma([2.0d0, 1.0d300, 1.0d-300, nan])
    print '(8es11.3)', bessel_j0([z, inf]), bessel_j1([z, inf]), bessel_y0([z, inf]), bessel_y1([z, inf])
    print '(3es11.3)', hypot(3.0d200, 4.0d200), hypot(3.0d-200, 4.0d-200), hypot(3.0e30, 4.0e30)
    print '(12f12.0)', (gamma(real(i, kind=8)), i = 1, 12)
  end subroutine special

  subroutine bit_functions()
    integer :: a(5) = [0, 1, -1, 1000, -huge(1) - 1], n = 3, to(2) = [0, -1]
    integer(8) :: b(5) = [0_8, 1_8, -1_8, 1000000000000_8, -huge(1_8) - 1]
    integer :: i
    print '(a)', 'bits'
    print '(5i12)', leadz(a), leadz(b), trailz(a), trailz(b), popcnt(a), popcnt(b), poppar(a), poppar(b)
    print '(5i12)', shiftl(a, n), shiftr(a, n), shifta(a, n), shifta(a, 31), ishftc(a, n), ishftc(a, -n), ishftc(a, 2, 5)
    print '(5i21)', shiftl(b, n), shiftr(b, n), shifta(b, n), ishftc(b, -n), ishftc(b, 5, 11), ibset(b, 40), ibclr(b, 3)
    print '(5i12)', ibset(a, 4), ibclr(a, 3), ibits(a, 2, n), merge_bits(a, 77, 15), dshiftl(a, 1000, 5), dshiftr(5, a, 5)
    print '(5i21)', ibits(b, 3, 20), dshiftl(b, b, 7), dshiftr(b, b, 7)
    print '(8i12)', maskl(0), maskl(5), maskl(32), maskr(0), maskr(5), maskr(32), maskl(n), maskr(n)
    print '(3i21)', maskl(5, kind=8), maskr(64, kind=8), maskr(n, kind=8)
    print '(20l2)', bge(a, 1), bgt(a, 1), ble(a, 1), blt(a, 1), bge(b, 1_8), blt(b, a)
    call mvbits(1000, 3, 4, to, 1)
    print '(5i6)', to, bits, mask, low
    i = 0
    do n = 1, 20
      i = i + popcnt(n * 12345) * ibits(n, 1, 2) + ieor(shiftl(n, 2), shiftr(n, 1))
    end do
    print '(i8)', i
  end subroutine bit_functions

  subroutine model()
    real(8) :: x(6) = [1.0d0, -0.1d0, 1.0d300, 3.0d-310, 0.0d0, 12345.678d0]
    real :: r(5) = [1.0, -0.1, 1.0e30, 0.0, 12345.678]
    print '(a)', 'model'
    print '(6i8)', exponent(x), exponent(r)
    print '(6es16.8)', fraction(x), scale_it(x), set_exponent(x, 5), spacing(x), rrspacing(x)
    print '(5es14.5)', fraction(r), set_exponent(r, -5), spacing(r), rrspacing(r)
    print '(6l2)', nearest(x, 1.0d0) > x, nearest(x, -1.0) < x
    print '(4es16.8)', nearest(1.0d0, 1.0d0) - 1, nearest(1.0d0, -1.0d0) - 1, nearest(1.0, 2.0) - 1, nearest(0.0, -1.0)
  end subroutine model

  elemental real(8) function scale_it(x)                   ! scale itself is a function of module m57
    real(8), intent(in) :: x
    scale_it = set_exponent(x, exponent(x) - 3)
  end function scale_it

  subroutine reductions()
    integer :: v(6) = [3, 1, 4, 1, 5, 9], a(2,3) = reshape([1, 5, 3, 7, 7, 2], [2, 3]), t(2,2,2), n, i
    integer(8) :: b(3) = [12_8, 10_8, 1099511627776_8]
    real(8) :: x(2,3) = reshape([1.0d0, 5.0d0, 3.0d0, 7.0d0, 7.0d0, 2.0d0], [2, 3])
    logical :: l(2,3)
    t = reshape([(mod(7 * i, 9), i = 1, 8)], [2, 2, 2])
    l = a > 2
    print '(a)', 'reductions'
    print '(12i5)', iall(v), iany(v), iparity(v), iall(v, dim=1), iany(v, mask=v > 3), iany(v, mask=v < 0), iall(a), &
      iany(a, dim=1), iparity(a, dim=2)
    print '(12i5)', iany(t), iparity(t, dim=1), iall(t, dim=3), iparity(t, dim=2, mask=t > 2)
    print '(3i15)', iany(b), iall(b(1:2)), iparity(b)
    print '(9l2)', parity(l), parity(l, dim=1), parity(l, dim=2), parity(v > 1)
    print '(12i4)', maxloc(a), minloc(a), maxloc(x), minloc(x, mask=l), maxloc(a, dim=1), maxloc(a, dim=2), minloc(x, dim=2)
    print '(12i4)', maxloc(a, back=.true.), maxloc(v, dim=1, back=.true.), minloc(v, back=.true.), maxloc(t), minloc(t, dim=3)
    print '(12i4)', maxloc(a, dim=1, mask=l), maxloc(x, dim=2, mask=x > 100), maxloc(t, dim=2, mask=t < 8), minloc(v, mask=v > 1)
    print '(12i4)', findloc(a, 7), findloc(a, 7, back=.true.), findloc(a, 7, dim=1), findloc(a, 7, dim=2, back=.true.), &
      findloc(x, 8.0d0)
    print '(12i4)', findloc(t, 5), findloc(v, 1), findloc(v, 1, back=.true.), findloc(a, 7, mask=.not. l), &
      int(maxloc(v, dim=1, kind=8))
    print '(6f12.6)', norm2(x), norm2(x, dim=1), norm2(x, dim=2), norm2(real(a), dim=2)
    n = 2
    print '(9i4)', size(a, dim=n), lbound(a, dim=n), ubound(a, dim=n), shape(a + 1), shape(x(:,2:) * 2), size(t, dim=n)
  end subroutine reductions

  subroutine shifts()
    integer :: v(5) = [1, 2, 3, 4, 5], a(2,3) = reshape([1, 2, 3, 4, 5, 6], [2, 3]), t(2,2,2), i
    real(8) :: x(3) = [1.5d0, 2.5d0, 3.5d0]
    complex(8) :: c(2) = [(1.0d0, 2.0d0), (3.0d0, 4.0d0)]
    logical :: l(3) = [.true., .false., .false.]
    t = reshape([(i, i = 1, 8)], [2, 2, 2])
    print '(a)', 'shifts'
    print '(10i4)', cshift(v, 2), cshift(v, -1), cshift(v, 12, dim=1), eoshift(v, 2), eoshift(v, -1), eoshift(v, 9), &
      eoshift(v, 1, 99)
    print '(12i4)', cshift(a, 1), cshift(a, 1, dim=2), cshift(a, [1, 0, 1]), cshift(a, [1, -1], dim=2)
    print '(12i4)', eoshift(a, 1), eoshift(a, -1, dim=2), eoshift(a, 1, -7, dim=2), eoshift(a, [0, 1, -1], boundary=9)
    print '(8i4)', cshift(t, 1), cshift(t, 1, dim=3), eoshift(t, 1, dim=2), eoshift(t, -1, 0, dim=3)
    print '(6f6.1, 8f5.1, 3l2)', cshift(x, 1), eoshift(x, -1), cshift(c, 1), eoshift(c, 1), cshift(l, -1)
    print '(12i4)', pack(v, v > 3, [9, 9, 9, 9]), pack(a, a > 4, v), unpack([10, 20, 30], [.true., .false., .true.], 0)
    print '(12i4)', unpack([10, 20, 30], a > 3, a), unpack([1, 2, 3, 4, 5], a < 5, field=-1)
    print '(12i4)', reshape(v, [2, 3], pad=[0]), reshape(a, [3, 2], order=[2, 1])
    print '(12i4)', reshape(v, [2, 2, 3], [7, 8], [3, 1, 2]), reshape(source=v, shape=[3])
    v = cshift(v, 1)
    print '(5i4)', v
  end subroutine shifts

  subroutine inquiry()
    real(8) :: x = 1
    real :: r(3, 2) = 1
    complex(8) :: c = 1
    integer(int64) :: k = 1
    character(len=7) :: s = 'abc'
    print '(a)', 'inquiry'
    print '(12i6)', digits(x), digits(r), digits(1), digits(k), precision(x), precision(r), precision(c), range(x), range(r), &
      range(1), range(k), range(c)
    print '(12i6)', maxexponent(x), minexponent(x), maxexponent(r), minexponent(r), radix(x), radix(1), bit_size(1), bit_size(k), &
      storage_size(x), storage_size(s), storage_size(c), storage_size(1)
    print '(12i6)', rank(r), rank(1), rank(s), selected_real_kind(p=10), selected_real_kind(r=100), selected_real_kind(6, 30, 2), &
      selected_real_kind(6), selected_char_kind('ASCII'), numeric_storage_size, character_storage_size, size(lens), real64
    print '(9l2)', lge('b', 'a'), lgt('a', 'a'), lle('abc', 'abd'), llt('b', 'a'), logical(x > 0), is_contiguous(r)
    print '(3i4, 4f8.3)', dim(5, 3), dim(3, 5), dim(-1, -4), dim(2.5d0, 1.0d0), dim(r(1,1), 2.0), dprod(1.5, 3.0)
  end subroutine inquiry

  subroutine keywords()
    integer :: v(4) = [4, 3, 2, 1]
    print '(a)', 'keywords'
    print '(12i5)', max(a1=1, a2=2, a3=5), min(7, a2=3), mod(p=3, a=8), modulo(a=-8, p=3), sum(array=v, mask=v > 1), &
      merge(tsource=1, fsource=2, mask=v(1) > 5), merge(1, 2, mask=.true.), ishft(i=1, shift=4), &
      index(string='abcb', substring='b'), index('abcb', 'b', back=.true.), maxval(array=v), size(array=v)
    print '(6f9.4)', sqrt(x=4.0), atan2(y=1.0, x=2.0), sign(a=1.0, b=-2.0), hypot(y=3.0, x=4.0), gamma(x=2.5), &
      dot_product(vector_a=[1.0, 2.0], vector_b=[3.0, 4.0])
  end subroutine keywords
end program t57
