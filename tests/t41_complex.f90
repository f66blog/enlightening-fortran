! complex numbers: constants, arithmetic, parts, functions, arrays, procedures, input and output
module m41
  implicit none
  integer, parameter :: dp = selected_real_kind(15)
  complex(dp), parameter :: im = (0, 1), z0 = (1.5_dp, -2.0_dp), z1 = z0 * im + 2 / z0 - im**3
  complex, parameter :: tab(3) = [(1.0, 2.0), (0.5, -0.25), (-3, 4)]
  real, parameter :: half = 0.5
  complex, parameter :: named = (half, -1)
  type :: state
    integer :: n = 1
    complex(dp) :: amp = (3.0_dp, 4.0_dp)
    complex :: c(2) = [(1, 0), (0, 1)]
  end type state
  interface describe
    procedure :: d4, d8, dr
  end interface describe
  interface operator(<)
    procedure :: smaller
  end interface operator(<)
contains
  subroutine d4(z)
    complex, intent(in) :: z
    print '(a,2f8.3)', 'complex(4)', z
  end subroutine d4
  subroutine d8(z)
    complex(dp), intent(in) :: z
    print '(a,2f8.3)', 'complex(8)', z
  end subroutine d8
  subroutine dr(x)
    real, intent(in) :: x
    print '(a,f8.3)', 'real', x
  end subroutine dr
  pure logical function smaller(a, b)
    complex(dp), intent(in) :: a, b
    smaller = abs(a) < abs(b)
  end function smaller
  elemental complex(dp) function rotate(z, phi) result(r)
    complex(dp), intent(in) :: z
    real(dp), intent(in) :: phi
    r = z * exp(im * phi)
  end function rotate
  pure recursive function fft(x) result(y)
    complex(dp), intent(in) :: x(:)
    complex(dp) :: y(size(x))
    complex(dp) :: a(size(x) / 2), b(size(x) / 2), w
    integer :: k, n
    n = size(x)
    if (n == 1) then
      y = x
      return
    end if
    a = fft(x(1::2))
    b = fft(x(2::2))
    do k = 1, n / 2
      w = exp(-2 * acos(-1.0_dp) * im * (k - 1) / n)
      y(k) = a(k) + w * b(k)
      y(k + n / 2) = a(k) - w * b(k)
    end do
  end function fft
  subroutine conj_all(z)
    complex(dp), intent(inout) :: z(:)
    z = conjg(z)
  end subroutine conj_all
end module m41

program t41
  use m41
  implicit none
  complex :: a, b, c
  complex(dp) :: x, y, z, v(4), w(2, 2), s(8)
  complex(dp), allocatable :: d(:)
  complex(dp), pointer :: p
  complex(dp), target :: tg(3)
  real(dp), pointer :: q(:)
  real :: r
  integer :: i, k
  type(state) :: t, u(2)
  character(len=60) :: line
  a = (1.0, 2.0)
  b = (3.0, -0.5)
  print *, a, b
  print *, a + b, a - b, a * b, a / b, -a
  print *, a + 1, 2 * a, a / 2, 1 / a, 2.5 - a
  print *, a == b, a /= b, a == (1.0, 2.0), a == 1, cmplx(3) == 3
  print *, im, z0, z1, tab, named
  x = z0
  y = (0.3_dp, 0.7_dp)
  print *, x * y, x / y, y / x, x + a, a * y
  print *, kind(a), kind(x), kind(a * x), kind(abs(x)), kind(real(x)), kind(cmplx(1, 2, kind=dp))
  print *, real(a), aimag(a), a%re, a%im, real(x), aimag(x), int(b), dble(a), real(x, kind=4), nint(real(x))
  print *, conjg(a), abs(b), abs((3.0, 4.0)), abs(z0), conjg(z0), aimag(conjg(x)), aimag(x * y)
  a%re = 7
  a%im = a%re - 9
  print *, a, z0%re, tab(2)%im
  print *, cmplx(1.5), cmplx(1, 2), cmplx(1.0_dp, 0.1_dp, kind=dp), cmplx(x, kind=4), cmplx(y, kind=dp)
  print *, a**2, a**3, a**0, a**(-1), a**(-2), b**7
  k = 5
  print *, x**k, x**(-k), y**11_8, x**70, tab(1)**2
  z = 2
  print *, z, z**0.5_dp == sqrt(z)
  ! functions
  print '(2f16.11)', sqrt(x), sqrt(-x), sqrt((-4.0_dp, 0.0_dp)), sqrt((0.0_dp, 2.0_dp)), sqrt((0.0_dp, 0.0_dp))
  print '(2f16.11)', exp(x), log(x), log((1.0_dp, 1e-6_dp)), sin(x), cos(x), tan(x), sinh(x), cosh(x), tanh(x)
  print '(2f16.11)', x**y, x**0.25_dp, 2.0_dp**x, exp(im * acos(-1.0_dp)), log(-im)
  print '(2f10.5)', exp(a / 5), sqrt(a), log(a), sin(b), cos(b), a**(0.5, 0.5)
  print '(2es14.6)', abs((3e200_dp, 4e200_dp)), abs((3e30, 4e30)), abs(cmplx(-0.0, 1e-30))
  ! arrays
  v = [(cmplx(i, -i, kind=dp), i = 1, 4)]
  print *, v
  print *, sum(v), product(v(1:3)), dot_product(v, v), dot_product(v, 2 * v(4:1:-1)), size(v)
  v = v * im + 1
  print *, v, abs(v(2:3)), real(v), aimag(v)
  v%re = v%im
  v(2:3)%im = [5, 6]
  print *, v, v%im, maxval(abs(v)), count(v == v(1))
  w = reshape([x, y, conjg(x), conjg(y)], [2, 2])
  print *, matmul(w, w), transpose(w)
  print *, matmul(w, [1, 2]), sum(w, dim=1)
  where (aimag(v) > 4)
    v = v / 2
  elsewhere
    v = conjg(v) * x
  end where
  print *, v
  call conj_all(v(1:4:3))
  print *, v
  allocate (d(2), source=x)
  d = [d, y]
  print *, d, merge(d, -d, abs(d) > 1), merge(x, y, k > 9)
  s = [(cmplx(cos(0.7_dp * i), 0.1_dp * i, kind=dp), i = 0, 7)]
  print '(4f12.7)', fft(s)
  print '(4f12.7)', conjg(fft(conjg(fft(s)))) / 8 - s
  print '(4f12.7)', rotate(v, 0.5_dp), rotate(x, [0.1_dp, 0.2_dp])
  ! pointers, components, generic procedures
  tg = [x, y, x + y]
  p => tg(2)
  p = p * 2
  q => tg%im
  q = q + 1
  print *, tg, q, associated(p, tg(2))
  t%amp = t%amp * im
  t%c(2)%re = 0.25
  u(1) = t
  u%amp = u%amp / 2
  print *, t, u, state(5, (1, 1), [tab(1), tab(3)])
  call describe(a)
  call describe(x)
  call describe(r_of(a))
  print *, x < y, y < x
  associate (e => x + y, f => x%im)
    f = 9
    print *, e, x
  end associate
  z = (0, 0)
  do i = 1, 30
    z = z**2 + (-0.12_dp, 0.75_dp)
  end do
  print '(2f12.8)', z
  do concurrent (i = 1:4)
    v(i) = v(i) * i - im
  end do
  print *, v
  ! input and output
  print '(a,2f8.3,1x,a)', 'z =', a, 'end'
  print '(3(f6.2,","))', a, b
  write (*, *) 'text', a, 1, x, 'text'
  print *, a * 1e10, a * 1e-5, x * 1e20_dp, x * 0
  line = ' (1.5,-2.5) ( 3 , 4e1 ),2*(7,8) , (1d0,2d0)'
  read (line, *) a, x, b, c, y
  print *, a, x, b, c, y
  read (line, *, iostat=i) r
  print *, i > 0
  line = '1.25 7'
  read (line, *, iostat=i) a
  print *, i > 0
  read (line, '(f4.2,f3.0)') a
  print *, a
  open (unit=21, file='t41.tmp', form='unformatted', access='stream', status='replace')
  write (21) v, a
  rewind (21)
  read (21) d, x, b
  close (21, status='delete')
  print *, d, x, y, b
  print *, transfer(a, [0.0]), transfer([1.0_dp, 2.0_dp], x), transfer((1.0, 2.0), 1_8)
contains
  real function r_of(z)
    complex, intent(in) :: z
    r_of = real(z)
  end function r_of
end program t41
