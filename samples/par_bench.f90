! par_bench - do concurrent on several processors, with real(8):
!   enfor -parallel -avx2 samples\par_bench.f90
!   set ENFOR_THREADS=1     (number of threads; without it all the processors)
program par_bench
  implicit none
  integer, parameter :: wp = kind(1.0d0), NX = 1200, NY = 800, NB = 4000, NS = 20000000, NM = 700
  integer, allocatable :: depth(:, :)
  real(wp), allocatable :: x(:, :), a(:, :), m(:), p(:, :), q(:, :), r(:, :)
  real(wp) :: s, u, d(3), g(3), t0
  complex(wp) :: c, z
  integer :: i, j, k, n, bins(1000)
  real(wp), parameter :: PI = acos(-1.0_wp), GOLDEN = 0.6180339887498949_wp

  allocate(depth(NX, NY))
  t0 = now()
  do concurrent (j = 1:NY, i = 1:NX) local(c, z, k)
    c = cmplx(-2.2_wp + 3.2_wp * i / NX, -1.2_wp + 2.4_wp * j / NY, kind=wp)
    z = 0
    do k = 1, 300
      if (real(z)**2 + aimag(z)**2 > 4) exit
      z = z * z + c
    end do
    depth(i, j) = k
  end do
  call show('Mandelbrot', t0, real(sum(depth), kind=wp))

  allocate(x(3, NB), a(3, NB), m(NB))
  do concurrent (i = 1:NB)
    x(:, i) = [sin(1.0_wp * i), cos(2.0_wp * i), sin(3.0_wp * i)]
    m(i) = 1.0_wp / NB
  end do
  t0 = now()
  do concurrent (i = 1:NB) local(g, d, u, j)
    g = 0
    do j = 1, NB
      d = x(:, j) - x(:, i)
      u = d(1)**2 + d(2)**2 + d(3)**2 + 1.0e-4_wp
      g = g + m(j) / (u * sqrt(u)) * d
    end do
    a(:, i) = g
  end do
  call show('gravity', t0, sum(abs(a)))

  t0 = now()
  s = 0
  do concurrent (i = 1:NS) reduce(+: s)
    s = s + 4 / (1 + ((i - 0.5_wp) / NS)**2)
  end do
  call show('sum for pi', t0, s / NS - PI)

  t0 = now()
  n = 0
  do concurrent (i = 1:NS / 10) reduce(+: n)
    if (sin(real(i, kind=wp))**2 + cos(0.5_wp * i) > 1) n = n + 1
  end do
  call show('sin and cos', t0, real(n, kind=wp))

  t0 = now()
  bins = 0
  do concurrent (i = 1:NS) local(k) reduce(+: bins)
    k = int(modulo(i * GOLDEN, 1.0_wp) * size(bins)) + 1
    bins(k) = bins(k) + 1
  end do
  call show('histogram', t0, sum(real(bins, kind=wp)**2))

  allocate(p(NM, NM), q(NM, NM), r(NM, NM))
  do concurrent (j = 1:NM, i = 1:NM)
    p(i, j) = 1.0_wp / (i + j)
    q(i, j) = i - j
  end do
  t0 = now()
  do concurrent (j = 1:NM) local(k)
    r(:, j) = 0
    do k = 1, NM
      r(:, j) = r(:, j) + p(:, k) * q(k, j)
    end do
  end do
  call show('matrix product', t0, sum(r))
contains
  real(wp) function now()
    integer(selected_int_kind(18)) :: t, rate
    call system_clock(t, rate)
    now = real(t, kind=wp) / rate
  end function now

  subroutine show(what, start, value)
    character(len=*), intent(in) :: what
    real(wp), intent(in) :: start, value
    write(*, '(a, t18, f9.2, a, es25.16)') what, (now() - start) * 1000, ' ms', value
  end subroutine show
end program par_bench
