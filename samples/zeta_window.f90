! For the shell of the CoreP4X (samples/shell.f90): the way of zeta(1/2 + i t) in the complex plane while t grows. Every time
! it goes through the middle, there is a zero of Riemann's zeta function; they are written to the console.
! enfor -app -o zeta.app samples/app.f90 samples/zeta_window.f90      copy zeta.app to the card; type: zeta  or  zeta 100
program zeta_window
  use app
  implicit none
  integer, parameter :: dp = 8, TERMS = 160, TAIL = 600
  real(dp), parameter :: PI = 3.1415926535897932385_dp
  integer, pointer :: canvas(:,:)
  real(dp) :: weight(TERMS), logs(TERMS), c(0:TERMS), t, last, now, dt, zero
  complex(dp) :: z
  integer :: px(0:TAIL-1), py(0:TAIL-1), k, m, j, n, i, zeros, ios, light
  character(len=20) :: text
  c = 0
  c(1) = 0.5_dp
  weight = 0
  do m = 1, TERMS
    weight = weight + c(1:)
    do j = TERMS, 1, -1
      c(j) = (c(j) + c(j-1)) / 2
    end do
  end do
  do j = 1, TERMS
    logs(j) = log(real(j, kind=dp))
    if (mod(j, 2) == 0) weight(j) = -weight(j)
  end do
  t = 1
  call get_command_argument(1, text)
  if (text /= ' ') read(text, *, iostat=ios) t
  t = min(max(t, 0.5_dp), 100.0_dp)
  call open_window(canvas)
  if (.not. associated(canvas)) stop 'no free window'
  write(*, '(a)') 'zeta(1/2 + i t); it is in the middle for t ='
  px = 0
  py = 0
  dt = 0.02_dp
  n = 0
  zeros = 0
  z = zeta(t)
  last = size_of(z, t)
  do while (t < 100)
    do k = 1, 3
      t = t + dt
      z = zeta(t)
      now = size_of(z, t)
      if (now * last < 0) then                 ! between the last two: on a straight line, once more on the smaller one
        zero = t - dt * now / (now - last)
        zero = improve(zero, dt / 20)
        zeros = zeros + 1
        write(*, '(i3,f10.4)') zeros, zero
      end if
      last = now
      n = n + 1
      px(mod(n, TAIL)) = 90 + nint(28 * real(z, kind=dp))
      py(mod(n, TAIL)) = 120 - nint(28 * aimag(z))
    end do
    canvas = int(z'060A18')
    canvas(90, :) = int(z'304060')
    canvas(:, 120) = int(z'304060')
    canvas(118, 118:122) = int(z'8090B0')      ! 1
    do k = TAIL - 1, 0, -1                     ! the oldest ones are dark
      if (n - k < 1) cycle
      i = px(mod(n - k, TAIL))
      j = py(mod(n - k, TAIL))
      if (i < 2 .or. i > 238 .or. j < 2 .or. j > 238) cycle
      light = 255 - 215 * k / TAIL
      canvas(i:i+1, j:j+1) = ior(ishft(light, 16), ior(ishft(light * 3 / 4, 8), 60))
    end do
    i = min(max(px(mod(n, TAIL)), 4), 236)
    j = min(max(py(mod(n, TAIL)), 4), 236)
    canvas(i-2:i+3, j-2:j+3) = int(z'FFFFFF')
    canvas(2:1+nint(2.36_dp * t), 236:238) = int(z'50A0FF')      ! t, up to 100
    call show_window()
    call sleep_ms(10)
  end do
  write(*, '(i0,a)') zeros, ' zeros'
  call sleep_ms(20000)

contains

  complex(dp) function zeta(t)                 ! see samples/zeta.f90
    real(dp), intent(in) :: t
    complex(dp) :: s
    integer :: j
    s = cmplx(0.5_dp, t, kind=dp)
    zeta = 0
    do j = TERMS, 1, -1
      if (abs(weight(j)) > 1.0e-7_dp) zeta = zeta + weight(j) * exp(-s * logs(j))
    end do
    zeta = zeta / (1 - exp((1 - s) * logs(2)))
  end function zeta

  real(dp) function size_of(z, t)              ! with a sign
    complex(dp), intent(in) :: z
    real(dp), intent(in) :: t
    real(dp) :: a
    a = t / 2 * log(t / (2 * PI)) - t / 2 - PI / 8 + 1 / (48 * t) + 7 / (5760 * t**3)
    size_of = cos(a) * real(z, kind=dp) - sin(a) * aimag(z)
  end function size_of

  real(dp) function improve(x, h)
    real(dp), intent(in) :: x, h
    real(dp) :: a, b
    a = size_of(zeta(x - h), x - h)
    b = size_of(zeta(x + h), x + h)
    improve = x - h * (a + b) / (b - a)
  end function improve
end program zeta_window
