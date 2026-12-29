! Moving circles on the screen of the M5Stack CoreP4X.
! enfor -esp32p4 -o screen samples/corep4x.f90 samples/screen.f90       python tools/p4run.py screen
program screen
  use corep4x
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer, parameter :: N = 5
  integer, allocatable :: image(:,:)
  real :: x(N), y(N), vx(N), vy(N), r(N)
  integer :: color(N), k, i, j, step
  logical :: ok
  integer(int64) :: t0, t1, rate
  call screen_start(ok)
  if (.not. ok) stop 'the screen does not work: try screen_test.f90'
  allocate(image(WIDTH, HEIGHT))
  x = [100, 200, 300, 150, 350]
  y = [100, 300, 150, 380, 330]
  vx = [5.0, -3.5, 4.0, 6.0, -4.5]
  vy = [3.0, 4.5, -5.0, -2.5, 3.5]
  r = [60, 45, 70, 35, 50]
  color = [int(z'FF5040'), int(z'40C0FF'), int(z'FFD040'), int(z'60E080'), int(z'C080FF')]
  call system_clock(t0, rate)
  do step = 1, 600
    image = int(z'101828')
    do k = 1, N
      do j = max(1, int(y(k) - r(k))), min(HEIGHT, int(y(k) + r(k)))
        i = int(sqrt(max(0.0, r(k)**2 - (j - y(k))**2)))
        image(max(1, int(x(k)) - i):min(WIDTH, int(x(k)) + i), j) = color(k)
      end do
    end do
    call screen_show(image)
    x = x + vx
    y = y + vy
    where (x < r .or. x > WIDTH - r) vx = sign(vx, WIDTH / 2 - x)
    where (y < r .or. y > HEIGHT - r) vy = sign(vy, HEIGHT / 2 - y)
  end do
  call system_clock(t1)
  write(*, '(a,f0.1)') 'pictures per second: ', 600 / (real(t1 - t0) / real(rate))
end program screen
