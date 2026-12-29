! Circles on the screen of the M5Stack CoreP4X that can be caught with the fingers (up to 5), moved and thrown.
! enfor -esp32p4 -o touch samples/corep4x.f90 samples/touch.f90       python tools/p4run.py touch
! After 60 seconds without a finger the program ends.
program touch
  use corep4x
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer, parameter :: N = 6, FINGERS = 5
  integer, allocatable :: image(:,:)
  real :: x(N), y(N), vx(N), vy(N), r(N), d, best, dx, dy
  integer :: color(N), points(2, FINGERS), held(N), empty(N), k, f, i, c, count, most, pictures
  logical :: ok, free(FINGERS)
  integer(int64) :: t0, t, last, rate
  call screen_start(ok)
  if (.not. ok) stop 'the screen does not work: try screen_test.f90'
  allocate(image(WIDTH, HEIGHT))
  x = [100, 200, 300, 150, 350, 240]
  y = [100, 300, 150, 380, 330, 240]
  vx = [5.0, -3.5, 4.0, 6.0, -4.5, 3.0]
  vy = [3.0, 4.5, -5.0, -2.5, 3.5, 4.0]
  r = [60, 45, 70, 40, 50, 55]
  color = [int(z'FF5040'), int(z'40C0FF'), int(z'FFD040'), int(z'60E080'), int(z'C080FF'), int(z'FF90C0')]
  held = 0                                     ! > 0: a finger holds it
  empty = 0                                    ! pictures without its finger
  most = 0
  pictures = 0
  call system_clock(t0, rate)
  last = t0
  do
    count = touches(points)
    if (count < 0) stop 'the touch chip does not answer'
    call system_clock(t)
    if (count > most) write(*, '(i0,a,i0,a,i0)') count, ' finger(s), the last one at ', points(1, count), ', ', points(2, count)
    most = max(most, count)
    if (count > 0) last = t
    if (t - last > 60 * rate) exit
    free = .false.
    free(1:count) = .true.
    do k = 1, N                                ! those that are held go with the nearest finger
      if (held(k) == 0) cycle
      f = nearest(x(k), y(k), 150.0)
      if (f > 0) then
        dx = points(1, f) - x(k)
        dy = points(2, f) - y(k)
        vx(k) = 0.5 * vx(k) + 0.5 * dx
        vy(k) = 0.5 * vy(k) + 0.5 * dy
        x(k) = points(1, f)
        y(k) = points(2, f)
        free(f) = .false.
        empty(k) = 0
      else
        empty(k) = empty(k) + 1
        if (empty(k) > 2) held(k) = 0          ! let go: it flies on
      end if
    end do
    do f = 1, count                            ! the other fingers catch what is under them
      if (.not. free(f)) cycle
      best = 1
      c = 0
      do k = 1, N
        d = ((points(1, f) - x(k))**2 + (points(2, f) - y(k))**2) / (r(k) + 15)**2
        if (held(k) == 0 .and. d < best) then
          best = d
          c = k
        end if
      end do
      if (c > 0) then
        held(c) = 1
        empty(c) = 0
        vx(c) = 0
        vy(c) = 0
      end if
    end do
    where (held == 0)
      x = x + vx
      y = y + vy
      vx = 0.995 * vx
      vy = 0.995 * vy
    end where
    where (x < r) vx = abs(vx)
    where (x > WIDTH - r) vx = -abs(vx)
    where (y < r) vy = abs(vy)
    where (y > HEIGHT - r) vy = -abs(vy)
    image = int(z'101828')
    do k = 1, N
      call disk(x(k), y(k), r(k), color(k))
      if (held(k) > 0) call disk(x(k), y(k), 12.0, int(z'FFFFFF'))
    end do
    do f = 1, count                            ! a small one at every finger
      call disk(real(points(1, f)), real(points(2, f)), 6.0, int(z'FFFFFF'))
    end do
    call screen_show(image)
    pictures = pictures + 1
  end do
  write(*, '(a,f0.1,a,i0)') 'pictures per second: ', pictures / (real(t - t0) / real(rate)), ', fingers: ', most

contains

  integer function nearest(a, b, limit)        ! the free finger next to a, b
    real, intent(in) :: a, b, limit
    integer :: f
    real :: d, best
    nearest = 0
    best = limit**2
    do f = 1, count
      d = (points(1, f) - a)**2 + (points(2, f) - b)**2
      if (free(f) .and. d < best) then
        best = d
        nearest = f
      end if
    end do
  end function nearest

  subroutine disk(a, b, radius, c)
    real, intent(in) :: a, b, radius
    integer, intent(in) :: c
    integer :: i, j
    do j = max(1, int(b - radius)), min(HEIGHT, int(b + radius))
      i = int(sqrt(max(0.0, radius**2 - (j - b)**2)))
      image(max(1, int(a) - i):min(WIDTH, int(a) + i), j) = c
    end do
  end subroutine disk
end program touch
