! The screen of the M5Stack CoreP4X with interrupts: the timer moves a clock hand and rings 200 times in a second, whatever the
! drawing needs; the touch chip reports with its pin that there is something to read. Every finger makes a ring.
! enfor -esp32p4 -o ripples samples/corep4x.f90 samples/interrupts.f90 samples/ripples.f90      python tools/p4run.py ripples
! After 30 seconds without a finger the program ends.
module motion
  implicit none
  integer, parameter :: RINGS = 24
  integer :: ticks = 0, reports = 0, seen = 0
  real :: angle = 0, radius(RINGS) = 0         ! 0: there is no ring
contains
  subroutine tick()                            ! 200 times in a second
    integer :: k
    ticks = ticks + 1
    angle = angle + 6.2831853 / (200 * 10)     ! once around in 10 seconds
    if (angle > 6.2831853) angle = angle - 6.2831853
    do k = 1, RINGS
      if (radius(k) > 0) radius(k) = radius(k) + 0.8
      if (radius(k) > 260) radius(k) = 0
    end do
  end subroutine tick

  subroutine touched()                         ! the pin of the touch chip
    reports = reports + 1
  end subroutine touched
end module motion

program ripples
  use corep4x
  use interrupts
  use motion
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer, parameter :: PALETTE(6) = [int(z'FF5040'), int(z'40C0FF'), int(z'FFD040'), int(z'60E080'), int(z'C080FF'), &
                                      int(z'FF90C0')]
  integer, allocatable :: image(:,:)
  integer :: x(RINGS), y(RINGS), color(RINGS), points(2, 5), n, k, new, pictures, last, now, last_ring, asked
  real :: a, r(RINGS)
  logical :: ok
  integer(int64) :: t0, t, rate
  call screen_start(ok)
  if (.not. ok) stop 'the screen does not work: try screen_test.f90'
  n = touches(points)                          ! wakes the chip up
  if (n < 0) stop 'the touch chip does not answer'
  allocate(image(WIDTH, HEIGHT))
  new = 0
  pictures = 0
  last = 0
  last_ring = 0
  asked = 0
  call on_pin(touched, 1, FALLING)
  call on_timer(tick, 5000)
  call system_clock(t0, rate)
  do
    now = current(ticks)
    if (now - last > 200 * 30) exit
    if (current(reports) /= seen .or. now - asked > 200) then      ! only then the slow way to the chip; once a second anyway
      asked = now
      seen = current(reports)
      n = touches(points)
      if (n > 0) last = now
      if (n > 0 .and. now - last_ring >= 24) then
        last_ring = now
        do k = 1, n
          new = mod(new, RINGS) + 1
          x(new) = points(1, k)
          y(new) = points(2, k)
          color(new) = PALETTE(mod(new, 6) + 1)
          radius(new) = 8
        end do
      end if
    end if
    call interrupts_off()                      ! all from the same moment
    a = angle
    r = radius
    call interrupts_on()
    image = int(z'0C1220')
    do k = 1, RINGS
      if (r(k) > 0) call ring(x(k), y(k), r(k), color(k))
    end do
    call hand(a)
    call screen_show(image)
    pictures = pictures + 1
  end do
  call system_clock(t)
  write(*, '(a,f0.1)') 'pictures per second: ', pictures / (real(t - t0) / real(rate))
  write(*, '(a,f0.2,a,i0)') 'timer interrupts per second: ', current(ticks) / (real(t - t0) / real(rate)), &
    ', reports of the touch chip: ', current(reports)

contains

  subroutine ring(cx, cy, radius, c)           ! 5 pixels wide
    integer, intent(in) :: cx, cy, c
    real, intent(in) :: radius
    integer :: j, i1, i2
    real :: d
    do j = max(1, cy - int(radius)), min(HEIGHT, cy + int(radius))
      d = real(j - cy)**2
      i2 = int(sqrt(max(0.0, radius**2 - d)))
      i1 = int(sqrt(max(0.0, (radius - 5)**2 - d)))
      if (abs(j - cy) >= radius - 5) i1 = 0
      image(max(1, cx - i2):min(WIDTH, cx - i1), j) = c
      image(max(1, cx + i1):min(WIDTH, cx + i2), j) = c
    end do
  end subroutine ring

  subroutine hand(a)                           ! at the edge: a point that goes around, 12 marks
    real, intent(in) :: a
    integer :: k
    do k = 0, 11
      call dot(240 + 225 * sin(k * 0.52359878), 240 - 225 * cos(k * 0.52359878), 3, int(z'607090'))
    end do
    do k = 0, 25
      call dot(240 + k * 8 * sin(a), 240 - k * 8 * cos(a), 3, int(z'E0E8FF'))
    end do
  end subroutine hand

  subroutine dot(px, py, h, c)
    real, intent(in) :: px, py
    integer, intent(in) :: h, c
    integer :: i, j
    i = int(px)
    j = int(py)
    image(max(1, i - h):min(WIDTH, i + h), max(1, j - h):min(HEIGHT, j + h)) = c
  end subroutine dot
end program ripples
