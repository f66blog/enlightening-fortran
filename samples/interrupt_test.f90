! Interrupts of the ESP32-P4: the timer calls a procedure 1000 times in a second while the program calculates and writes.
! enfor -esp32p4 -o interrupt-test samples/interrupts.f90 samples/interrupt_test.f90       python tools/p4run.py interrupt-test
module counters
  implicit none
  integer :: ticks = 0
  real(8) :: series = 0
contains
  subroutine tick()
    ticks = ticks + 1
    series = series + 1.0d0 / real(ticks, kind=8)**2
  end subroutine tick
end module counters
program interrupt_test
  use interrupts
  use counters
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer :: k, round, before, wrong
  integer(int64) :: t0, t1, rate
  real(8) :: s
  real, allocatable :: a(:,:), b(:,:), c(:,:), first(:,:)
  call on_timer(tick, 1000)
  call system_clock(t0, rate)
  allocate(a(60, 60), b(60, 60))
  call random_number(a)
  call random_number(b)
  first = matmul(a, b)
  wrong = 0
  do round = 1, 5
    before = current(ticks)
    s = 0
    do k = 1, 100000
      s = s + 1.0d0 / real(k, kind=8)**2
    end do
    do k = 1, 5
      c = matmul(a, b)                         ! must always be the same
      if (any(c /= first)) wrong = wrong + 1
    end do
    write(*, '(a,i0,a,f14.12,a,i0,a)') 'round ', round, ': sum of 1/k**2 = ', s, ', ', current(ticks) - before, ' interrupts'
  end do
  call interrupts_off()
  before = ticks
  do k = 1, 1000000
    if (current(ticks) /= before) exit
  end do
  write(*, '(a,l1)') 'none while they are off: ', k > 1000000
  call interrupts_on()
  before = current(ticks)
  call system_clock(t0)
  do
    call system_clock(t1)
    if (t1 - t0 >= 2 * rate) exit
  end do
  write(*, '(a,i0)') 'in 2 seconds (should be 2000): ', current(ticks) - before
  write(*, '(a,f8.6,a,f8.6)') 'the sum in the interrupts: ', series, ', pi**2/6 = ', acos(-1.0d0)**2 / 6
  write(*, '(a,i0)') 'wrong products: ', wrong
end program interrupt_test
