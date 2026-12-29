! How long does it take to count the primes up to 3000000, or to the number behind the name (speed 1000000)? For the shell of
! the CoreP4X: start it once, then twice at the same time. With two cores the time stays the same, with three programs it does not.
! enfor -app -o speed.app samples/speed.f90         (or without -app for the computer)
program speed
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer :: n, k, count, last, ios
  character(len=20) :: text
  integer(int64) :: t0, t1, rate
  last = 3000000
  call get_command_argument(1, text)
  if (text /= ' ') read(text, *, iostat=ios) last
  last = min(max(last, 3), 100000000)
  call system_clock(t0, rate)
  count = 1
  do n = 3, last, 2
    do k = 3, n, 2
      if (k * k > n) exit
      if (mod(n, k) == 0) exit
    end do
    if (k * k > n) count = count + 1
  end do
  call system_clock(t1)
  write(*, '(i0,a,f0.2,a)') count, ' primes, ', real(t1 - t0) / real(rate), ' s'
end program speed
