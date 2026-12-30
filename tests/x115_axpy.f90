! x115_axpy.f90 - y = a * x + y in a do concurrent construct, compared bit for bit with the same loop on the CPU:
! enfor -mac -gpu-always x115_axpy.f90 (the first test of Metal). The same construct runs for arrays whose elements are
! side by side and for every second element; with values where a multiplication and an addition in one step (fma) would
! round differently; with NaN, infinity and -0; with very small numbers (subnormal). Without -fast every result must have
! the same bits as on the CPU (a NaN may be another NaN). Only subnormal numbers may be 0 on the GPU (MANUAL.md): Apple's
! GPUs (M4) take them as 0 and make 0 of them, so in case 5 also the result of the CPU with these rules is accepted
! (subnormal numbers in x and y are 0, and so are subnormal results)
program x115_axpy
  implicit none
  integer, parameter :: n = 1000000
  real, allocatable :: x(:), y(:), want(:), zero(:)
  real :: a
  integer :: i, seed
  integer(8) :: t0, t1, rate
  real(8) :: first, again, cpu_time
  allocate(x(n), y(n), want(n), zero(n))
  seed = 12345
  ! --- 1: arrays whose elements are side by side
  a = 2.5
  do i = 1, n
    x(i) = random() * 100 - 50
    y(i) = random() * 100 - 50
  end do
  want = y
  call system_clock(t0, rate)
  call cpu(a, x, want)
  call system_clock(t1)
  cpu_time = real(t1 - t0, kind=8) / real(rate, kind=8)
  call system_clock(t0)
  call axpy(a, x, y)
  call system_clock(t1)
  first = real(t1 - t0, kind=8) / real(rate, kind=8)
  call report('1 elements side by side', y, want)
  ! the same once more: the program for the GPU is translated already
  y = want
  call cpu(a, x, want)
  call system_clock(t0)
  call axpy(a, x, y)
  call system_clock(t1)
  again = real(t1 - t0, kind=8) / real(rate, kind=8)
  call report('1 the same again', y, want)
  ! --- 2: every second element
  do i = 1, n
    y(i) = random() * 10 - 5
  end do
  want = y
  call cpu(-0.75, x(1:n:2), want(2:n:2))
  call axpy(-0.75, x(1:n:2), y(2:n:2))
  call report('2 every second element', y, want)
  ! --- 3: y = -(a * x) rounded: a * x + y is 0 in two steps, but the error of the rounding in one (fma)
  a = 1.0 + 1.0 / 4096
  do i = 1, n
    x(i) = 1.0 + random()
    y(i) = -(a * x(i))
  end do
  want = y
  call cpu(a, x, want)
  call axpy(a, x, y)
  call report('3 a*x+y without fma', y, want)
  ! --- 4: NaN, infinity, -0, the largest numbers
  do i = 1, n
    x(i) = special(mod(i, 7))
    y(i) = special(mod(i / 7, 7))
  end do
  want = y
  call cpu(3.0, x, want)
  call axpy(3.0, x, y)
  call report('4 NaN, infinity, -0', y, want)
  ! --- 5: subnormal numbers
  do i = 1, n
    x(i) = transfer(int(1 + mod(int(i, kind=8) * 7919, 8388000_8)), 1.0)        ! in 8 bytes: no overflow
    y(i) = transfer(int(1 + mod(int(i, kind=8) * 104729, 16776000_8)), 1.0)      ! half of them normal
  end do
  want = y
  call cpu(0.5, x, want)
  do i = 1, n                              ! the same where subnormal numbers are 0
    zero(i) = flush(flush(0.5 * flush(x(i))) + flush(y(i)))
  end do
  call axpy(0.5, x, y)
  call report('5 subnormal numbers', y, want, zero)
  write(*, '(a,f9.4,a,f9.4,a,f9.4,a)') 'time: first ', first, ' s, again ', again, ' s, CPU ', cpu_time, ' s'
contains
  subroutine axpy(a, x, y)
    real, intent(in) :: a, x(:)
    real, intent(inout) :: y(:)
    integer :: i
    do concurrent (i = 1:size(y))
      y(i) = a * x(i) + y(i)
    end do
  end subroutine axpy

  subroutine cpu(a, x, y)
    real, intent(in) :: a, x(:)
    real, intent(inout) :: y(:)
    integer :: i
    do i = 1, size(y)
      y(i) = a * x(i) + y(i)
    end do
  end subroutine cpu

  real function random()                   ! in [0, 1)
    seed = int(mod(int(seed, kind=8) * 16807_8, 2147483647_8))
    if (seed < 0) seed = seed + 2147483647
    random = real(mod(seed, 8388608)) / 8388608
  end function random

  real function flush(v)                   ! 0 (with the sign) instead of a subnormal number
    real, intent(in) :: v
    integer :: b
    b = transfer(v, 0)
    flush = v
    if (iand(b, 2139095040) == 0) flush = transfer(iand(b, -2147483647 - 1), 1.0)
  end function flush

  real function special(k)
    integer, intent(in) :: k
    integer, parameter :: bits(0:6) = [2143289344, 2139095040, -8388608, -2147483647 - 1, 0, 2139095039, 1065353216]
    special = transfer(bits(k), 1.0)       ! NaN, infinity, -infinity, -0, 0, the largest, 1
  end function special

  subroutine report(what, y, want, zero)
    character(len=*), intent(in) :: what
    real, intent(in) :: y(:), want(:)
    real, intent(in), optional :: zero(:)   ! also accepted
    integer :: i, wrong, first_wrong, zeros
    wrong = 0
    first_wrong = 0
    zeros = 0
    do i = 1, size(y)
      if (transfer(y(i), 0) == transfer(want(i), 0)) cycle
      if (y(i) /= y(i) .and. want(i) /= want(i)) cycle
      if (present(zero)) then
        if (transfer(y(i), 0) == transfer(zero(i), 0)) then
          zeros = zeros + 1
          cycle
        end if
      end if
      wrong = wrong + 1
      if (first_wrong == 0) first_wrong = i
    end do
    if (wrong == 0 .and. present(zero)) then
      write(*, '(3a,i0,a)') 'case ', what, ': all ', size(y), ' the same, or calculated with 0 for subnormal numbers'
      if (zeros > 0) write(0, '(3a,i0,a)') 'note: case ', what, ': ', zeros, ' results calculated with 0 for subnormal numbers'
    else if (wrong == 0) then
      write(*, '(3a,i0,a)') 'case ', what, ': all ', size(y), ' the same'
    else
      write(*, '(3a,i0,a,i0,a,i0,a,z8.8,a,z8.8)') 'case ', what, ': ', wrong, ' of ', size(y), ' differ, the first ', &
        first_wrong, ': ', transfer(y(first_wrong), 0), ' instead of ', transfer(want(first_wrong), 0)
    end if
  end subroutine report
end program x115_axpy
