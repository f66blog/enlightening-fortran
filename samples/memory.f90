! Memory outside the chip (ESP32-P4: 32 MB): how much can be allocated, is it all right, how fast is it?
! enfor -esp32p4 samples/memory.f90 -o memory       python tools/p4run.py memory
program memory
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer, allocatable :: a(:)
  integer :: big(100000)                       ! 400 KB: static, also outside
  real, allocatable :: x(:,:), y(:,:), z(:,:)
  integer :: n, i, k, stat, wrong
  integer(int64) :: t0, t1, rate
  n = 64
  do                                           ! megabytes
    allocate(a(n * 262144), stat=stat)
    if (stat == 0 .or. n == 1) exit
    n = n - 1
  end do
  if (stat /= 0) stop 'less than 1 MB'
  write(*, '(a,i0,a)') 'allocated: ', n, ' MB'
  wrong = 0
  do k = 1, 2
    call system_clock(t0, rate)
    do i = 1, size(a)
      a(i) = ieor(i * 1664525, k)
    end do
    call system_clock(t1)
    call report('written')
    call system_clock(t0)
    do i = 1, size(a)
      if (a(i) /= ieor(i * 1664525, k)) wrong = wrong + 1
    end do
    call system_clock(t1)
    call report('read   ')
  end do
  write(*, '(a,i0)') 'wrong words: ', wrong
  deallocate(a)
  big = [(i, i = 1, size(big))]
  write(*, '(a,i0)') 'static array: ', sum(big(1:60000)) - sum(big(1:59999))
  allocate(x(200, 200), y(200, 200), z(200, 200))
  call random_number(x)
  y = 0
  do i = 1, 200
    y(i, i) = 1
  end do
  call system_clock(t0)
  z = matmul(x, y)
  call system_clock(t1)
  write(*, '(a,l1,a,f0.3,a)') 'matmul with 200 x 200 real(4): ', all(z == x), ', ', real(t1 - t0) / real(rate), ' s'

contains

  subroutine report(what)
    character(len=*), intent(in) :: what
    real :: s
    s = real(t1 - t0) / real(rate)
    write(*, '(2a,f8.3,a,f8.2,a)') what, ': ', s, ' s, ', real(n) / max(s, 1e-6), ' MB/s'
  end subroutine report
end program memory
