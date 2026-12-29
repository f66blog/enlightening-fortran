! A program for a computer without an operating system: it calculates, asks and answers through the serial port.
! enfor -riscv32 samples/bare.f90 -o bare       qemu-system-riscv32 -M virt -bios none -nographic -kernel bare
! enfor -esp32p4 samples/bare.f90 -o bare       python tools/p4run.py bare
program bare
  use, intrinsic :: iso_fortran_env, only: int64, real64, compiler_options
  implicit none
  integer(int64) :: start, finish, rate
  character(len=20) :: line
  integer :: n, ios
  write(*, '(2a)') 'Fortran without an operating system, compiled with ', compiler_options()
  call system_clock(start, rate)
  call mandelbrot()
  call system_clock(finish)
  write(*, '(a,f8.3,a)') 'time: ', real(finish - start, kind=real64) / real(rate, kind=real64), ' s'
  do
    write(*, '(a)', advance='no') 'a number (0: end): '
    read(*, '(a)', iostat=ios) line
    if (ios /= 0) exit
    read(line, *, iostat=ios) n
    if (ios /= 0) cycle
    if (n == 0) exit
    write(*, '(i0,a,f0.15,a,i0,a)') n, ': root ', sqrt(abs(real(n, kind=real64))), ', ', primes(abs(n)), ' primes up to it'
  end do

contains

  subroutine mandelbrot()                      ! real(8) is calculated by software here
    complex(real64) :: z, c
    integer :: i, j, k
    character(len=64) :: row
    do j = -10, 10
      do i = 1, len(row)
        c = cmplx(-2.2_real64 + 0.05_real64 * i, 0.11_real64 * j, kind=real64)
        z = 0
        do k = 1, 60
          z = z * z + c
          if (real(z)**2 + aimag(z)**2 > 4) exit
        end do
        row(i:i) = merge('#', merge('+', '.', k > 6), k > 60)
      end do
      write(*, '(a)') row
    end do
  end subroutine mandelbrot

  integer function primes(n)
    integer, intent(in) :: n
    integer :: i, j, top
    top = min(n, 20000)
    primes = 0
    do i = 2, top
      do j = 2, i
        if (j * j > i) exit
        if (mod(i, j) == 0) exit
      end do
      if (j * j > i) primes = primes + 1
    end do
  end function primes
end program bare
