! ESP32-S31: do concurrent on both cores.
!   enfor -esp32s31 -parallel samples/two_s31.f90 -o two_s31        python tools/p4run.py two_s31
! Every loop runs twice, as `do` on one core and as `do concurrent`. The sum of real(4) differs in the last digits, because
! the parts are added in another order; this does not depend on the number of cores.
program two_s31
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_loc, c_f_pointer
  implicit none
  integer, parameter :: NX = 64, NY = 22, MOST = 400, N = 1000000
  integer :: steps(NX, NY), i, j, turn
  integer(int64) :: t0, t1, rate, total
  real :: one
  real, allocatable :: a(:), b(:)
  real :: s
  character(len=NX) :: line
  character(len=*), parameter :: SHADES = ' .:-=+*#%@'

  print '(a)', compiler_options_of()
  call system_clock(t0, rate)
  do turn = 1, 5
    do j = 1, NY
      do i = 1, NX
        steps(i, j) = escape(-2.2 + 0.05 * i, -1.2 + 0.105 * j)
      end do
    end do
  end do
  call system_clock(t1)
  one = seconds()
  call system_clock(t0)
  do turn = 1, 5
    do concurrent (j = 1:NY, i = 1:NX)
      steps(i, j) = escape(-2.2 + 0.05 * i, -1.2 + 0.105 * j)
    end do
  end do
  call system_clock(t1)
  do j = 1, NY
    do i = 1, NX
      line(i:i) = SHADES(1 + mod(steps(i, j), 10):1 + mod(steps(i, j), 10))
    end do
    print '(a)', line
  end do
  total = sum(int(steps, kind=int64))
  print '(a,i0)', 'second core (2: it runs):     ', peek(int(z'2F010BA0'))            ! one_start in rt/bare32.c
  print '(a,2f9.4,a,i0)', 'Mandelbrot, real(4):          ', one, seconds(), ' s, steps ', total

  allocate(a(N), b(N))
  call system_clock(t0)
  do i = 1, N
    a(i) = real(mod(i, 1000))
    b(i) = 0.5
  end do
  call system_clock(t1)
  one = seconds()
  call system_clock(t0)
  do concurrent (i = 1:N)
    a(i) = real(mod(i, 1000))
    b(i) = 0.5
  end do
  call system_clock(t1)
  print '(a,2f9.4,a)', 'filling 8 MB outside:         ', one, seconds(), ' s'
  s = 0
  call system_clock(t0)
  do i = 1, N
    s = s + a(i) * b(i)
  end do
  call system_clock(t1)
  one = seconds()
  print '(a,es14.6)', 'sum on one core:              ', s
  s = 0
  call system_clock(t0)
  do concurrent (i = 1:N) reduce(+: s)
    s = s + a(i) * b(i)
  end do
  call system_clock(t1)
  print '(a,2f9.4,a,es14.6)', 'sum of products, 1000000:     ', one, seconds(), ' s, ', s
contains
  pure integer function escape(x, y)
    real, intent(in) :: x, y
    real :: u, v, w
    u = 0
    v = 0
    do escape = 0, MOST - 1
      w = u * u - v * v + x
      v = 2 * u * v + y
      u = w
      if (u * u + v * v > 4) exit
    end do
  end function escape
  integer function peek(at)
    integer, intent(in) :: at
    integer, pointer :: here, there
    type(c_ptr), target :: p
    p = c_null_ptr
    call c_f_pointer(c_loc(p), here)
    here = at
    call c_f_pointer(p, there)
    peek = there
  end function peek
  real function seconds()
    seconds = real(t1 - t0) / real(rate)
  end function seconds
  function compiler_options_of() result(r)
    use, intrinsic :: iso_fortran_env, only: compiler_options
    character(len=:), allocatable :: r
    r = 'options: ' // compiler_options()
  end function compiler_options_of
end program two_s31
