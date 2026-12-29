! One program on both cores of the CoreP4X: pictures of the Mandelbrot set, each calculated twice, first by an ordinary loop, then
! by do concurrent, whose columns are divided between the two cores. For the shell, see app.f90:
!
!   enfor -app -parallel -o both.app samples/app.f90 samples/both.f90
!
! Without -parallel the same program uses one core, with the same results. It also works without a window (two are possible).
program both
  use, intrinsic :: iso_fortran_env, only: int64
  use app
  implicit none
  integer, parameter :: SIDE = 240, DEPTH = 150
  integer :: a(SIDE, SIDE), b(SIDE, SIDE), i, j, picture
  integer, pointer :: canvas(:, :)
  integer(int64) :: t0, t1, t2, rate
  real :: width, step, one, two
  call open_window(canvas)
  width = 3.0
  do picture = 1, 8
    step = width / SIDE
    call system_clock(t0, rate)
    do j = 1, SIDE
      do i = 1, SIDE
        a(i, j) = steps(-0.7436439 + (i - 120) * step, 0.1318259 + (j - 120) * step)
      end do
    end do
    call system_clock(t1)
    do concurrent (j = 1:SIDE, i = 1:SIDE)
      b(i, j) = steps(-0.7436439 + (i - 120) * step, 0.1318259 + (j - 120) * step)
    end do
    call system_clock(t2)
    one = real(t1 - t0) / real(rate)
    two = real(t2 - t1) / real(rate)
    write(*, '(a,i0,2(a,f0.3),a,f0.2)') 'picture ', picture, ': do ', one, ' s, do concurrent ', two, ' s, ratio ', one / two
    if (any(a /= b)) write(*, '(a)') 'the results are different!'
    if (associated(canvas)) then
      where (b > DEPTH)
        b = 0
      elsewhere
        b = ior(ishft(iand(b * 9, 255), 16), ior(ishft(iand(b * 5, 255), 8), iand(b * 17 + 60, 255)))
      end where
      canvas = b
      call show_window()
    end if
    width = width * 0.5
  end do
  call sleep_ms(5000)

contains

  pure integer function steps(a, b)            ! until the point escapes
    real, intent(in) :: a, b
    real :: x, y, t
    x = 0
    y = 0
    do steps = 1, DEPTH
      t = x * x - y * y + a
      y = 2 * x * y + b
      x = t
      if (x * x + y * y > 4) exit
    end do
  end function steps
end program both
