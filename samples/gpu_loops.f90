! gpu_loops.f90 - some calculations written in plain Fortran, with 'do concurrent' and nothing else
!   enfor -fast -avx2 gpu_loops.f90 -o cpu.exe
!   enfor -fast -avx2 -gpu gpu_loops.f90 -o gpu.exe
! Any other compiler that knows reduce (Fortran 2023) can translate it, too.
module work
  implicit none
  type :: body_t
    real :: x = 0, y = 0, z = 0, mass = 0
  end type body_t
contains
  subroutine mandelbrot(steps, most, x0, y0, h)
    integer, intent(out) :: steps(:, :)
    integer, intent(in) :: most
    real, intent(in) :: x0, y0, h
    integer :: i, j
    do concurrent (j = 1:size(steps, dim=2), i = 1:size(steps, dim=1))
      block
        real :: x, y, cx, cy, t
        integer :: n
        cx = x0 + (i - 1) * h
        cy = y0 + (j - 1) * h
        x = 0
        y = 0
        do n = 0, most - 1
          t = x * x - y * y + cx
          y = 2 * x * y + cy
          x = t
          if (x * x + y * y > 4) exit
        end do
        steps(i, j) = n
      end block
    end do
  end subroutine mandelbrot

  subroutine gravity(b, ax, ay, az, eps)
    type(body_t), intent(in) :: b(:)
    real, intent(out) :: ax(:), ay(:), az(:)
    real, intent(in) :: eps
    integer :: i
    do concurrent (i = 1:size(b))
      block
        real :: sx, sy, sz, dx, dy, dz, r, w
        integer :: j
        sx = 0
        sy = 0
        sz = 0
        do j = 1, size(b)
          dx = b(j)%x - b(i)%x
          dy = b(j)%y - b(i)%y
          dz = b(j)%z - b(i)%z
          r = 1 / sqrt(dx * dx + dy * dy + dz * dz + eps)
          w = b(j)%mass * r * r * r
          sx = sx + dx * w
          sy = sy + dy * w
          sz = sz + dz * w
        end do
        ax(i) = sx
        ay(i) = sy
        az(i) = sz
      end block
    end do
  end subroutine gravity

  subroutine saxpy(y, a, x)
    real, intent(inout) :: y(:)
    real, intent(in) :: a, x(:)
    integer :: i
    do concurrent (i = 1:size(y))
      y(i) = y(i) + a * x(i)
    end do
  end subroutine saxpy

  subroutine wave(y, x)
    real, intent(out) :: y(:)
    real, intent(in) :: x(:)
    integer :: i
    do concurrent (i = 1:size(y))
      y(i) = sin(6 * x(i)) * exp(-x(i))
    end do
  end subroutine wave

  subroutine statistics(x, total, most, least, positive)
    real, intent(in) :: x(:)
    real, intent(out) :: total, most, least
    integer, intent(out) :: positive
    integer :: i
    total = 0
    most = -huge(most)
    least = huge(least)
    positive = 0
    do concurrent (i = 1:size(x)) reduce(+:total, positive) reduce(max:most) reduce(min:least)
      total = total + x(i) * x(i)
      most = max(most, x(i))
      least = min(least, x(i))
      if (x(i) > 0) positive = positive + 1
    end do
  end subroutine statistics

  integer function lattice_points(n) result(r)             ! in a circle with the radius n / 2
    integer, intent(in) :: n
    integer :: i, j
    r = 0
    do concurrent (j = 1:n, i = 1:n) reduce(+:r)
      if ((2 * i - n) ** 2 + (2 * j - n) ** 2 <= n * n) r = r + 1
    end do
  end function lattice_points
end module work

program gpu_loops
  use work
  implicit none
  integer, parameter :: WIDTH = 1024, NBODY = 32768, LONG = 12 * 1024 * 1024
  integer, allocatable :: steps(:, :)
  type(body_t), allocatable :: b(:)
  real, allocatable :: ax(:), ay(:), az(:), x(:), y(:)
  real(8) :: t(4)
  real :: r(4)
  integer :: i, n
  allocate(steps(WIDTH, WIDTH), b(NBODY), ax(NBODY), ay(NBODY), az(NBODY), x(LONG), y(LONG))
  print '(a)', 'times in milliseconds: the first run, then the best of the following ones'
  do i = 1, 4
    t(1) = seconds()
    call mandelbrot(steps, 1000, -2.25, -1.5, 3.0 / WIDTH)
    call note(i, seconds() - t(1))
  end do
  call show('Mandelbrot 1024 x 1024, up to 1000 steps')
  print '(a,i0)', '    sum of all steps: ', sum(int(steps, kind=8))
  do i = 1, NBODY
    call random_number(r)
    b(i) = body_t(r(1), r(2), r(3), r(4))
  end do
  do i = 1, 2
    t(1) = seconds()
    call gravity(b, ax, ay, az, 1e-4)
    call note(i, seconds() - t(1))
  end do
  call show('gravity between 32768 bodies')
  print '(a,3f12.3)', '    mean acceleration:', norm2(real(ax, kind=8)) / sqrt(real(NBODY, kind=8)), &
    norm2(real(ay, kind=8)) / sqrt(real(NBODY, kind=8)), norm2(real(az, kind=8)) / sqrt(real(NBODY, kind=8))
  call random_number(x)
  y = 1
  do i = 1, 8
    t(1) = seconds()
    call saxpy(y, 0.5, x)
    call note(i, seconds() - t(1))
  end do
  call show('y = y + a * x, 12 million elements')
  print '(a,es9.1)', '    largest error:', maxval(abs(y - (1 + 4 * x)))
  do i = 1, 5
    t(1) = seconds()
    call wave(y, x)
    call note(i, seconds() - t(1))
  end do
  call show('y = sin(6 * x) * exp(-x), 12 million elements')
  print '(a,es9.1)', '    largest error:', maxval(abs(y - real(sin(6 * real(x, kind=8)) * exp(-real(x, kind=8)))))
  do i = 1, 5
    t(1) = seconds()
    call statistics(y, r(1), r(2), r(3), n)
    call note(i, seconds() - t(1))
  end do
  call show('sum of squares, maximum, minimum, count')
  print '(a,3f12.6,i10)', '    mean square, maximum, minimum, positive:', r(1) / LONG, r(2:3), n
  do i = 1, 3
    t(1) = seconds()
    n = lattice_points(10000)
    call note(i, seconds() - t(1))
  end do
  call show('100 million points, how many in a circle?')
  print '(a,f12.6)', '    pi is about', 4 * real(n, kind=8) / 1d8
contains
  subroutine note(i, time)                 ! t(3): the first run, t(4): the best of the others
    integer, intent(in) :: i
    real(8), intent(in) :: time
    if (i == 1) t(3:4) = [time, huge(time)]
    if (i > 1) t(4) = min(t(4), time)
  end subroutine note

  subroutine show(what)
    character(len=*), intent(in) :: what
    print '(a46,2f11.2)', what, 1000 * t(3:4)
  end subroutine show

  real(8) function seconds()
    integer(8) :: n, rate
    call system_clock(n, rate)
    seconds = real(n, kind=8) / rate
  end function seconds
end program gpu_loops
