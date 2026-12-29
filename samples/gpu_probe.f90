! gpu_probe.f90 - what makes the GPU slower or faster? The same work in several forms
!   enfor -fast -avx2 -gpu gpu_probe.f90
module probes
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

  subroutine gravity_1(b, ax, ay, az, eps)                 ! b(i) is read in every turn of the inner loop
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
  end subroutine gravity_1

  subroutine gravity_2(b, ax, ay, az, eps)                 ! b(i) is read once
    type(body_t), intent(in) :: b(:)
    real, intent(out) :: ax(:), ay(:), az(:)
    real, intent(in) :: eps
    integer :: i
    do concurrent (i = 1:size(b))
      block
        real :: sx, sy, sz, dx, dy, dz, r, w, x, y, z
        integer :: j
        sx = 0
        sy = 0
        sz = 0
        x = b(i)%x
        y = b(i)%y
        z = b(i)%z
        do j = 1, size(b)
          dx = b(j)%x - x
          dy = b(j)%y - y
          dz = b(j)%z - z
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
  end subroutine gravity_2

  subroutine gravity_3(n, x, y, z, mass, ax, ay, az, eps)  ! an array for every component
    integer, intent(in) :: n
    real, intent(in) :: x(n), y(n), z(n), mass(n), eps
    real, intent(out) :: ax(n), ay(n), az(n)
    integer :: i
    do concurrent (i = 1:n)
      block
        real :: sx, sy, sz, dx, dy, dz, r, w, xi, yi, zi
        integer :: j
        sx = 0
        sy = 0
        sz = 0
        xi = x(i)
        yi = y(i)
        zi = z(i)
        do j = 1, n
          dx = x(j) - xi
          dy = y(j) - yi
          dz = z(j) - zi
          r = 1 / sqrt(dx * dx + dy * dy + dz * dz + eps)
          w = mass(j) * r * r * r
          sx = sx + dx * w
          sy = sy + dy * w
          sz = sz + dz * w
        end do
        ax(i) = sx
        ay(i) = sy
        az(i) = sz
      end block
    end do
  end subroutine gravity_3

  subroutine gravity_4(p, mass, acc, eps)                  ! the same with operations of whole vectors
    real, intent(in) :: p(:, :), mass(:), eps
    real, intent(out) :: acc(:, :)
    integer :: i
    do concurrent (i = 1:size(p, dim=2))
      block
        real :: d(3), s(3)
        integer :: j
        s = 0
        do j = 1, size(p, dim=2)
          d = p(:, j) - p(:, i)
          s = s + d * mass(j) / sqrt(dot_product(d, d) + eps) ** 3
        end do
        acc(:, i) = s
      end block
    end do
  end subroutine gravity_4

  pure subroutine attract(p, q, eps, acc)                  ! the acceleration of p by q is added
    type(body_t), intent(in) :: p, q
    real, intent(in) :: eps
    real, intent(inout) :: acc(3)
    real :: d(3)
    d = [q%x - p%x, q%y - p%y, q%z - p%z]
    acc = acc + d * q%mass / sqrt(dot_product(d, d) + eps) ** 3
  end subroutine attract

  subroutine gravity_5(b, acc, eps)                        ! with objects and a subroutine
    type(body_t), intent(in) :: b(:)
    real, intent(out) :: acc(:, :)
    real, intent(in) :: eps
    integer :: i
    do concurrent (i = 1:size(b))
      block
        type(body_t) :: p
        real :: s(3)
        integer :: j
        p = b(i)
        s = 0
        do j = 1, size(b)
          call attract(p, b(j), eps, s)
        end do
        acc(:, i) = s
      end block
    end do
  end subroutine gravity_5

  subroutine saxpy_1(y, a, x)                              ! any stride
    real, intent(inout) :: y(:)
    real, intent(in) :: a, x(:)
    integer :: i
    do concurrent (i = 1:size(y))
      y(i) = y(i) + a * x(i)
    end do
  end subroutine saxpy_1

  subroutine saxpy_2(n, y, a, x)                           ! neighbours in memory
    integer, intent(in) :: n
    real, intent(inout) :: y(n)
    real, intent(in) :: a, x(n)
    integer :: i
    do concurrent (i = 1:n)
      y(i) = y(i) + a * x(i)
    end do
  end subroutine saxpy_2

  subroutine histogram(x, h)                               ! atomic operations with integers
    real, intent(in) :: x(:)
    integer, intent(inout) :: h(:)
    integer :: i
    do concurrent (i = 1:size(x)) reduce(+:h)
      block
        integer :: k
        k = int(x(i) * size(h)) + 1
        h(k) = h(k) + 1
      end block
    end do
  end subroutine histogram

  subroutine deposit(x, q, h)                              ! with real numbers: try until nobody else interferes
    real, intent(in) :: x(:), q(:)
    real, intent(inout) :: h(:)
    integer :: i
    do concurrent (i = 1:size(x)) reduce(+:h)
      block
        integer :: k
        k = int(x(i) * size(h)) + 1
        h(k) = h(k) + q(i)
      end block
    end do
  end subroutine deposit

  subroutine moments(x, m)                                 ! a few elements: a copy for every iteration
    real, intent(in) :: x(:)
    real, intent(inout) :: m(4)
    integer :: i
    do concurrent (i = 1:size(x)) reduce(+:m)
      m = m + [x(i), x(i) ** 2, x(i) ** 3, x(i) ** 4]
    end do
  end subroutine moments

  subroutine hashes(n, total)                              ! integer(8)
    integer, intent(in) :: n
    integer(8), intent(inout) :: total
    integer :: i
    do concurrent (i = 1:n) reduce(+:total)
      block
        integer(8) :: h
        integer :: k
        h = i
        do k = 1, 8
          h = ieor(h, ishft(h, -30)) * 1181783497276652981_8 + k
        end do
        total = total + ishft(h, -20)
      end block
    end do
  end subroutine hashes
end module probes

program gpu_probe
  use probes
  implicit none
  integer, parameter :: WIDTH = 1024, NBODY = 32768, LONG = 12 * 1024 * 1024
  integer, allocatable :: steps(:, :)
  type(body_t), allocatable :: b(:)
  real, allocatable :: ax(:), ay(:), az(:), x(:), y(:), p(:, :), acc(:, :)
  real(8) :: start, t, first, early, best
  real :: r(4), m(4), charge(4096)
  integer :: i, turn, bins(1024)
  integer(8) :: total
  logical :: more
  allocate(steps(WIDTH, WIDTH), b(NBODY), ax(NBODY), ay(NBODY), az(NBODY), x(LONG), y(LONG), p(3, NBODY), acc(3, NBODY))
  do i = 1, NBODY
    call random_number(r)
    b(i) = body_t(r(1), r(2), r(3), r(4))
  end do
  call random_number(x)
  y = 1
  print '(a)', 'milliseconds: the first run, the best of runs 2 to 4, the best within a second; runs'
  call begin()
  do while (more)
    call mandelbrot(steps, 1000, -2.25, -1.5, 3.0 / WIDTH)
    call done('Mandelbrot')
  end do
  call begin()
  do while (more)
    call gravity_1(b, ax, ay, az, 1e-4)
    call done('gravity, b(i) read again and again')
  end do
  call begin()
  do while (more)
    call gravity_2(b, ax, ay, az, 1e-4)
    call done('gravity, b(i) read once')
  end do
  x(1:NBODY) = b%x
  x(NBODY+1:2*NBODY) = b%y
  x(2*NBODY+1:3*NBODY) = b%z
  x(3*NBODY+1:4*NBODY) = b%mass
  call begin()
  do while (more)
    call gravity_3(NBODY, x(1:NBODY), x(NBODY+1:2*NBODY), x(2*NBODY+1:3*NBODY), x(3*NBODY+1:4*NBODY), ax, ay, az, 1e-4)
    call done('gravity, separate arrays')
  end do
  p(1, :) = b%x
  p(2, :) = b%y
  p(3, :) = b%z
  call begin()
  do while (more)
    call gravity_4(p, b%mass, acc, 1e-4)
    call done('gravity, vectors')
  end do
  acc = 0
  call begin()
  do while (more)
    call gravity_5(b, acc, 1e-4)
    call done('gravity, objects and a subroutine')
  end do
  print '(a,es9.1)', '    largest difference:', maxval([abs(acc(1, :) - ax), abs(acc(2, :) - ay), abs(acc(3, :) - az)]) &
    / maxval(abs(acc))
  call begin()
  do while (more)
    call saxpy_1(y, 1e-6, x)
    call done('saxpy, assumed shape')
  end do
  call begin()
  do while (more)
    call saxpy_2(LONG, y, 1e-6, x)
    call done('saxpy, explicit shape')
  end do
  bins = 0
  call begin()
  do while (more)
    call histogram(x, bins)
    call done('histogram, 1024 integers')
  end do
  if (sum(int(bins, kind=8)) /= int(turn, kind=8) * LONG) print '(a)', 'the histogram is wrong'
  charge = 0
  call begin()
  do while (more)
    call deposit(x, y, charge)
    call done('histogram, 4096 real numbers')
  end do
  m = 0
  call begin()
  do while (more)
    call moments(x, m)
    call done('sum of vectors with 4 elements')
  end do
  total = 0
  call begin()
  do while (more)
    call hashes(4 * 1024 * 1024, total)
    call done('4 million hashes in integer(8)')
  end do
contains
  subroutine begin()
    turn = 0
    early = huge(early)
    best = huge(best)
    more = .true.
    start = seconds()
    t = start
  end subroutine begin

  subroutine done(what)
    character(len=*), intent(in) :: what
    real(8) :: now
    now = seconds()
    t = now - t
    turn = turn + 1
    if (turn == 1) first = t
    if (turn > 1 .and. turn <= 4) early = min(early, t)
    if (turn > 1) best = min(best, t)
    more = turn < 4 .or. now - start < 1
    if (.not. more) print '(a36,3f9.2,i7)', what, 1000 * first, 1000 * early, 1000 * best, turn
    t = seconds()
  end subroutine done

  real(8) function seconds()
    integer(8) :: n, rate
    call system_clock(n, rate)
    seconds = real(n, kind=8) / rate
  end function seconds
end program gpu_probe
