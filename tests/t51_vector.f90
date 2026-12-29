! loops that can work on several elements at once, and loops that only seem so: all orders of statements
! and distances between the elements, both kinds of reals, remainders, strides, scalars in between
module t51_m
  implicit none
  type :: box
    real(8), allocatable :: u(:, :)
    real(8) :: v(0:30) = 0.5d0
    real(8) :: h = 0.125d0
  end type box
contains
  subroutine s8m3(r)                        ! distance -3
    real(8), intent(out) :: r
    real(8) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=8) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5d0
      c(i) = c(i) + a(i - 3)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5d0 + b(i - 3)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i - 3) = a(i - 3) + c(i) * 0.25d0
    end do
    do i = n, 1, -1
      b(i) = a(i - 3) + b(i) * 0.5d0
    end do
    do i = 1, n
      b(i) = b(i - 3) + 0.25d0 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5d0
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5d0)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75d0 + a(i) + b(i) * 0.5d0 + c(i) * 0.25d0
    end do
  end subroutine s8m3

  subroutine s8m2(r)                        ! distance -2
    real(8), intent(out) :: r
    real(8) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=8) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5d0
      c(i) = c(i) + a(i - 2)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5d0 + b(i - 2)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i - 2) = a(i - 2) + c(i) * 0.25d0
    end do
    do i = n, 1, -1
      b(i) = a(i - 2) + b(i) * 0.5d0
    end do
    do i = 1, n
      b(i) = b(i - 2) + 0.25d0 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5d0
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5d0)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75d0 + a(i) + b(i) * 0.5d0 + c(i) * 0.25d0
    end do
  end subroutine s8m2

  subroutine s8m1(r)                        ! distance -1
    real(8), intent(out) :: r
    real(8) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=8) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5d0
      c(i) = c(i) + a(i - 1)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5d0 + b(i - 1)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i - 1) = a(i - 1) + c(i) * 0.25d0
    end do
    do i = n, 1, -1
      b(i) = a(i - 1) + b(i) * 0.5d0
    end do
    do i = 1, n
      b(i) = b(i - 1) + 0.25d0 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5d0
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5d0)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75d0 + a(i) + b(i) * 0.5d0 + c(i) * 0.25d0
    end do
  end subroutine s8m1

  subroutine s8p1(r)                        ! distance 1
    real(8), intent(out) :: r
    real(8) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=8) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5d0
      c(i) = c(i) + a(i + 1)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5d0 + b(i + 1)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i + 1) = a(i + 1) + c(i) * 0.25d0
    end do
    do i = n, 1, -1
      b(i) = a(i + 1) + b(i) * 0.5d0
    end do
    do i = 1, n
      b(i) = b(i + 1) + 0.25d0 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5d0
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5d0)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75d0 + a(i) + b(i) * 0.5d0 + c(i) * 0.25d0
    end do
  end subroutine s8p1

  subroutine s8p2(r)                        ! distance 2
    real(8), intent(out) :: r
    real(8) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=8) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5d0
      c(i) = c(i) + a(i + 2)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5d0 + b(i + 2)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i + 2) = a(i + 2) + c(i) * 0.25d0
    end do
    do i = n, 1, -1
      b(i) = a(i + 2) + b(i) * 0.5d0
    end do
    do i = 1, n
      b(i) = b(i + 2) + 0.25d0 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5d0
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5d0)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75d0 + a(i) + b(i) * 0.5d0 + c(i) * 0.25d0
    end do
  end subroutine s8p2

  subroutine s8p3(r)                        ! distance 3
    real(8), intent(out) :: r
    real(8) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=8) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5d0
      c(i) = c(i) + a(i + 3)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5d0 + b(i + 3)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i + 3) = a(i + 3) + c(i) * 0.25d0
    end do
    do i = n, 1, -1
      b(i) = a(i + 3) + b(i) * 0.5d0
    end do
    do i = 1, n
      b(i) = b(i + 3) + 0.25d0 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5d0
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5d0)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75d0 + a(i) + b(i) * 0.5d0 + c(i) * 0.25d0
    end do
  end subroutine s8p3

  subroutine s8p5(r)                        ! distance 5
    real(8), intent(out) :: r
    real(8) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=8) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5d0
      c(i) = c(i) + a(i + 5)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5d0 + b(i + 5)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i + 5) = a(i + 5) + c(i) * 0.25d0
    end do
    do i = n, 1, -1
      b(i) = a(i + 5) + b(i) * 0.5d0
    end do
    do i = 1, n
      b(i) = b(i + 5) + 0.25d0 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5d0
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5d0)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75d0 + a(i) + b(i) * 0.5d0 + c(i) * 0.25d0
    end do
  end subroutine s8p5

  subroutine s4m3(r)                        ! distance -3
    real(4), intent(out) :: r
    real(4) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=4) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5
      c(i) = c(i) + a(i - 3)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5 + b(i - 3)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i - 3) = a(i - 3) + c(i) * 0.25
    end do
    do i = n, 1, -1
      b(i) = a(i - 3) + b(i) * 0.5
    end do
    do i = 1, n
      b(i) = b(i - 3) + 0.25 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75 + a(i) + b(i) * 0.5 + c(i) * 0.25
    end do
  end subroutine s4m3

  subroutine s4m2(r)                        ! distance -2
    real(4), intent(out) :: r
    real(4) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=4) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5
      c(i) = c(i) + a(i - 2)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5 + b(i - 2)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i - 2) = a(i - 2) + c(i) * 0.25
    end do
    do i = n, 1, -1
      b(i) = a(i - 2) + b(i) * 0.5
    end do
    do i = 1, n
      b(i) = b(i - 2) + 0.25 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75 + a(i) + b(i) * 0.5 + c(i) * 0.25
    end do
  end subroutine s4m2

  subroutine s4m1(r)                        ! distance -1
    real(4), intent(out) :: r
    real(4) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=4) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5
      c(i) = c(i) + a(i - 1)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5 + b(i - 1)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i - 1) = a(i - 1) + c(i) * 0.25
    end do
    do i = n, 1, -1
      b(i) = a(i - 1) + b(i) * 0.5
    end do
    do i = 1, n
      b(i) = b(i - 1) + 0.25 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75 + a(i) + b(i) * 0.5 + c(i) * 0.25
    end do
  end subroutine s4m1

  subroutine s4p1(r)                        ! distance 1
    real(4), intent(out) :: r
    real(4) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=4) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5
      c(i) = c(i) + a(i + 1)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5 + b(i + 1)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i + 1) = a(i + 1) + c(i) * 0.25
    end do
    do i = n, 1, -1
      b(i) = a(i + 1) + b(i) * 0.5
    end do
    do i = 1, n
      b(i) = b(i + 1) + 0.25 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75 + a(i) + b(i) * 0.5 + c(i) * 0.25
    end do
  end subroutine s4p1

  subroutine s4p2(r)                        ! distance 2
    real(4), intent(out) :: r
    real(4) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=4) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5
      c(i) = c(i) + a(i + 2)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5 + b(i + 2)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i + 2) = a(i + 2) + c(i) * 0.25
    end do
    do i = n, 1, -1
      b(i) = a(i + 2) + b(i) * 0.5
    end do
    do i = 1, n
      b(i) = b(i + 2) + 0.25 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75 + a(i) + b(i) * 0.5 + c(i) * 0.25
    end do
  end subroutine s4p2

  subroutine s4p3(r)                        ! distance 3
    real(4), intent(out) :: r
    real(4) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=4) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5
      c(i) = c(i) + a(i + 3)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5 + b(i + 3)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i + 3) = a(i + 3) + c(i) * 0.25
    end do
    do i = n, 1, -1
      b(i) = a(i + 3) + b(i) * 0.5
    end do
    do i = 1, n
      b(i) = b(i + 3) + 0.25 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75 + a(i) + b(i) * 0.5 + c(i) * 0.25
    end do
  end subroutine s4p3

  subroutine s4p5(r)                        ! distance 5
    real(4), intent(out) :: r
    real(4) :: a(-9:40), b(-9:40), c(-9:40), t, u
    integer :: i, n
    a = 1
    c = 0
    do i = -9, 40
      b(i) = real(i * i, kind=4) / 64
    end do
    n = 21
    do i = 1, n
      a(i) = b(i) * 0.5
      c(i) = c(i) + a(i + 5)
    end do
    do i = 1, n
      c(i) = c(i) * 0.5 + b(i + 5)
      b(i) = a(i) - b(i)
    end do
    do i = 1, n
      a(i) = b(i) + 1
      a(i + 5) = a(i + 5) + c(i) * 0.25
    end do
    do i = n, 1, -1
      b(i) = a(i + 5) + b(i) * 0.5
    end do
    do i = 1, n
      b(i) = b(i + 5) + 0.25 * b(i)
    end do
    t = 0
    do i = 1, n - 2
      t = a(i) * 0.5
      u = t + c(i)
      c(i) = max(u, t) - min(u, b(i), 0.5)
    end do
    r = t + u
    do i = -9, 40
      r = r * 0.75 + a(i) + b(i) * 0.5 + c(i) * 0.25
    end do
  end subroutine s4p5

  subroutine shapes(a, b, x, n, r)         ! strides are only known at run time
    integer, intent(in) :: n
    real(8), intent(inout) :: a(:), b(:, :)
    type(box), intent(inout) :: x
    real(8), intent(out) :: r
    integer :: i, j
    integer(8) :: k
    do j = 1, n
      do i = 1, size(a) - 1
        a(i) = a(i) + x%h * b(i, j) / (abs(b(j, i)) + 1)
      end do
      do i = 0, 30
        x%v(i) = sqrt(x%v(i) + 1) - x%h
      end do
      do k = 1_8, 9_8
        x%u(k, j) = x%u(k, j) + a(k) * x%u(j, j + 3)
        b(j, k) = x%u(k, j)
      end do
      do i = 1, 10
        x%u(i, j) = x%u(i, j) + x%u(i, j + 1)    ! different columns
      end do
    end do
    do concurrent (i = 1:9)
      a(i) = a(i) * 2 + x%v(i)
    end do
    a(2:9) = a(1:8) + b(1:8, 2)
    a(1:8) = -a(2:9) * x%h
    b = max(b, 0.25d0) * 0.5d0 + abs(b)
    r = sum(a) + sum(b) + sum(x%v) + sum(x%u)
  end subroutine shapes
end module t51_m
program t51_vector
  use t51_m
  implicit none
  real(8) :: r8, a(40), b(12, 24), nan
  real(4) :: r4, s(0:17), t(0:17)
  type(box) :: x
  integer :: i, j, n
  call s8m3(r8)
  print '(a,es24.15)', '8m3', r8
  call s8m2(r8)
  print '(a,es24.15)', '8m2', r8
  call s8m1(r8)
  print '(a,es24.15)', '8m1', r8
  call s8p1(r8)
  print '(a,es24.15)', '8p1', r8
  call s8p2(r8)
  print '(a,es24.15)', '8p2', r8
  call s8p3(r8)
  print '(a,es24.15)', '8p3', r8
  call s8p5(r8)
  print '(a,es24.15)', '8p5', r8
  call s4m3(r4)
  print '(a,es15.6)', '4m3', r4
  call s4m2(r4)
  print '(a,es15.6)', '4m2', r4
  call s4m1(r4)
  print '(a,es15.6)', '4m1', r4
  call s4p1(r4)
  print '(a,es15.6)', '4p1', r4
  call s4p2(r4)
  print '(a,es15.6)', '4p2', r4
  call s4p3(r4)
  print '(a,es15.6)', '4p3', r4
  call s4p5(r4)
  print '(a,es15.6)', '4p5', r4
  do i = 1, 24
    do j = 1, 12
      b(j, i) = 0.125d0 * (i - 2 * j)
    end do
    a(i) = i
  end do
  a(25:) = 1
  allocate (x%u(12, 12))
  x%u = 0.375d0
  call shapes(a(1:12), b, x, 3, r8)
  print '(es24.15)', r8
  call shapes(a(2:24:2), b(:, 1:24:2), x, 4, r8)
  print '(es24.15)', r8
  call shapes(a(12:1:-1), b(12:1:-1, :), x, 2, r8)
  print '(es24.15)', r8
  do n = 0, 9                              ! remainders
    s = 1.5
    t = 2
    do i = 1, n
      s(i) = t(i) / 3 + s(i)
    end do
    t(n:2*n-1) = s(1:n) * 0.7
    print '(18f6.3)', s
    print '(18f6.3)', t
  end do
  nan = a(1) * 0
  nan = nan / nan                          ! max and min with something that is not a number
  b(:, 1) = 1
  b(1:3, 1) = nan
  b(:, 2) = 2
  b(3:5, 2) = nan
  do i = 1, 12
    b(i, 3) = b(i, 1) - b(i, 2)
    b(i, 4) = abs(b(i, 3))
  end do
  print '(12f6.2)', b(:, 3:4)
end program t51_vector
