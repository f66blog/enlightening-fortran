! where: masks of arrays of any size, with elsewhere, nested, with changes of the variables in the masks
module m
  implicit none
  integer, parameter :: N = 20
  type :: p_t
    real :: x = 0, y = 0
  end type p_t
  integer :: seen(50, N) = 3
contains
  elemental integer function twice(i)
    integer, intent(in) :: i
    twice = 2 * i + 1
  end function twice
  pure elemental integer function other(i, j)
    integer, intent(in) :: i, j
    other = seen(i, j)
  end function other
  subroutine columns(a, b, c, k)
    integer, intent(inout) :: a(:, :), b(:, :)
    real, intent(inout) :: c(:, :)
    integer, intent(in) :: k
    integer :: j
    do concurrent (j = 1:size(a, dim=2))
      where (a(:, j) < 0) a(:, j) = -a(:, j)
      where (a(:, j) > 30)
        a(:, j) = a(:, j) - k
        b(:, j) = a(:, j) * 2
      elsewhere (a(:, j) > 20)
        b(:, j) = twice(b(:, j))
        a(:, j) = b(:, j) + a(:, j)
        where (mod(a(:, j), 2) == 0)
          a(:, j) = a(:, j) / 2
        elsewhere
          c(:, j) = a(:, j)
        end where
      elsewhere
        c(:, j) = sqrt(real(a(:, j)))
      end where
      where (c(:, j) > 3 .and. b(:, j) /= 0) c(:, j) = c(:, j) / b(:, j)
      if (mod(j, 2) == 0) where (a(:, j) == 7) a(:, j) = 70
    end do
  end subroutine columns
  subroutine small(a, p, r)
    integer, intent(inout) :: a(:, :)
    type(p_t), intent(inout) :: p(:, :)
    integer, intent(out) :: r(:)
    integer :: j
    do concurrent (j = 1:N)
      block
        integer :: v(4), w(6, 5), u(30), s(5, 6)
        real :: q(3)
        logical :: l(30)
        integer :: i
        v = [j, j - 5, 5 - j, 2 * j - 7]
        where (v > 0)
          v = v + maxval(v)
        elsewhere
          v = minval(v) - 100
        end where
        do i = 1, 5
          w(:, i) = i * [1, -2, 3, -4, 5, -6] + j
        end do
        outer: where (w > 4)
          where (w > 8) w = w - 10
          where (w < 3)
            w = w + sum(v)
          elsewhere
            w = 0
          end where
        elsewhere (w < -4) outer
          w = -w
        elsewhere outer
          w = w * 100 + maxval(w)
        end where outer
        s = 0
        where (transpose(w) > 10) s = transpose(w)
        do i = 1, 30
          u(i) = i * i - 20 * j
        end do
        l = u > 0
        where (l)
          l = .false.
          u = u - 1
        elsewhere
          u(30:1:-1) = 5
        end where
        where (u(1:29) > 100) u(1:29) = u(1:29) + 1000
        q = [1.0, 2.0, 3.0] * j
        where (q > 10) q = 10 + 0.5 * (q - 10)
        r(j) = sum(v) + sum(w) + sum(u) + count(l) + nint(4 * sum(q)) + sum(s)
        where (p(:, j)%x > p(:, j)%y)
          p(:, j)%x = p(:, j)%y
          p(:, j)%y = 1
        elsewhere
          p(:, j)%y = p(:, j)%x + a(1, j)
        end where
        where (a(:40, j) > 5)
          a(:40, j) = a(:40, j) - 3
          a(3:42, j) = a(3:42, j) + 1
        end where
      end block
    end do
  end subroutine small
  subroutine functions(a)
    integer, intent(inout) :: a(:, :)
    integer :: j
    do concurrent (j = 1:N)
      where (other(1, j) + a(:, j) > 9) a(:, j) = other(2, j) + a(:, j)
    end do
    do concurrent (j = 1:N)
      block
        integer :: k(50), i
        do i = 1, 50
          k(i) = 51 - i
        end do
        where (seen(:, j) > 2) seen(:, j) = seen(:, j) + k
      end block
    end do
  end subroutine functions
end module m
program x94_gpu
  use m
  implicit none
  integer :: a(50, N), b(50, N), i, j, r(N)
  real :: c(50, N)
  type(p_t) :: p(60, N)
  do j = 1, N
    do i = 1, 50
      a(i, j) = mod(i * i * j, 97) - 40
      b(i, j) = mod(i * j, 13)
      c(i, j) = mod(i + j, 11)
    end do
    do i = 1, 60
      p(i, j)%x = mod(i * j, 17)
      p(i, j)%y = mod(i * j, 19)
    end do
  end do
  do i = 1, 3
    call columns(a, b, c, i)
    print '(a,(12i6))', 'columns ', sum(a, dim=1)
    print '(a,(12i6))', '        ', sum(b, dim=1)
    print '(a,(12f8.2))', '        ', c(:, 6)
  end do
  call small(a, p, r)
  print '(a,(10i7))', 'small   ', r
  print '(a,(12i6))', '        ', sum(a, dim=1)
  print '(a,(12f8.2))', '        ', (sum(p(:, j)%x), sum(p(:, j)%y), j = 1, N)
  call functions(a)
  print '(a,(12i6))', 'function', sum(a, dim=1), sum(seen, dim=1)
end program x94_gpu
