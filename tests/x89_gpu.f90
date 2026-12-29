! subroutines that change parts of objects or their own subscripts: the same output with and without -gpu-always
module m
  implicit none
  type :: pair_t
    integer :: a = 0, b = 0, next = 0
    integer :: c(2) = 0
  end type pair_t
contains
  pure subroutine set_a(p, v)
    type(pair_t), intent(inout) :: p
    integer, intent(in) :: v
    p%a = v
  end subroutine set_a
  pure subroutine bump(n, x)
    integer, intent(inout) :: n, x
    n = n + 1
    x = x + 100 * n
  end subroutine bump
  pure subroutine fill(n, x)
    integer, intent(inout) :: n
    integer, intent(out) :: x(2)
    n = n + 2
    x = [n, -n]
  end subroutine fill
end module m
program x89_gpu
  use m
  implicit none
  integer, parameter :: N = 40
  type(pair_t) :: p(N), q(N), r(N)
  integer :: i, x(2, N), y(3), z(N + 4)
  do i = 1, N
    p(i) = pair_t(i, 2 * i, N + 1 - i, [3, 4])
    q(i) = pair_t(-i, -i, mod(i, N) + 1, [5, 6])
  end do
  x = 0
  z = 0
  do concurrent (i = 1:N)                    ! two iterations change different parts of the same object
    call set_a(p(p(i)%next), i)
    p(i)%b = 1000 + i
  end do
  print '(10i6)', p%a, p%b
  do concurrent (i = 1:N)
    call set_a(p(i), 7 * i)
    p(N + 1 - i)%c(2) = i
  end do
  print '(10i6)', p%a, (p(i)%c(2), i = 1, N)
  do concurrent (i = 1:N)                    ! the place of an argument is found before the call
    block
      integer :: k, w(4, 2)
      type(pair_t) :: t
      w = i
      k = 1
      call bump(k, w(k, 2))
      call fill(k, w(k:k+1, 1))
      call bump(t%next, t%c(t%next + 1))
      r(q(i)%next) = pair_t(w(1, 2), w(2, 1), q(i)%next, [w(3, 1), t%c(1)])
      x(:, i) = w(1:2, 2) + [k, t%next]
      call fill(k, x(:, i))
    end block
  end do
  print '(10i6)', r%a, r%b, r%next, (r(i)%c, i = 1, N), x
  do concurrent (i = 1:N)                    ! y is used like a local array
    call fill_y(i, y(1:2))
    z(i) = y(1) + y(2) * 2
  end do
  print '(10i6)', z
contains
  pure subroutine fill_y(k, v)
    integer, intent(in) :: k
    integer, intent(out) :: v(2)
    v = [k, k + 1]
  end subroutine fill_y
end program x89_gpu
