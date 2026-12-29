! an argument changes the subscripts of another one: the place was found before the call
module m
  implicit none
  type :: p_t
    integer :: a(6)
    integer :: k
  end type p_t
contains
  pure subroutine s(k, e)
    integer, intent(inout) :: k
    integer, intent(inout) :: e(2)
    e = e + 10 * k
    k = k + 2
  end subroutine s
  pure subroutine s1(k, e)
    integer, intent(inout) :: k
    integer, intent(inout) :: e
    e = e + 10 * k
    k = k + 2
  end subroutine s1
  pure subroutine so(k, o)
    integer, intent(inout) :: k
    type(p_t), intent(inout) :: o
    o%k = o%k + 10 * k
    k = k + 1
  end subroutine so
  pure subroutine sr(e, k)
    integer, intent(inout) :: e(2)
    integer, intent(inout) :: k
    call s(k, e)
  end subroutine sr
end module m
program x91_gpu
  use m
  implicit none
  integer, parameter :: N = 4
  integer :: i, w(6, N), x(6, N), y(6, N), z(6, N), u(6, N), v(6, N)
  type(p_t) :: o(3, N), q(N)
  w = 1; x = 1; y = 1; z = 1; u = 1; v = 1
  do i = 1, N
    q(i) = p_t(1, 1)
    o(1, i) = p_t(1, 1); o(2, i) = p_t(1, 1); o(3, i) = p_t(1, 1)
  end do
  do concurrent (i = 1:N)
    block
      integer :: h, l(6)
      h = 2
      call s(h, w(h:h+1, i))
      h = 2
      call s1(h, x(h, i))
      h = 2
      call sr(y(h:h+1, i), h)
      h = 1
      call s(h, z(h:h+2:2, i))
      h = 2
      l = 1
      call s(h, l(h:h+1))
      u(:, i) = l
      h = 2
      call s(h, q(i)%a(h:h+1))
      h = 1
      call so(h, o(h, i))
      h = 1
      call s(h, o(h, i)%a(1:2))
      h = 2
      l = 1
      call s1(h, l(h))
      v(:, i) = l
    end block
  end do
  print '(a,24(1x,i0))', 'section  ', w
  print '(a,24(1x,i0))', 'element  ', x
  print '(a,24(1x,i0))', 'reversed ', y
  print '(a,24(1x,i0))', 'step     ', z
  print '(a,24(1x,i0))', 'local    ', u
  print '(a,24(1x,i0))', 'component', (q(i)%a, i = 1, N)
  print '(a,24(1x,i0))', 'object   ', o%k
  print '(a,48(1x,i0))', 'obj. arr.', (o(1, i)%a, o(3, i)%a, i = 1, N)
  print '(a,24(1x,i0))', 'local el.', v
end program x91_gpu
