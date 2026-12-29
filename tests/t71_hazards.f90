! hazards for small arrays and copied arguments
module h
  implicit none
  integer :: state = 0
  type t
    real(8) :: p(2,2) = 1
    integer :: id(4) = 0
  end type
contains
  integer function nextv()
    state = state + 1
    nextv = state
  end function
  function pair() result(r)
    integer :: r(2)
    r = [nextv(), nextv()]
  end function
  subroutine alias(a, k)
    integer, intent(inout) :: a(:)
    integer, intent(in) :: k
    a(1) = 100
    print *, k, a
  end subroutine
  integer function twice(k)
    integer, intent(in) :: k
    twice = 2 * k
  end function
  recursive function deep(n) result(r)
    integer, intent(in) :: n
    integer :: r(3), s(3)
    if (n == 0) then
      r = [1, 2, 3]
    else
      s = deep(n - 1)
      r = s(3:1:-1) + deep(n - 1) * n
    end if
  end function
  function logic(a) result(r)
    integer, intent(in) :: a(3)
    logical :: r(3)
    r = a > 1 .and. [.true., .false., .true.]
  end function
  function cube() result(r)
    complex(8) :: r(2,1,2)
    r(:,1,1) = [(1.0d0, 2.0d0), (3.0d0, -1.0d0)]
    r(:,1,2) = conjg(r(:,1,1)) * r(1,1,1)
  end function
end module
program p
  use h
  implicit none
  integer :: a(4), b(4), i, k, m(2,3), n(3,2), u(3)
  integer, target :: tt(3) = [1, 2, 3]
  integer, pointer :: q(:)
  type(t) :: x, y(3)
  logical :: l(3)
  real(8) :: r(3), s(3)
  a = [nextv(), nextv(), nextv(), nextv()]
  print *, a
  a(1:2) = pair() + pair() * 10
  print *, a, state
  a = [a(2), a(1), a(4), a(3)]
  print *, a
  a([1, 3]) = a([2, 4])
  print *, a
  a = a(1)
  print *, a
  a = [1, 2, 3, 4]
  a = a * a(2)
  a(2:4) = a(1:3)
  a(1:3) = a(2:4) + a(1)
  print *, a
  call alias(a, state)
  do i = 1, 3
    k = i
    b(i) = twice(k) + twice(i)
    k = k + 1
    u(i) = twice(k)
  end do
  print *, b(1:3), u, k, i
  u = deep(4)
  print *, u, logic(u), logic([3, 3, 0])
  l = logic(u) .neqv. .true.
  print *, l
  m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
  n = transpose(m)
  print *, n
  m(:, 2:3) = m(:, 1:2)
  print *, m
  m(1, :) = m(1, 3:1:-1)
  print *, m
  do i = 1, 2
    m(i, :) = m(3-i, :) + i
    n(:, i) = m(i, :) * n(:, 3-i)
  end do
  print *, m, n
  q => tt
  tt = q(3:1:-1)
  print *, tt
  tt(2:3) = q(1:2)
  print *, tt
  x%p = x%p + reshape([1, 2, 3, 4], [2, 2])
  x%id = [(i, i = 1, 4)]
  y(2) = x
  y(3)%p(:, 1) = y(2)%p(2, :)
  y(3)%id(2:) = y(2)%id(:3) * x%id(4)
  print *, y(3)%p, y(3)%id
  r = [1.0d0, 2.0d0, 3.0d0]
  s = r / r(3) + sum(r)
  r = r / r(3)
  print *, r, s, cube()
  r = merge(r, s, [.true., .false., .true.])
  where (r > 1) s = r
  print *, r, s, max(r, s), sqrt(r)
  r(:2) = r(2:) * 2
  r(3:1:-2) = r(1:3:2)
  print *, r
end program
