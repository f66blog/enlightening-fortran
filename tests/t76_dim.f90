! t76: the keyword dim, also with a value that is not constant, and bounds of sections and expressions
program t76_dim
  implicit none
  integer :: a(5) = [3, 1, 2, 5, 4], b(2,3) = reshape([1, 5, 3, 4, 2, 6], [2, 3]), t(2,2,3), k, i, j
  integer(8) :: m(2,3)
  real :: x(2,3)
  real(8) :: y(3,2)
  complex :: z(2,2)
  logical :: l(2,3), q(2,2,3)
  integer, allocatable :: e(:,:)
  t = reshape([(i, i = 1, 12)], [2, 2, 3])
  l = b > 3
  q = mod(t, 3) == 0
  m = b * 3000000000_8
  x = b / 4.0
  y = transpose(real(b, kind=8)) / 3
  z = reshape([(1, 2), (3, 4), (5, 6), (7, 8)], [2, 2])
  do k = 1, 2
    print *, sum(b, dim=k), product(b, dim=k), maxval(b, dim=k), minval(b, dim=k)
    print *, sum(b, dim=k, mask=l), product(b, mask=l, dim=k), sum(m, dim=k), maxval(m, dim=k)
    print '(12f8.3)', sum(x, dim=k), maxval(x, dim=k, mask=x < 1), product(y, dim=k), minval(y, dim=k), sum(z, dim=k)
    print *, count(l, dim=k), any(l, dim=k), all(l, dim=k), count(b > 2, dim=k), maxloc(b, dim=k), findloc(b, 4, dim=k)
    print *, size(b, dim=k), ubound(b, dim=k), lbound(b, dim=k), size(m, dim=k, kind=8), ubound(b(:,2:3), dim=k)
    print *, cshift(b, 1, dim=k), sum(b * 2, dim=3-k), eoshift(b, shift=1, boundary=9, dim=k)
  end do
  do k = 1, 3
    print *, sum(t, dim=k), maxval(t, dim=k), minval(t, dim=k, mask=t > 3)
    print *, count(q, dim=k), any(q, dim=k), all(q, dim=k)
  end do
  print *, spread(a, dim=1, ncopies=2), spread(ncopies=2, source=a, dim=2), spread(7, dim=1, ncopies=3)
  ! bounds
  allocate(e(-2:3, 0:4), source=1)
  i = 2
  j = 4
  print *, lbound(e), ubound(e), lbound(e(:,:)), ubound(e(:,:)), lbound((e)), ubound((e)), ubound(e(-2:i:2, j:))
  print *, ubound(e(i:, 3), dim=1), ubound(e(:, i:j), dim=2), lbound(e(0:, :), dim=1), ubound(e + 1, dim=1), ubound(e(3:2, :))
  print *, ubound(a(i:j)), ubound(a([1, 3, i]), dim=1), ubound(pack(a, a > 2), dim=1), ubound(ones(j), dim=1), &
    shape(e(:, i:j)), size(e(i:, :), dim=1)
  print *, ubound(e(:, i:j), kind=8), ubound(e, dim=2, kind=8), lbound(-b, kind=8), len('abc', kind=8), index('abc', 'c', kind=8)
contains
  pure function ones(n) result(r)
    integer, intent(in) :: n
    integer :: r(n)
    r = 1
  end function ones
end program t76_dim
