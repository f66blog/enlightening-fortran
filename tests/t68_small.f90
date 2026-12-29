! arrays with a few elements, functions with array results, matmul of several sizes
module msm
  implicit none
  type body
    real(8) :: x(3) = 0, v(3) = [1.0d0, 0.0d0, -1.0d0], m = 2, r(3,3) = 0
  end type
  real(8) :: g(3) = [1.0d0, 2.0d0, 3.0d0]
  integer :: calls = 0
  abstract interface
    function f_v(x) result(r)
      real(8), intent(in) :: x(3)
      real(8) :: r(3)
    end function
  end interface
contains
  pure function cross(a, b) result(c)
    real(8), intent(in) :: a(3), b(3)
    real(8) :: c(3)
    c = [a(2)*b(3) - a(3)*b(2), a(3)*b(1) - a(1)*b(3), a(1)*b(2) - a(2)*b(1)]
  end function
  function change_g(x) result(r)
    real(8), intent(in) :: x(3)
    real(8) :: r(0:2)
    calls = calls + 1
    g(1) = g(1) + 10
    r = x(3:1:-1) + g(1)
    r(0) = -r(0)
  end function
  function by_loop(n) result(r)
    integer, value :: n
    integer :: r(2,2)
    integer :: i
    r = 0
    do i = 1, n
      r(1,:) = r(1,:) + i
      r(:,2) = r(:,2) * 2 - r(2,1)
    end do
  end function
  subroutine rotate(a, b)
    real(8), intent(inout) :: a(3), b(3)
    a = [a(3), a(1), a(2)]
    b = a - b
  end subroutine
  function apply(f, x) result(r)
    procedure(f_v) :: f
    real(8), intent(in) :: x(3)
    real(8) :: r(3)
    r = f(x) + f(2 * x)
  end function
  recursive function power(a, n) result(r)
    integer, intent(in) :: a(2,2)
    integer, value :: n
    integer :: r(2,2)
    if (n == 0) then
      r = reshape([1, 0, 0, 1], [2, 2])
    else
      r = matmul(a, power(a, n - 1))
    end if
  end function
end module
program p
  use msm
  implicit none
  type(body) :: b(2)
  real(8) :: v(3), w(3), r(3,3), s(3,3), h(2), q(4,4)
  real(4) :: z(3)
  integer :: i, j, k, n, m(2,2), ix(3), t(3,3)
  integer, allocatable :: ia(:,:), ib(:,:), ic(:,:)
  real(8), allocatable :: da(:,:), db(:,:), dc(:,:), dd(:,:), de(:,:), v2(:)
  real(4), allocatable :: sa(:,:), sb(:,:), sc(:,:), sd(:,:)
  complex :: c(2,2)
  logical :: l(3)
  v = [1.0d0, 2.0d0, 4.0d0]
  w = cross(v, [3.0d0, 1.0d0, 2.0d0]) + v
  print *, w, cross(cross(v, w), w)
  v = v(3:1:-1)
  print *, v
  v(2:3) = v(1:2)
  print *, v
  v(1:2) = v(2:3) * v(1)
  print *, v
  g = change_g(g) + g
  print *, g, calls
  v = [g(2), sum(g), 1.0d0 * calls]
  print *, v, calls
  call rotate(v, w)
  call rotate(w, g)
  print *, v, w, g
  r = reshape([(i * 0.5d0, i = 1, 9)], [3,3])
  s = matmul(r, transpose(r)) - r
  r = matmul(r, s)
  r = transpose(r)
  print *, r
  r(2,:) = r(:,3)
  r(:,1) = matmul(r, v)
  v = matmul(v, r) / 3
  print *, r, v
  i = 2
  b(i)%x = b(i)%v * i + b(3-i)%v
  b(1)%r = r
  b(2)%r(:,i) = matmul(b(1)%r, b(2)%x)
  print *, b(2)%x, b(2)%r
  l = v > w
  where (l) v = 0
  print *, l, v, l .and. v > 0
  ix = [3, 1, 2]
  v = w(ix)
  w = merge(v, w, w > 1)
  print *, v, w, min(v, w), max(v, 0.0d0), abs(v)
  z = real(v)
  z = z / 3 + z(1)
  print *, z, nint(z), mod(ix, 2)
  print *, apply(change_g, v), calls
  m = by_loop(4)
  print *, m, power(m, 5), by_loop(0)
  m = matmul(m, by_loop(2)) + m
  print *, m
  c = reshape([(cmplx(i, -i), i = 1, 4)], [2,2])
  c = matmul(c, transpose(c)) * (0.0, 1.0)
  print *, c
  h = [1, 2]
  h = h(2) * h
  print *, h, dot_product(h, h)
  q = 0.5d0
  q(2,3) = 7
  q = matmul(q, q) + q
  print *, q
  t = spread([1,2,3], dim=1, ncopies=3)
  t = matmul(t, t)
  print *, t
  do n = 1, 60, 7                          ! numbers without rounding: all orders give the same
    do k = 1, 230, 76
      do j = 1, 9, 2
        allocate (ia(n,k), ib(k,j))
        ia = reshape([(mod(i * 7, 11) - 5, i = 1, n * k)], [n, k])
        ib = reshape([(mod(i * 5, 13) - 6, i = 1, k * j)], [k, j])
        ic = matmul(ia, ib)
        da = ia
        db = ib
        dc = matmul(da, db)
        sa = ia
        sb = ib
        sc = matmul(sa, sb)
        if (any(nint(dc) /= ic) .or. any(nint(sc) /= ic)) print *, 'wrong', n, k, j
        if (any(nint(matmul(transpose(db), transpose(da))) /= transpose(ic))) print *, 'wrong t', n, k, j
        allocate (de(2 * n, k), sd(k, 2 * j))
        de = 1
        de(::2, :) = da
        sd = 2
        sd(:, 2::2) = sb
        dd = matmul(de(::2, :), db)
        sc = matmul(sa, sd(:, 2::2))
        if (any(nint(dd) /= ic) .or. any(nint(sc) /= ic)) print *, 'wrong g', n, k, j
        deallocate (ia, ib, de, sd)
      end do
    end do
  end do

end program
