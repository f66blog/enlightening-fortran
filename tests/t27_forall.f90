module cells
  implicit none
  type :: point
    integer :: x = 0, y = 0
    real :: w(3) = 0.0
  end type point
  type :: money
    integer :: yen = 0, sen = 0
  end type money
  interface assignment(=)
    module procedure from_int
  end interface
contains
  elemental subroutine from_int(m, i)
    type(money), intent(out) :: m
    integer, intent(in) :: i
    m%yen = i / 100
    m%sen = mod(i, 100)
  end subroutine from_int
  pure integer function square(i)
    integer, intent(in) :: i
    square = i * i
  end function square
end module cells

program t27_forall
  use cells
  implicit none
  integer, parameter :: n = 6
  integer :: a(n, n), b(n), c(n), d(n), i, j, k, v(3)
  real :: r(n), q(n, n)
  logical :: big(n)
  character(len=4) :: s(n)
  type(point) :: p(n)
  type(money) :: m(n), mm(2, 3)
  i = 77
  ! --- index dependent
  forall (i = 1:n, j = 1:n) a(i, j) = 10 * i + j
  print '(6i4)', a
  print *, 'i is', i
  forall (k = 1:n) b(k) = square(k)
  print *, b
  forall (i = 1:n, j = 1:n, i > j) a(i, j) = 0
  print '(6i4)', a
  forall (i = 1:n) a(i, i) = -a(i, i)
  print '(6i4)', a
  forall (i = n:1:-2) b(i) = 2 * b(i) + i
  print *, b
  forall (i = 1:3, b(2*i) > 20) b(2*i) = 0
  print *, b
  forall (i = 5:1) b(i) = 99
  print *, b
  ! --- several assignments: each one completely before the next
  fill: forall (i = 1:n)
    c(i) = i
    d(i) = c(n+1-i) * 10
    r(i) = real(d(i)) / 4.0
  end forall fill
  print *, c
  print *, d
  print '(6f7.2)', r
  ! --- rows, strings, components
  forall (i = 1:n) q(i, :) = r * i
  print '(6f7.1)', q
  forall (i = 1:n, mod(i, 2) == 0) q(:, i) = -q(:, i)
  print '(6f7.1)', q
  s = 'abcd'
  forall (i = 1:n) s(i)(2:3) = achar(64 + i) // achar(96 + i)
  print '(6(a, 1x))', s
  forall (i = 1:n)
    p(i)%x = i
    p(i)%y = p(i)%x * 2
    p(i)%w(2) = 0.5 * i
  end forall
  print *, p%x, p%y
  print '(6f5.1)', (p(i)%w(2), i = 1, n)
  forall (i = 1:n, k = 1:3) p(i)%w(k) = i + k * 0.25
  print '(3f7.2)', (p(i)%w, i = 1, n)
  v = [3, 1, 2]
  forall (i = 1:3) b(v(i)) = i * 100
  print *, b
  forall (i = 1:n) m(i) = i * 123
  print *, m%yen, m%sen
  if (n > 3) forall (i = 1:n) c(i) = n - i
  print *, c
  ! --- value dependent
  where (mod(b, 100) == 0) b = b / 100
  print *, b
  where (a < 0) a = -a
  print '(6i4)', a
  where (b > maxval(b) / 2) b = b - maxval(b)
  print *, b
  outer: where (a > 0)
    where (mod(a, 2) == 0)
      a = a / 2
    elsewhere (a > 50)
      a = 1000
    elsewhere
      a = a + 1
    end where
  elsewhere outer
    a = -1
  end where outer
  print '(6i6)', a
  b = [1, 2, 3, 4, 5, 6]
  big = b > 3
  where (big)
    m = b * 1001
    where (b == 5) c = 55
    c = c + 1
  elsewhere
    m = -1
    r = 0.0
  end where
  print *, m%yen, m%sen
  print *, c
  print '(6f7.2)', r
  mm = 0
  where (reshape([1, 2, 3, 4, 5, 6], [2, 3]) > 2) mm = reshape([1, 2, 3, 4, 5, 6], [2, 3]) * 150
  print *, mm%yen, mm%sen
  if (n > 3) where (b > 4) b = 0
  print *, b
contains
end program t27_forall
