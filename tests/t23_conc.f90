! do concurrent without locality specifiers
module m23
  implicit none
  integer :: calls = 0
contains
  pure real function f(x)
    real, intent(in) :: x
    f = x * x + 1
  end function f
  subroutine smooth(a, b)
    real, intent(in) :: a(:, :)
    real, intent(out) :: b(:, :)
    integer :: i, j, n
    n = size(a, dim=1)
    b = 0
    do concurrent (i = 2:n-1, j = 2:size(a, dim=2)-1)
      b(i, j) = (a(i-1, j) + a(i+1, j) + a(i, j-1) + a(i, j+1)) / 4
    end do
    do concurrent (j = 1:size(a, dim=2), i = 1:n, i == 1 .or. i == n .or. j == 1 .or. j == size(a, dim=2))
      b(i, j) = a(i, j)
    end do
  end subroutine smooth
end module m23

program t23
  use m23
  implicit none
  integer, parameter :: n = 8
  integer :: i, j, k, lo, hi, step
  real :: a(n, n), b(n, n), x(20)
  integer :: p(20), q(20)
  character(len=3) :: names(4)
  do concurrent (i = 1:n, j = 1:n)
    a(i, j) = f(real(i - j))
  end do
  call smooth(a, b)
  print '(8f8.3)', b
  lo = 19
  hi = 2
  step = -3
  p = 0
  do concurrent (i = lo:hi:step)
    p(i) = i
    q(i) = -i
  end do
  print '(20i4)', p
  p = [(mod(7 * i, 20), i = 1, 20)]
  do concurrent (i = 1:20, p(i) > 10 .and. mod(i, 2) == 1)
    p(i) = 100 + p(i)
  end do
  print '(20i4)', p
  do concurrent (k = 1:4)
    names(k) = repeat(achar(64 + k), k)
    write(names(k)(3:3), '(i1)') k
  end do
  print *, names
  x = 1
  do concurrent (k = 6:20)
    x(k) = x(k) + sum(x(1:3)) * k
  end do
  print '(10f7.1)', x
  outer: do i = 1, 3
    do concurrent (j = 1:3, i /= 2)
      if (j == i) cycle
      p(j) = i * j
    end do
    if (i == 2) cycle outer
    print *, p(1:3)
  end do outer
end program t23
