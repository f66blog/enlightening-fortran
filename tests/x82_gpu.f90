! operations with arrays on the GPU: prints the same with and without -gpu-always
module mm
  implicit none
  integer, parameter :: tab(0:3) = [3, 1, 4, 1]
contains
  pure function rot(v, k) result(r)
    real, intent(in) :: v(3)
    integer, intent(in) :: k
    real :: r(3)
    integer :: j
    r = v
    do j = 1, k
      r = [r(3), r(1), r(2)]
      if (sum(r) < 0) return
    end do
    r(1:2) = r(2:1:-1)
  end function
  pure real function norm1(v)
    real, intent(in) :: v(-1:1)
    norm1 = maxval(abs(v)) + v(0) + size(v) + lbound(v, dim=1)
  end function
  subroutine sub(a, b, n, m)
    integer, intent(in) :: n, m
    real, intent(inout) :: a(0:, :)
    real, intent(in) :: b(n)
    integer :: i, k
    do concurrent (i = 1:m, sum(a(:, i)) > 0) local(k)
      a(1:, i) = a(1:, i) + b(2:)
      k = i
      a(0, i) = sum(a(ubound(a,dim=1):1:-3, i), mask=a(ubound(a,dim=1):1:-3, i) > 5)
    end do
    print *, sum(a, dim=1)
    do concurrent (i = 1:m) local(k)
      k = i * 7
      a(k:k-3, i) = 100
      a(::7, i) = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
      a(3:1:-1, i) = rot(a(1:3, i), i) + rot(rot(b(1:3), 1), 2)
      a(5, i) = norm1(a(2:4, i)) + sum(tab(1:mod(i,4))) + sum(tab)
      a(8:6+mod(i,4)*1, i) = -1
      a(10:39, i) = spread(a(5, i), dim=1, ncopies=30) * a(10:39, i)
      a(20:, i) = min(a(20:, i), b(21:), 25.0)
      a(39:, i) = real(merge(int(a(39:, i)), 0, a(39:, i) > 3 .and. a(39:, i) < 1000)) ** 2
    end do
    print *, sum(a, dim=1)
  end subroutine
end module
program t
  use mm
  implicit none
  real :: a(41, 5), b(41)
  integer :: i
  do i = 1, 41; a(i, :) = i; b(i) = mod(i * 7, 11); end do
  a(:, 3) = -a(:, 3)
  call sub(a, b, 41, 5)
end program
