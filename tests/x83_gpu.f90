! operations with arrays on the GPU: prints the same with and without -gpu-always
module mm
  implicit none
  integer, parameter :: n = 50
  real :: g(n, 8) = 1
  integer :: h(n, 8) = 1
contains
  elemental real function prev(k, i)
    integer, intent(in) :: k, i
    prev = 1
    if (k > 1) prev = g(k-1, i) + 1
  end function
end module
program t
  use mm
  implicit none
  integer :: i, j
  do i = 1, 8; do j = 1, n; g(j,i) = j; end do; end do
  do concurrent (i = 1:8)
    g(:, i) = prev([(j, j=1,n)], i)
  end do
  print *, sum(g), g(50,1)
  do j = 1, n; h(j,:) = j; end do
  do i = 1, 8; do j = 1, n; g(j,i) = j; end do; end do
  do concurrent (i = 1:8)
    g(:, i) = prev(h(:, i), i)
  end do
  print *, sum(g), g(50,1)
  do concurrent (i = 1:8)
    g(3:n, i) = g(3:n, i) + prev(h(3:n, i), i)
  end do
  print *, sum(g), g(50,1)
end program
