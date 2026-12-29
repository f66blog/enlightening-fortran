! a mask made with cycle and two loops that read the same array: must print 63.0 and 6400.0
program t
  implicit none
  integer :: i, n0, j
  real :: a(50, 64), b(50, 64), r(64)
  real, allocatable :: al(:, :)
  allocate(al(50, 64))
  n0 = 0
  b = 1.5
  a = 1
  al = 2
  r = 0
  do concurrent (i = 1:64)
    block
      real :: d(40); integer :: j
      if (mod(i, 3) == 1) cycle
      do j = 1, 40; d(j) = b(j, i); end do
      do j = 1, n0; al(18 + j, i) = b(7 + j, i); end do
      r(i) = d(40)
    end block
  end do
  print "(2f10.1)", sum(r), sum(al)
end program t
