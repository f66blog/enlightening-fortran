! operations with arrays on the GPU: prints the same with and without -gpu-always
module mm
  implicit none
contains
  pure real function first22(m)
    real, intent(in) :: m(2, 2)
    first22 = m(1,1) + 10*m(2,1) + 100*m(1,2) + 1000*m(2,2)
  end function
end module
program t
  use mm
  implicit none
  real, allocatable :: w(:,:)
  real :: r(3), v(6), u(4,4)
  integer :: i, n
  n = 4
  allocate(w(n,n))
  do i = 1, 16; w(mod(i-1,4)+1, (i-1)/4+1) = i; end do
  u = w
  do concurrent (i = 1:3)
    u(:,i) = w(:,i)
    r(i) = sum(w) * 0 + first22(w) * i
  end do
  print *, r
  do concurrent (i = 1:3)
    r(i) = sum(w(1:n-i+1,:)) * 0 + first22(w(1:n-i+1,:)) * i
  end do
  print *, r
end program
