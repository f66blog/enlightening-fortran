program big
  implicit none
  integer, parameter :: i8 = selected_int_kind(18)
  real(8), allocatable :: x(:)
  integer(i8) :: n, k(1)
  n = 200000000_i8                         ! 1.6 GB; with 24 GB of memory and more also 2500000000_i8 (20 GB)
  allocate (x(n))
  do concurrent (integer(i8) :: i = 1:n)
    x(i) = real(i, kind=8)
  end do
  write (*, *) size(x, kind=i8), maxloc(x, kind=i8), sum(x)
  k = shape(x, kind=i8)
  write (*, *) k, lbound(x, kind=i8), minloc(x, kind=i8), findloc(x, 77.0d0, kind=i8), count(x > 5, kind=i8)
end program big
