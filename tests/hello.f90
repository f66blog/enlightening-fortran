program hello
  implicit none
  integer :: i
  real(8) :: x
  print *, 'Hello from 32-bit Fortran'
  do i = 1, 3
    x = sqrt(real(i, kind=8))
    print *, i, x, real(x)
  end do
end program hello
