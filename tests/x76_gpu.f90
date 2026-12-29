module m
  implicit none
  type :: a_t
    real :: x
    integer :: k(3)
    real(8) :: d
    real :: y
  end type
  type(a_t), allocatable :: q(:)
end module
program t
  use m
  implicit none
  type(a_t) :: p(40), z(5, 7)
  integer :: i, j
  allocate(q(-3:40))
  do concurrent (i = 1:40)
    p(i)%k = 0
  end do
  do i = -3, 40
    q(i)%x = i; q(i)%k = i * [1, 2, 3]; q(i)%d = i; q(i)%y = 0.5 * i
  end do
  do concurrent (i = 1:40)
    p(i)%x = q(i)%y + q(41 - i)%x
    p(i)%y = q(i - 4)%k(2)
    p(i)%k(3) = nint(q(i)%y)
    p(i)%k(mod(i, 2) + 1) = q(i)%k(mod(i, 3) + 1)
  end do
  do concurrent (i = 1:5, j = 1:7)
    z(i, j)%y = p(i + 5 * j - 5)%x
    z(i, j)%x = q(i + j)%y
  end do
  print *, sum(p%x), sum(p%y), p(9)%k(3), sum([(sum(p(i)%k), i = 1, 40)]), p(7)%x, z(3, 4)%y, z(5, 7)%x, sum(z%y)
end program
