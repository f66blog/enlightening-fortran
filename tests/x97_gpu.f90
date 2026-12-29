! where: changes under other names and in functions; found by random tests
module mm
  implicit none
  integer :: g(50) = 1
  integer, target :: t(50)
contains
  pure integer function rd(k)
    integer, intent(in) :: k
    rd = g(k) + g(7)
  end function
end module
program x97_gpu
  use mm
  implicit none
  integer, pointer :: q(:)
  integer :: b(50, 4), i, a(50, 4), m
  b = 0; t = 2; q => t; a = 0
  do concurrent (i = 1:4)
    a(:, i) = i
  end do
  do concurrent (i = 1:1)
    where (a(:, i) > 0)
      q(:) = a(:, i) * 5
      b(:, i) = sum(t) + a(:, i)
    end where
  end do
  print *, sum(b), t(3)
  b = 0
  do concurrent (i = 1:1)
    where (a(:, i) > 0)
      g(:) = i * 10
      b(:, i) = rd(3) + a(:, i)
    end where
  end do
  print *, sum(b), g(3)
  b = 0; g = 1
  do concurrent (i = 1:1)
    where (a(:, i) > 0)
      g(i:49+i) = i * 10
      b(:, i) = rd(3) + a(:, i)
    end where
  end do
  print *, sum(b), g(3)
  t = 2
  do concurrent (i = 1:2)
    where (a(1:25, i) > 0)
      q(25*i-24:25*i) = a(1:25, i) * 5
      b(1:25, i) = sum(t(25*i-24:25*i)) + a(1:25, i)
    end where
  end do
  print *, sum(b), t(3)
  g = 1; b = 0
  do concurrent (i = 1:50)          ! one iteration: its own elements
    if (i <= 1) then
    where (a(1:40, i) > 0)
      g(i:i+39) = 10
      b(1:40, i) = rd(i) + a(1:40, i)
    end where
    end if
  end do
  print *, sum(b), g(3)
end program x97_gpu
