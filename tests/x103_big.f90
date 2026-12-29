! x103: indices and bounds beyond 2**31 with integer(8), also in do concurrent, forall and with -parallel
program x103_big
  implicit none
  integer, parameter :: i8 = selected_int_kind(18)
  integer(i8) :: i, j, s, n, m, lo
  integer :: k, a(0:20000), b(40, 500)
  real(8) :: x
  lo = 2147480000_i8
  n = lo + 20000
  a = 0
  do concurrent (integer(i8) :: i = lo:n)
    a(i - lo) = int(mod(i, 1000_i8))
  end do
  write(*,*) sum(a)
  s = 0
  do concurrent (integer(i8) :: i = lo:n, mod(i, 3_i8) == 0) reduce(+: s)
    s = s + i
  end do
  write(*,*) s
  s = 0
  do concurrent (integer(i8) :: i = n:lo:-7_i8) reduce(+: s)
    s = s + i
  end do
  write(*,*) s
  b = 0
  do concurrent (integer(i8) :: i = 1:40, j = 5000000001_i8:5000000500_i8, mod(i + j, 4_i8) /= 1)
    b(i, j - 5000000000_i8) = int(i * (j - 5000000000_i8))
  end do
  write(*,*) sum(b), b(3, 1), b(40, 500)
  x = 0
  m = 30000000_i8
  do concurrent (integer(i8) :: i = 1:m) reduce(+: x)
    if (mod(i, 10000000_i8) == 0) x = x + i
  end do
  write(*,*) x
  k = 0
  forall (integer(i8) :: i = lo:lo + 10, j = 1:3, i /= lo + 5) b(i - lo + 1, j) = -int(i - lo)
  write(*,*) b(1:11, 1:3), k
end program x103_big
