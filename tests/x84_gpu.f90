! operations with arrays on the GPU: prints the same with and without -gpu-always
program t
  implicit none
  integer :: i, k, r(20)
  real :: x(20), u(100), v(100), c(100, 20)
  integer :: b(60)
  x = 1; u = [(i, i=1,100)] ; v = 0
  do concurrent (i = 1:20) local(k)
    k = i * 1000
    r(i) = 0
    if (k <= 10 .and. sum(x(1:k)) > 3) r(i) = 1
  end do
  print *, r
  do concurrent (i = 1:20) local_init(u) local(v)
    v = u(100:1:-1)
    u(1:99) = v(2:100) + i
    c(:, i) = u
  end do
  print *, sum(c), u(1), v(1)
  do concurrent (i = 1:20)          ! b(1:3) is a temporary outside of the loop
    k = 1
    do while (k <= 3)
      b(k) = i
      k = k + 1
    end do
    r(i) = b(1) + b(3)
  end do
  print *, r
end program
