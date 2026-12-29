! array reductions under other names, two lower bounds that are expressions
program x98_gpu
  implicit none
  integer, parameter :: N = 500
  integer :: i, k, few(4), many(60), w(9, 2), n0, n3
  integer, pointer :: p(:)
  integer, target :: tt(4)
  few = 0
  tt = 0
  many = 0
  associate (u => few, v => many)
    do concurrent (i = 1:N) reduce(+:u, v)
      u(1 + mod(i, 4)) = u(1 + mod(i, 4)) + i
      v(1 + mod(i, 60)) = v(1 + mod(i, 60)) + 1
    end do
  end associate
  print '(8i7)', few, many(::20)
  p => tt
  do concurrent (i = 1:N) reduce(+:p)
    p(1 + mod(i, 4)) = p(1 + mod(i, 4)) + i
  end do
  print '(8i7)', tt
  n0 = 1
  n3 = 2
  w = 0
  do concurrent (i = n0 + 1:9, k = n3 - 1:0:-1)
    w(i, k + 1) = 10 * i + k
  end do
  print '(9i4)', w
end program x98_gpu
