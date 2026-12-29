! x101: scalars outside of do concurrent that only some iterations set (options -gpu, -parallel)
program x101_set
  implicit none
  integer, parameter :: n = 20000
  integer :: i, j, m, k1, k2, k3, k4, k5, k6, k7, k8, a(n), b(n), c(4,n), d(n), e(n)
  k1 = -1; k2 = -1; k3 = -1; k4 = -1; k5 = -1; k6 = -1; k7 = -1; k8 = -1
  a = [(mod(i*7, 13), i = 1, n)]
  m = 3
  ! 1: loop with exit, value set after the loop: always
  do concurrent (i = 1:n)
    do j = 1, 5
      if (j > a(i)) exit
    end do
    k1 = j + a(i)
    b(i) = k1
  end do
  print *, sum(b)
  ! 2: constant loop, always executed
  do concurrent (i = 1:n)
    do j = 1, 5
      k2 = j*a(i)
      c(1+mod(j,4), i) = k2
    end do
  end do
  print *, sum(c(1:3,:))
  ! 3: downward constant loop without iteration
  do concurrent (i = 1:n)
    do j = 1, 5, -1
      k3 = j + a(i)
    end do
    b(i) = i
  end do
  print *, sum(b), k3
  ! 4: downward with iterations, step -2
  do concurrent (i = 1:n)
    do j = 5, 1, -2
      k4 = j + a(i)
      d(i) = k4
    end do
  end do
  print *, sum(d)
  ! 5: variable bound, value needed later
  do concurrent (i = 1:n)
    do j = i, 1 - n + n*(i/n)*m
      k5 = i
      if (j >= i) exit
    end do
    b(i) = 2
  end do
  print *, sum(b), k5
  ! 6: cycle of the construct inside an inner loop's if
  outer: do concurrent (i = 1:n)
    do j = 1, 3
      if (i /= 77) cycle outer
    end do
    k6 = i
  end do outer
  print *, k6
  ! 7: value behind cycle within inner loop
  do concurrent (i = 1:n)
    do j = 1, 3
      if (i /= 99) cycle
      k7 = i + j
    end do
  end do
  print *, k7
  ! 8: infinite loop with exit first
  do concurrent (i = 1:n)
    do
      if (i /= 12345) exit
      k8 = i
      exit
    end do
    e(i) = i
  end do
  print *, k8, sum(e)
end program
