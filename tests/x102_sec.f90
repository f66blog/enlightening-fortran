! x102: outside arrays that are changed by sections in do concurrent (options -gpu, -parallel)
program x102_sec
  implicit none
  integer, parameter :: n = 300
  type t
    integer :: v(4), w
  end type
  type(t) :: o(n)
  integer :: i, j, a(n,n), b(n), s(n), r(n), q(2*n), tt(n), lo(n), hi(n)
  a = 0; s = 0; r = 0; q = 0; b = 0
  do concurrent (i = 1:n)
    a(1:i,i) = i
  end do
  print *, sum(a)
  do concurrent (i = 1:n)
    a(:,i) = i + 1
  end do
  print *, sum(a)
  do concurrent (i = 1:n)
    q(2*i-1:2*i) = i
  end do
  print *, sum(q), q(2*n)
  do concurrent (i = 1:n)
    o(i)%v(:) = i
    o(i)%v(2:3) = 2*i
    o(i)%w = 1
  end do
  j = 0
  do i = 1, n
    j = j + o(i)%v(1) + 3*o(i)%v(2) + 5*o(i)%v(3) + 7*o(i)%v(4)
  end do
  print *, j, sum(o%w)
  lo = [(i, i = 1, n)]; hi = lo
  do concurrent (i = 1:n)
    q(lo(i):hi(i)) = 7*i
  end do
  print *, sum(q)
  do concurrent (i = 1:n)                  ! temporary, from above
    tt(i:1:-1) = i
    r(i) = sum(tt(1:i))
  end do
  print *, sum(r)
  do concurrent (i = 1:n)                  ! temporary, lower bound left out
    tt(:i) = 2*i
    r(i) = sum(tt(:i))
  end do
  print *, sum(r)
  do concurrent (i = 1:n)                  ! temporary, where
    where (a(1:i,i) > 0) tt(1:i) = i
    r(i) = sum(tt(1:i))
  end do
  print *, sum(r)
  do concurrent (i = 1:n, j = 1:n)
    a(i,j) = i - j
  end do
  print *, sum(abs(a))
end program
