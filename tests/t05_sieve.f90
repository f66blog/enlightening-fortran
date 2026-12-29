program t05
  implicit none
  integer, parameter :: n = 200000
  logical :: comp(n)
  integer :: i, j, cnt
  comp = .false.
  cnt = 0
  do i = 2, n
    if (comp(i)) cycle
    cnt = cnt + 1
    if (i > 446) cycle
    do j = i*i, n, i
      comp(j) = .true.
    end do
  end do
  print *, 'primes below', n, ':', cnt
  write (*,*) "it's", ' "quoted"', 'cont&
    &inued', & ! comment
    1 .eq. 1, 1.e0, .5, 3.
  write(*,*)
  IF (cnt > 5) PRINT *, 'Mixed Case'; print *, 'second'
end program t05
