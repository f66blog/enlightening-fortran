program c3
  implicit none
  integer :: a(4,4)=0, i, j, m=3, n=4
    do concurrent (i = 1:n) default(none) shared(a, n, m)
      do concurrent (j = 1:n, i /= m) default(none) shared(a, i)
        a(j, i) = i
      end do
    end do
    print *, a
end program
