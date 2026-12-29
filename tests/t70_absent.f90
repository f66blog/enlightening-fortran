! an absent argument is passed on by a procedure that is translated in place
module m
 implicit none
contains
 integer function g(a, mask) result(k)
  integer, intent(in) :: a(:)
  logical, intent(in), optional :: mask(:)
  integer :: i
  character(len=2) :: c
  c = 'ab'
  k = 0
  if (present(mask)) k = 100
  if (c == 'ab') k = k + sum(a)
 end function
 subroutine h(a, r, mask)
  integer, intent(in) :: a(:)
  integer, intent(out) :: r
  logical, intent(in), optional :: mask(:)
  r = g(a, mask)
 end subroutine
end module
program p
 use m
 implicit none
 integer :: v(3) = [3, 1, 4], i, r
 do i = 1, 2
  call h(v, r)
  print *, r
 end do
end program
