! value arguments in vectorised calls
module m
 implicit none
contains
 pure real(8) function f(x, a, k)
  real(8), value :: x
  real(8), value :: a
  integer, value :: k
  if (x > a) x = a
  x = x*x + a
  if (k > 2) x = -x
  a = a + 1
  f = x * a
 end function
 pure real(8) function g(x, l)
  real(8), value :: x
  logical, value :: l
  x = x + 1
  if (l) x = sqrt(x)
  g = f(x, x, 3) + x
 end function
 pure real(4) function h(x, y)
  real(4), value :: x, y
  y = y * x
  x = y - x
  h = x + y
 end function
end module
program p
 use m
 implicit none
 real(8) :: a(101), b(101)
 real(4) :: c(37), d(37)
 integer :: i
 do i = 1, 101
  a(i) = 0.37d0 * i
 end do
 do i = 1, 101
  b(i) = f(a(i), 10.0d0, 2)
 end do
 print *, sum(b), b(::17)
 do i = 1, 101
  b(i) = f(a(i), b(i), 3) + g(a(i), .true.) + a(i)
 end do
 print *, sum(b), b(::17)
 do i = 1, 101
  a(i) = g(a(i), .false.)
 end do
 print *, sum(a), a(::17)
 c = [(i * 0.25, i = 1, 37)]
 do i = 1, 37
  d(i) = h(c(i), 2.0) + h(1.5, c(i))
 end do
 print *, d(::5)
end program
