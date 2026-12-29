! constant expressions with components of constants (gfortran 13 crashes); expected output at the end
module mk
  implicit none
  type p2
    integer :: x = 1, y = 2
    real(8) :: r(2) = [1.5d0, 2.5d0]
    character(len=3) :: s = 'abc'
  end type
  type q2
    type(p2) :: a(2), b
    logical :: l = .true.
    complex :: z = (1.0, 2.0)
    integer(8) :: big = 2_8**40
  end type
  integer :: j
  type(p2), parameter :: tp(3) = [p2(1,2), p2(3,4), p2(s='xyz')], t1 = tp(2)
  type(q2), parameter :: q = q2(b=p2(7)), aa(2) = [q2 :: q, q2(a=tp(2:3), b=t1, l=.false.)]
  integer, parameter :: a = t1%y, b(3) = tp%x, c = tp(3)%y, d = sum(tp%x), e = q%b%x, f(2) = q%a%y, g(2) = aa%b%y, h = aa(2)%a(2)%x
  real(8), parameter :: r(2) = tp(1)%r, r2 = tp(1)%r(2)
  character(len=*), parameter :: s = tp(3)%s, s2(3) = tp%s, s3 = tp(3)%s(2:3)
  logical, parameter :: l(2) = aa%l
  complex, parameter :: z = q%z
  real, parameter :: im = q%z%im, re(2) = aa%z%re
  integer(8), parameter :: big = q%big
  integer :: w(t1%y, size(tp))
end module
program p
  use mk
  implicit none
  print *, a, b, c, d
  print *, e, f, g, h
  print *, r, r2
  print *, s, s2, s3, l, z
  print *, im, re, big, shape(w)
  print *, [(tp(j)%x, j=1,3)]
end program
! expected:
!           4           1           3           1           2           5
!           7           2           2           2           4           1
!   1.5000000000000000        2.5000000000000000        2.5000000000000000     
! xyzabcabcxyzyz T F             (1.00000000,2.00000000)
!   2.00000000       1.00000000       1.00000000            1099511627776           4           3
!           1           3           1
