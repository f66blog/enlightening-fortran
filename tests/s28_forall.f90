! what gfortran 13 does not accept: typed index of forall, simple procedures
module m28
  implicit none
  integer :: a(8) = [1, 2, 3, 4, 5, 6, 7, 8]
  type :: cell
    integer :: v = 0
  end type cell
  interface assignment(=)
    module procedure put
  end interface
contains
  elemental simple subroutine put(c, i)
    type(cell), intent(out) :: c
    integer, intent(in) :: i
    c%v = 2 * i
  end subroutine put
  simple integer function tri(i)
    integer, intent(in) :: i
    tri = i * (i + 1) / 2
  end function tri
end module m28

program s28
  use m28
  implicit none
  type(cell) :: c(8)
  integer :: m(3, 4), i
  i = 5
  forall (integer :: i = 1:8, mod(i, 2) == 0) a(i) = a(i) + tri(i)
  if (any(a /= [1, 5, 3, 14, 5, 27, 7, 44]) .or. i /= 5) print *, 'wrong: 1', a
  rows: forall (integer :: r = 1:3)
    m(r, :) = tri(r)
    m(r, r) = -r
    m(r, r + 1) = m(r, r + 1) + 100
  end forall rows
  if (any(m /= reshape([-1, 3, 6, 101, -2, 6, 1, 103, -3, 1, 3, 106], [3, 4]))) print *, 'wrong: 2', m
  forall (integer :: k = 1:8) c(k) = a(k)
  if (any(c%v /= 2 * a)) print *, 'wrong: 3', c%v
  where (a > 10) c = 0
  if (sum(c%v) /= 42) print *, 'wrong: 4', c%v
  print *, 'all ok'
end program s28
