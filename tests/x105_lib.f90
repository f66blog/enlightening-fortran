! x105: cshift, eoshift, reshape, pack, unpack, maxloc, findloc and the like
program x105_lib
  implicit none
  integer, parameter :: i8 = selected_int_kind(18)
  integer :: a(6) = [1, 2, 3, 4, 5, 6], b(2, 3), k = 2
  integer(i8) :: s = 3
  real(8) :: x(5) = [3, 1, 4, 1, 5]
  b = reshape(a, [2, 3])
  write(*,*) cshift(a, 1), cshift(a, k), cshift(a, s), cshift(b, 1, dim=2), cshift(b, shift=-1, dim=1)
  write(*,*) eoshift(a, 2), eoshift(a, -k, boundary=9), eoshift(b, 1, dim=2)
  write(*,*) reshape(a(1:3), [2, 3], pad=[0]), reshape(a, [3, 2], order=[2, 1]), reshape([1, 2], [int(s)], pad=[7, 8])
  write(*,*) pack(a, a > 3, [0, 0, 0, 0]), unpack([10, 20, 30], a > 3, a), unpack([1, 2, 3, 4, 5, 6], b > 0, 0)
  write(*,*) maxloc(x), minloc(x, back=.true.), maxloc(x, dim=1), findloc(x, 1.0d0), findloc(x, 1.0d0, back=.true.), &
    findloc(x, 1.0d0, dim=1), maxloc(b), maxloc(b, dim=1), findloc(b, 4), findloc(b, 5, dim=2)
  write(*,*) maxloc(x, kind=i8), maxloc(x, dim=1, kind=i8), findloc(x, 5.0d0, dim=1, kind=i8), count(b > 2, dim=2, kind=i8)
  write(*,*) parity(a > 3), iall(a), iany(a), iparity(a), norm2(x), any(a > 5), size(b, dim=k), ubound(b, dim=k)
end program x105_lib
