! x106: cshift and eoshift with an array of shifts, integer(4) and integer(8)
program x106_shift
  implicit none
  integer :: a(3,2) = reshape([1,2,3,4,5,6],[3,2])
  print '(12i4)', cshift(a, [1, -1], dim=1)
  print '(12i4)', cshift(a, [1, 0, 1], dim=2)
  print "(12i4)", cshift(a, [1_8, 2_8])
  print "(12i4)", cshift(a, -7_8, dim=2)
  print "(12i4)", eoshift(a, [1, -1], dim=1), eoshift(a, [1, 0, 1], 9, dim=2), eoshift(a, [1_8, 0_8], boundary=7)
end program
