! transfer, findloc, aint, anint, hexadecimal constants, named constants in constructors, arguments
program t19
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none
  type :: pair
    integer :: a = 0
    real :: b = 0
  end type pair
  integer, parameter :: low(3) = [1, 2, 3], high(2) = [10, 20], both(6) = [low, 99, high]
  character(len=3), parameter :: d1(2) = ['mon', 'tue'], d2(2) = [character(len=3) :: 'we', 'th'], days(4) = [d1, d2]
  character(len=2), parameter :: packed(3) = ['ab', 'cd', 'ef']
  integer, parameter :: smallest = -2147483647 - 1
  integer :: i, w(2), n, status
  integer, allocatable :: words(:)
  real(real64) :: x
  real :: r
  character(len=8) :: s
  character(len=:), allocatable :: t
  character(len=1) :: bytes(8)
  type(pair) :: p, q(2)
  logical :: flags(5)

  print *, both, days, packed, smallest
  x = -1.5_real64
  w = transfer(x, w)
  print '(2z9.8)', w
  print *, transfer(w, x), transfer(1.0, 1), transfer(1065353216, 1.0)
  s = 'ABCDEFGH'
  words = transfer(s, [0])
  print '(i0,2(1x,z8.8))', size(words), words
  print *, transfer(words, s), '|', transfer([72, 105], 'abcd') == 'H' // achar(0) // achar(0) // achar(0)
  words = transfer('ABCDEFGHIJ', words, size=2)
  print *, size(words), transfer(words, 'xxxxxxxx')
  bytes = transfer(s, bytes)
  print '(8(a,1x))', bytes
  words = transfer([1.0, 2.0, 3.0], words)
  print *, words
  q = transfer([1, 1065353216, 2, 1073741824], q)
  print *, q
  p = q(2)
  print *, transfer(p, [0]), size(transfer([1.0_real64, 2.0_real64, 3.0_real64], w))
  t = transfer(1684234849, 'four')
  print *, t, len(t)

  print *, findloc([3, 5, 7, 5], 5), findloc([3, 5, 7, 5], 5, dim=1), findloc([3, 5, 7, 5], 5, dim=1, back=.true.)
  print *, findloc(days, 'th', dim=1), findloc(days, 'sun', dim=1), findloc([1.5, 2.5], 2.5, dim=1)
  flags = [(mod(i, 3) == 0, i = 1, 5)]
  print *, findloc(flags, .true., dim=1), findloc([1, 2, 1, 2], 2, dim=1, mask=[.true., .false., .true., .true.])

  do i = -5, 5
    r = i * 0.5
    print *, aint(r), anint(r), aint(r * 1.0e9_real64), anint(i * 0.3_real64)
  end do
  print *, aint(2.7), anint(-2.5_real64), anint(0.49999999999999994_real64), anint(4503599627370497.0_real64)

  print *, int(z'FF'), int(z'7fffffff'), int(o'17'), int(b'1010'), iand(255, int(z'0F0')), ior(int(z'F000'), 1)

  print *, command_argument_count()
  call get_command_argument(1, s, n, status)
  print *, '[', s, ']', n, status > 0
  call get_command_argument(number=0, length=n)
  print *, n > 0
  if (i > 100) stop 3, quiet=.true.
  if (i > 100) stop 'message', quiet=.false.
  stop 0, quiet=.true.
end program t19
