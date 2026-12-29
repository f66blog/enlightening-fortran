! internal files and input: list-directed and formatted
module formatting
  implicit none
contains
  function str(i) result(r)              ! used inside other I/O statements
    integer, intent(in) :: i
    character(len=:), allocatable :: r
    character(len=20) :: buf
    write(buf, '(i0)') i
    r = trim(buf)
  end function str
  pure integer function parse(s)
    character(len=*), intent(in) :: s
    integer :: ios
    read(s, *, iostat=ios) parse
    if (ios /= 0) parse = -1
  end function parse
end module formatting

program t17
  use, intrinsic :: iso_fortran_env, only: real64, iostat_end, iostat_eor
  use formatting
  implicit none
  type :: point
    integer :: id = 0
    real(real64) :: x(2) = 0
    character(len=4) :: tag = '-'
  end type point
  type(point) :: p, q(2)
  character(len=80) :: line, lines(4)
  character(len=10) :: a, b, words(4)
  character(len=:), allocatable :: s
  integer :: i, j, k, ios, v(6), m(2,3), n
  real :: r, rv(4)
  real(real64) :: d, dv(5)
  character(len=30) :: t
  logical :: l1, l2, l3
  character(len=30), parameter :: num(28) = [character(len=30) :: '1', '-2.5', '+3.', '.25', '1e3', '1.5d-3', &
    '2.5+2', '1.0E+0005', '0.1', '9007199254740993', '1.7976931348623157e308', '1e400', '-1e-400', '5e-324', &
    '2.2250738585072011e-308', '123456789012345678901234567', '0.000000000000000000000000001234', 'inf', '-Infinity', &
    '1.00000005960464477539062', '1.000000059604644775390626', '3.4028235e38', '1.4e-45', '7e-46', '8.5e-46', &
    '4.35', '0.3', '1.2345678901234567890123456789']

  ! writing to strings
  write(line, *) 'x =', 1.5, 7
  print '(a)', '[' // trim(line) // ']'
  write(line, '(3(i4,","),f8.3)') 1, 2, 3, 4.5
  print '(a)', trim(line)
  write(lines, '(a,i2)') ('line', i, i = 1, 4)
  print '(a)', (trim(lines(i)), i = 1, 4)
  write(lines(1:4:2), '(i3)') 10, 20
  print '(4a8)', lines
  line = repeat('*', 80)
  write(line(11:20), '(f10.4)') 3.14159
  print '(a)', line
  print '(4a)', 'one ', str(1), ' and ', str(22) // '.'
  print *, str(333), ' ', str(-4)
  write(line, '(a)') 'number ' // str(12) // ' of ' // str(99)
  print '(a)', trim(line)
  write(a, '(a)', iostat=ios) 'much too long for ten'
  print *, ios == iostat_eor

  ! list-directed input
  line = '12, -7   8  3*5'
  read(line, *) v
  print *, v
  v = -1
  line = '1,,3,2*,9/ 77'
  read(line, *) v
  print *, v
  line = "'it''s' plain, ""two words"" .true. f T"
  read(line, *) a, b, words(1), l1, l2, l3
  print *, a, '|', b, '|', words(1), '|', l1, l2, l3
  lines = [character(len=80) :: '1 2', '', '  3', '4 5 6']
  read(lines, *) i, j, k, n
  print *, i, j, k, n
  read(lines, *) m
  print '(3i4)', transpose(m)
  t = '7 1.5 -2.5 abcdef'
  read(t, *) p
  print *, p%id, p%x, p%tag
  line = '1 2 3 ab 4 5 6 cd'
  read(line, *) q
  print '(i3,2f6.2,1x,a)', q
  line = '4 10 20 30 40'
  read(line, *) n, (v(i), i = 1, n)
  print *, n, v
  do i = 1, size(num)
    t = num(i)
    read(t, *) d
    read(t, *) r
    print *, d, r
    read(t, '(f30.0)') d
    read(t, '(e30.4)') r
    print '(2(es26.17e3))', d, r
  end do
  print *, parse('42'), parse('4x2'), parse(''), parse('2147483647'), parse('2147483648'), parse('-2147483647')

  ! formatted input
  line = '  12 34-567  8.25  1234 1 2 3  T .false.ABCDEFGHIJKLMNOP'
  read(line, '(i4,i3,i4,f6.1,f6.2,f6.0,l3,l8,a4,a12)') i, j, k, r, rv(1), rv(2), l1, l2, a, b
  print *, i, j, k, r, rv(1:2), l1, l2, a, b
  read(line, '(t3,i2,tr1,i2,tl4,i3)', iostat=ios) i, j, k
  print *, ios == iostat_end, i, j, k
  t = '12 345   -6'
  read(t, '(bn,3i4)') i, j, k
  print *, i, j, k
  t = 'ff 777 1011'
  read(t, '(z2,1x,o3,1x,b4)') i, j, k
  print *, i, j, k
  t = '1.5E2 2.5D1 3.5+1 45-1 '
  read(t, '(2p,5(f5.1,1x))') dv(1:4)
  print *, dv(1:4)
  t = '123456'
  read(t, '(1p,f6.3)') d
  print *, d
  s = '12345678'
  read(s, '(4(f2.1))') rv
  print *, rv
  read(s, '(*(i2))') v(1:4)
  print *, v(1:4)
  t = 'ab'
  read(t, '(a5)') a
  print *, a, len_trim(a)
  a = 'unchanged'
  t = 'xy,z'
  read(t, '(a)') a(3:5)
  print *, a

  ! errors
  t = '12a'
  read(t, *, iostat=ios) i
  print *, ios > 0
  t = '1 2'
  read(t, *, iostat=ios) i, j, k
  print *, is_iostat_end(ios), i, j
  t = '  '
  read(t, '(i2)', iostat=ios) i
  print *, ios, i
  line = 'unchanged'
  t = '5'
  read(t, *, iostat=ios, iomsg=line) i
  print *, ios, i, trim(line)
  t = '(f3.1'
  read(t, t, iostat=ios) r
  print *, ios > 0

  ! formats in variables, reuse, nesting
  line = '(a,2(1x,i0,2(":",i2.2)))'
  print line, 'times', 1, 2, 3, 4, 5, 6
  print '(i2,2(f5.1,a))', 1, 1.0, 'a', 2.0, 'b', 3.0, 'c'
  print '("a",(i3))', 1, 2, 3
  print '(2(i2,1x),"|")', (i, i = 1, 5)
  print '(*(i0,:,","))', [1, 2, 3]
  print '(3x,a,t2,a,t20,a,tl3,a)', 'abc', 'X', 'end', 'E'
  print '(a,/,a,//,a)', 'first', 'second', 'fourth'
  print '(a5,a)', 'ab', 'cd'
  print '(1x,''it''''s'',1x,"""quoted""")'
  print '(2i4)', m
  print '()'
end program t17
