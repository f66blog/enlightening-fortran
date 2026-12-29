! strings: concatenation, substrings, intrinsic functions, string functions, deferred length
module text
  implicit none
  character(len=*), parameter :: digits = '0123456789', upper = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
  type :: entry
    character(len=:), allocatable :: key
    integer, allocatable :: value
    character(len=4) :: unit = 'm'
  end type entry
contains
  function lower(s) result(t)
    character(len=*), intent(in) :: s
    character(len=len(s)) :: t
    integer :: i, k
    do i = 1, len(s)
      t(i:i) = s(i:i)
      k = index(upper, s(i:i))
      if (k > 0) t(i:i) = achar(iachar('a') + k - 1)
    end do
  end function lower
  recursive function str(n) result(s)
    integer, intent(in) :: n
    character(len=:), allocatable :: s
    if (n < 0) then
      s = '-' // str(-n)
    else if (n < 10) then
      s = digits(n+1:n+1)
    else
      s = str(n / 10) // digits(mod(n, 10)+1:mod(n, 10)+1)
    end if
  end function str
  character(len=6) function fixed(k)
    integer, intent(in) :: k
    fixed = 'k=' // str(k)
  end function fixed
  function reverse(s) result(r)
    character(len=*), intent(in) :: s
    character(len=:), allocatable :: r
    integer :: i
    allocate(character(len=len(s)) :: r)
    do i = 1, len(s)
      r(len(s)-i+1:len(s)-i+1) = s(i:i)
    end do
  end function reverse
  logical function palindrome(s)
    character(len=*), intent(in) :: s
    character(len=len_trim(s)) :: t
    integer :: i, n
    n = 0
    t = ' '
    do i = 1, len(s)
      if (verify(lower(s(i:i)), 'abcdefghijklmnopqrstuvwxyz') /= 0) cycle
      n = n + 1
      t(n:n) = lower(s(i:i))
    end do
    palindrome = t(1:n) == reverse(t(:n))
  end function palindrome
  subroutine append(s, x, sep)
    character(len=:), allocatable, intent(inout) :: s
    character(len=*), intent(in) :: x
    character(len=*), intent(in), optional :: sep
    if (.not. allocated(s)) then
      s = x
    else if (present(sep)) then
      s = s // sep // x
    else
      s = s // ' ' // x
    end if
  end subroutine append
  integer function words(s)
    character(len=*), intent(in) :: s
    integer :: i, j
    words = 0
    i = 1
    do while (i <= len(s))
      j = verify(s(i:), ' ')
      if (j == 0) exit
      i = i + j - 1
      words = words + 1
      j = scan(s(i:), ' ')
      if (j == 0) exit
      i = i + j - 1
    end do
  end function words
end module text

program t12
  use text
  implicit none
  character(len=10) :: a, b, w(3)
  character(len=20) :: long
  character(len=:), allocatable :: s, t
  character(len=3) :: tri(2)
  type(entry) :: e, f
  type(entry), allocatable :: dict(:)
  integer :: i, k
  integer, allocatable :: num
  a = 'hello'
  b = 'world'
  print *, trim(a) // ', ' // trim(b) // '!', len(a // b), len_trim(a), len(trim(a)), a // '|'
  long = a(1:4) // b(2:3) // a(5:)
  print *, long, '|', long(3:6), '|', a(3:2), '|', a(:3), a(4:)
  a(2:4) = 'EYXX'
  print *, a, adjustr(a) // '|', adjustl('   left ') // '|', repeat('ab', 3), repeat(trim(b), 2)
  a(2:) = a
  print *, a
  a(:9) = a(2:)
  print *, a
  print *, index('banana', 'an'), index('banana', 'an', back=.true.), index('abc', ''), index('abc', 'abcd'), &
    index('abc', '', back=.true.), scan('fortran', 'tr'), scan('fortran', 'tr', back=.true.), verify('aabbc', 'ab'), &
    verify('aabb', 'ab'), verify('xaab', 'ab', back=.true.), scan('abc', '')
  print *, iachar('A'), achar(66), char(67) // achar(68), ichar('z'), iachar(b(2:2)), new_line('a') == achar(10)
  print *, lower('MiXeD Case 42') // '|', str(0), str(-1234567), fixed(42) // '|', fixed(123456) // '|'
  print *, reverse('stressed'), palindrome('A man, a plan, a canal: Panama'), palindrome('not one')
  print *, words('  the quick  brown fox '), words(''), words('one')
  w = ['x', 'y', 'z']
  w(2) = trim(w(1)) // trim(w(3)) // w(2)
  print *, w, w(2)(1:3) // '|', w(:)(1:2), len(w), len(w(1)(2:4))
  w(:)(2:3) = 'QR'
  w = w // 'tail'
  print *, w, w // '-' // w(3:1:-1), index(w, 'R'), len_trim(w)
  tri = ['abc', 'def']
  tri = tri(2:1:-1)(2:3) // tri(:)(1:1)
  print *, tri, tri == ['fed', 'bca']
  do i = 1, 5
    call append(s, str(i * i))
    if (mod(i, 2) == 0) call append(t, sep='+', x=str(i)); if (i > 3) cycle
    call append(t, 'n' // str(i), '-')
  end do
  print *, s, '|', t, '|', len(s), len(t), allocated(s)
  s = s(3:6)
  print *, s, len(s)
  s = trim(adjustl(s)) // 'end'
  t = s
  s = ''
  print *, '[' // s // ']', len(s), t, s < t, 'abc' < 'abd', 'ab' == 'ab   ', 'b' > 'a' // 'zz'
  deallocate(s)
  allocate(s, source=t // t)
  print *, s, allocated(s)
  call move_alloc(s, t)
  print *, t, allocated(s), len(t)
  select case (trim(lower('YES ')))
  case ('no'); print *, 'negative'
  case ('yes'); print *, 'affirmative'
  end select
  e%key = 'width'
  e%value = 12
  f = e
  f%key = f%key // '2'
  f%value = f%value * 2 + e%value
  print *, e%key, e%value, f%key, f%value, f%unit, allocated(f%value)
  allocate(dict(0))
  do k = 1, 4
    dict = [dict, entry('item' // str(k), k * 11)]
  end do
  dict(2)%key = dict(3)%key(3:) // '!'
  deallocate(dict(4)%value)
  dict = dict([4, 2, 1])
  do k = 1, size(dict)
    if (allocated(dict(k)%value)) print *, dict(k)%key, dict(k)%value + 1, len(dict(k)%key), dict(k)%unit
  end do
  print *, dict(1)%key // dict(3)%key(1:2), allocated(dict(1)%value)
  allocate(num)
  num = 5
  num = num * num
  print *, num, merge('yes', 'no ', num > 20), merge(trim(b), 'other', num < 20)
  s = ''
  do i = 1, 2000
    s = s // achar(iachar('a') + mod(i, 26))
    if (trim(s) == 'zz') print *, 'never'
  end do
  print *, len(s), s(1:5), s(1996:), index(s, 'xyza', back=.true.)
end program t12
