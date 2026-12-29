! arrays of strings with a length decided at run time: more places (gfortran 13 fails); expected output at the end
module m3
  implicit none
  character(len=:), allocatable :: words(:)
  type table
    character(len=:), allocatable :: names(:), more(:,:)
    character(len=:), allocatable :: title
    integer :: n = 0
  end type
  type, extends(table) :: big
    type(table), allocatable :: parts(:)
  end type
contains
  subroutine opt(a, b)
    character(len=:), allocatable, intent(in), optional :: a(:)
    character(len=*), intent(in), optional :: b(:)
    if (present(a)) then
      if (allocated(a)) print *, 'a', size(a), len(a)
    end if
    if (present(b)) print *, 'b', size(b), len(b), b
  end subroutine
  subroutine any_array(x)
    class(*), intent(in) :: x(:)
    select type (x)
    type is (character(len=*))
      print *, 'strings', size(x), len(x), x
    type is (integer)
      print *, 'integers', x
    end select
  end subroutine
  integer function total(a)
    character(len=*), intent(in) :: a(:)
    integer :: i
    total = 0
    do i = 1, size(a)
      total = total + len_trim(a(i))
    end do
  end function
  elemental function star(c) result(r)
    character(len=*), intent(in) :: c
    character(len=3) :: r
    r = '*' // c(1:1) // '*'
  end function
  subroutine work(n, m)
    integer, intent(in) :: n, m
    character(len=n) :: a(m), b(0:m, 2)
    character(len=2 * n) :: c(m)
    integer :: i
    a = [character(len=n) :: (repeat(achar(64 + i), i), i = 1, m)]
    b = '-'
    b(1:m, 2) = a
    c = a // a
    print *, len(a), len(b), len(c), size(b)
    print *, a, b(:, 2), c
    if (n > 1) call work(n - 1, m)
  end subroutine
  subroutine split(line, tokens)
    character(len=*), intent(in) :: line
    character(len=:), allocatable, intent(out) :: tokens(:)
    integer :: i, k, n, longest, start
    do k = 1, 2
      n = 0
      longest = 0
      start = 1
      do i = 1, len(line) + 1
        if (i <= len(line)) then
          if (line(i:i) /= ' ') cycle
        end if
        if (i > start) then
          n = n + 1
          longest = max(longest, i - start)
          if (k == 2) tokens(n) = line(start:i-1)
        end if
        start = i + 1
      end do
      if (k == 1) allocate (character(len=longest) :: tokens(n))
    end do
  end subroutine
end module
program p
  use m3
  implicit none
  character(len=:), allocatable :: a(:), b(:), t(:), g(:,:)
  type(table) :: x, y
  type(big) :: z, w
  class(table), allocatable :: q
  integer :: i, st
  logical, allocatable :: mask(:)
  call split('the quick brown  fox jumps', words)
  print *, size(words), len(words), words
  a = words
  call opt()
  call opt(a)
  call opt(b)
  call opt(b=a)
  call opt(b=b)
  call opt(b=a(2:3))
  call any_array(a)
  call any_array(a(::2))
  call any_array([1, 2])
  print *, total(a), total(words(2:)), total([character(len=len(a)) :: a, 'and more'])
  print *, star(a)
  print *, adjustr(a), trim(a(1)), len_trim(a), maxval(len_trim(a))
  a(1)(2:) = 'HE'
  print *, a == words, count(a == words), all(a >= 'a')
  where (a /= words) a = 'other'
  print *, a
  mask = a == 'fox'
  print *, pack(a, .not. mask), merge(a, words, mask)
  print *, cshift_(a), a(size(a):1:-1), a([1, 1])
  g = reshape(a(1:4), [2, 2])
  print *, g, len(g), shape(g), transpose(g), len(transpose(g))
  g = spread(a(2:3), dim=1, ncopies=2)
  print *, g
  a(2) = a(3)
  a(1) = a(2)(2:4) // a(1)
  print *, a
  allocate (b(2:4), mold=a)
  print *, len(b), lbound(b), ubound(b)
  deallocate (b)
  allocate (character(len=3) :: b(2), t(1), stat=st)
  print *, st, len(b), len(t)
  allocate (character(len=3) :: b(2), stat=st)
  print *, st /= 0
  read (*, *, iostat=st) b
  b = ['12', '34']
  read (b(2), *) i
  print *, i
  write (b(1), '(i2.2)') i / 7
  print *, b
  x%names = a
  x%more = g
  x%title = 'title'
  x%n = 3
  y = x
  x%names(:)(1:1) = '_'
  x%more(1, :) = 'more'
  print *, x%names, x%more, x%title, x%n
  print *, y%names, y%more, y%title, y%n
  y = table(names=[character(len=2) :: 'q', 'r'], title='t')
  print *, y%names, len(y%names), allocated(y%more), y%title, y%n
  z%names = b
  z%parts = [x, y]
  w = z
  z%parts(1)%names = 'gone'
  print *, w%names, w%parts(1)%names, w%parts(2)%names, z%parts(1)%names
  allocate (q, source=w)
  w = big()
  select type (q)
  type is (big)
    print *, q%parts(1)%names, len(q%parts(1)%names), q%names
  end select
  associate (n => q%names)
    n(1) = 'as'
    print *, n, len(n), size(n)
  end associate
  print *, q%names
  call work(4, 3)
  block
    character(len=i / 10) :: loc(2)
    loc = 'block'
    print *, loc, len(loc)
  end block
  do i = 1, 3
    a = [character(len=i) :: ('x', st = 1, i)]
    b = a
    a = b // a
  end do
  print *, a, len(a)
contains
  function cshift_(a) result(r)
    character(len=*), intent(in) :: a(:)
    character(len=len(a)) :: r(size(a))
    r(:size(a) - 1) = a(2:)
    r(size(a)) = a(1)
  end function
end program
! expected:
!           5           5 the  quickbrownfox  jumps
! a           5           5
! b           5           5 the  quickbrownfox  jumps
! b           2           5 quickbrown
! strings           5           5 the  quickbrownfox  jumps
! strings           3           5 the  brownjumps
! integers           1           2
!          21          18          26
! *t**q**b**f**j*
!   thequickbrown  foxjumpsthe           3           5           5           3           5           5
! F T T T T           4 T
! otherquickbrownfox  jumps
! otherquickbrownjumpsthe  quickbrownfox  jumps
! quickbrownfox  jumpsotherjumpsfox  brownquickotherotherother
! otherquickbrownfox             5           2           2 otherbrownquickfox             5
! quickquickbrownbrown
! rowotbrownbrownfox  jumps
!           5           2           4
!           0           3           3
! T
!          34
! 0434
! _owot_rown_rown_ox  _umpsmore quickmore browntitle           3
! rowotbrownbrownfox  jumpsquickquickbrownbrowntitle           3
! q r            2 F t           0
! 0434_owot_rown_rown_ox  _umpsq r gonegonegonegonegone
! _owot_rown_rown_ox  _umps           5 0434
! as34           2           2
! as34
!           4           4           8           8
! A   BB  CCC -   A   BB  CCC A   A   BB  BB  CCC CCC 
!           3           3           6           8
! A  BB CCC-  A  BB CCCA  A  BB BB CCCCCC
!           2           2           4           8
! A BBCC- A BBCCA A BBBBCCCC
!           1           1           2           8
! ABC-ABCAABBCC
! bloblo           3
! x  x  x  x  x  x             6
