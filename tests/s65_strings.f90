! arrays of strings whose length is decided at run time (gfortran 13 cannot translate or run this); expected output at the end
module ms
  implicit none
  type table
    character(len=:), allocatable :: names(:)
    integer, allocatable :: n(:)
  end type
contains
  subroutine show(a)
    character(len=*), intent(in) :: a(:)
    integer :: i
    print *, size(a), len(a), ('[' // a(i) // ']', i = 1, size(a))
  end subroutine
  subroutine change(a)
    character(len=*), intent(inout) :: a(:)
    a(1) = 'changed'
    a(size(a))(2:3) = '##'
  end subroutine
  subroutine fill(a, n)
    character(len=:), allocatable, intent(out) :: a(:)
    integer, intent(in) :: n
    integer :: i
    print *, allocated(a)
    allocate (character(len=n) :: a(n))
    do i = 1, n
      a(i) = repeat(achar(96 + i), i)
    end do
  end subroutine
  subroutine extend(a, s)
    character(len=:), allocatable, intent(inout) :: a(:)
    character(len=*), intent(in) :: s
    integer :: n
    n = max(len(a), len(s))
    a = [character(len=n) :: a, s]
  end subroutine
  function squares(n) result(r)
    integer, intent(in) :: n
    character(len=:), allocatable :: r(:)
    integer :: i
    allocate (character(len=n + 2) :: r(n))
    do i = 1, n
      write (r(i), '(i0)') i * i
    end do
  end function
  function padded(a, n) result(r)
    character(len=*), intent(in) :: a(:)
    integer, intent(in) :: n
    character(len=n) :: r(size(a))
    character(len=n + 1) :: work(3)
    r = a
    work = 'xyz'
    work(2) = r(1)
    call show(work)
  end function
  subroutine sort(a)
    character(len=*), intent(inout) :: a(:)
    character(len=len(a)) :: t
    integer :: i, j
    do i = 2, size(a)
      t = a(i)
      j = i - 1
      do while (j >= 1)
        if (a(j) <= t) exit
        a(j + 1) = a(j)
        j = j - 1
      end do
      a(j + 1) = t
    end do
  end subroutine
end module
program p
  use ms
  implicit none
  character(len=:), allocatable :: a(:), b(:), c(:,:), s
  character(len=4) :: fixed(3) = ['one ', 'two ', 'four']
  type(table) :: t, u
  type(table), allocatable :: v(:)
  integer :: i, n
  a = ['alpha', 'beta ', 'gamma']
  call show(a)
  print *, len(a), size(a), allocated(a), lbound(a), ubound(a)
  a = fixed
  call show(a)
  a(2) = 'longer than four'
  call show(a)
  a = 'x'
  call show(a)
  a = 'yes'
  call show(a)
  call change(a)
  call show(a)
  call show(a(3:1:-2))
  call show(a(:)(2:3))
  call fill(a, 4)
  call show(a)
  call extend(a, 'a long one')
  call show(a)
  call extend(a, 'b')
  call show(a(4:))
  b = a
  a(1) = 'only a'
  print *, b(1), a(1), len(b)
  deallocate (a)
  a = squares(3)
  call show(a)
  call show(squares(2))
  a = a // '!'
  call show(a)
  a = padded(a, 3)
  call show(a)
  allocate (c(2,2), source=reshape(['ab', 'cd', 'ef', 'gh'], [2,2]))
  print *, c, len(c), shape(c)
  c(2,1)(1:1) = 'Z'
  call show(c(:,1))
  call show(c(2,:))
  n = 7
  b = [character(len=7) :: 'pear', 'apple', 'fig', 'n1', 'n2', 'n3']
  call sort(b)
  call show(b)
  print *, minval([(len_trim(b(i)), i = 1, size(b))]), index(b, 'p'), b(2) == 'fig', any(b == 'fig')
  t%names = b(2:4)
  t%n = [1, 2, 3]
  u = t
  t%names(1) = 'new'
  call show(u%names)
  call show(t%names)
  print *, len(u%names), u%names(3)(1:2), u%n
  v = [t, u]
  v(1)%names = [character(len=9) :: v(1)%names, v(2)%names]
  call show(v(1)%names)
  call move_alloc(v(1)%names, a)
  print *, allocated(v(1)%names), size(a), len(a)
  deallocate (b)
  allocate (b, source=a(2:3))
  call show(b)
  allocate (character(len=0) :: v(1)%names(3))
  print *, size(v(1)%names), len(v(1)%names)
  b = [character(len=5) ::]
  print *, size(b), len(b)
  s = 'abc'
  b = [character(len=len(s)) :: s, s // '']
  call show(b)
  write (*, '(3a8)') a
  do i = 1, 3
    b = [character(len=i) :: b, 'zzzzzz']
  end do
  call show(b)
end program
! expected:
!           3           5 [alpha][beta ][gamma]
!           5           3 T           1           3
!           3           4 [one ][two ][four]
!           3           4 [one ][long][four]
!           3           1 [x][x][x]
!           3           3 [yes][yes][yes]
!           3           3 [cha][yes][y##]
!           2           3 [y##][cha]
!           3           2 [ha][es][##]
! F
!           4           4 [a   ][bb  ][ccc ][dddd]
!           5          10 [a         ][bb        ][ccc       ][dddd      ][a long one]
!           3          10 [dddd      ][a long one][b         ]
! a         only a              10
!           3           5 [1    ][4    ][9    ]
!           2           4 [1   ][4   ]
!           3           6 [1    !][4    !][9    !]
!           3           4 [xyz ][1   ][xyz ]
!           3           3 [1  ][4  ][9  ]
! abcdefgh           2           2           2
!           2           2 [ab][Zd]
!           2           2 [Zd][gh]
!           6           7 [apple  ][fig    ][n1     ][n2     ][n3     ][pear   ]
!           2           2           0           0           0           0           1 T T
!           3           7 [fig    ][n1     ][n2     ]
!           3           7 [new    ][n1     ][n2     ]
!           7 n2           1           2           3
!           6           9 [new      ][n1       ][n2       ][fig      ][n1       ][n2       ]
! F           6           9
!           2           9 [n1       ][n2       ]
!           3           0
!           0           5
!           2           3 [abc][abc]
!new     n1      n2      
!fig     n1      n2      
!           5           3 [a  ][a  ][z  ][zz ][zzz]
