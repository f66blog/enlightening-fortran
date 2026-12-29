! arguments: components in declarations, absent arguments, expressions that look like variables; constructors
module m_arguments
  implicit none
  type :: box
    integer :: n = 0
    character(len=10) :: name = ' '
    real(8) :: v(2) = 0
  end type box
  type :: holder
    integer, allocatable :: b(:)
    character(len=:), allocatable :: s
    integer, allocatable :: k
  end type holder
  integer :: shared = 5
  character(len=6) :: text = 'abcd'
contains
  subroutine work(self, a)
    type(box), intent(in) :: self
    integer, intent(in) :: a(self%n)
    real(8) :: b(self%n, 2)
    b = 1
    print *, size(b), self%n, sum(a), sum(b)
  end subroutine work
  function label(self) result(r)
    class(box), intent(in) :: self
    character(len=len_trim(self%name)) :: r
    r = self%name
  end function label
  pure function twice(self) result(r)
    type(box), intent(in) :: self
    integer :: r(self%n)
    r = self%n * 2
  end function twice
  integer function given(a, b, c)
    integer, intent(in), optional :: a, b(:)
    class(box), intent(in), optional :: c
    given = 0
    if (present(a)) given = a
    if (present(b)) given = given + 10
    if (present(c)) given = given + 100
  end function given
  subroutine alias(a, b)
    type(box), intent(in) :: a
    type(box), intent(out) :: b
    b%n = a%n
    b%v = a%v + 1
  end subroutine alias
  subroutine alias_holder(a, b)
    type(holder), intent(in) :: a
    type(holder), intent(out) :: b
    allocate (b%b(2))
    b%b = a%b(1:2) + 1
  end subroutine alias_holder
  subroutine change(x)
    integer, intent(in) :: x
    shared = 0
    shared = shared + x
  end subroutine change
  subroutine change_text(x)
    character(len=*), intent(in) :: x
    text = 'x'
    text(2:) = x
  end subroutine change_text
end module m_arguments
program s59
  use m_arguments
  implicit none
  character(len=*), parameter :: a(*) = [character(len=6) :: 'alpha', 'beta'], b(2) = [character(len=3) :: 'a', 'bcde']
  real(8), parameter :: e(1) = [real(4) :: 0.1d0]
  real :: d(2) = [integer :: 1.7, 2.2]
  type(box) :: x
  type(holder) :: h
  integer, allocatable :: none(:), z(:), k
  integer, pointer :: p
  character(len=:), allocatable :: s
  integer :: j(3)
  x = box(3, 'abc', [1.0d0, 2.0d0])
  call work(x, [1, 2, 3])
  print *, '[', label(x), ']', twice(x)
  nullify (p)
  print *, given(k, none), given(p), given(b=none), given(a=4, c=x)
  k = 7
  allocate (p)
  p = 8
  none = [1]
  print *, given(k, none), given(p), given(b=none)
  deallocate (p)
  call alias((x), x)
  print *, x%n, x%v
  shared = 5
  call change(+shared)
  print *, shared
  call change(int(shared))
  print *, shared
  call change((shared))
  print *, shared
  call change_text(trim(text))
  print *, text
  j = [1, 2, 3]
  call shift(+j)
  print *, j
  print *, len(a), len(b), a, b, d, e
  h = holder(z, s, k)
  print *, allocated(h%b), allocated(h%s), h%k
  allocate (z(0:2))
  z = [4, 5, 6]
  s = 'text'
  deallocate (k)
  h = holder(z, s, k)
  print *, lbound(h%b), ubound(h%b), h%b, h%s, allocated(h%k)
  call alias_holder((h), h)
  print *, h%b, allocated(h%s)
contains
  subroutine shift(x)
    integer, intent(in) :: x(:)
    j = 0
    j(:2) = x(2:)
  end subroutine shift
end program s59
! expected output (gfortran 13 fails here):
!            6           3           6   6.0000000000000000
!  [abc]           6           6           6
!            0           0           0         104
!           17           8          10
!            3   2.0000000000000000        3.0000000000000000
!            5
!            5
!            5
!  xabcd
!            2           3           0
!            6           3 alpha beta  a  bcd   1.00000000       2.00000000      0.10000000149011612
!  F F           7
!            0           2           4           5           6 text F
!            6           7 F
