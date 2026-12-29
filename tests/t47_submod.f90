! submodules and separate module procedures
module m47
  implicit none
  private
  public :: point, dist, swap, stats, area, make, count_calls, vec, describe, norm2d, greet
  integer, parameter :: dp = kind(1d0)
  integer, protected, public :: calls = 0
  integer :: hidden = 42
  type :: point
    private
    real(dp) :: x = 0, y = 0
  contains
    procedure :: show => show_point
    procedure, private :: add
    generic :: operator(+) => add
  end type point
  interface
    module subroutine show_point(self, label)
      class(point), intent(in) :: self
      character(len=*), intent(in), optional :: label
    end subroutine show_point
    pure module function add(self, other) result(r)
      class(point), intent(in) :: self
      type(point), intent(in) :: other
      type(point) :: r
    end function add
    module function dist(a, b) result(d)
      type(point), intent(in) :: a, b
      real(dp) :: d
    end function dist
    elemental module subroutine swap(a, b)
      integer, intent(inout) :: a, b
    end subroutine swap
    module subroutine stats(n, x, mean, scale)
      integer, intent(in) :: n
      real(dp), intent(in) :: x(n)
      real(dp), intent(out) :: mean
      real(dp), intent(in), optional :: scale
    end subroutine stats
    module function vec(n) result(v)
      integer, intent(in) :: n
      integer :: v(n)
    end function vec
    module function greet(name) result(s)
      character(len=*), intent(in) :: name
      character(len=:), allocatable :: s
    end function greet
    recursive module function count_calls(k) result(c)
      integer, intent(in) :: k
      integer :: c
    end function count_calls
    pure real(dp) module function norm2d(x, y)
      real(dp), intent(in) :: x, y
    end function norm2d
  end interface
  interface area
    module function area_square(a) result(r)
      real(dp), intent(in) :: a
      real(dp) :: r
    end function area_square
    module function area_rect(a, b) result(r)
      real(dp), intent(in) :: a, b
      real(dp) :: r
    end function area_rect
  end interface area
contains
  type(point) function make(x, y)
    real(dp), intent(in) :: x, y
    make = point(x, y)
    calls = calls + 1
  end function make
  module procedure norm2d
    norm2d = sqrt(x * x + y * y)
  end procedure norm2d
  subroutine describe()
    print *, 'hidden', hidden, area(2.0_dp), area(2.0_dp, 3.0_dp)
  end subroutine describe
end module m47

submodule (m47) points
  implicit none
  character(len=*), parameter :: form = '(a,2f8.3)'
  integer :: shown = 0
  interface
    module subroutine note()
    end subroutine note
  end interface
contains
  module subroutine show_point(self, label)
    class(point), intent(in) :: self
    character(len=*), intent(in), optional :: label
    shown = shown + 1
    if (present(label)) then
      print form, label, self%x, self%y
    else
      print form, 'point', self%x, self%y
    end if
    call note()
    call helper()
  end subroutine show_point
  module procedure add
    r%x = self%x + other%x
    r%y = self%y + other%y
  end procedure add
  module procedure dist
    real(dp) :: dx, dy
    dx = a%x - b%x
    dy = a%y - b%y
    d = norm2d(dx, dy)
    hidden = hidden + 1
  end procedure dist
  subroutine helper()
    calls = calls + 10
  end subroutine helper
end submodule points

submodule (m47:points) deeper
contains
  module procedure note
    print *, 'shown', shown, hidden
  end procedure note
end submodule deeper

submodule (m47) others
  implicit none
contains
  elemental module subroutine swap(a, b)
    integer, intent(inout) :: a, b
    integer :: t
    t = a
    a = b
    b = t
  end subroutine swap
  module procedure stats
    integer :: i
    mean = 0
    do i = 1, n
      mean = mean + x(i)
    end do
    mean = mean / n
    if (present(scale)) mean = mean * scale
    call inner()
  contains
    subroutine inner()
      print *, 'inner', n, size(x)
    end subroutine inner
  end procedure stats
  module procedure vec
    integer :: i
    v = [(i * i, i = 1, n)]
  end procedure vec
  module function greet(name) result(s)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: s
    s = 'hello, ' // name // '!'
  end function greet
  module procedure count_calls
    if (k == 0) then
      c = 0
    else
      c = 1 + count_calls(k - 1)
    end if
  end procedure
  module procedure area_square
    r = area_rect(a, a)
  end procedure area_square
  module procedure area_rect
    r = a * b
  end procedure area_rect
end submodule others

program t47
  use m47
  implicit none
  type(point) :: p, q
  integer :: a(3), b(3)
  real(8) :: m
  p = make(1d0, 2d0)
  q = make(4d0, 6d0)
  call p%show()
  call q%show('q')
  q = p + q
  call q%show(label='sum')
  print *, dist(p, q), calls, norm2d(3d0, 4d0)
  a = [1, 2, 3]
  b = 0
  call swap(a, b)
  print *, a, b
  call stats(4, [1d0, 2d0, 3d0, 4d0], m)
  print *, m
  call stats(x=[1d0, 2d0], n=2, mean=m, scale=10d0)
  print *, m, vec(5), greet('world'), count_calls(6)
  call describe()
end program t47
