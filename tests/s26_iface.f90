! interface features that gfortran 13 does not compile correctly or does not know
module m26
  implicit none
  private
  type, public :: money
    integer :: cents = 0
  end type money
  abstract interface
    subroutine action(i)
      integer, intent(in) :: i
    end subroutine action
    simple integer function map(i)
      integer, intent(in) :: i
    end function map
  end interface
  generic, public :: operator(+) => add, add_int                 ! Fortran 2018
  generic :: assignment(=) => set
  generic, public :: total => total_money, total_int
  public :: assignment(=), each, table, action
contains
  pure type(money) function add(a, b)
    type(money), intent(in) :: a, b
    add%cents = a%cents + b%cents
  end function add
  pure type(money) function add_int(a, i)
    type(money), intent(in) :: a
    integer, intent(in) :: i
    add_int%cents = a%cents + 100 * i
  end function add_int
  pure subroutine set(a, i)
    type(money), intent(out) :: a
    integer, intent(in) :: i
    a%cents = 100 * i
  end subroutine set
  pure integer function total_money(v) result(r)
    type(money), intent(in) :: v(:)
    r = sum(v%cents)
  end function total_money
  pure integer function total_int(v) result(r)
    integer, intent(in) :: v(:)
    r = sum(v)
  end function total_int
  subroutine each(n, f)
    integer, intent(in) :: n
    procedure(action) :: f
    call inner(n)
  contains
    recursive subroutine inner(k)                                 ! calls the argument of its host
      integer, intent(in) :: k
      if (k == 0) return
      call inner(k - 1)
      call f(k)
    end subroutine inner
  end subroutine each
  simple function table(f, n) result(r)
    procedure(map) :: f
    integer, intent(in) :: n
    integer :: r(n), i
    r = [(f(i), i = 1, n)]
  end function table
end module m26

program s26
  use m26
  implicit none
  integer :: s
  type(money) :: a, b(2)
  s = 0
  call each(4, collect)
  if (s /= 1234) print *, 'wrong: 1', s
  a = 3
  a = a + 2 + a
  b = [a, a + 1]
  if (a%cents /= 800 .or. total(b) /= 1700 .or. total([1, 2]) /= 3) print *, 'wrong: 2', a%cents, total(b)
  if (any(table(cube, 3) /= [1, 8, 27])) print *, 'wrong: 3'
  a = a%cents
  if (a%cents /= 80000) print *, 'wrong: 4', a
  print *, 'all ok'
contains
  subroutine collect(i)
    integer, intent(in) :: i
    s = 10 * s + i
  end subroutine collect
  simple integer function cube(i)
    integer, intent(in) :: i
    cube = i**3
  end function cube
end program s26
