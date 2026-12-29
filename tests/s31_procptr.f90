! what gfortran 13 cannot compile: an internal procedure as interface of a pointer, a procedure
! pointer in a block construct, simple interfaces
program s31
  implicit none
  abstract interface
    simple integer function map(i)
      integer, intent(in) :: i
    end function map
  end interface
  procedure(greet), pointer :: hello
  procedure(map), pointer :: f
  integer :: a(5), i, calls
  type :: node
    integer :: v = 0
    type(node), pointer :: next => null()
  end type node
  type(node), parameter :: empty = node(7, null())
  type(node), save :: fixed = node(8, null())
  type(node) :: x
  calls = 0
  hello => greet
  call hello(3)
  call hello(4)
  if (calls /= 7) print *, 'wrong: 1', calls
  f => cube
  forall (i = 1:5) a(i) = f(i)             ! f cannot see a: its interface is simple
  if (any(a /= [1, 8, 27, 64, 125])) print *, 'wrong: 2', a
  block
    procedure(map), pointer :: g
    g => f
    if (g(g(2)) /= 512) print *, 'wrong: 4'
  end block
  x = empty
  if (x%v /= 7 .or. associated(x%next) .or. associated(fixed%next) .or. fixed%v /= 8) print *, 'wrong: 3'
  print *, 'all ok'
contains
  subroutine greet(n)
    integer, intent(in) :: n
    calls = calls + n
  end subroutine greet
  simple integer function cube(i)
    integer, intent(in) :: i
    cube = i**3
  end function cube
end program s31
