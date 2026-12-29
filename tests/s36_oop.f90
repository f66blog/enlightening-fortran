! what gfortran 13 does not compile or run correctly: assignment of objects with class components, class
! components in structure constructors, simple type-bound procedures
module m36
  implicit none
  type, abstract :: node
  contains
    procedure(eval_node), deferred :: eval
  end type node
  type, extends(node) :: const
    integer :: v = 0
    integer, allocatable :: extra(:)
  contains
    procedure :: eval => eval_const
  end type const
  type, extends(node) :: product
    class(node), allocatable :: a, b
  contains
    procedure :: eval => eval_product
  end type product
  type :: holder
    class(node), allocatable :: item
  end type holder
  abstract interface
    pure integer function eval_node(self)
      import :: node
      class(node), intent(in) :: self
    end function eval_node
  end interface
  type :: grid
    integer :: n = 0
  contains
    procedure :: at
  end type grid
contains
  pure integer function eval_const(self)
    class(const), intent(in) :: self
    eval_const = self%v
    if (allocated(self%extra)) eval_const = eval_const + sum(self%extra)
  end function eval_const
  pure recursive integer function eval_product(self)
    class(product), intent(in) :: self
    eval_product = self%a%eval() * self%b%eval()
  end function eval_product
  simple integer function at(self, i)
    class(grid), intent(in) :: self
    integer, intent(in) :: i
    at = self%n * i
  end function at
  function make(i) result(r)
    integer, intent(in) :: i
    type(const) :: r
    r = const(i, [1, 3])
  end function make
  integer function twice(x)
    class(node), intent(in) :: x
    twice = 2 * x%eval()
  end function twice
end module m36

program s36
  use m36
  implicit none
  type(product) :: p, q
  type(holder) :: list(4), other(4)
  type(grid) :: g
  class(node), allocatable :: x
  integer :: i, a(3)
  p = product(const(2), product(a=const(3, [1, 1]), b=const(7)))
  if (p%eval() /= 70) print *, 'wrong: 1', p%eval()
  q = p
  deallocate(p%b)
  allocate(const :: p%b)
  if (q%eval() /= 70 .or. p%eval() /= 0) print *, 'wrong: 2', q%eval(), p%eval()
  q = product(q, q)                        ! the new object contains copies of the old one
  if (q%eval() /= 4900) print *, 'wrong: 3', q%eval()
  list(1)%item = const(5)
  list(3)%item = q
  other = list
  deallocate(list(3)%item)
  if (allocated(other(2)%item) .or. .not. allocated(other(3)%item)) print *, 'wrong: 4'
  if (other(1)%item%eval() + other(3)%item%eval() /= 4905) print *, 'wrong: 5'
  other(1:2) = [holder(const(8)), holder(product(const(8), const(8)))]
  if (other(1)%item%eval() /= 8 .or. other(2)%item%eval() /= 64) print *, 'wrong: 6'
  x = other(2)%item
  select type (x)
  type is (product)
    x%a = const(10)
    if (x%eval() /= 80) print *, 'wrong: 7'
    x%a = x                                ! an object inside itself
    if (x%eval() /= 640) print *, 'wrong: 8', x%eval()
  class default
    print *, 'wrong: 9'
  end select
  x = make(6)                              ! the result of a function moves into x
  if (x%eval() /= 10) print *, 'wrong: 11', x%eval()
  if (twice(make(1)) /= 10) print *, 'wrong: 12'
  g%n = 3
  forall (i = 1:3) a(i) = g%at(i)
  if (any(a /= [3, 6, 9])) print *, 'wrong: 10', a
  print *, 'all ok'
end program s36
