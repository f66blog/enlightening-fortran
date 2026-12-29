module numbers
  implicit none
  type :: vec
    real :: x = 0, y = 0
  contains
    procedure, private :: add_vec, add_real, copy_int
    procedure, private, pass(b) :: real_times
    procedure, private :: minus
    generic, public :: operator(+) => add_vec, add_real
    generic, public :: operator(*) => real_times
    generic, public :: operator(-) => minus
    generic, public :: operator(.dot.) => dot
    generic, public :: assignment(=) => copy_int
    procedure :: dot
    procedure :: norm => norm_vec
    procedure :: show => show_vec
  end type vec
  type, extends(vec) :: vec3
    real :: z = 0
  contains
    procedure :: norm => norm_vec3
    procedure :: show => show_vec3
  end type vec3
  ! visitor with a procedure pointer component that gets the object
  type :: counter
    integer :: n = 0
    procedure(bump), pointer :: next => null()
    procedure(report), pointer, pass(c) :: tell => null()
  end type counter
  type, abstract :: node
    class(node), pointer :: next => null()
  contains
    procedure(eval_node), deferred :: eval
    procedure :: total
  end type node
  type, extends(node) :: const
    integer :: v = 0
  contains
    procedure :: eval => eval_const
  end type const
  type, extends(node) :: product
    class(node), allocatable :: a, b
  contains
    procedure :: eval => eval_product
  end type product
  abstract interface
    recursive integer function eval_node(self)
      import :: node
      class(node), intent(in) :: self
    end function eval_node
  end interface
contains
  elemental function add_vec(a, b) result(r)
    class(vec), intent(in) :: a
    type(vec), intent(in) :: b
    type(vec) :: r
    r = vec(a%x + b%x, a%y + b%y)
  end function add_vec
  elemental function add_real(a, b) result(r)
    class(vec), intent(in) :: a
    real, intent(in) :: b
    type(vec) :: r
    r = vec(a%x + b, a%y + b)
  end function add_real
  elemental function real_times(a, b) result(r)
    real, intent(in) :: a
    class(vec), intent(in) :: b
    type(vec) :: r
    r = vec(a * b%x, a * b%y)
  end function real_times
  elemental function minus(a) result(r)
    class(vec), intent(in) :: a
    type(vec) :: r
    r = vec(-a%x, -a%y)
  end function minus
  elemental real function dot(a, b)
    class(vec), intent(in) :: a, b
    dot = a%x * b%x + a%y * b%y
  end function dot
  elemental subroutine copy_int(a, i)
    class(vec), intent(inout) :: a
    integer, intent(in) :: i
    a%x = i
    a%y = -i
  end subroutine copy_int
  pure real function norm_vec(a)
    class(vec), intent(in) :: a
    norm_vec = sqrt(a%x**2 + a%y**2)
  end function norm_vec
  pure real function norm_vec3(a)
    class(vec3), intent(in) :: a
    norm_vec3 = sqrt(a%x**2 + a%y**2 + a%z**2)
  end function norm_vec3
  subroutine show_vec(a, label, unit)
    class(vec), intent(in) :: a
    character(len=*), intent(in) :: label
    integer, intent(in), optional :: unit
    print '(a, 2f8.3, l2)', label, a%x, a%y, present(unit)
  end subroutine show_vec
  subroutine show_vec3(a, label, unit)
    class(vec3), intent(in) :: a
    character(len=*), intent(in) :: label
    integer, intent(in), optional :: unit
    call a%vec%show(label // ':', unit)
    print *, a%z
  end subroutine show_vec3
  subroutine bump(self, by)
    class(counter), intent(inout) :: self
    integer, intent(in) :: by
    self%n = self%n + by
  end subroutine bump
  subroutine bump_twice(self, by)
    class(counter), intent(inout) :: self
    integer, intent(in) :: by
    self%n = self%n + 2 * by
    self%next => bump
  end subroutine bump_twice
  subroutine report(text, c)
    character(len=*), intent(in) :: text
    class(counter), intent(in) :: c
    print *, text, c%n
  end subroutine report
  recursive integer function eval_const(self)
    class(const), intent(in) :: self
    eval_const = self%v
  end function eval_const
  recursive integer function eval_product(self)
    class(product), intent(in) :: self
    eval_product = self%a%eval() * self%b%eval()
  end function eval_product
  integer function total(self)             ! over the list that starts here
    class(node), intent(in), target :: self
    class(node), pointer :: p
    total = 0
    p => self
    do while (associated(p))
      total = total + p%eval()
      p => p%next
    end do
  end function total
  real function longest(a, b)
    class(vec), intent(in) :: a
    class(vec), intent(in), optional :: b
    longest = a%norm()
    if (present(b)) longest = max(longest, b%norm())
  end function longest
  function pick(a, b, first) result(p)
    class(vec), intent(in), target :: a, b
    logical, intent(in) :: first
    class(vec), pointer :: p
    p => b
    if (first) p => a
  end function pick
end module numbers

program t35_oop2
  use numbers
  implicit none
  type(vec), target :: a
  type(vec) :: b, many(3)
  type(vec3) :: c
  type(vec3), target :: d
  class(vec), pointer :: p, q
  type(vec), pointer :: plain
  type(counter) :: k
  type(const), target :: one, two
  type(product), target :: six
  class(node), pointer :: n
  class(vec), allocatable :: x
  integer :: i
  a = vec(1, 2)
  b = 3
  print *, a + b, a + 1.0, 2.0 * a, -a, a .dot. b
  b = 2.0 * (a + b) + (-a)
  call b%show('b')
  many = [(vec(i, 2 * i), i = 1, 3)]
  many = many + a
  print *, many
  print *, many .dot. a, many(2)%norm()
  c = vec3(1, 2, 2)
  print *, c%norm(), c%vec%norm(), c + 1.0, longest(a), longest(a, c), longest(c, a)
  call c%show('c', 6)
  ! --- pointers
  d = vec3(3, 4, 12)
  p => d
  print *, p%norm(), p%x, associated(p, d%vec)
  p%x = 0
  print *, d%x
  p => a
  q => p
  print *, q%norm(), associated(p, q), same_type_as(p, d), extends_type_of(d, p)
  p => pick(a, d, .false.)
  call p%show('picked')
  plain => p
  call plain%show('part')
  allocate(p, source=d)
  p%y = -1
  call p%show('new')
  deallocate(p)
  allocate(vec3 :: p)
  select type (p)
  class is (vec3)
    p%z = 5
  end select
  print *, p%norm()
  deallocate(p)
  p => null()
  print *, associated(p)
  allocate(x, source=pick(a, d, .false.))
  print *, x%norm(), x%dot(a)
  associate (y => x)
    print *, y%norm()
    call y%show('y')
  end associate
  ! --- procedure pointers with the object
  k%next => bump_twice
  k%tell => report
  call k%next(3)
  call k%next(3)
  call k%tell('count')
  ! --- expression tree and list
  one%v = 1
  two = const(v=2)
  six%a = const(v=2)
  allocate(product :: six%b)
  select type (f => six%b)
  type is (product)
    f%a = const(v=3)
    f%b = one
  end select
  one%next => two
  two%next => six
  print *, six%eval(), one%total(), two%total()
  n => one
  do while (associated(n))
    select type (n)
    type is (const)
      print *, 'const', n%v
    type is (product)
      print *, 'product', n%a%eval()
    end select
    n => n%next
  end do
end program t35_oop2
