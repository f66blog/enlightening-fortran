module ops
  implicit none
  type :: button                           ! the interface comes later and uses the type
    character(len=6) :: label = ' '
    integer :: count = 0
    procedure(handler), pointer, nopass :: action => null()
  end type button
  type :: entry
    character(len=5) :: name = ' '
    procedure(real_function), pointer, nopass :: f => null()
  end type entry
  abstract interface
    subroutine plain()
    end subroutine plain
    subroutine handler(b, n)
      import :: button
      type(button), intent(inout) :: b
      integer, intent(in) :: n
    end subroutine handler
    pure real function real_function(x)
      real, intent(in) :: x
    end function real_function
    function words(n) result(r)
      integer, intent(in) :: n
      character(len=n) :: r
    end function words
    function grow(a) result(r)
      integer, intent(in) :: a(:)
      integer, allocatable :: r(:)
    end function grow
  end interface
  procedure(real_function), pointer :: current => null()
  procedure(square), pointer, private :: hidden => null()     ! a module procedure as interface
contains
  pure real function square(x)
    real, intent(in) :: x
    square = x * x
  end function square
  pure real function half(x)
    real, intent(in) :: x
    half = x / 2
  end function half
  subroutine press(b, n)
    type(button), intent(inout) :: b
    integer, intent(in) :: n
    b%count = b%count + n
    print *, 'press ', b%label, b%count
  end subroutine press
  subroutine swap_action(b, n)
    type(button), intent(inout) :: b
    integer, intent(in) :: n
    print *, 'first ', b%label, n
    b%action => press
  end subroutine swap_action
  real function integral(f, a, b)
    procedure(real_function) :: f
    real, intent(in) :: a, b
    integer :: i
    integral = 0
    do i = 1, 100
      integral = integral + f(a + (i - 0.5) * (b - a) / 100)
    end do
    integral = integral * (b - a) / 100
  end function integral
  subroutine choose(which)
    integer, intent(in) :: which
    select case (which)
    case (1);     current => square
    case (2);     current => half
    case default; nullify(current)
    end select
    hidden => current
  end subroutine choose
  logical function same()
    same = associated(hidden, current)
  end function same
  function stars(n) result(r)
    integer, intent(in) :: n
    character(len=n) :: r
    r = repeat('*', n)
  end function stars
  function twice(a) result(r)
    integer, intent(in) :: a(:)
    integer, allocatable :: r(:)
    r = [a, a]
  end function twice
  subroutine host(scale)                   ! pointers to internal procedures
    integer, intent(in) :: scale
    procedure(handler), pointer :: p
    type(button) :: b
    integer :: calls
    calls = 0
    b%label = 'inner'
    p => inside
    call p(b, 3)
    call p(b, 4)
    b%action => p
    call b%action(b, 5)
    print *, b%count, calls, associated(b%action, inside), associated(b%action, press)
  contains
    subroutine inside(b, n)
      type(button), intent(inout) :: b
      integer, intent(in) :: n
      calls = calls + 1
      b%count = b%count + scale * n
    end subroutine inside
  end subroutine host
end module ops

program t30_procptr
  use ops
  implicit none
  type(button) :: b, many(3)
  type(entry) :: table(3)
  type(entry), pointer :: e
  procedure(real_function), pointer :: f, g
  procedure(words), pointer :: w
  procedure(grow), pointer :: more
  procedure(plain), pointer :: hello
  integer :: i
  f => square
  print *, f(3.0), f(f(2.0)), integral(f, 0.0, 3.0)
  g => f
  f => half
  print *, f(3.0), g(3.0), associated(f), associated(f, g), associated(g, square)
  nullify(f)
  print *, associated(f), associated(f, g)
  do i = 1, 3
    call choose(i)
    if (associated(current)) print *, current(5.0), same()
  end do
  print *, same()
  b%label = 'ok'
  b%action => swap_action
  call b%action(b, 1)
  call b%action(b, 2)
  call b%action(b, 3)
  many%label = ['red   ', 'green ', 'blue  ']
  many(1)%action => press
  many(3) = many(1)
  many(3)%label = 'copy'
  do i = 1, 3
    if (associated(many(i)%action)) call many(i)%action(many(i), 10 * i)
  end do
  table(1) = entry('sq', square)
  table(2) = entry('half', half)
  table(3) = entry('none', null())
  do i = 1, 3
    if (.not. associated(table(i)%f)) cycle
    print *, table(i)%name, table(i)%f(8.0), table(i)%f(1.0) + 1
  end do
  allocate(e)
  e%f => table(1)%f
  print *, e%f(1.5), associated(e%f, table(1)%f)
  deallocate(e)
  w => stars
  print *, w(5) // '|', len(w(3))
  more => twice
  print *, more([1, 2, 3]), size(more([5]))
  call host(2)
  hello => greet
  call hello()
contains
  subroutine greet()
    print *, 'hello', i
  end subroutine greet
end program t30_procptr
