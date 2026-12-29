! When finalization occurs (Fortran 2018, 7.5.6.3): the values of constructors are not finalized,
! results of functions are. Checks itself; gfortran 13 agrees with -std=f2018 except for the order
! of local variables
module fin
  implicit none
  type :: base
    integer :: i = 0
  contains
    final :: end_base
  end type base
  type, extends(base) :: child
    integer :: j = 0
  contains
    final :: end_child
  end type child
  type :: part                             ! elemental: also for arrays
    integer :: k = 0
  contains
    final :: end_part
  end type part
  type :: whole
    type(base) :: b
    type(part) :: p(2)
    integer, allocatable :: data(:)
    type(base), allocatable :: more
  end type whole
  type :: buffer                           ! owns the target of a pointer
    integer, pointer :: p(:) => null()
  contains
    final :: end_buffer
  end type buffer
  integer :: parts = 0, buffers = 0
  character(len=200) :: log = ' '
contains
  subroutine check(what, expected)
    character(len=*), intent(in) :: what, expected
    if (log /= expected) print *, 'wrong: ', what, ': ', trim(log), ' expected: ', expected
    log = ' '
  end subroutine check
  subroutine note(letter, i)
    character(len=*), intent(in) :: letter
    integer, intent(in) :: i
    character(len=12) :: t
    write (t, '(a, i0)') letter, i
    log = trim(log) // ' ' // t
  end subroutine note
  subroutine end_base(x)
    type(base), intent(inout) :: x
    call note('b', x%i)
    x%i = -x%i
  end subroutine end_base
  subroutine end_child(x)
    type(child), intent(inout) :: x
    call note('c', x%i)
  end subroutine end_child
  impure elemental subroutine end_part(x)
    type(part), intent(inout) :: x
    parts = parts + 1 + 0 * x%k
  end subroutine end_part
  subroutine end_buffer(x)
    type(buffer), intent(inout) :: x
    if (.not. associated(x%p)) return
    deallocate(x%p)
    buffers = buffers - 1
  end subroutine end_buffer
  function new_base(i) result(r)
    integer, intent(in) :: i
    type(base) :: r
    r%i = i
  end function new_base
  function make(kind) result(r)
    integer, intent(in) :: kind
    class(base), allocatable :: r
    if (kind == 1) then
      allocate(base :: r)
    else
      allocate(child :: r)
    end if
    r%i = kind
  end function make
  integer function peek(x)
    class(base), intent(in) :: x
    peek = x%i
  end function peek
  subroutine open_buffer(b, n)
    type(buffer), intent(out) :: b
    integer, intent(in) :: n
    allocate(b%p(n))
    buffers = buffers + 1
  end subroutine open_buffer
  subroutine locals(early)
    logical, intent(in) :: early
    type(base) :: a
    type(child) :: c
    type(base), allocatable :: h
    type(base), save :: s
    a%i = 1
    c%i = 2
    c%j = 3
    allocate(h)
    h%i = 4
    s%i = 5
    if (early) return
    call note('late', 0)
  end subroutine locals
  subroutine out(x)
    class(base), intent(out) :: x
    call note('in', x%i)
  end subroutine out
end module fin

program s37_final
  use fin
  implicit none
  type(base) :: a, b, v(2)
  type(child) :: c
  type(whole) :: w
  class(base), allocatable :: x, y
  type(base), allocatable :: h, g
  type(base), pointer :: p
  type(part) :: q(3)
  type(part), allocatable :: r(:)
  type(buffer) :: buf
  integer :: i
  log = ' '
  a = base(10)
  call check('constructor', ' b0')
  b = a
  call check('variable', ' b0')
  a = a
  call check('itself', ' b10')
  if (a%i /= 10) print *, 'wrong: value of a = a', a%i
  a = new_base(20)
  call check('function', ' b10 b20')
  c = child(1, 2)
  c = child(3, 4)
  call check('extended type', ' c0 b0 c1 b1')
  c%base = base(5)
  call check('part of an object', ' b3')
  call locals(.true.)
  call check('locals', ' b1 c2 b2 b4')
  call locals(.false.)
  call check('locals', ' late0 b1 c2 b2 b4')
  v = [base(1), base(2)]
  call check('array without elemental procedure', ' ')
  v(1) = base(3)
  call check('array element', ' b1')
  h = base(30)
  call check('not allocated', ' ')
  h = base(31)
  call check('allocated', ' b30')
  allocate(g, source=h)
  call check('source', ' ')
  call move_alloc(g, h)
  call check('move_alloc', ' b31')
  deallocate(h)
  call check('deallocate', ' b31')
  allocate(p)
  p%i = 40
  deallocate(p)
  call check('pointer', ' b40')
  x = base(50)
  x = child(51, 52)
  x = child(53, 54)
  call check('class', ' b50 c51 b51')
  allocate(y, source=x)
  x = base(55)
  deallocate(y)
  call check('class, source', ' c53 b53 c53 b53')
  call out(x)
  call out(c)
  call check('intent(out)', ' b55 in0 c5 b5 in0')
  x = make(2)
  call check('allocatable function', ' b0 c2 b2')
  i = peek(make(1)) + peek(new_base(3))
  call check('results as arguments', ' b1 b3')
  w%b%i = 60
  allocate(w%more)
  w%more%i = 61
  log = ' '
  parts = 0
  w = whole(base(62), [part(1), part(2)], [1, 2, 3], base(63))
  call check('components', ' b60 b61')
  if (parts /= 2 .or. w%b%i /= 62 .or. w%more%i /= 63 .or. sum(w%data) /= 6) print *, 'wrong: components', parts
  deallocate(w%more)
  call check('component', ' b63')
  parts = 0
  q = part(1)
  if (parts /= 3) print *, 'wrong: elemental 1', parts
  q(2:3) = [part(2), part(3)]
  if (parts /= 5) print *, 'wrong: elemental 2', parts
  allocate(r(4))
  r = q                                    ! other shape: four old elements
  if (parts /= 9) print *, 'wrong: elemental 3', parts
  r = q
  if (parts /= 12) print *, 'wrong: elemental 4', parts
  deallocate(r)
  if (parts /= 15) print *, 'wrong: elemental 5', parts
  do i = 1, 3
    block
      type(base) :: t
      t%i = 70 + i
      if (i == 2) exit
    end block
  end do
  call check('block', ' b71 b72')
  call open_buffer(buf, 10)
  call open_buffer(buf, 20)
  if (buffers /= 1 .or. size(buf%p) /= 20) print *, 'wrong: buffer', buffers
  buf = buffer()
  if (buffers /= 0) print *, 'wrong: buffer', buffers
  print *, 'all ok'
end program s37_final
