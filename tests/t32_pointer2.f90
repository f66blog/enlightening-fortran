module mixed
  implicit none
  type :: item
    integer :: id = 0
    real :: x(2) = 0.0
    character(len=3) :: tag = 'abc'
    integer, allocatable :: own(:)
    integer, pointer :: lent(:) => null()
    type(item), pointer :: up => null()
  end type item
  interface kind_of
    module procedure of_pointer, of_allocatable
  end interface kind_of
contains
  subroutine of_pointer(p)
    integer, pointer, intent(inout) :: p(:)
    print *, 'pointer', associated(p)
  end subroutine of_pointer
  subroutine of_allocatable(p)
    integer, allocatable, intent(inout) :: p(:)
    print *, 'allocatable', allocated(p)
  end subroutine of_allocatable
  subroutine maybe(p, q)
    integer, pointer, optional, intent(in) :: p
    character(len=*), optional, intent(in) :: q
    if (present(p)) print *, 'p', associated(p)
    if (present(q)) print *, 'q', q
  end subroutine maybe
  subroutine relay(p)
    integer, pointer, optional, intent(in) :: p
    call maybe(p)
    call maybe(q='x')
  end subroutine relay
  function make_item(n) result(r)
    integer, intent(in) :: n
    type(item) :: r
    r%id = n
    r%own = [n, n + 1]
    allocate(r%lent(n))
    r%lent = -n
  end function make_item
  function new_item(n) result(p)
    integer, intent(in) :: n
    type(item), pointer :: p
    allocate(p)
    p = make_item(n)
    p%tag = 'new'
  end function new_item
  function name_of(p) result(r)
    type(item), target, intent(in) :: p
    character(len=3), pointer :: r
    r => p%tag
  end function name_of
  subroutine fill(a, n, m)
    integer, intent(in) :: n, m
    integer, intent(out) :: a(n, m)
    integer :: i, j
    do j = 1, m
      do i = 1, n
        a(i, j) = 10 * i + j
      end do
    end do
  end subroutine fill
  subroutine only_out(p, q)
    integer, pointer, intent(out) :: p
    type(item), pointer, intent(out) :: q(:)
    allocate(p, q(2))
    p = 1
  end subroutine only_out
end module mixed

program t32_pointer2
  use mixed
  implicit none
  type(item), target :: a(4), one
  type(item), pointer :: p, q(:)
  type(item) :: b
  integer, pointer :: ids(:), i1, grid(:, :), part(:, :), line(:)
  real, pointer :: xs(:)
  character(len=3), pointer :: tags(:)
  integer, allocatable :: al(:)
  integer, target :: base(6, 6), zero(0)
  integer :: i, j
  character(len=20) :: buffer
  do i = 1, 4
    a(i) = make_item(i)
  end do
  ids => a%id
  print *, ids, lbound(ids), size(ids)
  ids(2:3) = ids(3:2:-1)
  print *, a%id
  ids => a(4:2:-2)%id
  print *, ids
  tags => a%tag
  tags(::3) = ['one', 'two']
  print *, a%tag
  xs => a(3)%x
  xs = [1.5, 2.5]
  print *, a(3)%x, a(2)%x
  one = a(2)                               ! own is copied, lent is shared
  one%own(1) = 77
  one%lent(1) = 88
  print *, a(2)%own, a(2)%lent, one%own, associated(one%lent, a(2)%lent)
  q => a(2:3)
  q(1)%up => q(2)
  q(2)%up => a(1)
  print *, q(1)%up%up%id, a(2)%up%id, associated(q(1)%up, a(3))
  q%id = q%id + 100
  print *, a%id
  ids => q(2)%own
  ids(1) = -5
  print *, a(3)%own
  p => new_item(3)
  p%up => p
  print *, p%id, p%tag, p%own, p%lent, p%up%up%up%id
  b = p
  deallocate(p%lent)
  deallocate(p)
  print *, b%own, b%tag, associated(b%up)
  print *, name_of(one) // '!', len(name_of(a(1)))
  do i = 1, 4
    deallocate(a(i)%lent)
  end do
  ! --- arguments
  nullify(line)
  call kind_of(line)
  call kind_of(al)
  nullify(i1)
  call relay()
  call relay(i1)
  allocate(i1)
  call relay(i1)
  deallocate(i1)
  call only_out(i1, q)
  print *, i1, q%id, associated(q(1)%up), allocated(q(2)%own)
  deallocate(i1, q)
  ! --- rank 2
  base = 0
  part => base(2:6:2, 1:6:3)
  call fill(part, 3, 2)
  print '(6i4)', base
  grid(0:1, 5:7) => base(:, 1)
  print *, lbound(grid), ubound(grid), grid
  call fill(grid, 2, 3)
  print *, base(:, 1)
  line(1:36) => base
  print *, sum(line), line(8), maxloc(line)
  line => base(3, :)
  line = line + base(:, 1)                 ! row and column meet in one element
  print *, base(3, :)
  part => grid(1:0:-1, :)
  print *, part
  line => zero
  print *, associated(line), associated(line, zero), size(line)
  buffer = '11 22 33'
  line => base(1:5:2, 6)
  read (buffer, *) line
  print *, base(:, 6)
  read (buffer, *) (line(j), j = 3, 1, -1)
  write (buffer, '(3i5)') line
  print *, buffer
  ! --- where, sums and loops through pointers
  line => base(:, 2)
  line = [(i, i = -3, 2)]
  where (line < 0) line = -line
  print *, line, dot_product(line, line), any(line == 0), count(line > 1)
  do concurrent (i = 1:6)
    line(i) = line(i) * i
  end do
  print *, base(:, 2)
  al = line
  al(1) = 0
  print *, al, line(1)
end program t32_pointer2
