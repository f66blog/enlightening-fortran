! class(*): arguments, allocatable, pointers, components, arrays, select type
module m45
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  type :: point
    integer :: x = 1, y = 2
  end type point
  type, extends(point) :: named
    character(len=:), allocatable :: name
  end type named
  type :: node
    class(*), allocatable :: value
    type(node), allocatable :: next
  end type node
  type :: cell
    class(*), pointer :: p => null()
    class(*), allocatable :: list(:)
  end type cell
contains
  recursive subroutine show(x)
    class(*), intent(in) :: x
    select type (x)
    type is (integer)
      print *, 'integer', x
    type is (integer(int64))
      print *, 'integer(8)', x
    type is (real)
      print *, 'real', x
    type is (real(8))
      print *, 'real(8)', x
    type is (complex)
      print *, 'complex', x
    type is (complex(kind=8))
      print *, 'complex(8)', x
    type is (logical)
      print *, 'logical', x
    type is (character(len=*))
      print *, 'character', len(x), '[' // x // ']'
    type is (named)
      print *, 'named ', x%name, x%x
    class is (point)
      print *, 'some point', x%x, x%y
    class default
      print *, 'unknown'
    end select
  end subroutine show
  subroutine show_array(a)
    class(*), intent(in) :: a(:)
    integer :: i
    select type (a)
    type is (integer)
      print *, 'integers', a, sum(a)
    type is (real(8))
      print *, 'reals', a
    type is (character(*))
      print *, 'strings', len(a), (a(i) // '|', i = 1, size(a))
    class is (point)
      print *, 'points', a%x
    class default
      print *, 'array of', size(a)
    end select
  end subroutine show_array
  subroutine twice(x)
    class(*), intent(inout) :: x
    select type (x)
    type is (integer)
      x = 2 * x
    type is (real(8))
      x = 2 * x
    type is (character(*))
      x = x(len(x):) // x
    end select
  end subroutine twice
  subroutine maybe(x)
    class(*), intent(in), optional :: x
    if (present(x)) then
      call show(x)
    else
      print *, 'absent'
    end if
  end subroutine maybe
  subroutine pass_on(x)
    class(*), intent(in), optional :: x
    call maybe(x)
  end subroutine pass_on
  integer function size_of(x)
    class(*), intent(in) :: x
    size_of = 0
    select type (x)
    type is (integer);  size_of = 4
    type is (real(8));  size_of = 8
    type is (character(*)); size_of = len(x)
    end select
  end function size_of
  subroutine push(list, v)
    type(node), allocatable, intent(inout) :: list
    class(*), intent(in) :: v
    type(node), allocatable :: n
    allocate (n)
    allocate (n%value, source=v)
    call move_alloc(list, n%next)
    call move_alloc(n, list)
  end subroutine push
  recursive subroutine walk(list)
    type(node), intent(in) :: list
    call show(list%value)
    if (allocated(list%next)) call walk(list%next)
  end subroutine walk
end module m45

program t45
  use m45
  implicit none
  class(*), allocatable :: a, b, c(:), d(:, :)
  class(*), pointer :: p, q(:)
  integer, target :: i, k(5) = [1, 2, 3, 4, 5]
  real(8), target :: r = 2.5d0
  character(len=7), target :: s = 'fortran'
  character(len=:), allocatable :: dyn
  type(named), target :: nm
  type(node), allocatable :: list
  type(cell) :: cells(2), other
  nm%name = 'origin'
  i = 7
  call show(i)
  call show(i + 1)
  call show(10000000000_int64)
  call show(1.5)
  call show(r * 2)
  call show((1.0, 2.0))
  call show((1d0, 2d0))
  call show(i > 3)
  call show('text')
  call show(s(2:4))
  call show(trim('  abc   ') // s)
  call show(nm)
  call show(nm%point)
  call show(point(3, 4))
  dyn = repeat('ab', i)
  call show(dyn)
  call show('')
  call twice(i)
  call twice(r)
  call twice(s)
  call twice(k(3))
  print *, i, r, s, k
  call maybe()
  call maybe(i)
  call pass_on()
  call pass_on('given')
  print *, size_of(1), size_of(1d0), size_of('four'), size_of(.true.)
  call show_array(k)
  call show_array(k(5:1:-2))
  call show_array([1.5d0, 2.5d0])
  call show_array([point(5, 6), point(7, 8)])
  call show_array([.true., .false.])
  ! allocatable
  allocate (a, source=3)
  call show(a)
  a = 'now a string'
  call show(a)
  b = a
  a = 2.25d0
  call show(a)
  call show(b)
  b = nm
  call show(b)
  a = b
  deallocate (b)
  call show(a)
  allocate (real(8) :: b)
  select type (b)
  type is (real(8))
    b = 1d-3
  end select
  call show(b)
  deallocate (b)
  allocate (character(len=i - 10) :: b)
  select type (b)
  type is (character(*))
    b = 'abcdefgh'
  end select
  call show(b)
  deallocate (a)
  call move_alloc(b, a)
  print *, allocated(a), allocated(b)
  ! arrays
  allocate (c(3), source=[10, 20, 30])
  call show_array(c)
  call show(c(2))
  deallocate (c)
  allocate (c(4), source=k(1:4))
  call show_array(c(4:1:-1))
  allocate (integer :: d(2, 2))
  select type (d)
  type is (integer)
    d = reshape([1, 2, 3, 4], [2, 2])
  end select
  call show(d(2, 1))
  call show_array(d(2, :))
  ! pointers
  p => i
  call show(p)
  p => s
  call show(p)
  p => nm
  call show(p)
  p => k(2)
  call twice(p)
  print *, k(2), associated(p), associated(p, i)
  q => k(::2)
  call show_array(q)
  allocate (p, source=9.5d0)
  call show(p)
  deallocate (p)
  nullify (p)
  print *, associated(p)
  ! components
  call push(list, 1)
  call push(list, 'second')
  call push(list, nm)
  call push(list, 4d0)
  call walk(list)
  cells(1)%p => r
  allocate (cells(1)%list(2), source=[1d0, 2d0])
  cells(2) = cells(1)
  call show(cells(2)%p)
  call show_array(cells(2)%list)
  other = cells(1)
  deallocate (cells(1)%list)
  call show_array(other%list)
end program t45
