module lists
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: node
    integer :: value = 0
    type(node), pointer :: next => null()
  end type node
  type :: list
    integer :: n = 0
    type(node), pointer :: head => null(), tail => null()
  end type list
  type :: tree                             ! mutual reference with a type defined later
    type(leaf), pointer :: item => null()
    type(tree), pointer :: left => null(), right => null()
  end type tree
  type :: leaf
    character(len=8) :: name = 'none'
    integer :: count = 0
    type(tree), pointer :: owner => null()
  end type leaf
  type :: view
    real(dp), pointer :: x(:) => null(), m(:, :) => null()
    character(len=:), pointer :: s => null()
  end type view
  integer, pointer :: shared => null()
  integer, target :: store(10) = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
  interface show
    module procedure show_one, show_many
  end interface show
contains
  subroutine append(l, v)
    type(list), intent(inout) :: l
    integer, intent(in) :: v
    type(node), pointer :: p
    allocate(p)
    p%value = v
    if (associated(l%tail)) then
      l%tail%next => p
    else
      l%head => p
    end if
    l%tail => p
    l%n = l%n + 1
  end subroutine append

  subroutine print_list(l)
    type(list), intent(in) :: l
    type(node), pointer :: p
    p => l%head
    do while (associated(p))
      write (*, '(i5)', advance='no') p%value
      p => p%next
    end do
    print *, 'end', l%n
  end subroutine print_list

  subroutine reverse(l)
    type(list), intent(inout) :: l
    type(node), pointer :: p, q, r
    p => l%head
    l%tail => l%head
    nullify(q)
    do while (associated(p))
      r => p%next
      p%next => q
      q => p
      p => r
    end do
    l%head => q
  end subroutine reverse

  subroutine remove(l, v)                  ! all nodes with value v
    type(list), intent(inout) :: l
    integer, intent(in) :: v
    type(node), pointer :: p, before, old
    p => l%head
    before => null()
    do while (associated(p))
      if (p%value /= v) then
        before => p
        p => p%next
        cycle
      end if
      old => p
      p => p%next
      if (associated(before)) then
        before%next => p
      else
        l%head => p
      end if
      if (associated(l%tail, old)) l%tail => before
      deallocate(old)
      l%n = l%n - 1
    end do
  end subroutine remove

  subroutine clear(l)
    type(list), intent(inout) :: l
    type(node), pointer :: p
    do while (associated(l%head))
      p => l%head%next
      deallocate(l%head)
      l%head => p
    end do
    l = list()
  end subroutine clear

  recursive subroutine insert(t, name)
    type(tree), pointer, intent(inout) :: t
    character(len=*), intent(in) :: name
    if (.not. associated(t)) then
      allocate(t)
      allocate(t%item)
      t%item%name = name
      t%item%count = 1
      t%item%owner => t
    else if (name < t%item%name) then
      call insert(t%left, name)
    else if (name > t%item%name) then
      call insert(t%right, name)
    else
      t%item%count = t%item%count + 1
    end if
  end subroutine insert

  recursive subroutine walk(t, depth)
    type(tree), pointer, intent(in) :: t
    integer, intent(in) :: depth
    if (.not. associated(t)) return
    call walk(t%left, depth + 1)
    print *, depth, t%item%name, t%item%count, associated(t%item%owner, t)
    call walk(t%right, depth + 1)
  end subroutine walk

  recursive subroutine fell(t)
    type(tree), pointer, intent(inout) :: t
    if (.not. associated(t)) return
    call fell(t%left)
    call fell(t%right)
    deallocate(t%item)
    deallocate(t)
  end subroutine fell

  function find(l, v) result(p)
    type(list), intent(in) :: l
    integer, intent(in) :: v
    type(node), pointer :: p
    p => l%head
    do while (associated(p))
      if (p%value == v) return
      p => p%next
    end do
  end function find

  function every(a, step) result(p)
    integer, target, intent(in) :: a(:)
    integer, intent(in) :: step
    integer, pointer :: p(:)
    p => a(::step)
  end function every

  function smaller(a, b) result(p)
    integer, pointer, intent(in) :: a, b
    integer, pointer :: p
    p => a
    if (b < a) p => b
  end function smaller

  subroutine show_one(p)
    integer, pointer, intent(in) :: p
    if (associated(p)) then
      print *, 'one', p
    else
      print *, 'nothing'
    end if
  end subroutine show_one
  subroutine show_many(p)
    integer, pointer, intent(in) :: p(:)
    print *, 'many', lbound(p), ubound(p), p
  end subroutine show_many

  subroutine make(p, n)
    real(dp), pointer, intent(out) :: p(:)
    integer, intent(in) :: n
    integer :: i
    allocate(p(0:n-1))
    p = [(real(i, kind=dp) / 2, i = 1, n)]
  end subroutine make

  pure integer function length(head) result(n)
    type(node), intent(in) :: head
    n = 1
    if (associated(head%next)) n = 2
  end function length

  subroutine double(a, n)                  ! explicit shape: copy in, copy out
    integer, intent(in) :: n
    integer, intent(inout) :: a(n)
    a = 2 * a
  end subroutine double
  subroutine assumed(a)
    integer, intent(inout) :: a(0:)
    a(0) = -a(0)
    a(ubound(a, dim=1)) = -a(ubound(a, dim=1))
  end subroutine assumed
end module lists

program t29_pointer
  use lists
  implicit none
  type(list) :: l
  type(tree), pointer :: t
  type(node), pointer :: p
  type(node), target :: fixed(3)
  type(view) :: w
  integer, target :: a(12), i4, m(4, 5)
  integer, pointer :: q(:), r(:), pm(:, :), one, two
  integer, allocatable, target :: heap(:)
  real(dp), target :: grid(3, 4), x
  real(dp), pointer :: row(:), px
  character(len=10), target :: text(3)
  character(len=10), pointer :: pt(:), ps
  character(len=:), pointer :: ds
  logical, pointer :: flag
  integer :: i, j, stat
  ! --- lists
  do i = 1, 6
    call append(l, mod(i * i, 7))
  end do
  call print_list(l)
  call reverse(l)
  call print_list(l)
  call remove(l, 4)
  call print_list(l)
  call remove(l, 1)
  call print_list(l)
  p => find(l, 2)
  print *, associated(p), associated(find(l, 99))
  p%value = 22
  call print_list(l)
  call append(l, 5)
  call print_list(l)
  print *, length(l%head)
  call clear(l)
  call print_list(l)
  ! --- tree
  nullify(t)
  call insert(t, 'mango')
  call insert(t, 'apple')
  call insert(t, 'pear')
  call insert(t, 'fig')
  call insert(t, 'apple')
  call insert(t, 'zucchini')
  call walk(t, 0)
  call fell(t)
  print *, associated(t)
  ! --- array sections
  a = [(i, i = 1, 12)]
  q => a
  print *, lbound(q), ubound(q), sum(q), associated(q, a)
  q => a(2:12:3)
  print *, lbound(q), ubound(q), q, associated(q, a)
  q = q * 10
  print *, a
  q(2:3) = [-1, -2]
  print *, a, size(q), maxval(q), q(4)
  r => q(4:1:-1)
  print *, r
  r = q                                    ! overlap: the right side comes first
  print *, q
  call double(q, size(q))
  print *, a
  call assumed(q)
  print *, a
  q(5:) => a(3:6)
  print *, lbound(q), ubound(q), q
  pm(1:3, 0:3) => a
  print *, shape(pm), lbound(pm), pm(:, 2), pm(3, :)
  pm(2, :) = 0
  print *, a
  m = reshape([(i, i = 1, 20)], [4, 5])
  q => m(2, :)
  print *, q
  r => m(:, 3)
  r = r + 100
  print *, m(:, 3), q
  q(1:4) => a(::3)
  print *, q
  pm => m(2:3, ::2)
  print *, shape(pm), pm
  pm = transpose(reshape([1, 2, 3, 4, 5, 6], [3, 2]))
  print '(5i5)', transpose(m)
  q => every(a, 5)
  print *, q, associated(q, a(::5)), associated(q, a)
  print *, sum(every(store, 3)), store(1:2) + every(store, 9)
  ! --- scalars
  one => i4
  i4 = 5
  one = one + 1
  print *, one, i4, associated(one, i4)
  two => a(7)
  two = -7
  print *, a(7), associated(one, two), smaller(one, two)
  one => smaller(one, two)
  print *, associated(one, two), associated(one, a(7))
  one = 3
  print *, a(7), one + two
  call show(one)
  nullify(one)
  call show(one)
  q => a(1:3)
  call show(q)
  shared => store(4)
  shared = 44
  print *, store
  a = shared + a                           ! no overlap
  shared => a(1)
  a = shared * 2                           ! the element changes on the way
  print *, a
  ! --- allocation
  allocate(q(-1:2), stat=stat)
  q = [3, 1, 4, 1]
  print *, stat, lbound(q), ubound(q), q
  r => q
  deallocate(q)
  print *, associated(q)
  call make(row, 4)
  print *, lbound(row), row
  px => row(2)
  px = 9
  print *, row
  deallocate(row)
  allocate(heap(5), source=7)
  q => heap(2:4)
  q = 0
  print *, heap
  allocate(flag)
  flag = .true.
  print *, flag, .not. flag, flag .and. i4 > 3
  deallocate(flag)
  ! --- components
  grid = reshape([(real(i, kind=dp), i = 1, 12)], [3, 4])
  w%x => grid(2, :)
  w%m => grid
  w%x(3) = -1
  w%m(1, 1) = sqrt(2.0_dp)
  print '(3f8.3)', grid
  print *, size(w%m), sum(w%x), w%x(2) * w%x(4)
  do i = 1, 3
    fixed(i)%value = i * i
    if (i > 1) fixed(i-1)%next => fixed(i)
  end do
  fixed(3)%next => fixed(1)
  p => fixed(1)
  do i = 1, 7
    write (*, '(i4)', advance='no') p%next%next%value
    p => p%next
  end do
  print *
  fixed(1) = node(100, fixed(1)%next)
  print *, p%value, fixed(3)%next%value, fixed(1)%next%value
  p => fixed(2)
  p = node(7, null())
  print *, fixed%value, associated(fixed(2)%next)
  ! --- strings
  text = ['alpha     ', 'beta      ', 'gamma     ']
  pt => text(::2)
  print *, pt, len(pt)
  ps => pt(2)
  ps(1:1) = 'G'
  print *, text, trim(ps) // '!', len_trim(ps)
  allocate(character(len=5) :: ds)
  ds = 'hello world'
  print *, ds, len(ds)
  deallocate(ds)
  ds => text(2)(2:4)
  print *, ds, len(ds)
  w%s => text(1)
  print *, w%s // '|', len(w%s)
  x = 2.5_dp
  px => x
  print *, px**2 + x, sin(px) == sin(x)
  associate (first => pt(1), all => w%m)
    first = 'omega'
    all(3, 4) = 0
  end associate
  print *, text(1), grid(3, 4)
  do j = 1, 2
    block
      integer, pointer :: inner
      nullify(inner)
      inner => m(j, j)
      inner = 1000 + j
    end block
  end do
  print *, m(1, 1), m(2, 2)
end program t29_pointer
