! optional and keyword arguments, allocatable scalars, linked lists
module args
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type :: node
    integer :: value
    type(node), allocatable :: next
  end type node
  type :: config
    character(len=:), allocatable :: name
    real(dp), allocatable :: scale
    integer, allocatable :: sizes(:)
    logical :: verbose = .false.
  end type config
contains
  subroutine report(a, b, c, text, v, z)
    integer, intent(in) :: a
    integer, intent(in), optional :: b
    real(dp), intent(out), optional :: c
    character(len=*), intent(in), optional :: text
    integer, intent(in), optional :: v(:)
    type(config), intent(in), optional :: z
    integer :: bb
    bb = -1
    if (present(b)) bb = b
    if (present(c)) c = a * 0.5_dp
    print *, a, bb, present(b), present(c), present(text), present(v), present(z)
    if (present(text)) print *, 'text ', text, len(text)
    if (present(v)) print *, 'v', v, size(v)
    if (present(z)) print *, 'z ', z%name, z%sizes
  end subroutine report
  recursive subroutine relay(b, text, v, depth)
    integer, intent(in), optional :: b
    character(len=*), intent(in), optional :: text
    integer, intent(in), optional :: v(:)
    integer, intent(in) :: depth
    if (depth > 0) then
      call relay(b, text, v, depth - 1)
    else
      call report(depth, b, text=text, v=v)
    end if
  end subroutine relay
  pure integer function clamp(x, lo, hi) result(r)
    integer, intent(in) :: x
    integer, intent(in), optional :: lo, hi
    r = x
    if (present(lo)) r = max(r, lo)
    if (present(hi)) r = min(r, hi)
  end function clamp
  subroutine maybe(x, s)
    integer, allocatable, intent(inout), optional :: x
    character(len=:), allocatable, intent(out), optional :: s
    if (present(x)) then
      if (.not. allocated(x)) x = 10
      x = x + 1
    end if
    if (present(s)) s = 'set'
  end subroutine maybe
  recursive subroutine push(list, value)
    type(node), allocatable, intent(inout) :: list
    integer, intent(in) :: value
    if (.not. allocated(list)) then
      allocate(list)
      list%value = value
    else if (value < list%value) then
      call insert_front(list, value)
    else
      call push(list%next, value)
    end if
  end subroutine push
  subroutine insert_front(list, value)
    type(node), allocatable, intent(inout) :: list
    integer, intent(in) :: value
    type(node), allocatable :: head
    allocate(head)
    head%value = value
    call move_alloc(list, head%next)
    call move_alloc(head, list)
  end subroutine insert_front
  recursive integer function total(list) result(t)
    type(node), allocatable, intent(in) :: list
    t = 0
    if (allocated(list)) t = list%value + total(list%next)
  end function total
  recursive subroutine show(list)
    type(node), allocatable, intent(in) :: list
    if (.not. allocated(list)) return
    print *, list%value, allocated(list%next)
    call show(list%next)
  end subroutine show
  subroutine half(x)
    integer, intent(inout) :: x
    x = x / 2
  end subroutine half
end module args

program t13
  use args
  implicit none
  type(node), allocatable :: list
  type(config) :: c1, c2
  integer, allocatable :: n
  integer :: i, a(6)
  real(dp) :: r
  character(len=:), allocatable :: s
  a = [(i, i = 1, 6)]
  call report(1)
  call report(2, 7)
  call report(3, c=r, text='abc')
  call report(b=4, a=5, v=a(1:6:2))
  call report(6, v=[9, 8])
  c1%name = 'first'
  c1%sizes = [3, 1]
  call report(text=c1%name // '!', z=c1, a=7)
  print *, r
  call relay(depth=3)
  call relay(5, 'deep', a(2:3), 2)
  call relay(v=a, depth=1)
  print *, clamp(5), clamp(5, 7), clamp(5, hi=3), clamp(hi=8, lo=6, x=50), sum([(clamp(i, 2, 4), i = 1, 5)]), clamp(x=1)
  call maybe()
  call maybe(n)
  call maybe(n, s)
  call half(n)
  print *, n, s, n * 2 + 1, allocated(n)
  deallocate(n)
  print *, allocated(n)
  do i = 1, 6
    call push(list, mod(i * 5, 7))
  end do
  call show(list)
  deallocate(list%next%next%next)
  print *, total(list)
  c1%scale = 2.5_dp
  c2 = c1
  c2%scale = c2%scale * 2
  c2%name = c2%name // '+' // c1%name
  c2%sizes(1) = 99
  c1%verbose = c2%scale > c1%scale
  print *, c1%name, c1%scale, c1%sizes, c1%verbose, c2%name, c2%scale, c2%sizes, c2%verbose
  c2 = config('lit', sizes=[1, 2, 3])
  print *, c2%name, allocated(c2%scale), size(c2%sizes)
end program t13
