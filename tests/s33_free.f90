! Automatic deallocation: if anything were left behind, the memory (16 MB in DOSBox) would run out.
! Checks itself (a program built by gfortran 13 crashes here)
module boxes
  implicit none
  integer, parameter :: n = 500
  type :: box
    integer, allocatable :: a(:)
    character(len=:), allocatable :: s
    type(box), allocatable :: inner
  end type box
contains
  function make(k) result(r)
    integer, intent(in) :: k
    type(box) :: r
    integer :: i
    r%a = [(k + i, i = 1, n)]
    r%s = 'box'
    allocate(r%inner)
    r%inner%a = [k]
  end function make
  function vector(k) result(r)
    integer, intent(in) :: k
    integer, allocatable :: r(:)
    integer, allocatable :: work(:)
    allocate(work(n), source=k)
    if (mod(k, 2) == 0) then
      r = work
      return
    end if
    r = work(1:n/2)
  end function vector
  elemental integer function first(b, i)
    type(box), intent(in) :: b
    integer, intent(in) :: i
    first = b%a(1) + i
  end function first
  subroutine fresh(b, v)
    type(box), intent(out) :: b
    integer, allocatable, intent(out) :: v(:)
    allocate(v(n), source=1)
    b%a = v
  end subroutine fresh
  integer function step(k) result(t)
    integer, intent(in) :: k
    type(box) :: b, c, three(3)
    type(box), allocatable :: h(:), one
    type(box), pointer :: p
    integer, allocatable :: v(:)
    integer :: i, w(3)
    b = make(k)
    c = b
    b = make(k + 1)
    three = make(k)
    h = [make(1), c]
    h = h(2:1:-1)
    allocate(one, source=make(k))
    one%inner = one%inner
    v = vector(k) + vector(k)
    w = first(make(k), [1, 2, 3])
    t = b%a(1) + c%a(2) + three(3)%a(3) + h(1)%a(4) + one%inner%a(1) + size(v) + sum(w)
    call fresh(b, v)
    call fresh(b, v)
    allocate(p)
    p = make(3)
    p = make(4)
    t = t + p%a(1)
    deallocate(p)
    do i = 1, 4
      block
        integer, allocatable :: z(:)
        type(box) :: y
        allocate(z(n))
        y = make(i)
        if (i == 2) cycle
        t = t + y%a(1)
        if (i == 3 .and. mod(k, 3) == 0) return
        if (i == 3) exit
      end block
    end do
    associate (x => make(k), y => vector(k))
      t = t + x%a(1) + size(y)
      if (mod(k, 3) == 1) return
    end associate
    t = -t
  end function step
end module boxes

program s33_free
  use boxes
  implicit none
  integer :: k, t, m
  do k = 1, 3000
    m = n / 2                              ! the same sum without any allocation
    if (mod(k, 2) == 0) m = n
    t = 8 * k + 11 + 9 + m + 5 + 2 + 4
    if (mod(k, 3) /= 0) t = t + k + 1 + m
    if (mod(k, 3) == 2) t = -t
    if (step(k) /= t) print *, 'wrong: ', k, step(k), t
  end do
  print *, 'all ok'
end program s33_free
