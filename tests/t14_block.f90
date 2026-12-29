! block constructs: scope, lifetime, named exit, nesting, use and import inside
module work
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  integer :: level = 0
  type :: counter
    integer :: n = 5
    integer, allocatable :: seen(:)
  end type counter
contains
  integer function find(a, x) result(pos)
    integer, intent(in) :: a(:), x
    integer :: i
    search: block
      integer :: last
      last = size(a)
      do i = 1, last
        if (a(i) == x) exit search
      end do
      pos = 0
      return
    end block search
    pos = i
  end function find
  recursive function nested(n) result(s)
    integer, intent(in) :: n
    integer :: s
    integer :: i
    s = 0
    do i = 1, 3
      block
        integer :: tmp(n + i)
        type(counter) :: c
        character(len=n + i) :: text
        tmp = i
        text = repeat('x', 40)
        c%n = c%n + 1
        c%seen = tmp
        if (n > 0 .and. i == 2) then
          s = s + nested(n - 1)
          cycle
        end if
        s = s + sum(tmp) + c%n + size(c%seen) + len(text) + len_trim(text)
        if (s > 100000) return
      end block
    end do
  end function nested
  subroutine host(k)
    integer, intent(in) :: k
    integer :: v(3), i
    v = [1, 2, 3]
    block
      integer :: v(2), w
      v = k
      w = sum(v)
      call inner(w)
      print *, 'inner v', v, w
    end block
    print *, 'outer v', v
    do i = 1, 2
      block
        integer, save :: calls = 0
        integer, allocatable :: a(:)
        print *, 'fresh', allocated(a), calls
        calls = calls + 1
        allocate(a(i))
      end block
    end do
  contains
    subroutine inner(x)
      integer, intent(inout) :: x
      block
        integer :: k2
        k2 = k + v(3)
        x = x + k2
        v(1) = k2
      end block
    end subroutine inner
  end subroutine host
end module work

program t14
  use work
  implicit none
  integer :: i, j, n, total
  real(dp) :: x
  character(len=:), allocatable :: s
  i = 10
  x = 2.5_dp
  block
    integer :: i
    real :: x
    i = 1
    x = 0.5
    print *, 'in ', i, x
    deep: block
      character(len=3) :: i
      i = 'abc'
      print *, 'deep ', i
    end block deep
    print *, 'in ', i
  end block
  print *, 'out', i, x
  print *, find([4, 7, 9], 9), find([4, 7, 9], 5)
  print *, nested(0), nested(3)
  call host(20)
  call host(30)
  n = 4
  total = 0
  outer: do i = 1, 5
    work_area: block
      real(dp) :: m(n, i)
      integer :: k
      m = i
      do k = 1, 10
        if (k * i > 12) exit work_area
        if (k * i == 10) cycle outer
        if (total > 60) exit outer
        total = total + nint(sum(m(:, 1))) / n + size(m)
      end do
      total = total + 1000
    end block work_area
    total = total + 1
  end do outer
  print *, i, total
  check: if (total > 0) then
    if (n == 4) exit check
    print *, 'not printed'
  end if check
  pick: select case (n)
  case (4)
    do j = 1, 3
      if (j == 2) exit pick
    end do
    print *, 'not printed'
  end select pick
  print *, 'j', j
  do i = 1, 3
    block
      use work, only: lev => level
      character(len=i * 2) :: t
      type :: pair
        integer :: a, b
      end type pair
      type(pair) :: p
      integer, parameter :: ten = 10
      t = repeat('ab', 5)
      do j = 1, 3
        s = t // '|' // trim(t)
        lev = lev + len(s)
      end do
      p = pair(ten, i)
      print *, t, p, s, lev
    end block
  end do
  print *, level
end program t14
