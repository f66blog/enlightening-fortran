! modules: use/only/rename, access control, re-export, module data and procedures
module kinds
  use, intrinsic :: iso_fortran_env, only: sp => real32, dp => real64, output_unit
  implicit none
contains
  pure integer function dummy_kind()
    dummy_kind = 4
  end function dummy_kind
end module kinds

module constants
  use kinds, only: dp, sp
  implicit none
  private
  real(dp), parameter, public :: pi = 4 * atan(1.0_dp), e = exp(1.0_dp)
  real(dp), parameter :: hidden = 42
  integer, public, protected :: hits = 0
  character(len=*), parameter, public :: greeting = 'module constant'
  public :: touch, dp, secret
contains
  subroutine touch(n)
    integer, intent(in) :: n
    hits = hits + n
  end subroutine touch
  real(dp) function secret()
    secret = hidden + private_part(0.5_sp)
  end function secret
  real(sp) function private_part(x)
    real(sp), intent(in) :: x
    private_part = x * 3
  end function private_part
end module constants

module stack
  implicit none
  integer, parameter :: cap = 100
  integer, private :: data(cap), top = 0
  integer, public :: table(4) = [10, 20, 30, 40]
  real(8), save :: grid(3, 2)
contains
  subroutine push(x)
    integer, intent(in) :: x
    if (top == cap) error stop 'stack full'
    top = top + 1
    data(top) = x
  end subroutine push
  integer function pop()
    pop = data(top)
    top = top - 1
  end function pop
  pure integer function depth() result(d)
    d = top
  end function depth
  ! hanoi has an internal procedure using its host's variables and arguments
  integer function hanoi(n, label) result(moves)
    integer, intent(in) :: n
    character(len=*), intent(in) :: label
    integer :: trace(0:20)
    integer, parameter :: unused = 1
    integer :: i
    trace = 0
    moves = 0
    call move(n, 1, 3, 2)
    print *, label, len(label), moves, (trace(i), i = 0, 4)
  contains
    recursive subroutine move(k, from, to, via)
      integer, intent(in) :: k, from, to, via
      if (k == 0) return
      call move(k - 1, from, via, to)
      moves = moves + 1
      trace(k) = trace(k) + 1
      if (k == n .and. n < 0) print *, label
      call move(k - 1, via, to, from)
    end subroutine move
  end function hanoi
end module stack

module linalg
  use constants
  use kinds, only: single => sp
  implicit none
contains
  subroutine power(a, n, x, lambda, steps)
    integer, intent(in) :: n, steps
    real(dp), intent(in) :: a(n, 0:n-1)
    real(dp), intent(inout) :: x(n)
    real(dp), intent(out) :: lambda
    integer :: s, i
    real(dp) :: y(20)
    do s = 1, steps
      call apply()
      lambda = norm()
      do i = 1, n
        x(i) = y(i) / lambda
      end do
    end do
  contains
    subroutine apply()
      integer :: i, j
      do i = 1, n
        y(i) = 0
        do j = 1, size(a, dim=2)
          y(i) = y(i) + a(i, j - 1) * x(j)
        end do
      end do
    end subroutine apply
    real(dp) function norm()
      integer :: i
      norm = 0
      do i = 1, n
        norm = max(norm, abs(y(i)))
      end do
      call touch(1)
      if (scaled(norm) < 0) norm = 0
    end function norm
    real(single) function scaled(v)
      real(dp), intent(in) :: v
      scaled = real(v * size(x), kind=single)
    end function scaled
  end subroutine power
  ! recursion with an internal procedure: each instance has its own host frame
  recursive integer function nest(n) result(r)
    integer, intent(in) :: n
    integer :: mine
    mine = n * n
    if (n > 0) then
      r = nest(n - 1) + get()
    else
      r = 0
    end if
  contains
    integer function get()
      get = mine
    end function get
  end function nest
end module linalg

program t06
  use stack, only: push, pop, depth, tab => table, grid, hanoi
  use linalg, eigen => power
  use kinds
  implicit none
  integer :: i
  real(dp) :: h(3,3), v(3), lam
  call push(1); call push(22); call push(333)
  print *, depth()
  i = pop()
  print *, i, depth(), tab
  tab(2) = -tab(3)
  print *, tab, size(tab)
  grid = 1.5_dp
  grid(3, 2) = pi
  print *, grid, e, greeting, len(greeting)
  h = 0
  do i = 1, 3
    h(i, i) = 2
    if (i > 1) h(i, i-1) = -1
    if (i < 3) h(i, i+1) = -1
    v(i) = i
  end do
  call eigen(h, 3, v, lam, 60)
  print *, lam, v, hits
  print *, secret(), nest(10)
  i = hanoi(5, 'five disks')
  print *, i, scope_test(3)
  call touch(5)
  print *, hits, dummy_kind()
contains
  integer function scope_test(n)
    use stack, only: depth => cap
    integer, intent(in) :: n
    real :: pi
    pi = 3
    scope_test = depth + n + int(pi)
  end function scope_test
end program t06
