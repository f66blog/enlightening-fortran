! constant expressions: components, strings, derived types
module m3
  implicit none
  type t
    integer :: a = 1
    integer, allocatable :: b
    integer, allocatable :: c(:)
  end type
  type s
    real :: x(3) = [1.0, 2.0, 3.0] / 2
    character(len=4) :: n(2) = ['ab', 'cd'] // 'x'
    integer :: big(1000) = 7
    logical :: f = any([1,2,3] == 2)
  end type
  type(s), parameter :: ps(2) = [s(n='zz'), s(x=[4.0, 5.0, 6.0])]
  integer, private :: k
  integer, parameter :: ident(3,3) = reshape([1,0,0,0,1,0,0,0,1], [3,3]), five = size(ident) - 4
  integer, parameter :: e0(0) = [integer ::], s0 = sum(e0), p0 = product(e0), h0 = maxval(e0)
  logical, parameter :: a0 = all([logical ::]), o0 = any([logical ::])
  character(len=3), parameter :: words(2,2) = reshape(['abc', 'def', 'ghi', 'jkl'], [2,2])
  character(len=*), parameter :: w12 = words(1,2) // words(2,1)(3:3), col(2) = words(:,2), sub(2) = words(2,:)(2:3)
  real(8), parameter :: xs(5) = [(0.25d0 * k, k = 0, 4)], ys(5) = exp(-xs**2), total = sum(ys), mean = total / size(ys)

  real, parameter :: tbl(4) = [real :: 1, 2.5d0, (3, k=1,2)]
contains
  pure integer function n_of(i)
    integer, intent(in) :: i
    integer, parameter :: map(3) = [30, 20, 10]
    n_of = map(i)
  end function
end module
program p
  use m3
  implicit none
  type(t), allocatable :: y(:)
  type(s) :: v
  integer :: i
  y = [t ::]
  print *, size(y)
  y = [t :: t(3), t(4)]
  print *, size(y), y%a, allocated(y(1)%b)
  y = [t(1, null()), t(2, 5), t(3, c=null(), b=6)]
  print *, size(y), y%a, (allocated(y(i)%b), i=1,3), allocated(y(3)%c)
  print *, v%x, v%n, sum(v%big), v%f
  print *, ps(1)%n, ps(1)%x, ps(2)%n, ps(2)%x, ps(2)%big(1000)
  print *, ident, five, s0, p0, h0, a0, o0
  print *, words, w12, col, sub
  print *, xs, ys, total, mean, tbl
  print *, (n_of(i), i=1,3)
  select case (n_of(2))
  case (maxval([1,20])); print *, 'ok'
  case default; print *, 'no'
  end select
  block
    integer, parameter :: q(2) = ident(2:3,3), r = dot_product(q, q)
    integer :: z(r + 1)
    z = q(2)
    print *, q, r, z
  end block
end program
