! integer(8) and complex together with the other parts of the language
module m42
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer, parameter :: dp = kind(1d0)
  type :: base
    complex(dp) :: z = (1, -1)
    integer(int64) :: id = 7000000000_int64
  contains
    procedure :: scaled
    procedure :: next_id
  end type base
  type, extends(base) :: more
    complex(dp), allocatable :: tail(:)
    complex, pointer :: link => null()
  end type more
contains
  pure function scaled(self, f) result(r)
    class(base), intent(in) :: self
    complex(dp), intent(in) :: f
    complex(dp) :: r
    r = self%z * f
  end function scaled
  integer(int64) function next_id(self, step)
    class(base), intent(inout) :: self
    integer(int64), intent(in), optional :: step
    if (present(step)) then
      self%id = self%id + step
    else
      self%id = self%id + 1
    end if
    next_id = self%id
  end function next_id
  function pick(a, k) result(p)
    complex, intent(in), target :: a(:)
    integer(int64), intent(in) :: k
    complex, pointer :: p
    p => a(k)
  end function pick
  subroutine explicit(n, z)
    integer(int64), intent(in) :: n
    complex(dp), intent(inout) :: z(n, 2)
    z(n, :) = z(1, :) + n
  end subroutine explicit
  subroutine maybe(z)
    complex, intent(in), optional :: z
    if (present(z)) then
      print *, 'z', z
    else
      print *, 'no z'
    end if
  end subroutine maybe
  subroutine apply(f, z)
    interface
      function f(x) result(r)
        complex(8), intent(in) :: x
        complex(8) :: r
      end function f
    end interface
    complex(dp), intent(in) :: z
    print *, f(z) + f(-z), f(z) * 2
  end subroutine apply
  function cube(x) result(r)
    complex(8), intent(in) :: x
    complex(8) :: r
    r = x * x * x
  end function cube
end module m42

program t42
  use m42
  implicit none
  type(base) :: b, arr(3)
  type(more) :: m
  class(base), allocatable :: c
  complex, target :: t(4)
  complex(dp) :: w(3, 2), acc, g(3, 3)
  complex(dp), allocatable :: s, e(:, :)
  integer(int64) :: i, j, big(3, 3), total
  integer(int64), allocatable :: list(:)
  integer :: k
  logical :: mask(3, 3)
  print *, b%scaled((0.0_dp, 2.0_dp)), b%next_id(), b%next_id(5_int64), b%id
  m = more(z=(2, 3), id=5, tail=[(1.0_dp, 0.0_dp), (0.0_dp, 1.0_dp)])
  print *, m%z, m%id, m%tail, sum(m%tail), m%scaled(m%tail(2))
  allocate (c, source=m)
  print *, c%scaled((1.0_dp, 0.0_dp)), c%next_id()
  t = [(1, 2), (3, 4), (5, 6), (7, 8)]
  m%link => t(3)
  m%link = m%link * (0, 1)
  print *, t(3), pick(t, 2_int64), pick(t(2:4:2), 2_int64)
  arr(2)%z%im = 9
  arr%z%re = [1, 2, 3]
  arr%id = arr%id - [1, 2, 3]
  print *, arr, aimag(arr%z), sum(arr%z), maxval(arr%id)
  w = reshape([(cmplx(k, 0, kind=dp), k = 1, 6)], [3, 2])
  call explicit(3_int64, w)
  print *, w
  call maybe()
  call maybe(t(1))
  call maybe((1.0, 1.0) * t(2))
  call apply(cube, (1.0_dp, 1.0_dp))
  acc = 0
  do i = 1, 3
    do j = 3, 1, -1
      acc = acc + cmplx(i, j, kind=dp)
    end do
  end do
  print *, acc
  do concurrent (i = 1:3, j = 1:3)
    big(i, j) = 10_int64**(i + j) * merge(-1, 1, i > j)
  end do
  forall (i = 1:3, j = 1:3, i /= j) g(i, j) = cmplx(big(i, j), i, kind=dp)
  forall (i = 1:3) g(i, i) = 0
  print *, big, g
  mask = big > 0
  total = sum(big, mask=mask)
  print *, total, sum(big, dim=2, mask=mask), product(big(1, :)), sum(g, mask=mask), sum(g, dim=1)
  list = pack(big, .not. mask)
  print *, list, size(list), spread(list(1:2), dim=1, ncopies=2), maxloc(list), minval(big, dim=1)
  print *, pack(g, mask), transpose(big), matmul(big, [1, 0, 1]), matmul(big, g(:, 1:1))
  allocate (s, source=(1.5_dp, 2.5_dp))
  s = s + 1
  allocate (e(0:1, 2))
  e = s
  e(1, :) = conjg(e(0, :)) * [1, 2]
  print *, s, e, lbound(e), shape(e)
  deallocate (s)
  s = (4, 4)
  print *, s, dot_product(e(:, 1), e(:, 2)), any(e == s), all(e /= s), count(real(e) > 2)
  associate (z => e(1, 1), n => big(2, 2), v => e * 2)
    z = z + n
    print *, z, v, n
  end associate
  block
    complex(dp) :: q(2)
    integer(int64), parameter :: p(2) = [3_int64, 5000000000_int64]
    q = p
    q = q * [(0, 1), (1, 0)] + p(2)
    print *, q, int(q(2), kind=int64), nint(real(q(2)), kind=int64)
  end block
  select case (total)
  case (:0)
    print *, 'negative'
  case (1:9999999999_int64)
    print *, 'positive', total
  end select
  k = 0
  outer: do i = 2_int64**33, 2_int64**33 + 10
    if (mod(i, 2_int64) == 0) cycle outer
    k = k + 1
    if (k == 4) exit outer
  end do outer
  print *, i - 2_int64**33, k
end program t42
