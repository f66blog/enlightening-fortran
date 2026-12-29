! operations with arrays inside of do concurrent; every construct is compared with the same work in a do loop
module geometry
  implicit none
  integer :: failed = 0, number = 0
  real, parameter :: UNIT(3, 3) = reshape([1., 0., 0., 0., 1., 0., 0., 0., 1.], [3, 3])
contains
  pure function cross(a, b) result(c)
    real, intent(in) :: a(3), b(3)
    real :: c(3)
    c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
  end function cross
  pure real function length(a)
    real, intent(in) :: a(3)
    length = sqrt(dot_product(a, a))
  end function length
  pure function turned(a, m) result(c)
    real, intent(in) :: a(3), m(3, 3)
    real :: c(3)
    integer :: i
    do i = 1, 3
      c(i) = sum(m(i, :) * a)
    end do
  end function turned
  elemental real function soft(x)
    real, intent(in) :: x
    soft = x / (1 + abs(x))
  end function soft
  subroutine check(ok, what)
    logical, intent(in) :: ok
    character(len=*), intent(in) :: what
    number = number + 1
    if (.not. ok) failed = failed + 1
    if (.not. ok) print '(2a)', 'wrong: ', what
  end subroutine check
  logical function near(a, b)
    real, intent(in) :: a(:, :), b(:, :)
    near = all(abs(a - b) <= 2e-5 * (1 + abs(b)))
  end function near
end module geometry

module work
  use geometry
  implicit none
contains
  subroutine vectors(x, y, n)                ! shapes known from local arrays
    integer, intent(in) :: n
    real, intent(in) :: x(:, :)
    real, intent(inout) :: y(:, :)
    real, allocatable :: z(:, :)
    integer :: i
    allocate(z(3, n))
    do concurrent (i = 1:n)
      block
        real :: d(3), e(3), r, m(3, 3)
        d = x(:, i) - x(:, n + 1 - i)
        r = sqrt(sum(d ** 2) + 1)
        e = d / r
        e(2:3) = e(3:2:-1)
        m = 0
        m(:, 2) = e
        m = m + UNIT * 0.5
        d = matmul(m, d) + cross(e, x(:, i)) * length(d) + [1.0, r, real(mod(i, 5))]
        y(:, i) = merge(d, -d, d > 0.2) + maxval(e) - minval(abs(d)) + norm2(x(1:3, i))
        if (any(d > 3)) y(1, i) = count(x(:, i) > 0) + product(d(1:2))
        if (all(x(:, i) > 0)) y(3, i) = dot_product(x(:, i), turned(e, transpose(m)))
        y(2:3, i) = soft(y(2:3, i)) + matmul(e(1:2), m(1:2, 2:3))
      end block
    end do
    do i = 1, n
      z(:, i) = one(x(:, i), x(:, n + 1 - i), i)
    end do
    call check(near(y(1:3, 1:n), z), 'vectors')
  contains
    function one(a, b, i) result(y)
      real, intent(in) :: a(3), b(3)
      integer, intent(in) :: i
      real :: y(3), d(3), e(3), r, m(3, 3), c(3), l, f(3), s
      integer :: j, k
      do j = 1, 3
        d(j) = a(j) - b(j)
      end do
      r = sqrt(d(1) ** 2 + d(2) ** 2 + d(3) ** 2 + 1)
      e(1) = d(1) / r
      e(2) = d(3) / r
      e(3) = d(2) / r
      do j = 1, 3
        do k = 1, 3
          m(j, k) = 0
          if (k == 2) m(j, k) = e(j)
          if (j == k) m(j, k) = m(j, k) + 0.5
        end do
      end do
      l = sqrt(d(1) ** 2 + d(2) ** 2 + d(3) ** 2)
      c(1) = (e(2) * a(3) - e(3) * a(2)) * l
      c(2) = (e(3) * a(1) - e(1) * a(3)) * l
      c(3) = (e(1) * a(2) - e(2) * a(1)) * l
      do j = 1, 3
        f(j) = m(j, 1) * d(1) + m(j, 2) * d(2) + m(j, 3) * d(3) + c(j)
      end do
      f(1) = f(1) + 1
      f(2) = f(2) + r
      f(3) = f(3) + mod(i, 5)
      d = f
      s = max(e(1), e(2), e(3)) - min(abs(d(1)), abs(d(2)), abs(d(3))) + sqrt(a(1) ** 2 + a(2) ** 2 + a(3) ** 2)
      do j = 1, 3
        y(j) = -d(j) + s
        if (d(j) > 0.2) y(j) = d(j) + s
      end do
      if (d(1) > 3 .or. d(2) > 3 .or. d(3) > 3) then
        k = 0
        do j = 1, 3
          if (a(j) > 0) k = k + 1
        end do
        y(1) = k + d(1) * d(2)
      end if
      if (a(1) > 0 .and. a(2) > 0 .and. a(3) > 0) then
        y(3) = 0
        do j = 1, 3
          y(3) = y(3) + a(j) * (m(1, j) * e(1) + m(2, j) * e(2) + m(3, j) * e(3))
        end do
      end if
      y(2) = y(2) / (1 + abs(y(2))) + e(1) * m(1, 2) + e(2) * m(2, 2)
      y(3) = y(3) / (1 + abs(y(3))) + e(1) * m(1, 3) + e(2) * m(2, 3)
    end function one
  end subroutine vectors

  subroutine columns(a, b, c, k, n, m)       ! shapes only known at run time
    integer, intent(in) :: n, m
    real, intent(inout) :: a(n, m), c(:, :)
    real, intent(in) :: b(:, -1:)
    integer, intent(inout) :: k(:)
    real :: s, big, w(n, m)
    integer :: i, j, l, found
    do concurrent (j = 1:m)
      a(:, j) = 2 * b(:, j - 2) + j
      a(2:n:3, j) = -a(2:n:3, j)
      c(n:1:-1, j) = a(:, j) * 0.5
      k(j) = count(a(:, j) > b(:, j - 2)) + size(b(:, j - 2)) + size(a, dim=1)
    end do
    do j = 1, m
      do i = 1, n
        w(i, j) = 2 * b(i, j - 2) + j
        if (mod(i, 3) == 2) w(i, j) = -w(i, j)
      end do
    end do
    call check(near(a, w), 'columns')
    call check(near(c(n:1:-1, 1:m), 0.5 * w), 'columns, reversed')
    do j = 1, m
      found = 2 * n
      do i = 1, n
        if (w(i, j) > b(i, j - 2)) found = found + 1
      end do
      call check(k(j) == found, 'columns, count')
    end do
    s = 0
    big = -1
    do concurrent (j = 1:m) reduce(+:s) reduce(max:big)
      s = s + dot_product(a(:, j), b(:, j - 2))
      big = max(big, maxval(abs(a(:, j)), mask=b(:, j - 2) > 0))
      c(1, j) = sum(a(1:j, 1:3)) + sum(a(1, :)) + minval(b(j:, 0))
      c(2, j) = merge(1.0, 0.0, any(a(:, j) > 5 .and. b(:, j - 2) < 1))
    end do
    call check(abs(s - sum(real(w, kind=8) * b(:, -1:m - 2))) < 1e-3 * abs(s) + 1e-3, 'columns, sum')
    big = big - maxval(abs(w), mask=b(:, -1:m - 2) > 0)
    call check(abs(big) < 1e-3, 'columns, maximum')
    do j = 1, m
      s = 0
      do i = 1, 3
        do l = 1, j
          s = s + w(l, i)
        end do
      end do
      do i = 1, m
        s = s + w(1, i)
      end do
      call check(abs(c(1, j) - s - minval(b(j:, 0))) < 1e-3 * (1 + abs(s)), 'columns, sums')
      call check((c(2, j) > 0.5) .eqv. any(w(:, j) > 5 .and. b(:, j - 2) < 1), 'columns, any')
    end do
  end subroutine columns

  subroutine traps(n)
    integer, intent(in) :: n
    real :: d(3), x(3, n), y(n)
    integer :: i, j, k(4), h(n)
    type :: atom_t
      real :: p(3) = 0
      integer :: k = 0
      real :: v(3) = 0
      logical :: l = .false.
    end type atom_t
    type(atom_t) :: a(n)
    integer, parameter :: PRIMES(4) = [2, 3, 5, 7]
    do i = 1, n
      x(:, i) = [i, 2 * i, 3 * i]
    end do
    do concurrent (i = 1:n)                  ! d is used like a local array
      d = x(:, i) * 2
      d(1) = d(1) + 1
      y(i) = sum(d)
    end do
    call check(all(abs(y - [(12 * i + 1, i = 1, n)]) < 0.01), 'array outside as a temporary one')
    do concurrent (i = 1:n) local(d) local_init(k)
      d = [real(i), 0.0, 1.0]
      d = [d(3), d(1), d(2)]
      y(i) = d(1) + 10 * d(2) + 100 * d(3)
    end do
    call check(all(abs(y - [(1 + 10 * i, i = 1, n)]) < 0.01), 'rotated')
    k = [4, 3, 2, 1]
    do concurrent (i = 1:n) local_init(k)
      k = k + i
      k(k - i) = k
      h(i) = k(1) + 10 * k(2) + 100 * k(3) + 1000 * k(4) + sum(PRIMES * k) + PRIMES(mod(i, 4) + 1)
    end do
    do i = 1, n
      j = (i + 1) + 10 * (i + 2) + 100 * (i + 3) + 1000 * (i + 4) + 2 * (i + 1) + 3 * (i + 2) + 5 * (i + 3) + 7 * (i + 4)
      call check(h(i) == j + PRIMES(mod(i, 4) + 1), 'vector subscript')
    end do
    call check(all(k == [4, 3, 2, 1]), 'local_init keeps the value outside')
    do concurrent (i = 1:n)
      a(i)%p = x(:, i)
      a(i)%k = i
      a(i)%v(2:) = a(i)%p(:2) + a(i)%k
      a(i)%l = all(a(i)%v >= 0)
    end do
    call check(all(abs(a%k - [(i, i = 1, n)]) < 1) .and. all(a%l), 'components')
    do i = 1, n
      call check(all(abs(a(i)%v - [0, 2 * i, 3 * i]) < 0.01), 'array components')
    end do
    do concurrent (i = 1:n)
      y(i) = sum(a(1:i)%k * [(1, j = 1, 1)]) + sum(a%k)
    end do
    do concurrent (i = 1:n, j = 1:3)
      x(j, i) = sum(spread(a(i)%p, dim=2, ncopies=2)) + j + sum(reshape(a(i)%p(1:2), [1, 2]))
    end do
    call check(all(abs(x(2, :) - [(15 * i + 2, i = 1, n)]) < 0.01), 'spread and reshape')
  end subroutine traps
end module work

program x80_gpu
  use work
  implicit none
  real, allocatable :: x(:, :), y(:, :), a(:, :), b(:, :), c(:, :)
  integer, allocatable :: k(:)
  integer :: sizes(4), i
  sizes = [1, 7, 64, 1000]
  do i = 1, 4
    allocate(x(3, sizes(i)), y(4, sizes(i)))
    call random_number(x)
    x = 4 * x - 1.5
    y = 0
    call vectors(x, y, sizes(i))
    deallocate(x, y)
  end do
  allocate(a(50, 20), b(50, 20), c(50, 20), k(20))
  call random_number(b)
  b = 10 * b - 5
  call columns(a, b, c, k, 50, 20)
  call columns(a(1:20, 1:9), b(1:39:2, 20:4:-2), c(:20, :), k, 20, 9)
  call traps(1)
  call traps(30)
  print '(a,i0,a,i0)', 'checks: ', number, '  failed: ', failed
end program x80_gpu
