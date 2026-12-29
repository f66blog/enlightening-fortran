program t03
  implicit none
  integer, parameter :: dp = kind(1.0d0), n = 5
  real(dp) :: m(n,n), w(n,n), r(n,n), v(-2:2), total
  integer :: i, j, calls = 0, grid(3,4), t3(2,3,2), k
  logical :: flag(3)
  character(len=8) :: names(2), one
  do j = 1, n
    do i = 1, n
      m(i,j) = 1.0_dp / (i + j - 1)
      w(i,j) = merge(1.0_dp, 0.0_dp, i == j)
    end do
  end do
  call matmul3(n, m, w, r)
  print *, r
  print *, trace(r, n), size(m), size(m, dim=1), size(grid, dim=2)
  print *, fact(10), fib(20), gcd(1071, 462)
  print *, calls, ack(2, 3)
  grid = 7
  grid(2, 3) = -1
  print *, grid
  call bump(grid(1, 2), 3)
  print *, grid
  v = 0.25_dp
  v(-2) = 1
  v(i-6) = v(-2) + v(0)
  print *, v, v(2)
  flag = .false.
  flag(2) = .true.
  print *, flag, flag(1) .or. flag(2)
  total = 0
  do k = 1, 2
    do j = 1, 3
      do i = 1, 2
        t3(i, j, k) = i + 10*j + 100*k
      end do
    end do
  end do
  print *, (t3(1, j, 2), j = 1, 3), ((i*j, i = 1, 3), j = 1, 2), 'end'
  names(1) = 'abc'
  names(2) = 'much too long'
  one = names(2)
  print *, names(1), '|', names(2), '|', one, '|', names(1) == 'abc', names(1) < names(2), 'a ' == 'a'
  call show('text', names)
  call swap(names(1), one)
  print *, names, one
  select case (names(2))
  case ('abc'); print *, 'is abc'
  case ('m':'n'); print *, 'between'
  case default; print *, 'other'
  end select
  print *, twice(twice(3.0) + twice(1.0) * twice(2.0)), poly(2.0_dp, poly(0.5_dp, 1.0_dp))
  i = 3
  j = i + 0
  call keep(j)
  print *, i, j
  print *, counter()
  print *, counter()
  print *, integrate(1000), len('hello'), len(one)
  call bound(3, r)
  if (i == 3) stop
  print *, 'not reached'
contains
  pure subroutine matmul3(n, a, b, c)
    integer, intent(in) :: n
    real(dp), intent(in) :: a(n,n), b(n,n)
    real(dp), intent(out) :: c(n,n)
    integer :: i, j, k
    c = 0
    do j = 1, n
      do k = 1, n
        do i = 1, n
          c(i,j) = c(i,j) + a(i,k) * b(k,j)
        end do
      end do
    end do
  end subroutine matmul3
  pure real(dp) function trace(a, n)
    integer, intent(in) :: n
    real(dp), intent(in) :: a(n,*)
    integer :: i
    trace = 0
    do i = 1, n
      trace = trace + a(i,i)
    end do
  end function trace
  recursive integer function fact(n) result(f)
    integer, intent(in) :: n
    if (n <= 1) then
      f = 1
    else
      f = n * fact(n - 1)
    end if
  end function fact
  recursive function fib(n) result(f)
    integer, intent(in) :: n
    integer :: f
    calls = calls + 1
    if (n < 2) then
      f = n
      return
    end if
    f = fib(n-1) + fib(n-2)
  end function fib
  recursive integer function gcd(a, b) result(g)
    integer, intent(in) :: a, b
    if (b == 0) then
      g = a
    else
      g = gcd(b, mod(a, b))
    end if
  end function gcd
  recursive integer function ack(m, n) result(r)
    integer, intent(in) :: m, n
    if (m == 0) then
      r = n + 1
    else if (n == 0) then
      r = ack(m - 1, 1)
    else
      r = ack(m - 1, ack(m, n - 1))
    end if
  end function ack
  subroutine bump(x, n)
    integer, intent(in) :: n
    integer, intent(inout) :: x(n)
    integer :: i
    do i = 1, n
      x(i) = x(i) * 10 + i
    end do
  end subroutine bump
  subroutine show(s, list)
    character(len=*), intent(in) :: s
    character(len=8), intent(in) :: list(2)
    print *, s, len(s), s == 'text', list(2)
  end subroutine show
  subroutine swap(a, b)
    character(len=*), intent(inout) :: a, b
    character(len=8) :: t
    t = a
    a = b
    b = t
  end subroutine swap
  elemental real function twice(x)
    real, intent(in) :: x
    twice = x + x * 1.1
  end function twice
  real(dp) function poly(x, y)
    real(dp), intent(in) :: x, y
    poly = 1 + x * (y + x * (3 - y / (x + poly2(x, y))))
  end function poly
  real(dp) function poly2(x, y)
    real(dp), intent(in) :: x, y
    poly2 = x*x + (y*y + (x*y + (x/y + (x-y + (x+y) * (x + (y - (x * (y + 1))))))))
  end function poly2
  subroutine keep(k)
    integer, intent(inout) :: k
    k = k + 1
  end subroutine keep
  integer function counter()
    integer, save :: c = 40
    c = c + 1
    counter = c
  end function counter
  real(dp) function integrate(n)
    integer, intent(in) :: n
    integer :: i
    real(dp) :: h
    h = 1.0_dp / n
    integrate = 0
    do i = 1, n
      integrate = integrate + h * 4 / (1 + (h * (i - 0.5_dp))**2)
    end do
  end function integrate
  subroutine bound(k, a)
    integer, intent(in) :: k
    real(dp), intent(in) :: a(0:k-1, -1:*)
    print *, a(0,-1), a(k-1, 0), a(1, k-2), size(a, dim=1)
  end subroutine bound
end program t03
