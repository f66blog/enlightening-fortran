! sums, products, maxima and matmul: the numbers are chosen so that every order of the additions gives the
! same result. Compile with and without -fast and -avx2
module m_fast
  implicit none
  private
  public :: note, total, square, count_up
  real(8) :: total = 0
contains
  elemental real(8) function square(x)
    real(8), intent(in) :: x
    square = x * x
  end function square
  subroutine note(x)
    real(8), intent(in) :: x
    total = total + x
  end subroutine note
  real(8) function count_up(x)
    real(8), intent(in) :: x
    total = total + x
    count_up = 2 * x
  end function count_up
end module m_fast
program t55
  use m_fast
  implicit none
  integer :: n
  do n = 0, 37
    call loops(n)
  end do
  call arrays()
  call matrices()
contains
  subroutine loops(n)
    integer, intent(in) :: n
    real(8) :: a(40), b(40), c(40), s, p, hi, lo, d, u
    real(4) :: f(40), g
    integer :: i, k
    a = [(0.5d0 * mod(i * 7, 11) - 2, i = 1, 40)]
    b = [(real(mod(i * 5, 13) - 6, kind=8), i = 1, 40)]
    f = real(b)
    c = 0
    s = 100
    d = 1
    do i = 1, n
      s = s + a(i) * b(i)
      d = d - a(i) + b(i) - 1
    end do
    p = 1
    hi = -100
    lo = 100
    u = 0
    do i = 1, n
      p = p * sign(1.0d0, a(i) + 0.25d0)
      hi = max(hi, a(i) - b(i))
      lo = min(b(i) * a(i), lo, 50.0d0)
    end do
    do i = 1, n
      if (a(i) > 0) then
        u = u + a(i)
      else if (b(i) > 0) then
        u = u - b(i)
      end if
      c(i) = b(i) - a(i) * a(i)
    end do
    g = 0.5
    do i = 1, n
      g = g + f(i) * 0.25
    end do
    print '(i3,8f9.2)', n, s, d, p, hi, lo, u, g, sum(c)
    s = 0                                  ! the partial sums are needed
    do i = 1, n
      s = s + a(i)
      c(i) = s
    end do
    d = 0
    do i = 1, n
      if (d < 5) d = d + b(i)
    end do
    total = 0
    do i = 1, n
      call note(a(i))
      c(i) = c(i) + count_up(b(i))
    end do
    u = 0
    do k = 1, 3
      do i = 1, n
        u = u + square(a(i)) * k
      end do
      u = u + 1
    end do
    print '(3x,8f9.2)', s, d, total, u, sum(c), maxval(a(:n)) + minval(b(:n)), dot_product(a(:n), b(:n)), sum(square(b(1:n:2)))
  end subroutine loops
  subroutine arrays()
    real(8) :: a(17, 5), b(5), s
    real(4) :: f(33)
    integer :: i, k
    do k = 1, 5
      do i = 1, 17
        a(i, k) = mod(i * 3 + k * 5, 8) - 3
      end do
      b(k) = k
    end do
    f = [(0.5 * i, i = 1, 33)]
    print '(6f12.3)', sum(a), sum(a(::2, :)), sum(a * a - 1, mask=a > 0), maxval(a), minval(a(3:, 2:3)), product(a(1:9, 1) + 0.5d0)
    print '(5f12.3)', sum(a, dim=1), sum(a(:5, :), dim=2)
    print '(5f12.3)', sum(f), dot_product(f, f(33:1:-1)), norm2(f(6:6)), maxval(-f), sum(f(4:3))
    s = 0
    do k = 1, 5
      do i = 1, 17
        s = s + a(i, k) * b(k)
      end do
    end do
    print '(3f12.3)', s, merge(1.0d0, 0.0d0, huge(1.0d0) == minval(b(3:2))), sum(square(a(2, :)) + 1)
  end subroutine arrays
  subroutine matrices()
    real(8) :: a(9, 9), b(9, 9), c(9, 9)
    real(4) :: d(9, 9)
    real(8), allocatable :: e(:, :)
    integer :: i, k, n, m, l
    do k = 1, 9
      do i = 1, 9
        a(i, k) = 0.5d0 * mod(i * 5 + k * 3, 11) - 2
        b(i, k) = mod(i * 2 + k * 7, 9) - 4
      end do
    end do
    d = real(a)
    do n = 0, 9, 3
      do m = 0, 9
        do l = 1, 9, 4
          e = matmul(a(:n, :m), b(:m, :l))
          c = 0
          c(:n, :l) = e
          print '(3i3,4f10.2)', n, m, l, sum(c), sum(c(:, l) * b(:, 2)), sum(matmul(a(:n, :m), b(:m, l))), &
            sum(matmul(b(l, :m), a(:m, :n)))
        end do
      end do
    end do
    e = matmul(transpose(a), a(:, ::2))
    print '(9f8.2)', e
    a(:, 1:4) = matmul(a, a(:, 2:5))       ! the target is an argument
    print '(9f8.2)', a(:, 1:4), matmul(d(2:8:2, :), d(:, 3:4))
  end subroutine matrices
end program t55
