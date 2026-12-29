! operations with arrays on the GPU: prints the same with and without -gpu-always
module mm
  implicit none
  type p_t
    real :: x(3) = 0, v(3) = 1, m = 2
    integer :: id(2) = 5
  end type
contains
  pure function cross(a, b) result(c)
    real, intent(in) :: a(3), b(3)
    real :: c(3)
    c = [a(2)*b(3) - a(3)*b(2), a(3)*b(1) - a(1)*b(3), a(1)*b(2) - a(2)*b(1)]
  end function
end module
program t
  use mm
  implicit none
  type(p_t) :: p(40), q(40)
  real :: b(120), w(6,7), f(3), c(5,40), d(40,40), e(50)
  integer :: i, j, k(40), n, tot
  logical :: l(4,40)
  real :: s
  do i = 1, 40; p(i)%x = [i, 2*i, 3*i]; k(i) = 41 - i; c(:, i) = i * 0.7; end do
  do concurrent (i = 1:40)           ! valid: every iteration its own part
    do j = 3*i - 2, 3*i
      b(j) = j * 2
    end do
  end do
  print *, sum(b)
  do concurrent (i = 1:40, norm2(p(i)%x) > 10 .and. sum(c(:, i)) > 7) local(f)
    f = 0
    do j = 1, 40
      f = f + (p(j)%x - p(i)%x) * p(j)%m / (1 + dot_product(p(j)%x - p(i)%x, p(j)%x - p(i)%x))
    end do
    q(i)%v = p(i)%v + f
    q(i)%x(:) = cross(p(i)%x, q(i)%v)
    q(i)%id = int(q(i)%x(1:2) * 10) + p(i)%id(2:1:-1)
  end do
  s = 0; tot = 0
  do i = 1, 40; s = s + sum(q(i)%v) + sum(q(i)%x); tot = tot + sum(q(i)%id); end do
  print *, s, tot
  do concurrent (i = 1:6, j = 1:7) reduce(+:tot) reduce(max:s)
    w(i, j) = sum(c(:, i) * c(:, j)) + real(count(c(1:i, j) > 2))
    s = max(s, maxval(c(:, i+j)))
    tot = tot + sum(k(i:j)) + size(c(i:j, 1:2))
  end do
  print *, w, s, tot
  do concurrent (i = 1:40)
    l(:, i) = c(1:4, i) > 5 .and. c(2:5, i) < 20 .neqv. mod(i, 3) == 0
    d(:, i) = merge(c(1, :), real(k), c(1, :) > c(2, i))
    d(k, i) = c(1, 1:40)
    n = count(l(:, i))
    c(1:5:2, i) = [n, 2 * n, 3] * 1.5
  end do
  print *, count(l), sum(c)
  associate (z => e(2:50))
    e = [(real(i), i = 1, 50)]
    do concurrent (i = 1:2)
      z(24*(i-1)+1:24*i) = e(24*(i-1)+1:24*i) * 2
    end do
  end associate
end program
