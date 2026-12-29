! integer(8) on the GPU: arrays, variables, components, functions, reductions
module m
  implicit none
  integer, parameter :: i8 = selected_int_kind(18), N = 3000
  integer(i8), parameter :: BIG = 5000000000_i8, MASK = int(z'0FFFFFFFFFFFFFFF', kind=i8)
  type :: t_t
    integer :: k = 0
    integer :: pad = 7
    integer(i8) :: s = 9000000001_i8
    integer(i8) :: v(2) = [1_i8, -6000000000_i8]
  end type t_t
contains
  pure integer(i8) function mixed(x) result(r)             ! splitmix64
    integer(i8), intent(in) :: x
    r = iand(x, MASK) + 1000000007_i8
    r = ieor(r, ishft(r, -30)) * 1181783497276652981_i8
    r = ieor(r, ishft(r, -27)) * 6839041873_i8
    r = ieor(r, ishft(r, -31))
  end function mixed
  pure function pair(a, b) result(r)
    integer(i8), intent(in) :: a, b
    integer(i8) :: r(2)
    r = [a + b, a - b]
  end function pair
  pure subroutine change(a, b, t)
    integer(i8), intent(inout) :: a, b(2)
    type(t_t), intent(inout) :: t
    a = a * 3 + b(1)
    b(2) = b(2) - a
    t%s = t%s + b(2)
    t%v = t%v * 2
    t%k = t%k + 1
  end subroutine change
  subroutine work(a, b, c, x, t, k8, kk)
    integer(i8), intent(inout) :: a(:), b(:, :)
    integer, intent(inout) :: c(:)
    real, intent(out) :: x(:)
    type(t_t), intent(inout) :: t(:)
    integer(i8), intent(in) :: k8, kk(:)
    integer :: i
    do concurrent (i = 1:size(a))
      a(i) = a(i) * k8 + i
      b(1, i) = mixed(a(i))
      b(2, i) = merge(a(i), -a(i), mod(a(i), 3_i8) == 1) / (i + 1_i8)
      b(3, i) = modulo(-a(i), 1000003_i8) + abs(b(2, i)) + sign(BIG, b(2, i)) - max(a(i), 7 * BIG, int(i, kind=i8))
      c(i) = int(modulo(b(1, i), 1000_i8)) + merge(1, 0, a(i) > BIG .and. btest(b(1, i), 40))
      x(i) = real(ishft(a(i), -12)) + 0.5
    end do
    do concurrent (i = 1:size(a))
      block
        integer(i8) :: u(4), s
        type(t_t) :: p
        integer :: j
        do j = 1, 4
          u(j) = ishft(1_i8, 9 * j + mod(i, 7)) - i
        end do
        s = sum(u) + maxval(u) - minval(b(:, i)) + count(u > BIG, kind=i8)
        u(3:4) = pair(s, u(2))
        p = t(i)
        call change(s, u(2:3), p)
        call change(t(i)%s, t(i)%v, p)
        call change(b(3, i), b(1:2, i), t(i))
        t(i)%v(2) = t(i)%v(2) + dot_product(u, [1_i8, 2_i8, 3_i8, 4_i8]) + p%s + p%v(1) + p%k
        a(kk(i)) = ieor(s, not(u(4))) + int(2.5 * i, kind=i8) + nint(0.75 * i, kind=i8) + size(a, kind=i8) + u(1) ** 2
      end block
    end do
  end subroutine work
  subroutine sums(a, s, lo, hi, e, h, g)
    integer(i8), intent(in) :: a(:)
    integer(i8), intent(inout) :: s, lo, hi, e, h(5), g(:)
    integer(i8) :: q
    integer :: i, k
    k = 0
    q = 1
    do concurrent (i = 1:size(a)) reduce(+:s, h, k) reduce(min:lo) reduce(max:hi) reduce(ieor:e) reduce(*:q)
      s = s + a(i)
      lo = min(lo, a(i))
      hi = max(hi, a(i))
      e = ieor(e, a(i))
      h(mod(i, 5) + 1) = h(mod(i, 5) + 1) + a(i) / 2
      k = k + 1
      q = q * (2 * i + 1)
    end do
    print '(a,i0,1x,i0)', 'k, q     ', k, q
    do concurrent (i = 1:size(a)) reduce(+:g)              ! by the CPU: atomic operations
      g(mod(i, 100) + 1) = g(mod(i, 100) + 1) + a(i)
    end do
  end subroutine sums
end module m
program x96_gpu
  use m
  implicit none
  integer(i8) :: a(N), b(3, N), kk(N), s, lo, hi, e, h(5), g(100), total
  integer :: c(N), i, k
  real :: x(N)
  type(t_t) :: t(N)
  total = 0
  do i = 1, N
    a(i) = i * 123456789_i8 - 7
    kk(i) = N + 1 - i
  end do
  do k = 1, 3
    call work(a, b, c, x, t, 3_i8 ** k + 2, kk)
    print '(a,3i21)', 'a        ', a(1), a(N / 2), a(N)
    print '(a,(3i21))', 'b        ', b(:, 1), b(:, N)
    print '(a,3i8,3es14.6)', 'c, x     ', c(1), c(N / 2), c(N), x(1), x(N / 2), x(N)
    print '(a,2i8,3i21)', 't        ', t(N)%k, t(N)%pad, t(N)%s, t(N)%v
    do i = 1, N
      total = ieor(ishftc(total, 5), a(i) + b(1, i) - b(2, i) + b(3, i) + c(i) + t(i)%s + t(i)%v(1) - t(i)%v(2))
      a(i) = mod(a(i), 1000000000000_i8)
    end do
    print '(a,i21)', 'all      ', total
  end do
  s = 100
  lo = huge(lo)
  hi = -huge(hi)
  e = 0
  h = -1
  g = 0
  call sums(a, s, lo, hi, e, h, g)
  print '(a,(4i21))', 'sums     ', s, lo, hi, e, h
  print '(a,4i21)', 'many     ', sum(g), g(1:3)
end program x96_gpu
