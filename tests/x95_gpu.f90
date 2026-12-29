! arrays in reduce: small ones (every iteration has its own copy) and large ones (atomic operations)
module m
  implicit none
  integer, parameter :: N = 20000
contains
  subroutine histogram(x, lo, hi, h)
    real, intent(in) :: x(:), lo, hi
    integer, intent(inout) :: h(:)
    integer :: i
    do concurrent (i = 1:size(x)) reduce(+:h)
      block
        integer :: k
        k = int((x(i) - lo) / (hi - lo) * size(h)) + 1
        if (k >= 1 .and. k <= size(h)) h(k) = h(k) + 1
      end block
    end do
  end subroutine histogram
  subroutine kinds(k, a, b, c, d, e, f, g, q, r, s)        ! integers and logicals of any size
    integer, intent(in) :: k(:)
    integer, intent(inout) :: a(0:), b(:), c(:, :), d(:), e(:), f(:), g(100)
    logical, intent(inout) :: q(:), r(:), s(:, :)
    integer :: i
    do concurrent (i = 1:size(k)) reduce(+:a, g) reduce(max:b) reduce(min:c) reduce(iand:d) reduce(ior:e) reduce(ieor:f)
      a(mod(i, 90)) = a(mod(i, 90)) - k(i)
      b(k(i) + 1) = max(b(k(i) + 1), i, 7 * k(i))
      c(k(i) + 1, mod(i, 3) + 1) = min(mod(i, 1000) - 500, c(k(i) + 1, mod(i, 3) + 1))
      d(k(i) + 1) = iand(d(k(i) + 1), not(i))
      e(k(i) + 1) = ior(mod(i, 1024), e(k(i) + 1))
      f(k(i) + 1) = ieor(f(k(i) + 1), i)
      if (mod(i, 2) == 0) g(100 - k(i)) = 3 * i + (g(100 - k(i)) + 1) - k(i)
    end do
    do concurrent (i = 1:size(k)) reduce(.and.:q) reduce(.or.:r) reduce(.neqv.:s)
      q(k(i) + 1) = q(k(i) + 1) .and. i /= 777
      r(k(i) + 1) = i == 778 .or. r(k(i) + 1)
      s(mod(i, 7) + 1, k(i) + 1) = s(mod(i, 7) + 1, k(i) + 1) .neqv. mod(i, 5) == 0
    end do
    do concurrent (i = 1:size(k)) reduce(.eqv.:q) reduce(*:b)
      q(k(i) + 1) = q(k(i) + 1) .eqv. mod(i, 3) == 0
      b(k(i) + 1) = b(k(i) + 1) * (2 * mod(i, 2) + 1)
    end do
  end subroutine kinds
  subroutine reals(k, x, a, b, c, p)
    integer, intent(in) :: k(:)
    real, intent(in) :: x(:, :)
    real, intent(inout) :: a(:, :), b(:), c(:), p(50)
    integer :: i
    do concurrent (i = 1:size(k)) reduce(+:a) reduce(max:b) reduce(min:c) reduce(*:p)
      a(:, k(i) + 1) = a(:, k(i) + 1) + x(1:3, i)          ! multiples of 1/8: no rounding
      a(2, k(i) + 1) = 0.5 + a(2, k(i) + 1)
      b(k(i) + 1) = max(b(k(i) + 1), x(1, i))
      c(k(i) + 1) = min(x(2, i), c(k(i) + 1), x(3, i))
      if (mod(i, 500) == 0) p(k(i) / 2 + 1) = p(k(i) / 2 + 1) * 2
    end do
  end subroutine reals
  subroutine small(x, y, box, m, c, l, w)
    real, intent(in) :: x(:, :), y(:)
    real, intent(inout) :: box(3, 2), m(3, 3)
    integer, intent(inout) :: c(-1:1), w(20)
    logical, intent(inout) :: l(2)
    real :: s, lo(3), hi(3)
    integer :: i
    s = 0
    lo = box(:, 1)
    hi = box(:, 2)
    do concurrent (i = 1:size(x, dim=2), y(i) > 0) reduce(min:lo) reduce(max:hi) reduce(+:m, c, s, w) reduce(.or.:l)
      block
        integer :: j, k
        real :: z(3)
        lo = min(lo, x(1:3, i))
        do j = 1, 3
          if (x(j, i) > hi(j)) hi(j) = x(j, i)
        end do
        z = mod(int(x(1:3, i)), 8)
        m = m + spread(z, dim=2, ncopies=3) * spread(z, dim=1, ncopies=3)
        k = nint(sign(1.0, x(1, i))) - merge(1, 0, x(1, i) == 0)
        c(k) = c(k) + 1
        s = s + x(2, i)
        l(1 + mod(i, 2)) = l(1 + mod(i, 2)) .or. i > 19000
        w = w + i
        do j = 1, 20, 3
          w(j) = w(j) + j
        end do
      end block
    end do
    box(:, 1) = lo
    box(:, 2) = hi
    print '(a,f12.3)', 'sum     ', s
  end subroutine small
end module m
program x95_gpu
  use m
  implicit none
  integer :: h(300), k(N), i, j, a(0:89), b(90), c(90, 3), d(90), e(90), f(90), g(100), cc(-1:1), w(20)
  logical :: q(90), r(90), s(7, 90), l(2)
  real :: x(N), y(3, N), ra(5, 90), rb(90), rc(90), p(50), box(3, 2), mm(3, 3)
  integer, allocatable :: bins(:)
  do i = 1, N
    x(i) = mod(i * 37, 1001) * 0.01 - 1.0033
    k(i) = mod(i * 7 + i / 13, 90)
    y(:, i) = [mod(i * 11, 256) - 128, mod(i * 13, 512) - 200, mod(i, 64)] * 0.125
  end do
  h = 0
  do i = 1, 2
    call histogram(x, 0.0, 8.0, h)
    print '(a,10i6)', 'histogram ', sum(h), h(1:300:35)
  end do
  call histogram(x, 0.0, 8.0, h(1:300:7))
  print '(a,10i6)', 'every 7th ', sum(h), h(1:300:35)
  allocate(bins(5))
  bins = 0
  call histogram(x, -1.0, 9.02, bins)
  print '(a,10i6)', 'five      ', bins
  do concurrent (i = 1:N) reduce(+:bins)
    bins(mod(i, 5) + 1) = bins(mod(i, 5) + 1) + i
  end do
  print '(a,5i10)', 'five      ', bins
  a = 1; b = 5; c = 3; d = -1; e = 0; f = 0; g = 9
  q = .true.; r = .false.; s = .false.
  call kinds(k, a, b, c, d, e, f, g, q, r, s)
  print '(a,(7i12))', 'integers  ', a(0:89:11), b(1:90:19)
  print '(a,10i12)', 'integers  ', sum(c, dim=1), sum(d), sum(e), sum(f), sum(g)
  print '(a,10i8)', 'logicals  ', count(q), count(r), count(s)
  ra = 0.25; rb = -huge(1.0); rc = huge(1.0); p = 1
  call reals(k, y, ra(1:3, :), rb, rc, p)
  call reals(k(1:9999), y, ra(2:4, 90:1:-1), rb(90:1:-1), rc, p)
  print '(a,8f13.3)', 'floats    ', sum(ra, dim=2), sum(rb), sum(rc), sum(p)
  print '(a,9f9.3)', 'floats    ', ra(2, 1:90:10)
  box(:, 1) = 1
  box(:, 2) = 1
  mm = 0; cc = 100; l = .false.; w = 0
  call small(y, x, box, mm, cc, l, w)
  print '(a,6f10.3)', 'box       ', box
  print '(a,(3f14.2))', 'products  ', mm
  print '(a,3i8,2l2)', 'counts    ', cc, l
  print '(a,8i12)', 'many      ', w(1:8)
end program x95_gpu
