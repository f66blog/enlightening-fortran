! generated: elements of arrays of all kinds in counted loops, whose addresses are increased from turn to turn
module g
  implicit none
  integer :: mm = 2
  integer :: ix(-20:60) = 3
  real(8), target :: s1(-20:60)
  real(8) :: s2(-20:60, -20:60)
  real(8), allocatable :: h1(:)
  type :: part
    integer :: k = 1
    real(8) :: w(-20:60) = 0.25d0
  end type part
  type :: box
    type(part) :: in
    integer :: n = 2
    real(8) :: v(-20:60) = 0.5d0
    real(8), allocatable :: u(:, :)
  end type box
contains
  pure real(8) function cut(x)
    real(8), intent(in) :: x
    cut = x
    if (abs(cut) > 1.0d3) cut = cut * 1.0d-3
  end function cut
  subroutine bump(x, n)
    real(8), intent(inout) :: x(:)
    integer, intent(inout) :: n
    x(1) = x(1) * 0.5d0 + n
    n = mod(n + 1, 4)
    mm = mod(mm + 1, 4)
  end subroutine bump
  subroutine swap(x)
    type(box), intent(inout) :: x
    type(box) :: t
    t = x
    t%n = x%in%k
    t%in%k = x%n
    x = t
  end subroutine swap
  subroutine poke(x)
    class(box), intent(inout) :: x
    integer :: i
    do i = 1, x%n
      x%v(i + x%n) = x%v(i) * 0.5d0 + x%in%w(x%in%k + i)
      x%in%k = mod(x%in%k + 1, 4)
    end do
    x%n = mod(x%n + 1, 4)
  end subroutine poke
  subroutine again(h)
    real(8), allocatable, intent(inout) :: h(:)
    real(8), allocatable :: t(:)
    allocate (t(-20:60))
    t = h * 0.5d0
    call move_alloc(t, h)
  end subroutine again
  subroutine work(a, b, c, d, y, x, n, res)
    integer, intent(in) :: n
    integer :: nv
    real(8), intent(inout), target :: a(-20:), b(-20:, -20:)
    real(8), intent(inout) :: c(-20:n+58, -20:60), d(-20:*)
    real(8), allocatable, intent(inout) :: y(:)
    type(box), intent(inout) :: x
    real(8), intent(out) :: res
    real(8) :: e(-20:60, -20:60), f(-20:n+58, -20:60)
    real(8), allocatable :: z(:)
    real(8), pointer :: p1(:)
    integer :: i, j, k, w, l, m, ci, cj, ck, di, dj, dk
    integer(8) :: i8, j8, k8
    real(8) :: r, q
    r = 0.5d0
    q = 0.75d0
    l = 2
    m = 1
    w = 0
    nv = n - 1
    e = 0.25d0
    f = 0.125d0
    allocate (z(-20:60))
    z = 1.5d0
    p1(-20:) => a
    do i = 1, 3
      x%v(i * 3 - 2) = (s2((i - 1) * mm + i, i + i) - (c(9, i + nv) + b(i + mm, i + i))) * 0.5d0
    end do
    do i = 1, 6
      c(i + 3, i - 2) = cut((e(i - 8, i + nv) + (x%u(i * 3 - 2, -4 + i * x%n) - c(i + i, i - 7))))
      do concurrent (cj = 1:2, dj = 1:3)
        e(cj, dj) = a(cj + dj) + b(dj, x%in%k) + e(cj, dj)
      end do
      if (z(i + i) > 2.0d0) r = 1
      r = r * 0.5d0 + (h1(i + mm) + f(2 + i * mm, i - 7) * 0.25d0)
    end do
    do i = 1, 4
      a(1:8) = b(2, 1:8) + q
      call poke(x)
    end do
    res = r + sum(e) + sum(f) + sum(z) + l + m + nv
  end subroutine work
end module g
program t
  use g
  implicit none
  real(8), target :: a(-20:60), b(-20:60, -20:60), d(-20:140)
  real(8) :: c(-20:60, -20:60), e(-20:60, -20:60), res, g2(-20:60, -20:60), a2(-20:140)
  real(8), allocatable :: y(:), h2(:)
  real(8), pointer :: p1(:)
  type(box) :: x
  integer, parameter :: pn = 2
  integer :: i, j, k, w, l, m, ci, cj, ck, di, dj, dk
  integer(8) :: i8, j8, k8
  real(8) :: r, q
  r = 0.5d0
  q = 0.75d0
  l = 2
  m = 1
  w = 0
  allocate (h1(-20:60), y(-20:60), x%u(-20:60, -20:60))
  do i = -20, 60
    a(i) = 0.01d0 * i
    s1(i) = 0.02d0 * i + 1
    h1(i) = 1 - 0.01d0 * i
    y(i) = 0.03d0 * i
    ix(i) = modulo(i * 7, 9)
    do j = -20, 60
      b(i, j) = 0.01d0 * i - 0.02d0 * j
      s2(i, j) = 0.001d0 * i * j
    end do
  end do
  c = b * 0.5d0 + 1
  e = 0.5d0
  d = 1.25d0
  a2 = 1.5d0
  g2 = b + 0.25d0
  allocate (h2(-20:60))
  h2 = y - 1
  x%u = c
  p1(-20:) => a
  do i = 1, 3
    if (e(3, -4 + i * 3) > 1.5d0) r = 1
    x%u(i + l, i + x%in%k) = cut((x%u(i + m, 0 + i * x%in%k) - c(i - 8, (i - 1) * pn + i) * 0.25d0))
    x%in%w((i - 1) * l + i) = e((i - 1) * 3 + i, 2 * i) * 0.5d0
    s2(mod(int(i), 7), i * 3 - 2) = cut((s2(12 - i, ix(i)) + (s2(-3 + i * x%in%k, (i - 1) * m + i) - p1(2))))
  end do
  do i = 1, 7
    p1((i - 1) * 3 + i) = q * 0.5d0
    r = r * 0.5d0 + (s1((i - 1) * x%n + i) + x%u(i + i, i * 3 - 2)) * 0.25d0
  end do
  do i = 1, 6
    r = r + sum(b(i, 1:4)) * 0.125d0
    do j = 8, 1, -1
      x%u(i, 0 + i * x%n) = (x%u(j + j, j + pn) * 0.25d0 - (p1(j + m) - x%u(m, 11 - i))) * 0.5d0
      x%u(mod(int(i), 7), l) = x%v(-4 + j * mm) * 0.5d0
    end do
  end do
  do i = 1, 6
    if ((p1(i + x%in%k) + s2(i + mm, 11 - i)) > (p1((i - 1) * pn + i) - b(i + l, i * 3 - 2))) then
      x%in%k = 0
      if (x%v(i * 3 - 2) > 1.5d0) r = 1
    else
      if (e(i + i, i + i) > 2.0d0) cycle
      a(-2) = cut(x%in%w(i + pn))
    end if
    call again(h1)
    do j = 4, 8
      a(i + 7) = cut((c(i + m, 2 * i) + a(i * 3 - 2)))
      do k = 1, 4
        e(-i + 2 * (3 - 1), m) = h1(3 - j) * 0.25d0 * 0.5d0
        if (a(i) > 2.0d0) r = 1
        a(1:8) = b(2, 1:8) + q
      end do
      b((j - 1) * pn + i, j + l) = cut(1.25d0)
    end do
    if (e(ix(i), i + i) > 2.0d0) cycle
  end do
  call work(a, b, c, d, y, x, 2, res)
  call show(res)
  call work(b(7, :), g2(60:-20:-1, :), c, d, h2, x, 2, res)
  call show(res)
  print *, r, l, m, mm, w
contains
  subroutine show(r)
    real(8), intent(in) :: r
    integer :: n
    print '(6es22.14)', r, sum(a), sum(b), sum(c), sum(d), sum(e)
    print '(6es22.14)', sum(s1), sum(s2), sum(h1), sum(y), sum(x%v) + sum(x%in%w) + x%n + x%in%k, sum(x%u)
    do n = -20, 60, 9
      print '(6es22.14)', a(n), b(n, 3), s2(n, n), c(1, n), h1(n), x%u(n, 2)
    end do
  end subroutine show
  subroutine inner()
    m = mod(m + 1, 4)
    a(2) = a(2) * 0.5d0
  end subroutine inner
end program t
