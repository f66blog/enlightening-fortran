! reduce and masks of do concurrent; compares itself with ordinary loops. enfor -gpu-always x77_gpu.f90
module checks
  implicit none
  integer :: failed = 0, number = 0
  interface check
    module procedure check_int, check_real, check_log
  end interface
contains
  subroutine check_int(a, b, what)
    integer, intent(in) :: a, b
    character(len=*), intent(in) :: what
    call count_it(a == b, what)
  end subroutine check_int
  subroutine check_log(a, b, what)
    logical, intent(in) :: a, b
    character(len=*), intent(in) :: what
    call count_it(a .eqv. b, what)
  end subroutine check_log
  subroutine check_real(a, b, what)          ! b is accurate
    real, intent(in) :: a
    real(8), intent(in) :: b
    character(len=*), intent(in) :: what
    call count_it(abs(a - b) <= 2d-5 * abs(b), what)
  end subroutine check_real
  subroutine count_it(ok, what)
    logical, intent(in) :: ok
    character(len=*), intent(in) :: what
    number = number + 1
    if (ok) return
    failed = failed + 1
    print '(2a)', 'wrong: ', what
  end subroutine count_it
end module checks

module work
  use checks
  implicit none
  type :: point_t
    real :: x = 0
    integer :: k = 0
  end type point_t
contains
  subroutine one_index(n, x, k)
    integer, intent(in) :: n
    real, intent(in) :: x(:)
    integer, intent(in) :: k(n)
    character(len=20) :: name
    real :: s, p, most, least
    real(8) :: s8, p8, most8, least8
    integer :: i, c, m, d, b1, b2, b3, q, e(5)
    logical :: l(4), f(4)
    write (name, '(a,i0)') ' n = ', n
    s = 10
    s8 = 10
    c = 5
    m = -huge(1)
    d = 0
    do concurrent (i = 1:n) reduce(+:s, c, d) reduce(max:m)
      s = s + x(i) * x(i)
      if (mod(k(i), 3) == 0) c = c + k(i)
      m = max(m, k(i))
      if (x(i) < 0) cycle
      d = 1 + d
    end do
    e(1:3) = [5, -huge(1), 0]
    do i = 1, n
      s8 = s8 + real(x(i), kind=8) ** 2
      if (mod(k(i), 3) == 0) e(1) = e(1) + k(i)
      e(2) = max(e(2), k(i))
      if (x(i) >= 0) e(3) = e(3) + 1
    end do
    call check(abs(s - s8) < 1e-3 * s8, .true., 'sum' // name)
    call check(c, e(1), 'sum of integers' // name)
    call check(m, e(2), 'max' // name)
    call check(d, e(3), 'count' // name)
    b1 = not(0)
    b2 = 1
    b3 = 77
    q = 3
    e(1:4) = [b1, b2, b3, q]
    do concurrent (i = n:1:-3) reduce(iand:b1) reduce(ior:b2) reduce(ieor:b3) reduce(*:q)
      b1 = iand(b1, ior(k(i), 4096))
      b2 = ior(b2, iand(k(i), 255))
      b3 = ieor(b3, k(i))
      q = q * (2 * k(i) + 1)
    end do
    do i = n, 1, -3
      e(1) = iand(e(1), ior(k(i), 4096))
      e(2) = ior(e(2), iand(k(i), 255))
      e(3) = ieor(e(3), k(i))
      e(4) = e(4) * (2 * k(i) + 1)
    end do
    call check(all([b1, b2, b3, q] == e(1:4)), .true., 'iand ior ieor *' // name)
    l = [.false., .true., .true., .false.]
    f = l
    call logicals(n, x, k, l)
    do i = 1, n
      f(1) = f(1) .or. k(i) == 1000
      f(2) = f(2) .and. x(i) < 0.999
      f(3) = f(3) .eqv. mod(k(i), 2) == 0
      f(4) = f(4) .neqv. x(i) > 0.5
    end do
    call check(all(l .eqv. f), .true., 'logical' // name)
    p = 1
    most = -huge(most)
    least = huge(least)
    do concurrent (i = 1:n, x(i) > 0 .and. i > n / 2) reduce(*:p) reduce(max:most) reduce(min:least)
      p = p * (1 + 1e-5 * mod(i, 11))
      most = max(most, 0.5 * x(i))         ! whole groups are left out
      least = min(x(i), least)
    end do
    p8 = 1
    most8 = -huge(most)
    least8 = huge(least)
    do i = 1, n
      if (x(i) <= 0 .or. i <= n / 2) cycle
      p8 = p8 * (1 + 1d-5 * mod(i, 11))
      most8 = max(most8, 0.5d0 * x(i))
      least8 = min(least8, real(x(i), kind=8))
    end do
    call check(abs(p - p8) < 1e-2 * p8, .true., 'product' // name)
    call check(most, most8, 'largest' // name)
    call check(least, least8, 'smallest' // name)
    most = -7
    s = 0.5
    do concurrent (i = 1:n, k(i) == -1) reduce(max:most) reduce(+:s)         ! never
      most = max(most, x(i))
      s = s + 1
    end do
    call check(most, -7d0, 'nothing 1' // name)
    call check(s, 0.5d0, 'nothing 2' // name)
  end subroutine one_index

  subroutine logicals(n, x, k, l)
    integer, intent(in) :: n, k(n)
    real, intent(in) :: x(:)
    logical, intent(inout) :: l(4)
    logical :: a, b, c, d
    integer :: i
    a = l(1)
    b = l(2)
    c = l(3)
    d = l(4)
    do concurrent (i = 1:n) reduce(.or.:a) reduce(.and.:b) reduce(.eqv.:c) reduce(.neqv.:d)
      a = a .or. k(i) == 1000
      b = b .and. x(i) < 0.999
      c = c .eqv. mod(k(i), 2) == 0
      d = d .neqv. x(i) > 0.5
    end do
    l = [a, b, c, d]
  end subroutine logicals

  subroutine more_indices(n1, n2, n3)
    integer, intent(in) :: n1, n2, n3
    integer, allocatable :: a(:, :), b(:, :, :)
    integer :: i, j, k, s, t, u, m
    allocate(a(n1, n2), b(n1, n2, n3))
    s = 0
    t = 0
    do concurrent (j = 1:n2, i = 1:n1, mod(i + j, 7) /= 3) reduce(+:s) local(u)
      u = mod(i * j, 11)
      a(i, j) = u
      s = s + u
    end do
    do j = 1, n2
      do i = 1, n1
        if (mod(i + j, 7) /= 3) t = t + mod(i * j, 11)
      end do
    end do
    call check(s, t, 'two indices')
    s = 0
    t = 0
    m = 0
    b = 0
    do concurrent (k = 1:n3, j = 1:n2, i = 1:n1) reduce(+:s) reduce(max:m)
      block
        integer :: l
        do l = 1, mod(i + k, 4)
          s = s + l * j
        end do
      end block
      b(i, j, k) = i + j + k
      m = max(m, i * j - k)
    end do
    do k = 1, n3
      do j = 1, n2
        do i = 1, n1
          u = mod(i + k, 4)
          t = t + j * u * (u + 1) / 2
        end do
      end do
    end do
    call check(s, t, 'three indices')
    call check(m, n1 * n2 - 1, 'three indices, max')
    call check(b(n1, 1, n3) + b(1, n2, 1), n1 + n3 + n2 + 3, 'three indices, array')
  end subroutine more_indices

  subroutine masks(n)
    integer, intent(in) :: n
    real, allocatable, target :: x(:)
    real, pointer :: q(:), r(:)
    type(point_t), allocatable :: p(:)
    integer :: i, k
    real :: t
    allocate(x(n), p(n))
    do i = 1, n
      x(i) = i - n / 2
      p(i) = point_t(real(i), mod(i, 5))
    end do
    do concurrent (i = 1:n, x(i) > 0)
      x(i) = -x(i)
    end do
    call check(maxval(x) <= 0, .true., 'mask with the changed element')
    x = 1
    do concurrent (i = 1:n - 1, x(i) > 0)    ! the masks belong before the first iteration
      x(i + 1) = 0
    end do
    call check(count(x > 0), 1, 'mask with another element')
    x = 1
    q => x
    associate (y => q)
      do concurrent (i = 1:n - 1, y(i) > 0)
        x(i + 1) = 0
      end do
    end associate
    call check(count(x > 0), 1, 'mask with a pointer')
    x = 1
    r => x(n:1:-1)
    do concurrent (i = 1:n, q(i) > 0)
      r(i) = r(i) - 0.5
    end do
    call check(count(x > 0.4), n, 'mask with two pointers')
    do concurrent (i = 1:n, p(i)%k == 2)
      p(i)%x = 0
      p(i)%k = 7
    end do
    call check(count(p%k == 7 .and. p%x < 0.5), (n + 3) / 5, 'mask with components')
    t = 3
    k = 0
    do concurrent (i = 1:n, i > t) local_init(t) reduce(+:k)
      t = t + 1
      k = k + int(t)
    end do
    call check(k, 4 * (n - 3), 'mask and local_init')
    t = -1
    do concurrent (i = 1:n, i == 5)          ! only one iteration defines t
      t = p(i)%x
    end do
    call check(t, 5d0, 'one value')
  end subroutine masks
end module work

program x77_gpu
  use work
  implicit none
  integer, parameter :: LONG = 1000003, SIZES(10) = [0, 1, 5, 63, 64, 65, 1000, 65537, 200000, LONG]
  real, allocatable :: x(:)
  integer, allocatable :: k(:)
  integer :: i, j
  allocate(x(LONG), k(LONG))
  do i = 1, LONG
    x(i) = sin(real(mod(i, 1000)))
    k(i) = ieor(i * 7919, i / 3)
  end do
  do j = 1, size(SIZES)
    do i = 1, 2                              ! the first run of a program is special
      call one_index(SIZES(j), x, k)
    end do
  end do
  call more_indices(7, 9, 5)
  call more_indices(300, 401, 13)
  call more_indices(1, 5, 70)
  call masks(8)
  call masks(300000)
  print '(a,i0,a,i0)', 'checks: ', number, '  failed: ', failed
end program x77_gpu
