! elementary functions in loops for several elements at once: the bits must be the same as one by one.
! Functions of different libraries differ in the last digits, therefore only rounded values are printed
module t56_m
  implicit none
  integer, parameter :: N = 60
  integer :: turns = 0
  real(8), parameter :: BIG = 1.7976931348623157d308
  type :: wave_t
    real(8), allocatable :: u(:, :)
  end type wave_t
  interface same
    module procedure same8, same4
  end interface same
contains
  subroutine same8(name, a, b)              ! all bits; two values that are no numbers are the same
    character(len=*), intent(in) :: name
    real(8), intent(in) :: a(:), b(:)
    integer :: i, bad
    bad = 0
    do i = 1, size(a)
      if (a(i) /= a(i) .and. b(i) /= b(i)) cycle
      if (transfer(a(i), 0_8) /= transfer(b(i), 0_8)) bad = bad + 1
    end do
    turns = turns + 1
    if (bad > 0) write(*, '(2a,i6)') name, ' real(8): different elements: ', bad
  end subroutine same8

  subroutine same4(name, a, b)
    character(len=*), intent(in) :: name
    real(4), intent(in) :: a(:), b(:)
    integer :: i, bad
    bad = 0
    do i = 1, size(a)
      if (a(i) /= a(i) .and. b(i) /= b(i)) cycle
      if (transfer(a(i), 0) /= transfer(b(i), 0)) bad = bad + 1
    end do
    turns = turns + 1
    if (bad > 0) write(*, '(2a,i6)') name, ' real(4): different elements: ', bad
  end subroutine same4

  elemental real(8) function bell(x, w)
    real(8), intent(in) :: x, w
    real(8) :: t
    t = x / w
    bell = exp(-t * t) + 0.25d0 * sin(t)
  end function bell

  elemental real(8) function safe_log(x)
    real(8), intent(in) :: x
    if (x > 0) then
      safe_log = log(x)
    else if (x < 0) then
      safe_log = -log(-x) * cos(x)
    else
      safe_log = 0
    end if
  end function safe_log

  elemental real(4) function mixed(x, y)
    real(4), intent(in) :: x, y
    mixed = 1
    if (x < 0) return
    mixed = sqrt(x) ** y + tanh(x - y)
  end function mixed

  subroutine arguments(x)                   ! usual ones and all kinds of rare ones
    real(8), intent(out) :: x(:)
    integer :: i
    do i = 1, size(x)
      x(i) = (i - 30) * 0.37d0 + 0.001d0 * i * i
    end do
    x(3) = 0
    x(8) = -x(3)
    x(9) = 1
    x(12) = 709.9d0
    x(13) = -745.0d0
    x(18) = 1.0d-310
    x(19) = 1.0d22
    x(20) = 1647001
    x(25) = BIG
    x(26) = x(25) * 10
    x(27) = -x(26)
    x(28) = x(26) - x(26)
    x(31) = 1.0000001d0
    x(32) = 0.785d0
    x(33) = 1.5707963267948966d0
    x(35) = 3.1415926535897931d0
    x(38) = 0.5d0
    x(39) = 1.0d-9
    x(40) = -1
  end subroutine arguments

  subroutine all_functions()
    real(8) :: x(N), y(N), a(N, 14), b(N, 14)
    real(4) :: u(N), v(N), c(N, 14), d(N, 14)
    integer :: i, k
    character(len=5), parameter :: name(14) = ['exp  ', 'log  ', 'sin  ', 'cos  ', 'tan  ', 'atan ', 'tanh ', 'log10', &
      'power', 'asin ', 'acos ', 'sinh ', 'cosh ', 'atan2']
    call arguments(x)
    y = x(N:1:-1) * 0.5d0
    u = real(x, kind=4)
    v = real(y, kind=4)
    do i = 1, N
      a(i, 1) = exp(x(i))
      a(i, 2) = log(x(i))
      a(i, 3) = sin(x(i))
      a(i, 4) = cos(x(i))
      a(i, 5) = tan(x(i))
      a(i, 6) = atan(x(i))
      a(i, 7) = tanh(x(i))
      a(i, 8) = log10(x(i))
      a(i, 9) = abs(x(i)) ** y(i)
      a(i, 10) = asin(x(i))
      a(i, 11) = acos(x(i))
      a(i, 12) = sinh(x(i))
      a(i, 13) = cosh(x(i))
      a(i, 14) = atan2(x(i), y(i))
    end do
    do i = 1, N
      c(i, 1) = exp(u(i))
      c(i, 2) = log(u(i))
      c(i, 3) = sin(u(i))
      c(i, 4) = cos(u(i))
      c(i, 5) = tan(u(i))
      c(i, 6) = atan(u(i))
      c(i, 7) = tanh(u(i))
      c(i, 8) = log10(u(i))
      c(i, 9) = abs(u(i)) ** v(i)
      c(i, 10) = asin(u(i))
      c(i, 11) = acos(u(i))
      c(i, 12) = sinh(u(i))
      c(i, 13) = cosh(u(i))
      c(i, 14) = atan2(u(i), v(i))
    end do
    k = 0
    do i = 1, N
      b(i, 1) = exp(x(i))
      b(i, 2) = log(x(i))
      b(i, 3) = sin(x(i))
      b(i, 4) = cos(x(i))
      b(i, 5) = tan(x(i))
      b(i, 6) = atan(x(i))
      b(i, 7) = tanh(x(i))
      b(i, 8) = log10(x(i))
      b(i, 9) = abs(x(i)) ** y(i)
      b(i, 10) = asin(x(i))
      b(i, 11) = acos(x(i))
      b(i, 12) = sinh(x(i))
      b(i, 13) = cosh(x(i))
      b(i, 14) = atan2(x(i), y(i))
      d(i, 1) = exp(u(i))
      d(i, 2) = log(u(i))
      d(i, 3) = sin(u(i))
      d(i, 4) = cos(u(i))
      d(i, 5) = tan(u(i))
      d(i, 6) = atan(u(i))
      d(i, 7) = tanh(u(i))
      d(i, 8) = log10(u(i))
      d(i, 9) = abs(u(i)) ** v(i)
      d(i, 10) = asin(u(i))
      d(i, 11) = acos(u(i))
      d(i, 12) = sinh(u(i))
      d(i, 13) = cosh(u(i))
      d(i, 14) = atan2(u(i), v(i))
      k = k + 1                             ! an integer: one by one
    end do
    do k = 1, 14
      call same(name(k), a(:, k), b(:, k))
      call same(name(k), c(:, k), d(:, k))
      write(*, '(a,2(2f10.4,es13.5))') name(k), a(29, k), c(29, k), a(30, k), a(38, k), c(38, k), a(39, k)
    end do
  end subroutine all_functions

  subroutine short_loops()                  ! all remainders
    real(8) :: x(20), a(0:21), b(0:21)
    real(4) :: u(20), c(0:21), d(0:21)
    integer :: i, k, m
    do i = 1, 20
      x(i) = i * 0.3d0 - 2
      u(i) = i * 0.3 - 2
    end do
    do m = 0, 20
      a = -7
      b = -7
      c = -7
      d = -7
      do i = 1, m
        a(i) = 2 * exp(x(i)) + sin(x(i) * 0.5d0) / 3
      end do
      do i = 1, m
        c(i) = 2 * exp(u(i)) + sin(u(i) * 0.5) / 3
      end do
      k = 0
      do i = 1, m
        b(i) = 2 * exp(x(i)) + sin(x(i) * 0.5d0) / 3
        d(i) = 2 * exp(u(i)) + sin(u(i) * 0.5) / 3
        k = k + 1
      end do
      call same('short', a, b)
      call same('short', c, d)
    end do
    write(*, '(a,3f12.6)') 'short', sum(a), sum(c), a(21)
  end subroutine short_loops

  ! many values in registers while the functions are at work, also those for rare arguments
  subroutine registers(p, q)
    real(8), intent(in) :: p, q
    real(8) :: x(N), a(N), b(N), t, u, v, w, z
    integer :: i, k
    call arguments(x)
    v = p + q
    w = p - q
    z = p * 0.125d0
    do i = 1, N
      t = p * x(i) + q
      u = log(abs(t) + z) * v
      a(i) = (cos(t) * p + exp(u * z) * q) + (w * t + u) * z
    end do
    k = 0
    do i = 1, N
      t = p * x(i) + q
      u = log(abs(t) + z) * v
      b(i) = (cos(t) * p + exp(u * z) * q) + (w * t + u) * z
      k = k + 1
    end do
    call same('registers', a, b)
    write(*, '(a,4f12.6)') 'registers', a(1), a(2), a(N-1), a(N)
  end subroutine registers

  subroutine branches()
    real(8) :: x(N), a(N), b(N), t
    real(4) :: u(N), v(N), c(N), d(N)
    integer :: i, k
    do i = 1, N
      x(i) = (i - 25) * 0.21d0
      v(i) = mod(i, 7) * 0.3
    end do
    u = real(x, kind=4)
    a = 0
    b = 0
    do i = 1, N
      if (x(i) > 0.5d0) then
        a(i) = log(x(i)) + 1
      else if (exp(x(i)) > 0.25d0) then
        t = x(i) ** 2 + 1
        a(i) = t ** (-0.75d0)
      end if
      a(i) = a(i) + min(sin(x(i)), cos(x(i)))
    end do
    k = 0
    do i = 1, N
      if (x(i) > 0.5d0) then
        b(i) = log(x(i)) + 1
      else if (exp(x(i)) > 0.25d0) then
        t = x(i) ** 2 + 1
        b(i) = t ** (-0.75d0)
      end if
      b(i) = b(i) + min(sin(x(i)), cos(x(i)))
      k = k + 1
    end do
    call same('branches', a, b)
    write(*, '(a,4f12.6)') 'branches', a(1), a(20), a(28), a(N)
    do i = 1, N
      a(i) = safe_log(x(i)) + bell(x(i), 1.5d0)
    end do
    do i = 1, N
      c(i) = mixed(u(i), v(i)) * 0.5 - merge(exp(u(i)), log(1 - u(i)), u(i) > 0)
    end do
    do i = 1, N
      b(i) = safe_log(x(i)) + bell(x(i), 1.5d0)
      d(i) = mixed(u(i), v(i)) * 0.5 - merge(exp(u(i)), log(1 - u(i)), u(i) > 0)
      k = k + 1
    end do
    call same('functions', a, b)
    call same('functions', c, d)
    write(*, '(a,4f12.6)') 'functions', a(1), a(20), a(28), a(N)
    write(*, '(a,4f12.4)') 'functions', c(1), c(20), c(28), c(N)
    a = safe_log(x) + bell(x, 1.5d0)
    call same('elemental', a, b)
    c = mixed(u, v) * 0.5 - merge(exp(u), log(1 - u), u > 0)
    call same('elemental', c, d)
  end subroutine branches

  subroutine arrays(m)                      ! assignments of whole arrays, nested functions
    integer, intent(in) :: m
    type(wave_t) :: w
    real(8), allocatable :: f(:, :), g(:, :)
    real(8) :: s
    integer :: i, j, k
    allocate(w%u(m, 3), f(m, 3), g(m, 3))
    do j = 1, 3
      do i = 1, m
        w%u(i, j) = 0.1d0 * i - 0.3d0 * j
      end do
    end do
    s = 0.75d0
    f = exp(sin(w%u) * s) - cos(exp(-w%u * w%u) + s) ** 2
    k = 0
    do j = 1, 3
      do i = 1, m
        g(i, j) = exp(sin(w%u(i, j)) * s) - cos(exp(-w%u(i, j) * w%u(i, j)) + s) ** 2
        k = k + 1
      end do
    end do
    do j = 1, 3
      call same('arrays', f(:, j), g(:, j))
    end do
    f(2:m, 2) = atan2(w%u(2:m, 1), w%u(1:m-1, 3)) ** s
    f(:, 1) = abs(w%u(:, 2)) ** abs(w%u(:, 1)) + s ** w%u(:, 1)
    do i = 1, m
      if (i > 1) g(i, 2) = atan2(w%u(i, 1), w%u(i - 1, 3)) ** s
      g(i, 1) = abs(w%u(i, 2)) ** abs(w%u(i, 1)) + s ** w%u(i, 1)
      k = k + 1
    end do
    do j = 1, 2
      call same('arrays', f(:, j), g(:, j))
    end do
    s = 0
    do i = 1, m
      s = s + exp(-w%u(i, 1)) * log(2 + w%u(i, 3))
    end do
    write(*, '(a,5f12.6)') 'arrays', f(1, 1), f(m, 1), f(m, 2), f(m, 3), s
  end subroutine arrays
end module t56_m

program t56
  use t56_m
  implicit none
  integer :: m
  call all_functions()
  call short_loops()
  call registers(0.75d0, 1.25d0)
  call registers(-3.5d0, 0.5d0)
  call branches()
  do m = 9, 13
    call arrays(m)
  end do
  write(*, '(a,i4)') 'comparisons ', turns
end program t56
