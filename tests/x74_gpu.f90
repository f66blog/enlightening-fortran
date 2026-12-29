! do concurrent on the GPU: enfor -gpu-always x74_gpu.f90 must print the same as without this option
module shapes
  implicit none
  type :: body
    real :: x(3)
    real :: m
    integer :: id
  end type body
  type :: part
    integer :: n
    real :: w
  end type part
  type :: field
    integer :: nx = 0, ny = 0
    real :: h = 0.5
    type(part) :: p = part(3, 0.25)
    real, allocatable :: u(:, :)
    integer :: fixed(0:4) = [5, 4, 3, 2, 1]
  end type field
  integer :: factor = 3
  integer, parameter :: table(0:3) = [10, 20, 30, 40]
  real :: weights(5) = [1.0, 2.0, 4.0, 8.0, 16.0]
contains
  pure integer function collatz(n) result(steps)
    integer, value :: n
    steps = 0
    do while (n /= 1)
      if (mod(n, 2) == 0) then
        n = n / 2
      else
        n = 3 * n + 1
      end if
      steps = steps + 1
      if (steps > 1000) return
    end do
  end function collatz
  elemental real function poly(x)
    real, intent(in) :: x
    integer :: k
    poly = 0
    do k = 5, 1, -1
      poly = poly * x + weights(k)
    end do
  end function poly
  pure logical function odd(i)
    integer, intent(in) :: i
    odd = iand(i, 1) == 1
  end function odd
  pure integer function twice_odd(i)
    integer, intent(in) :: i
    if (odd(i)) then
      twice_odd = 2 * i
      return
    end if
    twice_odd = -i
  end function twice_odd
  subroutine shifted(a, b, n)
    integer, intent(in) :: n
    integer, intent(in) :: a(-2:)
    integer, intent(out) :: b(n, 0:1)
    integer :: i
    do concurrent (i = 1:n)
      b(i, 0) = a(i - 3) + ubound(a, dim=1) + size(a)
      b(i, 1) = lbound(a, dim=1) * a(n - 2 - i) + factor
    end do
  end subroutine shifted
  subroutine smooth(f)
    type(field), intent(inout) :: f
    real, allocatable :: v(:, :)
    integer :: i, j
    allocate(v, source=f%u)
    do concurrent (j = 2:f%ny - 1, i = 2:f%nx - 1)
      v(i, j) = f%h * (f%u(i-1, j) + f%u(i+1, j) + f%u(i, j-1) + f%u(i, j+1)) - f%p%w * f%u(i, j) + f%fixed(mod(i, 5))
    end do
    f%u = v
  end subroutine smooth
end module shapes
program x74
  use shapes
  implicit none
  integer, parameter :: n = 200
  integer :: i, j, k, m, s, a(n), b(n), c(n, 2), cube(4, 5, 6), lo, hi
  integer, target :: d(n)
  integer, pointer :: p(:), q(:)
  logical :: flag(n)
  real :: x(n), y(n), t, z(n)
  type(body) :: bodies(50)
  type(field) :: f
  character(len=*), parameter :: ints = '(12(1x,i0))'
  a = [(i * 7 - 300, i = 1, n)]
  do concurrent (i = 1:n)
    b(i) = a(i) / 3 + mod(a(i), 7) * 100 + modulo(a(i), 7) * 1000 + abs(a(i)) - max(a(i), 5, -a(i)) + min(a(i), 0)
  end do
  print ints, b(::17), sum(b)
  do concurrent (i = n:1:-3)
    b(i) = -i
  end do
  print ints, b(1:12), sum(b)
  do concurrent (i = 1:n) local(m, s)
    s = 0
    outer: do m = 1, i
      if (mod(m, 5) == 0) cycle outer
      if (m > 60) exit
      s = s + m * table(mod(m, 4))
    end do outer
    b(i) = s + m
  end do
  print ints, b(::13)
  do concurrent (i = 1:n)
    b(i) = collatz(i) + twice_odd(i)
  end do
  print ints, b(::11), sum(b)
  call shifted(a(n:1:-2), c(1:n/2, :), n / 2)
  print ints, c(1:4, :), c(97:100, :), sum(c(1:100, :))
  do concurrent (k = 1:6, j = 1:5, i = 1:4)
    cube(i, j, k) = i + 10 * j + 100 * k
  end do
  print ints, cube(:, 2, 3), sum(cube), maxval(cube)
  d = 1
  p => d(1:n:2)
  q => d(2:n:2)
  do concurrent (i = 1:size(p))
    p(i) = q(i) + i
  end do
  print ints, d(1:20), sum(d)
  do concurrent (i = 1:n)
    flag(i) = odd(i) .or. i > 150
    if (i > 1 .and. .not. flag(i)) then
      b(i) = 1
    else if (flag(i) .neqv. i < 10) then
      b(i) = 2
    else
      b(i) = 3
    end if
  end do
  print ints, count(flag), b(1:12), sum(b)
  do concurrent (i = 1:n)
    if (.not. flag(i)) cycle
    select case (mod(i, 12))
    case (1);         b(i) = 100
    case (2:4, 7);    b(i) = 200
    case (9:);        b(i) = 300
    case default;     b(i) = 400
    end select
  end do
  print ints, b(1:24), sum(b)
  lo = 3
  hi = 40
  m = 5
  do concurrent (i = lo:hi:m) local_init(m)
    block
      integer :: h(3), r
      logical :: ok
      do r = 1, 3
        h(r) = i * r + m
      end do
      m = m + 1
      ok = h(1) < h(2) .and. h(2) < h(3)
      b(i) = merge(h(1) + h(2) * h(3) + m, -1, ok)
    end block
  end do
  print ints, b(1:40), m
  do concurrent (i = 1:n)
    b(i) = ieor(ior(iand(i, 60), 3), 5) + ishft(i, 3) - ishft(i, -1) + ishft(i, mod(i, 40) - 20) + not(i) + &
           2 ** mod(i, 10) + mod(i, 9) ** 3 + sign(i, 100 - i) + merge(1, 0, btest(i, 2))
  end do
  print ints, b(::9), sum(b)
  ! --- real numbers
  do concurrent (i = 1:n)
    x(i) = (i - 100) * 0.0625
  end do
  do concurrent (i = 1:n)
    t = x(i) * 4
    y(i) = floor(t) + 2 * ceiling(t) + 4 * nint(t) + 8 * int(t) + aint(t) * 16 + anint(t) * 32 + abs(t) + sign(1.5, t) + &
           mod(t, 1.75) + max(t, -t, 0.5) + poly(x(i))
  end do
  print '(6f12.4)', y(::19), sum(y)
  z = 0
  call show('sin', sin(x), 1)
  call show('cos', cos(x), 2)
  call show('tan', tan(x), 3)
  call show('exp', exp(x), 4)
  call show('log', log(abs(x) + 0.5), 5)
  call show('atan', atan(x), 6)
  call show('atan2', atan2(x, x + 1), 7)
  call show('asin', asin(x * 0.125), 8)
  call show('acos', acos(x * 0.125), 9)
  call show('sinh', sinh(x), 10)
  call show('cosh', cosh(x), 11)
  call show('tanh', tanh(x), 12)
  call show('sqrt', sqrt(abs(x)), 13)
  call show('power', (abs(x) + 0.5) ** x, 14)
  call show('int. power', (abs(x) + 0.5) ** 7, 15)
  call show('log10', log10(abs(x) + 0.5), 16)
  ! --- objects
  do concurrent (i = 1:size(bodies))
    bodies(i)%m = 0.5 * i
    bodies(i)%id = i * i
  end do
  do concurrent (i = 1:size(bodies))
    bodies(i)%m = i
  end do
  do concurrent (i = 2:size(bodies))
    bodies(i)%m = bodies(i)%m + bodies(1)%id
  end do
  print '(f10.3,2i8)', sum(bodies%m), sum(bodies%id), size(bodies)
  f%nx = 20
  f%ny = 30
  allocate(f%u(20, 30))
  do concurrent (j = 1:30, i = 1:20)
    f%u(i, j) = i * j * 0.125
  end do
  call smooth(f)
  call smooth(f)
  print '(5f12.4)', f%u(5, 7), f%u(19, 29), sum(f%u)
  do concurrent (i = 1:0)
    b(i) = 1 / (i - i)
  end do
  s = 0
  do concurrent (i = 1:n) reduce(+:s)
    s = s + i
  end do
  print ints, s
contains
  subroutine show(name, right, k)
    character(len=*), intent(in) :: name
    real, intent(in) :: right(:)
    integer, intent(in) :: k
    integer :: i
    do concurrent (i = 1:n)
      select case (k)
      case (1); z(i) = sin(x(i))
      case (2); z(i) = cos(x(i))
      case (3); z(i) = tan(x(i))
      case (4); z(i) = exp(x(i))
      case (5); z(i) = log(abs(x(i)) + 0.5)
      case (6); z(i) = atan(x(i))
      case (7); z(i) = atan2(x(i), x(i) + 1)
      case (8); z(i) = asin(x(i) * 0.125)
      case (9); z(i) = acos(x(i) * 0.125)
      case (10); z(i) = sinh(x(i))
      case (11); z(i) = cosh(x(i))
      case (12); z(i) = tanh(x(i))
      case (13); z(i) = sqrt(abs(x(i)))
      case (14); z(i) = (abs(x(i)) + 0.5) ** x(i)
      case (15); z(i) = (abs(x(i)) + 0.5) ** 7
      case (16); z(i) = log10(abs(x(i)) + 0.5)
      end select
    end do
    if (any(abs(z - right) > 1e-6 * abs(right) + 1e-9)) then
      print '(2a,es12.3)', name, ' differs ', maxval(abs(z - right) / (abs(right) + 1e-6))
    else
      print '(2a)', name, ' ok'
    end if
  end subroutine show
end program x74
