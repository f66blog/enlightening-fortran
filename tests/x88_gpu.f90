! objects of derived types and subroutines inside of do concurrent: prints the same with and without -gpu-always
module things
  implicit none
  type :: vec_t
    real :: x = 0, y = 0, z = 0
  contains
    procedure :: length
    procedure :: scale_by
    procedure, private :: plus
    generic :: operator(+) => plus
  end type vec_t
  type :: body_t
    type(vec_t) :: p, v
    real :: mass = 1
    integer :: tag(3) = [7, 8, 9]
    logical :: fixed = .false.
  end type body_t
  type, extends(vec_t) :: colored_t
    integer :: color = 3
  end type colored_t
  type(vec_t), parameter :: UP = vec_t(0.0, 0.0, 1.0)
  type(vec_t) :: wind = vec_t(0.5, -0.25, 0.125)
  interface swap
    module procedure swap_int, swap_vec
  end interface swap
contains
  pure real function length(self)
    class(vec_t), intent(in) :: self
    length = sqrt(self%x ** 2 + self%y ** 2 + self%z ** 2)
  end function length
  pure subroutine scale_by(self, f)
    class(vec_t), intent(inout) :: self
    real, intent(in) :: f
    self%x = self%x * f
    self%y = self%y * f
    self%z = self%z * f
  end subroutine scale_by
  pure type(vec_t) function plus(a, b)
    class(vec_t), intent(in) :: a
    type(vec_t), intent(in) :: b
    plus = vec_t(a%x + b%x, a%y + b%y, a%z + b%z)
  end function plus
  pure function cross(a, b) result(c)
    type(vec_t), intent(in) :: a, b
    type(vec_t) :: c
    c%x = a%y * b%z - a%z * b%y
    c%y = a%z * b%x - a%x * b%z
    c%z = a%x * b%y - a%y * b%x
  end function cross
  pure subroutine swap_int(a, b)
    integer, intent(inout) :: a, b
    integer :: t
    t = a
    a = b
    b = t
  end subroutine swap_int
  pure subroutine swap_vec(a, b)
    type(vec_t), intent(inout) :: a, b
    type(vec_t) :: t
    t = a
    a = b
    b = t
  end subroutine swap_vec
  pure subroutine divide(n, d, quotient, rest)
    integer, intent(in) :: n, d
    integer, intent(out) :: quotient, rest
    quotient = 0
    rest = n
    if (d == 0) return
    quotient = n / d
    rest = n - quotient * d
  end subroutine divide
  pure subroutine sort3(a)
    integer, intent(inout) :: a(3)
    integer :: i, j
    do i = 1, 2
      do j = 1, 3 - i
        if (a(j) > a(j + 1)) call swap(a(j), a(j + 1))
      end do
    end do
  end subroutine sort3
  pure subroutine step(b, dt)
    type(body_t), intent(inout) :: b
    real, intent(in) :: dt
    if (b%fixed) return
    b%v = b%v + wind
    b%p%x = b%p%x + dt * b%v%x
    b%p%y = b%p%y + dt * b%v%y
    b%p%z = b%p%z + dt * b%v%z
    b%tag = b%tag(3:1:-1) + 1
  end subroutine step
  pure subroutine fresh(b)
    type(body_t), intent(out) :: b
    b%mass = 5
  end subroutine fresh
  subroutine show(what, r)
    character(len=*), intent(in) :: what
    real, intent(in) :: r(:)
    print '(a,t12,*(i9))', what, nint(100 * r)
  end subroutine show
end module things

program x88_gpu
  use things
  implicit none
  integer, parameter :: N = 100
  type(body_t) :: b(N), c(N)
  type(vec_t) :: v(N), w(N)
  type(colored_t) :: col(N)
  integer :: k(3, N), q(N), r(N), i
  real :: s(N)
  do i = 1, N
    b(i)%p = vec_t(i * 0.5, 10.0 - i, mod(i, 7) * 0.25)
    b(i)%v = vec_t(1.0, 0.1 * i, -0.5)
    b(i)%fixed = mod(i, 5) == 0
    k(:, i) = [mod(i * 7, 11), mod(i * 5, 13), mod(i * 3, 17)]
    col(i)%x = i
    col(i)%color = i
  end do
  do concurrent (i = 1:N)                    ! whole objects
    block
      type(body_t) :: p
      p = b(i)
      p%mass = p%p%length() + p%mass
      p%tag(2) = i
      p%v = cross(p%v, UP)
      c(i) = p
      v(i) = p%p + p%v
      w(i) = vec_t(p%p%z, p%p%x, p%p%y)
      s(i) = p%mass
    end block
  end do
  call show('objects', [s(3), s(100), c(4)%v%x, c(4)%v%y, real(c(4)%tag), v(7)%x, v(7)%y, v(7)%z, w(9)%x, w(9)%y])
  do concurrent (i = 1:N)                    ! subroutines that change elements, components, local variables
    block
      type(vec_t) :: a, d
      integer :: j
      call step(b(i), 0.25)
      call step(b(i), 0.5)
      call sort3(k(:, i))
      call swap(k(1, i), k(3, i))
      call divide(1000 + i, mod(i, 4), q(i), j)
      r(i) = j
      a = v(i)
      d = vec_t(a%y, a%x)
      call swap(a, d)
      call a%scale_by(2.0)
      call swap(v(i), a)
      d = vec_t(d%y, d%z, d%x)
      w(i) = d + a
    end block
  end do
  call show('step', [(b(i)%p%x, b(i)%p%y, b(i)%p%z, b(i)%v%x, i = 4, 6)])
  print '(a,t12,*(i5))', 'tags', b(4)%tag, b(5)%tag
  print '(a,t12,*(i5))', 'sorted', k(:, 1), k(:, 50), k(:, 99)
  print '(a,t12,*(i5))', 'divided', q(1:5), r(1:5)
  call show('swapped', [v(3)%x, v(3)%y, v(3)%z, w(3)%x, w(3)%y, w(3)%z])
  do concurrent (i = 1:N)                    ! default values, arrays of objects, a parent object, branches
    block
      type(body_t) :: new
      type(vec_t) :: t
      integer :: j
      call fresh(new)
      if (i > 50) new%tag(1) = -i
      c(i) = new
      t = vec_t()
      do j = 1, 3
        if (mod(i + j, 3) == 0) cycle
        t = t + v(j)
      end do
      if (t%length() > 1) t = UP
      s(i) = t%x + t%y + t%z + col(i)%length() + sum(new%tag) + new%mass
      call col(i)%scale_by(real(new%tag(3)))
      col(i)%color = col(i)%color + 1
    end block
  end do
  call show('defaults', [s(1), s(2), s(3), s(60), c(60)%mass, col(5)%x, real(col(5)%color), real(sum(c(60)%tag))])
end program x88_gpu
