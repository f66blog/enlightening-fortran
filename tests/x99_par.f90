! x99: do concurrent on several processors (option -parallel): procedures, frames, masks
module par_m
  implicit none
  integer :: shared_value = 7, moving = 1
  type :: base_t
    real(8) :: w = 2
  contains
    procedure :: f => base_f
  end type base_t
  type, extends(base_t) :: ext_t
  contains
    procedure :: f => ext_f
  end type ext_t
  interface operator(.plus.)
    procedure plus
  end interface
  interface twice
    procedure twice_r, twice_i
  end interface
contains
  pure real(8) function base_f(self, x)
    class(base_t), intent(in) :: self
    real(8), intent(in) :: x
    base_f = self%w * x
  end function base_f
  pure real(8) function ext_f(self, x)
    class(ext_t), intent(in) :: self
    real(8), intent(in) :: x
    ext_f = self%w + x
  end function ext_f
  pure real(8) function plus(a, b)
    real(8), intent(in) :: a, b
    plus = a + b
  end function plus
  pure real(8) function twice_r(a)
    real(8), intent(in) :: a
    twice_r = 2 * a .plus. 1.0d0
  end function twice_r
  pure integer function twice_i(a)
    integer, intent(in) :: a
    twice_i = 2 * a + shared_value
  end function twice_i
  pure integer function uses_moving(a)
    integer, intent(in) :: a
    uses_moving = a + moving
  end function uses_moving
  pure function digits_of(k) result(n)
    integer, intent(in) :: k
    integer :: n
    character(len=20) :: s
    write(s, '(i0)') k
    n = len_trim(s)
  end function digits_of
  pure real(8) function mean(a, n)
    integer, intent(in) :: n
    real(8), intent(in) :: a(n)
    real(8), allocatable :: t(:)
    integer :: i
    allocate(t(n))
    do concurrent (i = 1:n)
      t(i) = sqrt(a(i))
    end do
    mean = sum(t) / n
  end function mean
  subroutine large(n, r)
    integer, intent(in) :: n
    real(8), intent(out) :: r
    real(8) :: big(60000), small(10)
    integer :: i
    do concurrent (i = 1:60000)
      big(i) = i + n
    end do
    do concurrent (i = 1:10)
      small(i) = big(i) * 2
    end do
    r = sum(big) + sum(small)
  end subroutine large
  subroutine inner(n, r)
    integer, intent(in) :: n
    integer, intent(out) :: r(n)
    integer :: i, t, k, h(3)
    k = 4
    h = [1, 2, 3]
    do concurrent (i = 1:n)
      r(i) = host(i) + h(2)
    end do
    do concurrent (i = 1:n)
      t = 2 * i
      r(i) = r(i) + with_t(i)
    end do
    do concurrent (i = 1:n)
      r(i) = r(i) + uses_moving(i)
    end do
  contains
    pure integer function host(a)
      integer, intent(in) :: a
      host = a * k + h(3)
    end function host
    pure integer function with_t(a)
      integer, intent(in) :: a
      with_t = a + t
    end function with_t
  end subroutine inner
end module par_m
program x99_par
  use par_m
  implicit none
  integer, parameter :: n = 30000
  real(8) :: a(n), b(n), r
  integer :: i, j, k, c(n), d(300, 200), e(300, 200)
  type(base_t) :: o
  type(ext_t) :: q
  do concurrent (i = 1:n)
    a(i) = o%f(real(i, kind=8)) + q%f(real(i, kind=8))
  end do
  write(*,*) sum(a)
  do concurrent (i = 1:n)
    b(i) = twice(a(i)) .plus. 0.5d0
    c(i) = twice(i)
  end do
  write(*,*) sum(b), sum(c)
  do concurrent (i = 1:n)
    c(i) = digits_of(i)
  end do
  write(*,*) sum(c)
  do concurrent (i = 1:n/10)
    b(i) = mean(a, 100 + mod(i, 50))
  end do
  write(*,*) sum(b)
  do concurrent (j = 1:200)
    do concurrent (i = 1:300, mod(i, 3) /= 0)
      d(i, j) = i * j
    end do
    do concurrent (i = 1:300, mod(i, 3) == 0)
      d(i, j) = -i
    end do
    block
      integer :: s, w(300)
      w = d(:, j)
      s = sum(w)
      do i = 1, 300
        e(i, j) = w(i) + s
      end do
    end block
  end do
  write(*,*) sum(d), sum(e)
  call large(3, r)
  write(*,*) r
  call inner(n, c)
  write(*,*) sum(c)
  k = 0
  do concurrent (i = 1:n, j = 1:3, mod(i + j, 5) == 0) reduce(+: k)
    k = k + i / j
  end do
  write(*,*) k
  do concurrent (i = 1:n) local(k)
    k = mod(i, 7)
    c(i) = k * k
  end do
  write(*,*) sum(c), k
end program x99_par
