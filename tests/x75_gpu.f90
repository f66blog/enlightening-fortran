! memory: large arrays again and again, allocatable components, overlapping sections, integer(8) sizes
module m
  implicit none
  type :: field_t
    real, allocatable :: v(:, :)
    integer :: n = 0
    real :: scale = 1
  end type field_t
contains
  subroutine step(f, g)
    type(field_t), intent(in) :: f
    type(field_t), intent(inout) :: g
    integer :: i, j
    do concurrent (j = 2:f%n - 1, i = 2:f%n - 1)
      g%v(i, j) = f%scale * 0.25 * (f%v(i-1, j) + f%v(i+1, j) + f%v(i, j-1) + f%v(i, j+1))
    end do
  end subroutine step
  subroutine shift_up(a, k)
    real, intent(inout) :: a(:)
    integer, intent(in) :: k
    integer :: i
    do concurrent (i = 1:k)
      a(i) = a(i + k) + 1
    end do
  end subroutine shift_up
  function make(n, x) result(r)
    integer, intent(in) :: n
    real, intent(in) :: x
    real, allocatable :: r(:)
    integer :: i
    allocate(r(n))
    do concurrent (i = 1:n)
      r(i) = x * i
    end do
  end function make
end module m
program g5
  use m
  implicit none
  type(field_t) :: a, b
  type(field_t), allocatable :: c(:)
  real, allocatable :: w(:), s(:)
  integer :: i, k
  integer, parameter :: N = 700
  allocate(a%v(N, N), b%v(N, N))
  a%v = 0
  a%v(:, 1) = 100
  b%v = a%v
  a%n = N
  b%n = N
  b%scale = 0.99
  do i = 1, 20
    call step(a, b)
    call step(b, a)
  end do
  print '(a,4f12.5)', 'heat', a%v(350, 2), a%v(350, 5), b%v(3, 3), sum(real(a%v, kind=8))
  do k = 1, 30
    allocate(w(k * 60000))
    do concurrent (i = 1:size(w))
      w(i) = i + k
    end do
    call shift_up(w, size(w) / 2)
    if (mod(k, 6) == 0) print '(a,i4,3f12.1)', 'shift', k, w(1), w(size(w) / 2), w(size(w))
    deallocate(w)
  end do
  s = make(1000000, 0.5)
  print '(a,2f12.1)', 'made', s(1), s(1000000)
  s = [make(300000, 1.0), make(400000, 2.0)]
  print '(a,i8,2f12.1)', 'made', size(s), s(300000), s(700000)
  allocate(c(3))
  do k = 1, 3
    c(k) = a
    c(k)%scale = k
    call step(a, c(k))
  end do
  print '(a,3f12.5)', 'copies', (c(k)%v(350, 3), k = 1, 3)
  c = c(3:1:-1)
  print '(a,3f12.5)', 'copies', (c(k)%v(350, 3), k = 1, 3)
end program g5
