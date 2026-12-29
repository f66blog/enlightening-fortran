! the same loops with arrays that are contiguous or not, and that begin at a multiple of 16 bytes or not
module m
  implicit none
  type :: b_t
    real :: x(3) = 0, mass = 0
  end type b_t
  type :: d_t
    integer :: k(8) = 0
  end type d_t
  type :: late_t
    integer :: first = 0
    type(b_t) :: b(40)
    type(d_t) :: d(3, 40)
  end type late_t
  type :: pair_t
    integer :: k = 0
    type(b_t) :: b
  end type pair_t
contains
  subroutine work(b, r)
    type(b_t), intent(in) :: b(:)
    real, intent(out) :: r(:)
    integer :: i
    do concurrent (i = 1:size(b))
      block
        type(b_t) :: p
        integer :: j
        p = b(i)
        r(i) = 0
        do j = 1, size(b)
          r(i) = r(i) + b(j)%mass * (p%x(2) - b(j)%x(3)) + b(j)%x(1)
        end do
      end block
    end do
  end subroutine work
  subroutine plane(d, r, s)
    type(d_t), intent(in) :: d(:, 0:)
    integer, intent(out) :: r(:)
    integer, intent(inout) :: s(:, :)
    integer :: i
    do concurrent (i = 1:size(d, dim=2))
      r(i) = d(1, i - 1)%k(7) + 10 * d(size(d, dim=1), size(d, dim=2) - i)%k(2)
      s(:, i) = s(:, i) + d(1, i - 1)%k(4:5)
    end do
  end subroutine plane
  subroutine line(n, b, r)
    integer, intent(in) :: n
    type(b_t), intent(in) :: b(n)
    real, intent(out) :: r(n)
    integer :: i
    do concurrent (i = 1:n)
      r(i) = b(i)%x(3) - b(n + 1 - i)%mass
    end do
  end subroutine line
end module m
program x92_gpu
  use m
  implicit none
  type(b_t), target :: b(40)
  type(b_t), pointer :: q(:)
  type(d_t) :: d(3, 40)
  type(late_t) :: l
  type(pair_t) :: p(40)
  real :: r(80)
  integer :: h, i, j, k(80), s(4, 40)
  do i = 1, 40
    b(i)%x = [i, 2 * i, 3 - i]
    b(i)%mass = mod(i, 5)
    do j = 1, 3
      d(j, i)%k = [(i + 100 * j + 1000 * h, h = 1, 8)]
    end do
  end do
  l%b = b
  l%d = d
  p%b = b
  r = 0
  k = 0
  s = 0
  call work(b, r)
  print '(a,(10f10.1))', 'contiguous ', r(1:40:4)
  call work(b, r(2::2))
  print '(a,(10f10.1))', 'result     ', r(1:80:8), r(2:80:8)
  call work(b(1:39:2), r)
  print '(a,(10f10.1))', 'every 2nd  ', r(1:20:2)
  call work(b(40:1:-1), r(40:1:-1))
  print '(a,(10f10.1))', 'backwards  ', r(1:40:4)
  call work(l%b, r)
  print '(a,(10f10.1))', 'late       ', r(1:40:4)
  call work(l%b(3:40:3), r)
  print '(a,(10f10.1))', 'late, 3rd  ', r(1:13)
  call work(p%b, r)
  print '(a,(10f10.1))', 'pairs      ', r(1:40:4)
  q => b(5:)
  call work(q, r)
  print '(a,(10f10.1))', 'pointer    ', r(1:36:4)
  q => b(5::7)
  call work(q, r)
  print '(a,(10f10.1))', 'pointer, 7 ', r(1:6)
  call line(40, b, r)
  print '(a,(10f10.1))', 'explicit   ', r(1:40:4)
  call line(30, l%b(4:), r)
  print '(a,(10f10.1))', 'expl., late', r(1:30:3)
  call plane(d, k, s(1:2, :))
  print '(a,(10i8))', 'plane      ', k(1:40:4), s(:, 7)
  call plane(d(2:3, :), k, s(1:3:2, :))
  print '(a,(10i8))', 'rows       ', k(1:40:4), s(:, 7)
  call plane(d(1:3:2, 40:1:-3), k(1:40:2), s(4:1:-3, :))
  print '(a,(10i8))', 'steps      ', k(1:27:2), s(:, 7)
  call plane(l%d, k, s(3:4, :))
  print '(a,(10i8))', 'late       ', k(1:40:4), s(:, 7)
  call plane(l%d(3:1:-1, ::2), k(40:1:-1), s(2:1:-1, :))
  print '(a,(10i8))', 'late, steps', k(21:40), s(:, 7)
end program x92_gpu
