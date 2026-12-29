! default values of nested objects and arrays of objects, in blocks inside of loops too
module m
  implicit none
  type :: a_t
    integer :: k = 5
    real :: x(2) = [1.5, 2.5]
  end type a_t
  type :: b_t
    type(a_t) :: one
    type(a_t) :: some(3)
    type(a_t) :: other = a_t(9, [0.5, 0.25])
    logical :: l = .true.
    integer :: free
  end type b_t
contains
  pure type(b_t) function made(n)
    integer, intent(in) :: n
    made%free = n
    if (n > 5) return
    made%some(2)%k = n
  end function made
end module m
program x90_gpu
  use m
  implicit none
  integer, parameter :: N = 30
  integer :: i, k(N)
  real :: s(N), x(4, N)
  do concurrent (i = 1:N)
    block
      type(b_t) :: b, c(2)
      integer :: j, n
      b = made(i)
      s(i) = b%one%x(1) + b%some(3)%x(2) + b%other%k + b%other%x(2) + merge(100, 0, b%l) + b%free + b%some(2)%k
      n = 0
      do j = 1, 3
        block
          type(a_t) :: t, u(2)
          t%k = t%k + j
          u(1)%k = u(1)%k + u(2)%k * j
          u(2)%x(2) = -j
          n = n + t%k + u(1)%k + nint(4 * sum(u(1)%x + u(2)%x))
        end block
      end do
      c(2)%some(1)%k = n
      c(1)%free = i
      c(2)%free = c(1)%free + 1
      k(i) = (c(1)%some(1)%k + c(2)%some(1)%k) * 10 + c(2)%free
      x(1:2, i) = c(1)%one%x
      x(3:4, i) = c(2)%some(3)%x
    end block
  end do
  print '(10f8.2)', s
  print '(10i8)', k
  print '(8f6.2)', x(:, 1), x(:, N)
end program x90_gpu
