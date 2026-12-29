! arrays of the host with several dimensions in internal procedures
module m
  implicit none
  type :: t
    integer :: a = 0
    real(8) :: b = 0
  end type t
contains
  subroutine work(c, d, e, w, n)
    integer, intent(in) :: n
    integer, intent(inout) :: c(:, 0:)
    real(8), intent(inout) :: d(:, :, :)
    type(t), intent(inout) :: e(-1:, :)
    character(len=*), intent(inout) :: w(:, :)
    integer, allocatable :: f(:, :, :), g(:, :)
    integer, pointer :: p(:, :)
    integer, target :: q(n, n + 1)
    integer :: i, j, k, h(n, 2:n, 3)
    allocate(f(n, 2, -1:1), g(3:5, n))
    f = 0
    g = 0
    q = 0
    h = 0
    p => q(n:1:-1, ::2)
    k = 2
    call fill()
    call show(k)
    j = 1
    do i = 1, 2
      call again(i, j)
    end do
  contains
    subroutine fill()
      integer :: i, j, k
      do j = 1, 2
        do i = 1, n
          c(i, j) = 10 * i + j
          p(i, j) = c(i, j - 1) + 100
          h(i, j + 1, j) = i * j
          do k = -1, 1
            f(i, j, k) = i + 10 * j + 100 * k
            d(i, j, k + 2) = f(i, j, k) * 0.5d0
          end do
        end do
        e(j - 2, j)%a = c(j, j)
        e(j - 1, 1)%b = d(j, 1, j)
        w(j, 2) = achar(64 + j) // 'x'
      end do
      do i = 3, 5
        g(i, 2) = i * c(1, 1)
      end do
    end subroutine fill
    subroutine show(l)
      integer, intent(in) :: l
      integer :: x
      x = 3
      print *, c(x, l), c(l, 2), c(n, k), p(l, 2), p(x, l), q(l, x), f(l, 2, 1), f(x, l, l - 1)
      print *, d(l, l, 3), d(x, 1, l), g(5, l), g(x, k), e(0, l)%a, e(l - 2, 1)%b, h(x, l, 1), h(l, x, k)
      print *, w(l, l), w(1, k), w(l - 1, l)(2:2)
      print *, sum(c(:, l)), sum(p(l, :)), sum(d(:, l, x)), maxval(f(:, :, l - 1))
    end subroutine show
    subroutine again(i, l)
      integer, intent(in) :: i, l
      real(8) :: s
      integer :: a, b
      s = 0
      do a = 1, 2
        do b = 1, n
          s = s + d(b, a, i) * c(b, a) - f(b, l, 0)
          c(b, a) = c(b, a) + p(b, l)
        end do
        d(:, a, i) = d(:, a, i) + s
      end do
      print *, s, c(i, l), c(n, i), d(i, i, i)
    end subroutine again
  end subroutine work
end module m
program s72_host
  use m
  implicit none
  integer :: c(8, 5)
  real(8) :: d(4, 2, 3)
  type(t) :: e(3, 2)
  character(len=2) :: w(4, 2)
  c = 0
  d = 0
  w = '..'
  call work(c(1:8:2, :), d, e, w, 4)
  print *, sum(c), sum(d), w
end program s72_host
