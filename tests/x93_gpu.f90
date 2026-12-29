! array assignments that use other elements of the assigned array: large ones and ones of unknown size
module m
  implicit none
  integer, parameter :: N = 24
  type :: t_t
    integer :: v(80) = 0
    integer :: k = 0
  end type t_t
  type :: p_t
    integer :: x = 0, y = 0
  end type p_t
contains
  subroutine shifts(a, n1, k)
    integer, intent(inout) :: a(:, :, :)
    integer, intent(in) :: n1, k
    integer :: j
    do concurrent (j = 1:size(a, dim=3))
      a(2:, 1, j) = a(:n1-1, 1, j)
      a(:n1-1, 2, j) = a(2:, 2, j)
      a(k+1:n1, 3, j) = a(k:n1-1, 3, j) + 1
      a(k:n1-2, 4, j) = a(k+2:n1, 4, j) - a(k, 4, j)
      a(2:n1-1, 5, j) = a(1:n1-2, 5, j) + a(3:n1, 5, j) - 2 * a(2:n1-1, 5, j)
      a(5:n1-3, 6, j) = a(1:n1-7, 6, j) - a(8:n1, 6, j)
      a(1:n1-1:2, 7, j) = a(2:n1:2, 7, j)
      a(3:n1:2, 8, j) = a(1:n1-2:2, 8, j)
      a(n1:2:-1, 9, j) = a(n1-1:1:-1, 9, j)
      a(1:n1-1, 10, j) = a(1:n1-1, 9, j) + a(1:n1-1, 10, j)
      a(:, 11, j) = a(:, 11, j) - minval(a(:, 11, j))
    end do
    do concurrent (j = 1:size(a, dim=3))         ! the direction is unknown
      a(k+1:n1, 3, j) = a(1:n1-k, 3, j) + 1
    end do
  end subroutine shifts
  subroutine planes(a, n1, n2)
    integer, intent(inout) :: a(:, :, :)
    integer, intent(in) :: n1, n2
    integer :: j
    do concurrent (j = 1:size(a, dim=3))
      a(2:n1, 2:n2, j) = a(1:n1-1, 1:n2-1, j)
      a(1:n1-1, 2:n2, j) = a(2:n1, 1:n2-1, j) + a(2:n1, 2:n2, j)
      a(2:n1-1, 1:n2, j) = a(1:n1-2, 1:n2, j) - a(3:n1, 1:n2, j)
      a(3:n1-1, 1:n2-1, j) = a(1:n1-3, 1:n2-1, j) - a(4:n1, 1:n2-1, j) + a(3:n1-1, 2:n2, j)
    end do
  end subroutine planes
  subroutine constant(b, c, g, h)
    integer, intent(inout) :: b(50, 50, N), c(80, N), g(30, 30, N)
    type(t_t), intent(inout) :: h(:)
    integer :: j
    do concurrent (j = 1:N)
      block
        integer :: w(100), i(60)
        logical :: q(80)
        type(p_t) :: p(70)
        integer :: k
        do k = 1, 100
          w(k) = k * j
        end do
        do k = 1, 60
          i(k) = 1 + mod(7 * k + j, 60)
        end do
        w(2:100) = w(1:99)
        w(1:99) = w(1:99) + w(100:2:-1)
        w(1:60) = w(i)
        w(i) = w(1:60)
        b(2:, 2:, j) = b(:49, :49, j)
        g(2:29, 2:29, j) = g(1:28, 2:29, j) + g(3:30, 2:29, j) + g(2:29, 1:28, j) + g(2:29, 3:30, j)
        g(:, :, j) = transpose(g(:, :, j))
        c(:, j) = c(80:1:-1, j) + w(1:80)
        q = c(:, j) > 1000
        q(1:79) = q(2:80) .neqv. q(1:79)
        c(:, j) = c(:, j) + merge(1, 0, q)
        h(j)%v(2:80) = h(j)%v(1:79) + h(j)%k
        h(j)%v(1:79) = h(j)%v(2:80) + h(j)%v(1:79)
        do k = 1, 70
          p(k)%x = k
          p(k)%y = c(k, j)
        end do
        p(1:69)%x = p(2:70)%y
        p(2:70)%y = p(1:69)%x + p(1:69)%y
        h(j)%k = sum(p%x) + sum(p%y) + sum(i)
      end block
    end do
  end subroutine constant
  integer function check(a)
    integer, intent(in) :: a(:)
    integer :: i
    check = 0
    do i = 1, size(a)
      check = modulo(check * 31 + a(i), 100003)
    end do
  end function check
end module m
program x93_gpu
  use m
  implicit none
  integer :: a(65, 11, N), b(50, 50, N), c(80, N), g(30, 30, N), i, j, k, l
  type(t_t) :: h(N)
  do k = 1, N
    do j = 1, 11
      do i = 1, 65
        a(i, j, k) = mod(i * j + k * i * i, 1000)
      end do
    end do
    do j = 1, 50
      do i = 1, 50
        b(i, j, k) = 100 * i + j + k
        if (max(i, j) <= 30) g(i, j, k) = mod(i * i * j + k, 50)
      end do
    end do
    do i = 1, 80
      c(i, k) = mod(i * i * k, 777)
      h(k)%v(i) = i * k
    end do
    h(k)%k = k
  end do
  do l = 1, 11
    call shifts(a(:65 - 5 * mod(l, 4), :, :), 65 - 5 * mod(l, 4), l)
    print '(a,12i7)', 'shifts   ', l, (check([a(:, j, 1), a(:, j, N)]), j = 1, 11)
    a = mod(a, 1000)
  end do
  do l = 1, 3
    call planes(a(:62 + l, :, :), 62 + l, 8 + l)
    print '(a,12i7)', 'planes   ', l, (check([a(:, j, 1), a(:, j, N)]), j = 1, 11)
    a = mod(a, 1000)
  end do
  call planes(a, 3, 3)
  call planes(a, 2, 1)
  call planes(a, 0, 3)
  call shifts(a(:3, :, :), 3, 1)
  call shifts(a(:1, :, :), 1, 1)
  print '(a,12i7)', 'small    ', (check([a(:, j, 1), a(:, j, N)]), j = 1, 11)
  do l = 1, 2
    call constant(b, c, g, h)
    print '(a,12i7)', 'constant ', check(b(1:50, 50, 3)), check(b(2, :, 5)), (check(c(:, j)), check(h(j)%v), j = 1, N, 9), &
      check([(g(:, j, N), j = 1, 30)]), check(h%k)
  end do
end program x93_gpu
