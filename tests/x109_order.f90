! x109: the GPU rounds after every operation and keeps the order of parentheses, unless -fast is given: + - * give the
! same bits as on the CPU. Compares itself with ordinary loops. enfor -gpu-always x109_order.f90
module order
  use, intrinsic :: iso_fortran_env, only: compiler_options
  implicit none
  integer :: bad = 0
contains
  subroutine check(name, x, y)
    character(len=*), intent(in) :: name
    real, intent(in) :: x(:), y(:)
    integer :: n
    if (index(compiler_options(), '-fast') > 0) return     ! then the results may differ
    n = count(transfer(x, [0]) /= transfer(y, [0]))
    if (n == 0) return
    bad = bad + 1
    write (*, '(3a,i0,a,i0)') 'different: ', name, ' ', n, ' of ', size(x)
  end subroutine check

  pure real function sum_error(a, b) result(e)             ! of a + b (Knuth)
    real, intent(in) :: a, b
    real :: s, t
    s = a + b
    t = s - a
    e = (a - (s - t)) + (b - t)
  end function sum_error

  pure real function product_error(a, b) result(e)         ! of a * b (Dekker)
    real, intent(in) :: a, b
    real :: p, ah, al, bh, bl
    p = 4097 * a
    ah = p - (p - a)
    al = a - ah
    p = 4097 * b
    bh = p - (p - b)
    bl = b - bh
    p = a * b
    e = ((ah * bh - p) + ah * bl + al * bh) + al * bl
  end function product_error

  pure real function kahan(x) result(s)
    real, intent(in) :: x(1000)
    real :: c, y, t
    integer :: i
    s = 0
    c = 0
    do i = 1, 1000
      y = x(i) - c
      t = s + y
      c = (t - s) - y
      s = t
    end do
  end function kahan

  pure real function in_order(x) result(s)
    real, intent(in) :: x(1000)
    integer :: i
    s = 0
    do i = 1, 1000
      s = s + x(i)
    end do
  end function in_order

  ! number: which expression
  subroutine expressions(n, a, b, c)
    integer, intent(in) :: n
    real, intent(in) :: a(n), b(n), c(n)
    real, allocatable :: r(:, :), s(:, :)
    integer :: i
    allocate (r(n, 12), s(n, 12))
    do concurrent (i = 1:n)
      r(i, 1) = (a(i) + b(i)) - a(i)
      r(i, 2) = a(i) + (b(i) - a(i))
      r(i, 3) = (a(i) * b(i)) * c(i)
      r(i, 4) = a(i) * (b(i) * c(i))
      r(i, 5) = a(i) * b(i) + c(i)                         ! two roundings
      r(i, 6) = a(i) * b(i) - a(i) * c(i)
      r(i, 7) = a(i) * (b(i) - c(i))
      r(i, 8) = (a(i) + 1.0e6) - 1.0e6
      r(i, 9) = -(a(i) - b(i)) + c(i) * 3.0 * 0.3
      r(i, 10) = sum_error(a(i), b(i))
      r(i, 11) = product_error(a(i), b(i))
      r(i, 12) = (a(i) + b(i) + c(i))**3
    end do
    do i = 1, n
      s(i, 1) = (a(i) + b(i)) - a(i)
      s(i, 2) = a(i) + (b(i) - a(i))
      s(i, 3) = (a(i) * b(i)) * c(i)
      s(i, 4) = a(i) * (b(i) * c(i))
      s(i, 5) = a(i) * b(i) + c(i)
      s(i, 6) = a(i) * b(i) - a(i) * c(i)
      s(i, 7) = a(i) * (b(i) - c(i))
      s(i, 8) = (a(i) + 1.0e6) - 1.0e6
      s(i, 9) = -(a(i) - b(i)) + c(i) * 3.0 * 0.3
      s(i, 10) = sum_error(a(i), b(i))
      s(i, 11) = product_error(a(i), b(i))
      s(i, 12) = (a(i) + b(i) + c(i))**3
    end do
    call check('(a + b) - a', r(:, 1), s(:, 1))
    call check('a + (b - a)', r(:, 2), s(:, 2))
    call check('(a * b) * c', r(:, 3), s(:, 3))
    call check('a * (b * c)', r(:, 4), s(:, 4))
    call check('a * b + c', r(:, 5), s(:, 5))
    call check('a * b - a * c', r(:, 6), s(:, 6))
    call check('a * (b - c)', r(:, 7), s(:, 7))
    call check('(a + 1e6) - 1e6', r(:, 8), s(:, 8))
    call check('constants', r(:, 9), s(:, 9))
    call check('the error of a + b', r(:, 10), s(:, 10))
    call check('the error of a * b', r(:, 11), s(:, 11))
    call check('(a + b + c)**3', r(:, 12), s(:, 12))
  end subroutine expressions

  subroutine sums(n)
    integer, intent(in) :: n
    real, allocatable :: x(:, :), r(:, :), s(:, :)
    real(8) :: e
    integer :: i, k
    allocate (x(1000, n), r(n, 3), s(n, 3))
    call random_number(x)
    x(1, :) = 1000
    do concurrent (i = 1:n)
      block
        real :: total, c, y, t
        integer :: j
        total = 0
        c = 0
        do j = 1, 1000
          y = x(j, i) - c
          t = total + y
          c = (t - total) - y
          total = t
        end do
        r(i, 1) = total
        total = 0
        do j = 1, 1000
          total = total + x(j, i)
        end do
        r(i, 2) = total
        total = 0
        do j = 1, 1000
          total = total + x(j, i) * x(1001 - j, i)
        end do
        r(i, 3) = total
      end block
    end do
    k = 0
    do i = 1, n
      s(i, 1) = kahan(x(:, i))
      s(i, 2) = in_order(x(:, i))
      s(i, 3) = in_order(x(:, i) * x(1000:1:-1, i))
      e = sum(real(x(:, i), kind=8))
      if (abs(r(i, 1) - e) > spacing(real(e))) k = k + 1   ! really more precise
    end do
    call check('Kahan', r(:, 1), s(:, 1))
    call check('a sum in order', r(:, 2), s(:, 2))
    call check('products in order', r(:, 3), s(:, 3))
    if (k > 0 .and. index(compiler_options(), '-fast') == 0) then
      bad = bad + 1
      write (*, '(a,i0)') 'large errors with the method of Kahan: ', k
    end if
  end subroutine sums
end module order

program x109
  use order
  implicit none
  integer, parameter :: n = 20000
  real, allocatable :: a(:), b(:), c(:)
  allocate (a(n), b(n), c(n))
  call random_number(a)
  call random_number(b)
  call random_number(c)
  call expressions(n, a, b, c)
  call expressions(n, 1 + a, b * 1.0e-4, c - 0.5)
  call expressions(n, 1.0e5 * (a - 0.5), b, 1.0e-3 * c)
  call sums(2000)
  if (bad == 0) write (*, '(a)') 'all ok'
  if (bad > 0) error stop 1
end program x109
