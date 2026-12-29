! 素因数分解：ミラー・ラビン判定とポラードのρ法（integer(8)）
module numbers
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: factorize
contains
  ! a*b mod m。積が64ビットを超えないように、2倍と加算で計算する（m < 2**62）
  pure integer(int64) function mulmod(a, b, m) result(r)
    integer(int64), intent(in) :: a, b, m
    integer(int64) :: x, y
    if (max(a, b) < 3037000499_int64) then
      r = mod(a * b, m)
      return
    end if
    r = 0
    x = a
    y = b
    do while (y > 0)
      if (btest(y, 0)) r = mod(r + x, m)
      x = mod(2 * x, m)
      y = ishft(y, -1)
    end do
  end function mulmod

  pure integer(int64) function powmod(b, e, m) result(r)
    integer(int64), intent(in) :: b, e, m
    integer(int64) :: x, k
    r = 1
    x = mod(b, m)
    k = e
    do while (k > 0)
      if (btest(k, 0)) r = mulmod(r, x, m)
      x = mulmod(x, x, m)
      k = ishft(k, -1)
    end do
  end function powmod

  pure logical function is_prime(n)
    integer(int64), intent(in) :: n
    integer(int64), parameter :: base(12) = [2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37]
    integer(int64) :: d, x
    integer :: i, k, s
    is_prime = any(n == base)
    if (is_prime .or. n < 2 .or. any(mod(n, base) == 0)) return
    d = n - 1
    s = 0
    do while (mod(d, 2_int64) == 0)
      d = d / 2
      s = s + 1
    end do
    do i = 1, size(base)
      x = powmod(base(i), d, n)
      do k = 1, s
        if (x == 1 .or. x == n - 1) exit
        x = mulmod(x, x, n)
      end do
      if (x /= n - 1 .and. .not. (x == 1 .and. k == 1)) return
    end do
    is_prime = .true.
  end function is_prime

  pure recursive integer(int64) function gcd(a, b) result(r)
    integer(int64), intent(in) :: a, b
    if (b == 0) then
      r = a
    else
      r = gcd(b, mod(a, b))
    end if
  end function gcd

  pure integer(int64) function divisor(n) result(d)      ! 合成数nの約数
    integer(int64), intent(in) :: n
    integer(int64) :: x, y, c
    d = 2
    if (mod(n, 2_int64) == 0) return
    do c = 1, 100
      x = 2
      y = 2
      do
        x = mod(mulmod(x, x, n) + c, n)
        y = mod(mulmod(y, y, n) + c, n)
        y = mod(mulmod(y, y, n) + c, n)
        d = gcd(abs(x - y), n)
        if (d > 1) exit
      end do
      if (d < n) return
    end do
  end function divisor

  pure recursive function factorize(n) result(f)
    integer(int64), intent(in) :: n
    integer(int64), allocatable :: f(:)
    integer(int64) :: d
    if (n < 2) then
      f = [integer(int64) ::]
    else if (is_prime(n)) then
      f = [n]
    else
      d = divisor(n)
      f = [factorize(d), factorize(n / d)]
    end if
  end function factorize
end module numbers

program factor
  use, intrinsic :: iso_fortran_env, only: int64
  use numbers, only: factorize
  implicit none
  integer(int64), parameter :: n(6) = [360_int64, 1001_int64, 4294967297_int64, 600851475143_int64, &
                                       2_int64**61 - 1, 1000000016000000063_int64]
  integer(int64), allocatable :: f(:)
  integer :: i, k
  do i = 1, size(n)
    f = factorize(n(i))
    write (*, '(i0,a)', advance='no') n(i), ' = '
    do k = 1, size(f)
      if (k > 1) write (*, '(a)', advance='no') ' * '
      write (*, '(i0)', advance='no') f(k)
    end do
    print *
    if (product(f) /= n(i)) error stop 'wrong'
  end do
end program factor
