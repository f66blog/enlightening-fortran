! integer(8): arithmetic, conversions, arrays, loops, input and output
module m40
  use, intrinsic :: iso_fortran_env, only: int32, int64
  implicit none
  integer, parameter :: i8 = selected_int_kind(18)
  integer(i8), parameter :: big = huge(1_i8), prime = 1000000007_i8
  integer(i8), parameter :: tab(4) = [1_i8, 10000000000_i8, -3_i8, big]
  integer(i8), parameter :: folded = (2_i8**40 + 5) / 3 - mod(-7_i8, 4_i8) * 100000000000_i8
  type :: rec
    integer :: k = 1
    integer(i8) :: n = 5000000000_i8
    integer(i8) :: v(2) = [7_i8, 8000000000_i8]
  end type rec
  interface show
    procedure :: show4, show8
  end interface show
contains
  subroutine show4(i)
    integer, intent(in) :: i
    print *, 'default', i
  end subroutine show4
  subroutine show8(i)
    integer(i8), intent(in) :: i
    print *, 'long', i
  end subroutine show8
  pure recursive integer(i8) function fact(n) result(r)
    integer, intent(in) :: n
    if (n <= 1) then
      r = 1
    else
      r = n * fact(n - 1)
    end if
  end function fact
  pure integer(i8) function powmod(b, e, m) result(r)
    integer(i8), intent(in) :: b, e, m
    integer(i8) :: x, k
    r = 1
    x = modulo(b, m)
    k = e
    do while (k > 0)
      if (btest(k, 0)) r = mod(r * x, m)
      x = mod(x * x, m)
      k = ishft(k, -1)
    end do
  end function powmod
  elemental integer(int64) function twice(i) result(r)
    integer(int64), intent(in) :: i
    r = 2 * i
  end function twice
  subroutine change(i, a)
    integer(i8), intent(inout) :: i
    integer(i8), intent(inout) :: a(:)
    i = i + 1
    a = a - i
  end subroutine change
end module m40

program t40
  use m40
  implicit none
  integer(i8) :: a, b, c, v(5), w(3,2)
  integer(i8), allocatable :: d(:)
  integer :: i, j, k
  integer(i8) :: li, lj, n
  real :: x
  real(8) :: y
  type(rec) :: p, q(2)
  character(len=60) :: line
  logical :: ok
  a = 123456789012345_i8
  b = -987654321_i8
  print *, a, b, a + b, a - b, a * b
  print *, a / b, mod(a, b), modulo(a, b), mod(-a, 1000_i8), modulo(-a, 1000_i8)
  c = 4294967297_i8
  print *, a / c, mod(a, c), a / 7, mod(a, 7_i8), big / c, mod(big, c), (-big - 1) / 3
  print *, big / (big - 1), big / big, (big - 1) / big, big / 4294967296_i8, big / 4294967295_i8
  print *, folded, tab, big, -big - 1
  print *, 3_i8**20, (-3_i8)**21, 2_i8**62, a**0, b**2, 1_i8**(-5), 2_i8**(-1), (-1_i8)**(-3)
  i = 3
  n = 5
  print *, i**n, n**i, (-i)**n, kind(i**n), kind(i + n), kind(a), int64, int32
  print *, abs(b), sign(a, b), sign(b, a), min(a, b, c), max(a, b, c), -a
  print *, iand(a, c), ior(a, c), ieor(a, c), not(a)
  print *, ishft(1_i8, 40), ishft(a, -20), ishft(-1_i8, -63), ishft(a, 64), btest(a, 40), btest(a, 46)
  do i = -40, 40, 16
    write (*, '(i0,a)', advance='no') ishft(a, i), ';'
  end do
  print *
  print *, a == c, a /= c, a < c, a <= c, a > c, a >= c, a == a, b < 0, b >= 0, c > b
  k = 7
  print *, merge(a, b, k > 5), merge(a, b, k > 9), a + k, k - a, k < a, a * 2 == a + a
  ! conversions
  x = 1.5e10
  y = -7.5d15
  print *, int(x, kind=i8), nint(y, kind=i8), floor(-2.5, kind=i8), ceiling(-2.5, kind=i8), nint(2.5, kind=i8), &
    nint(-0.5d0, kind=i8)
  a = y
  b = x
  print *, a, b, int(b / 1000), real(a), real(a, kind=8), dble(c), real(big), real(big, kind=8)
  a = 9007199254740993_i8
  print *, real(a, kind=8), a * 1.0, a * 1d0, a + 0.5d0
  y = 2.5d0
  n = 40
  print '(es22.14,2es22.14)', y**n, y**(-n), 1.0000001**n
  k = int(c - 4294967290_i8)
  print *, k, int(z'7FFFFFFFFFFFFFFF', kind=i8), int(z'FFFFFFFF', kind=i8), iand(a, int(z'FFFF', kind=i8))
  ! arrays
  v = [(int(i, kind=i8)**9, i = 1, 5)] * 1000
  print *, v
  print *, sum(v), product(v(1:2)), maxval(v), minval(v), maxloc(v), minloc(v), size(v, kind=i8)
  print *, dot_product(v, tab([1, 2, 1, 3, 1])), count(v > 1000000_i8), any(v == 1000), findloc(v, v(4))
  w = reshape([1_i8, 2_i8, 3_i8, 4_i8, 5_i8, 6_i8], [3, 2]) * 3000000000_i8
  print *, matmul(transpose(w / 1000000000), w / 1000000000)
  print *, sum(w, dim=1), sum(w, dim=2)
  allocate (d(3))
  d = 6000000000_i8
  d = [d, 1_i8, twice(v(1:2))]
  print *, size(d), d
  d = pack(d, d > 5)
  print *, size(d), d(2:4:2), v([2_i8, 4_i8])
  call change(a, v(1:4:3))
  print *, a, v
  n = 3
  print *, v(n), v(n - 1:n), w(n, 2)
  ! loops
  k = 0
  do li = 4294967290_i8, 4294967310_i8, 5
    k = k + 1
    print *, k, li
  end do
  lj = -2
  do li = 5, 1, lj
    write (*, '(i4)', advance='no') li
  end do
  print *, li
  do i = 1, 3_i8
    v(i) = i
  end do
  do concurrent (li = 1:3, i = 1:2, li /= i)
    w(li, i) = li * 10 + i
  end do
  print *, w
  do li = 5, 1
    print *, 'never'
  end do
  print *, [(li * li, li = 1, 4)], kind([(li, li = 1, 4)])
  ! select case, procedures, components
  do i = 1, 4
    select case (tab(i))
    case (:-1_i8)
      print *, 'negative'
    case (1, 2)
      print *, 'small'
    case (9999999999_i8:20000000000_i8)
      print *, 'ten billion'
    case default
      print *, 'other'
    end select
  end do
  print *, fact(20), powmod(3_i8, prime - 2, prime), mod(3 * powmod(3_i8, prime - 2, prime), prime)
  call show(5)
  call show(5_i8)
  call show(k + a)
  p%n = p%n * p%k + p%v(2)
  q(2)%v(1) = p%n
  q%n = q%n + [1, 2]
  print *, p, q
  print *, transfer(1.0d0, 1_i8), transfer(4607182418800017408_i8, 1.0d0), transfer([1, 1], 1_i8)
  ! formats and input
  print '(i20,1x,i0,1x,i25.22,1x,sp,i0,ss)', a, b, a, a
  print '(z20,1x,o0,1x,b0,1x,z16.16,1x,z0)', 255_i8, 8_i8**20, 5_i8, a, -1_i8
  print '(i5,g0,g12.4)', a, a, 77_i8
  line = '  9223372036854775807, -9223372036854775808 2*12345678901'
  read (line, *) a, b, c, n
  print *, a, b, c, n
  read (line, '(i21)') a
  line = 'FFFFFFFFFF  777'
  read (line, '(z10,o5)') b, c
  print *, a, b, c
  read (line, *, iostat=i) a
  print *, i > 0
  line = '9223372036854775808'
  read (line, *, iostat=i) a
  print *, i > 0
  open (unit=20, file='t40.tmp', form='unformatted', access='stream', status='replace')
  write (20) v, 77_i8, 1
  inquire (unit=20, pos=i)
  rewind (20)
  v = 0
  read (20) v, a
  close (20, status='delete')
  print *, i, v, a
  ok = all(v >= 0)
  print *, ok, selected_int_kind(9), selected_int_kind(10), selected_int_kind(18)
end program t40
