program t01
  implicit none
  integer :: i, j, k, a, b
  integer, parameter :: big = huge(1), small = -big
  integer, parameter :: v(8) = [7, -7, 3, -3, 1, 0, 100000, -2147483647]
  logical :: p, q
  print *, big, small, 2**10, (-3)**3, 2**(-1), 7/2, -7/2, 0
  do i = 1, 8
    do j = 1, 5
      a = v(i); b = v(j)
      print *, a, b, a+b, a-b, a*b, a/b, mod(a,b), modulo(a,b), sign(a,b), min(a,b), max(a,b,2)
      print *, a<b, a<=b, a==b, a/=b, a>b, a>=b, iand(a,b), ior(a,b), ieor(a,b), not(a), abs(a)
    end do
  end do
  k = 5
  a = 3
  print *, (a+k)*(a-k)-(k/a)*(k-(a-(k*2))), -a**2, (-a)**2, a**k, k**0, (-1)**k, a*8, a*7, k-a*2+1
  print *, ishft(a, 4), ishft(-1, -28), ishft(a, k), ishft(-1, -k), ishft(1,32), btest(5, 0), btest(5, 1)
  p = a > 2 .and. k < 3 .or. .not. (a == 3)
  q = a == 3 .neqv. k == 5
  print *, p, q, p .eqv. q, p .or. .true., merge(1, 2, p), merge(1.5, 2.5, q), .not. p
  a = 0
  do i = 10, 1, -3
    a = a * 100 + i
  end do
  print *, a, i
  k = 2
  do i = 1, 9, k
    k = 100
    if (i == 5) cycle
    print *, 'step', i
  end do
  print *, i, k
  do i = 5, 1
    print *, 'never'
  end do
  print *, i
  outer: do i = 1, 10
    do j = 1, 10
      if (i * j == 42) exit outer
      if (j > i) cycle outer
    end do
  end do outer
  print *, i, j
  i = 27
  k = 0
  do while (i /= 1)
    if (mod(i, 2) == 0) then
      i = i / 2
    else
      i = 3 * i + 1
    end if
    k = k + 1
  end do
  print *, 'collatz', k
  do
    k = k - 7
    if (k < 0) exit
  end do
  print *, k
  do i = -3, 12
    select case (i)
    case (:-2)
      print *, i, 'low'
    case (1, 3, 5:7)
      print *, i, 'odd set'
    case default
      print *, i, 'default'
    case (10:)
      print *, i, 'high'
    end select
  end do
  select case (p)
  case (.true.); print *, 'yes'
  case (.false.); print *, 'no'
  end select
end program t01
