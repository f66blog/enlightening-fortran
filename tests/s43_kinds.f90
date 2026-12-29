! integer(8) and complex in constructs that gfortran 13 does not know yet; prints "all ok"
program s43
  implicit none
  integer, parameter :: dp = kind(1d0), i8 = selected_int_kind(18)
  complex(dp) :: acc, z(5), w
  integer(i8) :: total, most
  integer(i8), allocatable, target :: v(:)
  integer(i8), pointer :: p
  complex, target :: t(2)
  procedure(turn), pointer :: f => null()
  integer :: k, bad
  bad = 0
  acc = 0
  total = 0
  most = -huge(most)
  do concurrent (integer(i8) :: i = 4294967296_i8 : 4294967300_i8) reduce(+: acc, total) reduce(max: most)
    acc = acc + cmplx(i, 1, kind=dp)
    total = total + i
    most = max(most, i * 3)
  end do
  call check(abs(acc - (21474836490.0_dp, 5.0_dp)) < 1e-3_dp, 1)
  call check(total == 21474836490_i8, 2)
  call check(most == 4294967300_i8 * 3, 3)
  do concurrent (k = 1:5) local(w)
    w = cmplx(k, -k, kind=dp)
    z(k) = w * w
  end do
  call check(all(abs(z - [(cmplx(0, -2 * k * k, kind=dp), k = 1, 5)]) < 1e-12_dp), 4)
  v = [1_i8, 2_i8, 4294967296_i8]
  p => v(3)
  p = p + 1
  call check(v(3) == 4294967297_i8 .and. associated(p, v(3)), 5)
  f => turn
  call check(f(f((2.0, 1.0))) == (-2.0, -1.0), 6)
  t = (0, 0)
  call fill(t(2)%im, t%re)
  call check(all(t == [(3.0, 0.0), (3.0, 8.0)]), 7)
  call check((1.0, 0.0)**5000000000_i8 == 1, 8)
  call check(1.0_dp**(-5000000000_i8) == 1 .and. (-1)**5000000001_i8 == -1, 9)
  call check(sqrt((-1.0_dp, 0.0_dp)) == (0, 1), 10)
  if (bad == 0) print *, 'all ok'
contains
  complex function turn(x)
    complex, intent(in) :: x
    turn = x * (0, 1)
  end function turn
  subroutine fill(a, b)
    real, intent(out) :: a, b(:)
    a = 8
    b = 3
  end subroutine fill
  subroutine check(ok, n)
    logical, intent(in) :: ok
    integer, intent(in) :: n
    if (ok) return
    bad = bad + 1
    print *, 'wrong:', n
  end subroutine check
end program s43
