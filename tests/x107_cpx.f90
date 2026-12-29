! x107: complex numbers in reduce, scalars and arrays
program x107_cpx
  implicit none
  integer, parameter :: n = 200000
  complex(8) :: s, p, h(5), g(3, 4)
  complex :: c, q, f(7)
  complex(8), allocatable :: w(:, :)
  integer(8) :: k
  real(8) :: r
  integer :: i
  s = (1, 2); p = (1, 1); c = (0.5, 0.25); q = (1, 0); h = 0; f = (1, -1); g = 1; k = 0; r = 0
  allocate(w(-1:2, 3))
  w = (0, 1)
  do concurrent (i = 1:n) reduce(+: s, k, h) reduce(*: p) reduce(+: r)
    s = s + cmplx(i, -2 * i, kind=8)
    k = k + i
    h(mod(i, 5) + 1) = h(mod(i, 5) + 1) + cmplx(1, i, kind=8)
    if (mod(i, 20000) == 0) p = p * (0, 2)
    r = r + 1
  end do
  print *, s, k, r
  print *, h
  print *, p
  do concurrent (i = 1:n) reduce(+: c, f) reduce(*: q)
    c = c + cmplx(mod(i, 3), 1)
    if (mod(i, 10000) == 0) q = q * (0, 1)
    f(mod(i, 7) + 1) = f(mod(i, 7) + 1) + (1, 2)
  end do
  print *, c, q + (0, 0)          ! no -0
  print *, f
  do concurrent (i = 1:n) reduce(+: w) reduce(*: g)
    w(mod(i, 4) - 1, mod(i, 3) + 1) = w(mod(i, 4) - 1, mod(i, 3) + 1) + (0, 1)
    if (mod(i, 10007) == 0) g(mod(i, 3) + 1, 2) = g(mod(i, 3) + 1, 2) * (1, 1)
  end do
  print *, w
  print *, g
end program x107_cpx
