! x100: arrays in reduce on several processors (option -parallel)
module hist_m
  implicit none
contains
  subroutine histogram(x, bins, low, total)
    real(8), intent(in) :: x(:)
    integer, intent(inout) :: bins(:)
    real(8), intent(inout) :: low(0:), total
    integer :: i, k
    do concurrent (i = 1:size(x)) local(k) reduce(+: bins, total) reduce(min: low)
      k = int(x(i) * size(bins)) + 1
      bins(k) = bins(k) + 1
      low(k - 1) = min(low(k - 1), x(i))
      total = total + k
    end do
  end subroutine histogram
  subroutine explicit(n, m, x, s)
    integer, intent(in) :: n, m
    real(8), intent(in) :: x(n)
    real(8), intent(inout) :: s(-1:m-2, 2)
    integer :: i
    do concurrent (i = 1:n) reduce(+: s)
      s(mod(i, m) - 1, 1) = s(mod(i, m) - 1, 1) + i
      s(:, 2) = s(:, 2) + 1
    end do
  end subroutine explicit
end module hist_m
program x100_par
  use hist_m
  implicit none
  integer, parameter :: n = 100000, i8 = selected_int_kind(18)
  real(8), allocatable :: x(:), a(:, :), w(:, :)
  real(8) :: low(0:19), total, s(7, 2), t
  real :: r(4), q(3, 5)
  integer :: bins(20), i, j, k, h(8, 6), c(5)
  integer(i8) :: big(3)
  integer, pointer :: p(:)
  integer, allocatable, target :: g(:)
  logical :: seen(10), all_ok(4), par(3)
  allocate(x(n))
  do concurrent (i = 1:n)
    x(i) = mod(i * 7919_i8, 100003_i8) / 100003.0d0
  end do
  bins = 5; low = 10; total = 100
  call histogram(x, bins, low, total)
  write(*,*) sum(bins), bins(1:4), total
  write(*,'(5f12.8)') low
  h = 1
  call histogram(x, h(2, :), low, total)
  write(*,*) h(1:3, :), total
  s = 0.5d0
  call explicit(n, 7, x, s)
  write(*,'(4f16.2)') s
  allocate(a(3, -2:4), source=1.0d0)
  do concurrent (i = 1:n) reduce(+: a)
    a(mod(i, 3) + 1, mod(i, 7) - 2) = a(mod(i, 3) + 1, mod(i, 7) - 2) + 2
  end do
  write(*,'(7f10.0)') a
  r = 1; q = 1; big = [1, 2, 3]
  do concurrent (i = 1:20000) reduce(max: r) reduce(+: q) reduce(ieor: big)
    r(mod(i, 4) + 1) = max(r(mod(i, 4) + 1), real(i))
    q(mod(i, 3) + 1, mod(i, 5) + 1) = q(mod(i, 3) + 1, mod(i, 5) + 1) + 1
    big(mod(i, 3) + 1) = ieor(big(mod(i, 3) + 1), i * 1234567890123_i8)
  end do
  write(*,*) r, q, big
  allocate(g(30), source=0)
  p => g(2:30:3)
  do concurrent (i = 1:20000) reduce(+: p)
    p(mod(i, 10) + 1) = p(mod(i, 10) + 1) + i
  end do
  write(*,*) g
  seen = .false.; all_ok = .true.; par = [.true., .false., .true.]
  do concurrent (i = 1:20000) reduce(.or.: seen) reduce(.and.: all_ok) reduce(.neqv.: par)
    seen(mod(i, 5) * 2 + 1) = .true.
    all_ok(mod(i, 4) + 1) = all_ok(mod(i, 4) + 1) .and. i /= 777
    par(mod(i, 3) + 1) = par(mod(i, 3) + 1) .neqv. mod(i, 7) == 0
  end do
  write(*,*) seen, all_ok, par
  allocate(w(200, 200), source=0.0d0)
  do concurrent (i = 1:300) reduce(+: w)
    w(:, mod(i, 200) + 1) = w(:, mod(i, 200) + 1) + 1
  end do
  write(*,*) sum(w)
  c = 1
  do concurrent (j = 1:1000, i = 1:5, mod(i + j, 2) == 0) reduce(*: c)
    c(i) = c(i) * 3
  end do
  write(*,*) c
  j = 7                                    ! a construct inside of another one with reduce
  do concurrent (i = 1:1000) reduce(+: j) local(c)
    do concurrent (k = 1:5)
      c(k) = k * i
    end do
    j = j + sum(c)
  end do
  write(*,*) j
  t = 0
  do concurrent (i = 1:0) reduce(+: c, t)
    c(1) = c(1) + 1
  end do
  write(*,*) c, t
end program x100_par
