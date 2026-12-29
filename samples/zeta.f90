! The zeros of Riemann's zeta function. The Riemann hypothesis (1859): all of them with 0 < Re s < 1 have Re s = 1/2.
!
! 1. Newton's method from points on the line Re s = 0: the real part goes to 1/2 by itself.
! 2. All zeros with Re s = 1/2 and 0 < Im s < T, and how many there are with any real part. If both numbers are the same,
!    there is no other one up to T.
!
! The series: (1 - 2**(1-s)) zeta(s) = 1 - 1/2**s + 1/3**s - ... is slow or does not converge at all. Euler's
! transformation makes a fast one for every s: the terms get the weights W(j), the sums of binomial(m-1, j-1) / 2**m.
! enfor samples/zeta.f90 -o zeta
module zeta_function
  implicit none
  private
  public :: prepare, zeta, newton_step, theta, PI
  integer, parameter :: dp = 8, TERMS = 260
  real(dp), parameter :: PI = 3.1415926535897932385_dp
  real(dp) :: weight(TERMS) = 0, logs(TERMS) = 0

contains

  subroutine prepare()
    real(dp) :: c(0:TERMS)                     ! a row of Pascal's triangle, divided by 2**m
    integer :: m, j
    c = 0
    c(1) = 0.5_dp
    do m = 1, TERMS
      weight = weight + c(1:)
      do j = TERMS, 1, -1
        c(j) = (c(j) + c(j-1)) / 2
      end do
    end do
    do j = 1, TERMS
      logs(j) = log(real(j, kind=dp))
      if (mod(j, 2) == 0) weight(j) = -weight(j)
    end do
  end subroutine prepare

  subroutine eta(s, f, df)                     ! (1 - 2**(1-s)) zeta(s) and its derivative; good up to Im s = 120 or so
    complex(dp), intent(in) :: s
    complex(dp), intent(out) :: f, df
    complex(dp) :: p
    integer :: j
    f = 0
    df = 0
    do j = TERMS, 1, -1
      p = weight(j) * exp(-s * logs(j))
      f = f + p
      df = df - logs(j) * p
    end do
  end subroutine eta

  complex(dp) function zeta(s)
    complex(dp), intent(in) :: s
    complex(dp) :: f, df
    call eta(s, f, df)
    zeta = f / (1 - exp((1 - s) * logs(2)))
  end function zeta

  complex(dp) function newton_step(s)
    complex(dp), intent(in) :: s
    complex(dp) :: f, df
    call eta(s, f, df)
    newton_step = f / df
  end function newton_step

  real(dp) function theta(t)                   ! exp(i theta) zeta(1/2 + i t) is real
    real(dp), intent(in) :: t
    theta = t / 2 * log(t / (2 * PI)) - t / 2 - PI / 8 + 1 / (48 * t) + 7 / (5760 * t**3)
  end function theta
end module zeta_function

program zeros
  use zeta_function
  implicit none
  integer, parameter :: dp = 8
  real(dp), parameter :: T_END = 100, STEP = 0.05_dp
  complex(dp) :: s, d
  real(dp) :: t, a, b, m, za, zb, zm, turn
  complex(dp) :: z, before
  integer :: k, n
  call prepare()

  write(*, '(a)') "Newton's method, from Re s = 0:"
  s = (0.0_dp, 14.0_dp)
  do k = 0, 12
    write(*, '(i4,2f20.15)') k, real(s, kind=dp), aimag(s)
    d = newton_step(s)
    if (abs(d) < 1.0e-14_dp * abs(s)) exit
    s = s - d
  end do

  write(*, '(/,a,f0.1,a)') 'Zeros with Re s = 1/2 and Im s < ', T_END, ':'
  n = 0
  a = 1
  za = on_line(a)
  do while (a < T_END)
    b = min(a + STEP, T_END)
    zb = on_line(b)
    if (za * zb < 0) then                      ! the sign has changed: halve the interval
      t = b
      do k = 1, 60
        m = (a + b) / 2
        if (m <= a .or. m >= b) exit
        zm = on_line(m)
        if (za * zm > 0) then
          a = m
        else
          b = m
        end if
      end do
      n = n + 1
      write(*, '(f18.12)', advance=merge('yes', 'no ', mod(n, 4) == 0)) (a + b) / 2
      b = t
    end if
    a = b
    za = zb
  end do
  if (mod(n, 4) /= 0) write(*, *)

  ! The number of all zeros up to T is 1 + (theta(T) + arg zeta(1/2 + i T)) / pi. The argument is counted from Re s = 3,
  ! where it is nearly 0, along a line, so that full turns are not lost
  turn = 0
  before = (1.0_dp, 0.0_dp)
  do k = 0, 1000
    z = zeta(cmplx(3 - 2.5_dp * k / 1000, T_END, kind=dp))
    turn = turn + aimag(log(z / before))
    before = z
  end do
  write(*, '(/,a,i0)') 'found on the line:        ', n
  write(*, '(a,f0.6)') 'all with 0 < Re s < 1:    ', 1 + (theta(T_END) + turn) / PI
  if (nint(1 + (theta(T_END) + turn) / PI) == n) then
    write(*, '(a,f0.1,a)') 'So there is no exception up to Im s = ', T_END, ' (calculated, not proved)'
  else
    write(*, '(a)') 'They are not the same: the steps are too large, or this is a sensation'
  end if

contains

  real(dp) function on_line(t)                 ! real, with the same zeros as zeta(1/2 + i t)
    real(dp), intent(in) :: t
    on_line = real(exp(cmplx(0.0_dp, theta(t), kind=dp)) * zeta(cmplx(0.5_dp, t, kind=dp)), kind=dp)
  end function on_line
end program zeros
