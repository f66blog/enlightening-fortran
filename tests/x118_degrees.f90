! x118_degrees - the trigonometric functions of Fortran 2023 in degrees and in half turns. The exact values must be exact
program x118_degrees
  implicit none
  real(8), parameter :: a(12) = [0d0, 30d0, 60d0, 90d0, 120d0, 150d0, 180d0, 210d0, 240d0, 270d0, 300d0, 330d0]
  real(8), parameter :: s(12) = [0d0, 0.5d0, 2d0, 1d0, 2d0, 0.5d0, 0d0, -0.5d0, 2d0, -1d0, 2d0, -0.5d0]    ! 2: not checked
  real(8), parameter :: HALF = cosd(60d0)
  real(8) :: x, y
  integer :: i, k, bad
  bad = 0
  do k = -3, 3
    do i = 1, 12
      x = a(i) + 360 * k
      if (s(i) < 2) then
        if (sind(x) /= s(i)) bad = bad + 1
        if (cosd(x - 90) /= s(i)) bad = bad + 1
        if (real(sind(x), kind=4) /= sind(real(x, kind=4))) bad = bad + 1
      end if
    end do
    if (tand(45d0 + 180 * k) /= 1) bad = bad + 1
    if (sinpi(k + 0d0) /= 0 .or. cospi(k + 0.5d0) /= 0 .or. tanpi(k + 0.25d0) /= 1) bad = bad + 1
  end do
  print *, 'wrong exact values:', bad
  print *, HALF, asind(0.5d0), acosd(0.5d0), acosd(-0.5d0), atand(1d0), atand(-1d0, -1d0)
  print *, asinpi(1d0), acospi(-1d0), atanpi(1d0), atan2pi(1d0, -1d0), atan2d(1d0, 0d0)
  y = 0
  do i = -89, 89
    x = i
    y = max(y, abs(asind(sind(x)) - x), abs(atand(tand(x)) - x), abs(sind(x)**2 + cosd(x)**2 - 1))
  end do
  print *, 'largest difference below 1e-12:', y < 1d-12
end program x118_degrees
