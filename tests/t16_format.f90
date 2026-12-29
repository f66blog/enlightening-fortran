! formatted output: every edit descriptor with many values
program t16
  use, intrinsic :: iso_fortran_env, only: real32, real64
  implicit none
  character(len=12), parameter :: rf(38) = [character(len=12) :: 'f10.3', 'f8.0', 'f0.2', 'f0.5', 'f5.1', &
    'f1.0', 'f3.2', 'f20.12', 'e12.4', 'e10.3', 'e15.7e3', 'e9.2e1', 'e20.10e4', 'd14.6', 'es12.4', 'es10.2e3', &
    'es9.1', 'en12.3', 'en15.4e3', 'en10.1', 'g12.4', 'g10.3e3', 'g0', 'g0.4', 'g20.12', '1p,e12.4', '2p,e14.5', &
    '-1p,e12.4', '1p,f10.3', '-2p,f10.4', '3p,g14.5', 'sp,f9.3', 'sp,es12.3', 'ss,f9.3', 'e8.2', 'e7.2', 'g8.1', 'f30.20']
  real(real64), parameter :: x(30) = [real(real64) :: 0, 1, -1, 0.5, 1.5, 2.5, -2.5, 0.1, -0.1, 0.05, 9.9951, 99.951, &
    999.5, 9999.5, 0.999951, 0.0999951, 123.456, -123.456, 12345.678, 1.0e10, -9.87654321e15, 1.0e22, &
    1.0e-5, 1.23e-10, 1.0e99_real64, 1.0e100_real64, -1.0e-100_real64, 1.7976931348623157e308_real64, &
    2.2250738585072014e-308_real64, 0.0004999]
  character(len=8), parameter :: jf(16) = [character(len=8) :: 'i8', 'i0', 'i3', 'i8.4', 'i0.3', 'i5.0', 'i1', 'g0', &
    'g12.3', 'b36', 'b0', 'o14', 'z10', 'z0', 'z8.8', 'sp,i6']
  integer, parameter :: j(9) = [0, 1, -1, 42, -999, 1000, 123456, 2147483647, -2147483647]
  character(len=6), parameter :: cf(7) = [character(len=6) :: 'a', 'a3', 'a10', 'g0', 'g9.1', '2x,a', 'a1']
  character(len=40) :: f
  integer :: i, k
  real(real64) :: big
  do i = 1, size(rf)
    f = '("' // trim(rf(i)) // ' [",' // trim(rf(i)) // ',"]")'
    do k = 1, size(x)
      print f, x(k)
      if (abs(x(k)) < 1.0e38 .and. (abs(x(k)) > 1.0e-38 .or. x(k) == 0)) print f, real(x(k), kind=real32)
    end do
  end do
  do i = 1, size(jf)
    f = '("' // trim(jf(i)) // ' [",' // trim(jf(i)) // ',"]")'
    print f, (j(k), k = 1, size(j))
  end do
  do i = 1, size(cf)
    f = '("' // trim(cf(i)) // ' [",' // trim(cf(i)) // ',"]")'
    print f, 'Fortran', 'xy', '', 'a longer string'
  end do
  print '(l1,l5,l2,g0,1x,g4.1)', .true., .false., .true., .false., .true.
  big = 1.0e308_real64
  big = big * 10
  print '(3(f12.3,1x),f3.0,f2.0,f0.1,1x,g0,1x,es8.1,f8.1,f9.1)', big, -big, big - big, big, big, -big, big, -big, big, -big
  print '(3(f12.3,1x),g0,f4.1,f3.1)', -0.0, -0.001, 0.0, -0.0, -0.04, -0.04
end program t16
