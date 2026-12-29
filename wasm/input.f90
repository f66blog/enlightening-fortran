! 標準入力の数値を読み、平均と標準偏差を求めます
program statistics
  implicit none
  integer, parameter :: dp = selected_real_kind(15)
  real(dp), allocatable :: x(:)
  real(dp) :: v
  integer :: ios
  character(len=80) :: message
  x = [real(dp) ::]
  do
    read (*, *, iostat=ios, iomsg=message) v
    if (is_iostat_end(ios)) exit
    if (ios /= 0) error stop 'cannot read: ' // trim(message)
    x = [x, v]
  end do
  if (size(x) < 2) error stop 'at least two numbers, please'
  associate (mean => sum(x) / size(x))
    print '(a, i0)', 'numbers            ', size(x)
    print '(a, f0.4)', 'mean               ', mean
    print '(a, f0.4)', 'standard deviation ', norm2(x - mean) / sqrt(real(size(x) - 1, kind=dp))
  end associate
end program statistics
