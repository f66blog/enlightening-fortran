! マンデルブロ集合を文字で描く（complex）
program mandel
  implicit none
  integer, parameter :: dp = kind(1.0d0), nx = 76, ny = 23, limit = 200
  character(len=*), parameter :: shade = ' .:-=+*#%@'
  complex(dp), parameter :: corner = (-2.1_dp, -1.15_dp), size = (2.85_dp, 2.3_dp)
  character(len=nx) :: line
  complex(dp) :: c
  integer :: i, j, k
  do j = 0, ny - 1
    do i = 1, nx
      c = corner + cmplx(size%re * i / nx, size%im * j / (ny - 1), kind=dp)
      k = steps(c)
      k = merge(len(shade), 1 + mod(k, len(shade) - 1), k == limit)
      line(i:i) = shade(k:k)
    end do
    print '(a)', trim(line)
  end do
contains
  pure integer function steps(c)          ! z = z**2 + c が発散するまでの回数
    complex(dp), intent(in) :: c
    complex(dp) :: z
    z = 0
    do steps = 0, limit - 1
      if (abs(z) > 2) return
      z = z**2 + c
    end do
  end function steps
end program mandel
