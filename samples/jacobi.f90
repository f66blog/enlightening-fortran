! temperature of a square plate with one hot edge: Jacobi iteration
program jacobi
  implicit none
  integer, parameter :: dp = kind(1.0d0), n = 40
  character(len=*), parameter :: shade = ' .:-=+*#%@'
  real(dp) :: u(0:n+1, 0:n+1), v(0:n+1, 0:n+1), change
  character(len=2*n) :: line
  integer :: i, j, k
  u = 0
  u(:, 0) = 100                            ! the hot edge
  v = u
  iterations: do k = 1, 5000
    do concurrent (i = 1:n, j = 1:n)
      v(i, j) = (u(i-1, j) + u(i+1, j) + u(i, j-1) + u(i, j+1)) / 4
    end do
    associate (old => u(1:n, 1:n), new => v(1:n, 1:n))
      change = maxval(abs(new - old))
      old = new
    end associate
    if (change < 1.0e-4_dp) exit iterations
  end do iterations
  print '(a,i0,a,es9.2)', 'iterations: ', k, ', last change: ', change
  do j = 1, n, 2
    do i = 1, n
      k = shade_of(u(i, j))
      line(2*i-1:2*i) = shade(k:k) // shade(k:k)
    end do
    print '(a)', line
  end do
contains
  pure integer function shade_of(t)
    real(dp), intent(in) :: t
    shade_of = min(len(shade), 1 + int(t / 100 * len(shade)))
  end function shade_of
end program jacobi
