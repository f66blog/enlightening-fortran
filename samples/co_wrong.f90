! co_wrong.f90 - like co_heat.f90, but without the second sync all in the loop: the result depends on ENFOR_SEED
program wrong
  implicit none
  integer, parameter :: TOTAL = 24, STEPS = 200
  real :: t(0:TOTAL+1)[*]                  ! only 0 to n+1 are used
  real :: rod(TOTAL)[*]                    ! for the output, on image 1
  real :: new(TOTAL)
  integer :: me, n, step
  me = this_image()
  n = TOTAL / num_images()
  if (n * num_images() /= TOTAL) error stop 'the number of images must divide 24', quiet=.true.
  t = 0
  if (me == 1) t(0) = 100
  do step = 1, STEPS
    sync all
    if (me > 1)            t(0)   = t(n)[me-1]
    if (me < num_images()) t(n+1) = t(1)[me+1]
    new(1:n) = t(1:n) + 0.25 * (t(0:n-1) - 2 * t(1:n) + t(2:n+1))
    t(1:n) = new(1:n)
  end do
  rod((me-1)*n+1:me*n)[1] = t(1:n)
  sync all
  if (me == 1) print '(6f9.3)', rod
end program wrong
