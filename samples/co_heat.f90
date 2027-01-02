! co_heat.f90 - coarrays: the temperature of a rod whose left end is kept at 100 degrees. The images share the rod;
! each of them needs one value from both neighbours in every step. The result is the same for 1, 2, 3, 4, 6, 8, 12 or
! 24 images:
!   enfor co_heat.f90
!   set ENFOR_IMAGES=6
!   co_heat
! Take away one of the two sync all in the loop and try some values of ENFOR_SEED: the result becomes wrong, and it
! depends on who comes first.
program heat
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
    sync all
    new(1:n) = t(1:n) + 0.25 * (t(0:n-1) - 2 * t(1:n) + t(2:n+1))
    t(1:n) = new(1:n)
  end do
  rod((me-1)*n+1:me*n)[1] = t(1:n)
  sync all
  if (me == 1) print '(6f9.3)', rod
end program heat
