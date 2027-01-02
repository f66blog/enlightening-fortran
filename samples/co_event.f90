! co_event.f90 - coarrays: the rod of co_heat.f90 with events instead of sync all in the loop. An image puts its value into
! the neighbour's memory, tells it with event post and goes on; only the image that needs the value waits for it.
!   enfor -check co_event.f90
!   co_event
! Two places for every value, used in turns: a neighbour can be one step ahead, but not two. With one place only
! (0 instead of mod(step, 2)) -check finds the mistake.
program co_event
  use, intrinsic :: iso_fortran_env, only: event_type
  implicit none
  integer, parameter :: TOTAL = 24, STEPS = 200
  type(event_type) :: left[*], right[*]    ! a value from the left or right neighbour is there
  real :: from_left(0:1)[*], from_right(0:1)[*]
  real :: rod(TOTAL)[*]                    ! for the output, on image 1
  real :: t(0:TOTAL+1), new(TOTAL)         ! only 0 to n+1 are used
  integer :: me, n, step, k
  me = this_image()
  n = TOTAL / num_images()
  if (n * num_images() /= TOTAL) error stop 'the number of images must divide 24', quiet=.true.
  t = 0
  if (me == 1) t(0) = 100
  do step = 1, STEPS
    k = mod(step, 2)
    if (me > 1) then
      from_right(k)[me-1] = t(1)
      event post (right[me-1])
    end if
    if (me < num_images()) then
      from_left(k)[me+1] = t(n)
      event post (left[me+1])
    end if
    if (me > 1) then
      event wait (left)
      t(0) = from_left(k)
    end if
    if (me < num_images()) then
      event wait (right)
      t(n+1) = from_right(k)
    end if
    new(1:n) = t(1:n) + 0.25 * (t(0:n-1) - 2 * t(1:n) + t(2:n+1))
    t(1:n) = new(1:n)
  end do
  rod((me-1)*n+1:me*n)[1] = t(1:n)
  sync all
  if (me == 1) print '(6f9.3)', rod
end program co_event
