! event post, event wait, event_query: every number of images (a divisor of 24) gives the same, also with -check
program x123_events
  use, intrinsic :: iso_fortran_env, only: event_type
  implicit none
  integer, parameter :: TOTAL = 24, STEPS = 200
  type(event_type) :: left[*], right[*], ready(3)[*]
  real :: t(0:TOTAL+1)[*], rod(TOTAL)[*], new(TOTAL)
  integer :: me, np, n, step, k, box[*]
  me = this_image(); np = num_images()
  n = TOTAL / np
  t = 0
  if (me == 1) t(0) = 100
  sync all
  do step = 1, STEPS
    ! put the values where the neighbours need them and tell them
    if (me > 1)  then
      t(n+1)[me-1] = t(1)
      event post (right[me-1])
    end if
    if (me < np) then
      t(0)[me+1] = t(n)
      event post (left[me+1])
    end if
    if (me < np) event wait (right)
    if (me > 1)  event wait (left)
    new(1:n) = t(1:n) + 0.25 * (t(0:n-1) - 2 * t(1:n) + t(2:n+1))
    sync all
    t(1:n) = new(1:n)
    sync all
  end do
  rod((me-1)*n+1:me*n)[1] = t(1:n)
  event post (ready(2)[1])
  if (me == 1) then
    event wait (ready(2), until_count=np)
    print '(6f9.3)', rod
    call event_query(ready(2), k)
    print *, k
  end if
  sync all
  if (me == 1) then
    box = 5
    event post (ready(3)[np])
  end if
  if (me == np) then
    do
      call event_query(ready(3), k)
      if (k > 0) exit
    end do
    event wait (ready(3))
    print *, box[1]
  end if
end program x123_events
