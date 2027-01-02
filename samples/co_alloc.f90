! co_alloc.f90 - coarrays: the rod of co_heat.f90 in the usual form. Every image allocates just its share, and the exchange
! with the neighbours is a procedure with a coarray as an argument.
!   enfor -check co_alloc.f90
!   co_alloc
module rod
  implicit none
  private
  public :: exchange, show
contains
  subroutine exchange(t)                   ! the values beside the own share, which is t(1:n)
    real, intent(inout) :: t(0:)[*]
    integer :: n, me
    n = ubound(t, dim=1) - 1
    me = this_image()
    sync all
    if (me > 1)            t(0)   = t(n)[me-1]
    if (me < num_images()) t(n+1) = t(1)[me+1]
    sync all
  end subroutine exchange

  subroutine show(t)                       ! image 1 gets the shares of the others
    real, intent(in) :: t(0:)[*]
    integer :: n, k
    n = ubound(t, dim=1) - 1
    sync all
    if (this_image() == 1) then
      do k = 1, num_images()
        print '(a,i0,a,24f8.3)', 'image ', k, ':', t(1:n)[k]
      end do
    end if
    sync all
  end subroutine show
end module rod

program co_alloc
  use rod
  implicit none
  integer, parameter :: TOTAL = 24, STEPS = 200
  real, allocatable :: t(:)[:], new(:)
  integer :: n, step
  n = TOTAL / num_images()
  if (n * num_images() /= TOTAL) error stop 'the number of images must divide 24', quiet=.true.
  allocate(t(0:n+1)[*], source=0.0)        ! all images together; this is a sync all, too
  allocate(new(n))
  if (this_image() == 1) t(0) = 100
  do step = 1, STEPS
    call exchange(t)
    new = t(1:n) + 0.25 * (t(0:n-1) - 2 * t(1:n) + t(2:n+1))
    t(1:n) = new
  end do
  call show(t)
  deallocate(t)
end program co_alloc
