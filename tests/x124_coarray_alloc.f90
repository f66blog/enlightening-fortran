! allocatable coarrays and coarrays as arguments: every number of images (a divisor of 24) gives the same, also with -check
module halo
  implicit none
  type :: cell
    real :: v = 1.5
    integer :: k = 3
  end type cell
  real(8), allocatable :: field(:,:)[:]
contains
  subroutine exchange(t, n)                ! assumed shape
    real, intent(inout) :: t(0:)[*]
    integer, intent(in) :: n
    integer :: me
    me = this_image()
    sync all
    if (me > 1)            t(0)   = t(n)[me-1]
    if (me < num_images()) t(n+1) = t(1)[me+1]
    sync all
  end subroutine exchange
  subroutine collect(t, n, rod)            ! explicit shape
    integer, intent(in) :: n
    real, intent(in) :: t(0:n+1)[*]
    real, intent(out) :: rod(:)
    integer :: k
    sync all
    do k = 1, num_images()
      rod((k-1)*n+1:k*n) = t(1:n)[k]
    end do
  end subroutine collect
  subroutine add(s, k)                     ! scalar
    integer, intent(inout) :: s[*]
    integer, intent(in) :: k
    critical
      s[1] = s[1] + k
    end critical
  end subroutine add
  integer function peek(s, k)
    integer, intent(in) :: s[*]
    integer, intent(in) :: k
    integer :: a
    a = s
    sync all
    peek = s[k] + 0 * a
  end function peek
  subroutine nested(t, n)
    real, intent(inout) :: t(0:)[*]
    integer, intent(in) :: n
    call exchange(t, n)
    call exchange(t(:), n)
  end subroutine nested
end module halo
program x124_coarray_alloc
  use halo
  implicit none
  integer, parameter :: TOTAL = 24
  real, allocatable :: t(:)[:], big(:,:,:)[:]
  integer, allocatable :: s[:]
  type(cell), allocatable :: c(:)[:]
  character(len=6), allocatable :: w(:)[:]
  real :: new(TOTAL), rod(TOTAL)
  integer :: me, np, n, step, k
  me = this_image(); np = num_images()
  n = TOTAL / np
  if (allocated(t)) print *, 'wrong 0'
  allocate(t(0:n+1)[*], source=0.0)
  allocate(s[*], c(2)[*])
  allocate(w(-1:me-me)[*])
  if (.not. allocated(t) .or. size(t) /= n + 2 .or. lbound(t, dim=1) /= 0) print *, 'wrong 1'
  if (me == 1) t(0) = 100
  do step = 1, 200
    if (mod(step, 2) == 0) then
      call exchange(t, n)
    else
      call nested(t, n)
    end if
    new(1:n) = t(1:n) + 0.25 * (t(0:n-1) - 2 * t(1:n) + t(2:n+1))
    t(1:n) = new(1:n)
  end do
  call collect(t, n, rod)
  if (me == np) print '(6f9.3)', rod
  s = 0
  sync all
  call add(s, me)
  sync all
  if (s[1] /= np * (np + 1) / 2) print *, 'wrong 2', s[1]
  sync all
  s = me
  if (peek(s, np) /= np) print *, 'wrong 3'
  c(2)%k = me
  w = 'im' // achar(64 + me)
  sync all
  if (c(1)[np]%k /= 3 .or. abs(c(2)[1]%v - 1.5) > 0 .or. c(2)[np]%k /= np) print *, 'wrong 4'
  if (w(0)[np] /= 'im' // achar(64 + np)) print *, 'wrong 5'
  sync all
  do k = 1, 5                              ! the places are used again
    allocate(field(k, 3)[*])
    allocate(big(10*k, 10, 100)[*])
    field = me * k
    big = me
    sync all
    if (abs(sum(field(:,2)[np]) - np * k * k) > 0) print *, 'wrong 6', k
    if (abs(big(10*k,10,100)[np] - np) > 0) print *, 'wrong 7', k
    if (mod(k, 2) == 0) then
      deallocate(field, big)
    else
      deallocate(big)
      deallocate(field)
    end if
    if (allocated(field) .or. allocated(big)) print *, 'wrong 8'
  end do
  deallocate(t, s, c)
  if (me == 1) print *, 'done'
end program x124_coarray_alloc
