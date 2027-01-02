! coarrays with -check: eight pairs of accesses without a sync between them, whatever ENFOR_SEED is (4 images)
program x120_sync
  implicit none
  type :: pair
    integer :: x, y
  end type pair
  integer :: a(4,3)[*], s[*], got
  type(pair) :: p[*], q(3)[*]
  real(8) :: w(10)[*]
  character(len=3) :: c(5)[*]
  complex(8) :: z(2)[*]
  integer :: me, np, k
  me = this_image(); np = num_images()
  a = me; s = me; w = me; c = 'abc'; z = (1d0, 2d0)
  q%x = 1
  q(:)%y = 2
  sync all
  ! different components and elements: nothing is missing
  if (me == 1) p%x = 1
  if (me == 2) p[1]%y = 2
  q(2)[1 + mod(me, np)]%x = 7
  k = q(2)%y + q(1)%x
  if (me <= 3) a(:,me)[1] = [1, 2, 3, 4]
  if (me <= 2) w(me:10:2)[1] = 5
  c(me)[1] = 'xyz'
  sync all
  if (me == 1) print *, a(:,3), w(1:3), c(1:3), p%x, p%y, k, sum(q%x)
  sync all
  ! 1: section and element
  if (me == 1) a(2,:) = 0
  if (me == 2) got = a(2,3)[1]
  sync all
  ! 2: component
  if (me == 1) p%x = 1
  if (me == 2) got = p[1]%x
  sync all
  ! 3: two writes, argument, sum
  if (me == 1) call set(w(3:5))
  if (me == 2) print *, sum(w(1:3)[1]) > 0
  sync all
  if (me == 1) call set(w)
  if (me == 2) w(7)[1] = 3
  sync all
  ! 4: reading twice is fine
  k = s[1] + int(z(2)[1])
  sync all
  ! 5: sync images orders only these two
  if (me == 1) then
    s = 4
    sync images (2)
  else if (me == 2) then
    sync images (1)
    k = s[1]
    sync images (3)
  else if (me == 3) then
    sync images (2)
    k = s[1]                       ! fine: 1 -> 2 -> 3
  else
    k = s[1]                       ! not
  end if
  sync all
  critical
    s[1] = s[1] + 1
  end critical
  sync all
  if (me == 1) print *, 's', s
  sync all
  if (me == 1) s = 2
  critical
    k = s[1]                       ! not
  end critical
  sync all
  if (me == 3) read(unit=c(2)[1], fmt='(i2)', iostat=k) got
  if (me == 1) write(c(2), '(i2)') 12
  z(1)[1] = z(1)[1] * 2            ! not
contains
  subroutine set(x)
    real(8), intent(inout) :: x(:)
    x = x + 1
  end subroutine set
end program x120_sync
