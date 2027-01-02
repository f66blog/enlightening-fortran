! coarrays: the output depends on the number of images (ENFOR_IMAGES), but not on ENFOR_SEED
module store
  implicit none
  type :: point
    real(8) :: x, y
    integer :: id = 7
  end type point
  integer :: counter[*] = 0
  type(point) :: pts(2)[*]
  character(len=5) :: word[*]
  complex(8) :: z(-1:1,2)[*]
  integer(8), parameter :: BIG = 10_8**12
contains
  subroutine visit(k)
    integer, intent(in) :: k
    integer, save :: seen(3)[*]
    integer :: calls = 0
    calls = calls + 1
    seen(calls) = k * this_image()
    sync all
    if (this_image() == num_images()) print *, 'seen', seen(calls)[1], seen(1:calls)[num_images()]
    sync all
  end subroutine visit
  integer function left()
    left = this_image() - 1
    if (left == 0) left = num_images()
  end function left
end module store
program x119_images
  use store
  implicit none
  integer, parameter :: TOTAL = 24
  real(8) :: t(0:TOTAL+1)[*], all(TOTAL)[*] = -1
  real(8) :: new(TOTAL)
  logical :: flag[*]
  integer, dimension(3), codimension[*] :: a, b
  integer(8) :: small(5)[*]
  integer :: me, np, n, i, step, k
  me = this_image(); np = num_images()
  n = TOTAL / np
  t = 0
  if (me == 1) t(0) = 100
  do step = 1, 50
    sync all
    if (me > 1)  t(0)   = t(n)[me-1]
    if (me < np) t(n+1)[me] = t(1)[me+1]
    sync all
    new(1:n) = t(1:n) + 0.25d0 * (t(0:n-1) - 2 * t(1:n) + t(2:n+1))
    t(1:n) = new(1:n)
  end do
  all((me-1)*n+1:me*n)[1] = t(1:n)
  sync all
  if (me == 1) print '(6f9.4)', all
  sync all
  ! critical
  do i = 1, 12 / np
    critical
      k = counter[1]
      counter[1] = k + 1
    end critical
  end do
  sync all
  if (me == np) print *, 'counter', counter[1]
  ! types
  pts(1)%x = me; pts(2)%y = -me
  word = 'ab' // achar(64 + me)
  z = cmplx(me, -me, kind=8)
  flag = mod(me, 2) == 0
  a = [me, 10 * me, 100 * me]
  small = int(me, kind=8)
  sync all
  b(:)[left()] = a
  sync all
  call show(pts(1)[left()]%x == left(), 1)
  call show(pts(2)[left()]%y == -left() .and. pts(2)[left()]%id == 7, 2)
  call show(word[left()] == 'ab' // achar(64 + left()), 3)
  call show(all_equal(z(:,2)[left()], cmplx(left(), -left(), kind=8)), 4)
  call show(all_equal(z(0,:)[left()], cmplx(left(), -left(), kind=8)), 5)
  call show(flag[left()] .eqv. mod(left(), 2) == 0, 6)
  call show(sum(a[left()]) == 111 * left(), 7)
  call show(b(1)[left()] == me, 8)
  call show(maxval(small[left()]) == left(), 9)
  call show(size(a[1]) == 3 .and. lbound(z, dim=1) == -1 .and. size(z) == 6, 10)
  call visit(5)
  call visit(6)
  ! a ring with sync images
  if (me == 1) then
    counter = 1
    if (np > 1) sync images (2)
    if (np > 1) sync images (np)
    print *, 'ring', counter[np]
  else
    sync images (me - 1)
    counter = counter[me-1] * 2
    if (me < np) then
      sync images ([me + 1])
    else
      sync images (1)
    end if
  end if
  sync images (*)
  if (me == 1) write(*, '(a,2i4)') word[np], a(1)[np], a(2:2)[1]
contains
  logical function all_equal(x, y)
    complex(8), intent(in) :: x(:), y
    all_equal = all_true(x == y)
  end function all_equal
  logical function all_true(m)
    logical, intent(in) :: m(:)
    all_true = count(m) == size(m)
  end function all_true
  subroutine show(ok, k)
    logical, intent(in) :: ok
    integer, intent(in) :: k
    if (.not. ok) print *, 'wrong', k, 'image', me
  end subroutine show
end program x119_images
