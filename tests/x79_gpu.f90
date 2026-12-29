! elements of 16 and 32 bytes, also at places that are no multiple of 16; compares itself with ordinary loops
module m
  implicit none
  type :: body_t
    real :: x = 0, y = 0, z = 0
    integer :: k = 0
  end type body_t
  type :: long_t
    integer :: a(5) = 0
    real :: r = 0
    logical :: l = .false.
    integer :: last = 0
  end type long_t
  type :: box_t
    integer :: pad = 0
    type(body_t) :: b(301)
    type(long_t) :: c(301)
  end type box_t
  integer :: failed = 0, number = 0
contains
  subroutine check(b, c, y, what)
    type(body_t), intent(inout) :: b(:)
    type(long_t), intent(inout) :: c(:)
    real, intent(inout) :: y(:)
    character(len=*), intent(in) :: what
    type(body_t), allocatable :: b2(:)
    type(long_t), allocatable :: c2(:)
    real, allocatable :: y2(:)
    integer :: i, n, s, s2
    n = size(b)
    do i = 1, n
      b(i) = body_t(real(i), 0.5 * i, -i, mod(i * 7, 100))
      c(i) = long_t([i, 2 * i, 3 * i, 4 * i, 5 * i], 0.25 * i, mod(i, 3) == 0, -i)
    end do
    b2 = b
    c2 = c
    allocate(y2(n))
    ! --- only read
    do concurrent (i = 1:n)
      y(i) = b(i)%x + 2 * b(i)%y - b(n + 1 - i)%z + b(i)%k + c(i)%a(4) + c(i)%r + merge(1, 0, c(i)%l) + c(i)%last
    end do
    do i = 1, n
      y2(i) = b(i)%x + 2 * b(i)%y - b(n + 1 - i)%z + b(i)%k + c(i)%a(4) + c(i)%r + merge(1, 0, c(i)%l) + c(i)%last
    end do
    call compare(all(abs(y - y2) <= 0.01), what // ', read')
    ! --- changed and read again in the same iteration
    s = 0
    do concurrent (i = 1:n) reduce(+:s)
      b(i)%x = b(i)%y + 1
      b(i)%k = b(i)%k + 3
      c(i)%a(2) = b(i)%k
      if (c(i)%l) c(i)%last = c(i)%a(2) + c(i)%a(1)
      y(i) = b(i)%x * 2
      s = s + c(i)%last + b(i)%k
    end do
    s2 = 0
    do i = 1, n
      b2(i)%x = b2(i)%y + 1
      b2(i)%k = b2(i)%k + 3
      c2(i)%a(2) = b2(i)%k
      if (c2(i)%l) c2(i)%last = c2(i)%a(2) + c2(i)%a(1)
      y2(i) = b2(i)%x * 2
      s2 = s2 + c2(i)%last + b2(i)%k
    end do
    call compare(s == s2, what // ', sum')
    call compare(all(abs(y - y2) <= 0.01) .and. all(b%k == b2%k) .and. all(c%last == c2%last), what // ', changed')
  end subroutine check

  subroutine compare(ok, what)
    logical, intent(in) :: ok
    character(len=*), intent(in) :: what
    number = number + 1
    if (.not. ok) failed = failed + 1
    if (.not. ok) print '(2a)', 'wrong: ', what
  end subroutine compare
end module m

program x79_gpu
  use m
  implicit none
  integer, parameter :: N = 200000
  type(body_t), allocatable :: b(:)
  type(long_t), allocatable :: c(:)
  type(body_t) :: sb(301)
  type(long_t) :: sc(301)
  type(box_t), allocatable :: box(:)
  type(box_t) :: one
  real, allocatable :: y(:)
  integer :: turn
  allocate(b(N), c(N), y(N), box(200))     ! more than 1 MB: not copied
  do turn = 1, 2                           ! the same program for aligned arrays and others
    call check(b, c, y, 'large')
    call check(sb, sc, y(1:301), 'static')
    call check(one%b, one%c, y(1:301), 'component')
    call check(box(2)%b, box(3)%c, y(2:302), 'component of an element')
    call check(b(N:1:-1), c(1:N), y, 'reversed')
    call check(b(2:N:3), c(1:N:3), y(1:size(b(2:N:3))), 'sections')
    call check(box(1)%b(301:1:-2), sc(1:301:2), y(1:151), 'sections of components')
  end do
  print '(a,i0,a,i0)', 'checks: ', number, '  failed: ', failed
end program x79_gpu
