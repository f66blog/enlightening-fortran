! x110: with -gpu, arrays around the sizes from which on Linux gives them pages of 2 MB: contents, bounds, allocation and
! deallocation in any order, move_alloc, reallocation. enfor -gpu-always x110_pages.f90
program x110
  implicit none
  integer, parameter :: sizes(12) = [262143, 262144, 262145, 524288, 2097151, 2097152, 2097153, 2097152 + 16384, &
    4194303, 4194304, 4194305, 5000001]                    ! elements; 8 MB are 2097152
  type :: box
    integer, allocatable :: x(:)
  end type box
  type(box) :: b(12)
  integer, allocatable :: y(:)
  integer :: k, turn, n, bad
  bad = 0
  do turn = 1, 3
    do k = 1, 12
      n = sizes(k)
      allocate (b(k)%x(n))
      call fill(b(k)%x, n, k * turn)
    end do
    do k = 1, 12
      if (.not. right(b(k)%x, sizes(k), k * turn)) then
        bad = bad + 1
        write (*, '(a,i0,a,i0)') 'wrong: ', sizes(k), ' elements, turn ', turn
      end if
    end do
    do k = 1 + mod(turn, 2), 12, 2                         ! every second one, then the others
      deallocate (b(k)%x)
    end do
    do k = 2 - mod(turn, 2), 12, 2
      call move_alloc(b(k)%x, y)
      if (.not. right(y, sizes(k), k * turn)) bad = bad + 1
      y = [y(:size(y) - 1), 5, 6]
      if (size(y) /= sizes(k) + 1 .or. y(size(y)) /= 6 .or. y(size(y) - 2) /= sizes(k) - 1 + k * turn) bad = bad + 1
      deallocate (y)
    end do
  end do
  do turn = 1, 300                                         ! no memory may be lost
    allocate (y(5000001))
    y(turn * 10000) = 1
    deallocate (y)
  end do
  if (bad == 0) write (*, '(a)') 'all ok'
  if (bad > 0) error stop 1
contains
  subroutine fill(x, n, first)
    integer, intent(in) :: n, first
    integer, intent(out) :: x(n)
    do concurrent (integer :: i = 1:n)
      x(i) = i + first
    end do
  end subroutine fill
  logical function right(x, n, first)
    integer, intent(in) :: n, first, x(n)
    integer :: i
    right = .true.
    do i = 1, n
      if (x(i) /= i + first) right = .false.
    end do
  end function right
end program x110
