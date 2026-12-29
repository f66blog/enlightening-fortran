! linked list with allocatable components: deep copies. Checks itself (gfortran 13 fails here).
module list_mod
  implicit none
  type :: node
    integer :: value
    character(len=:), allocatable :: tag
    type(node), allocatable :: next
  end type node
contains
  recursive subroutine push(list, value)
    type(node), allocatable, intent(inout) :: list
    integer, intent(in) :: value
    type(node), allocatable :: head
    if (.not. allocated(list)) then
      allocate(list)
      list%value = value
      list%tag = repeat('*', value)
    else if (value < list%value) then
      call push(head, value)
      call move_alloc(list, head%next)
      call move_alloc(head, list)
    else
      call push(list%next, value)
    end if
  end subroutine push
  recursive integer function total(list) result(t)
    type(node), allocatable, intent(in) :: list
    t = 0
    if (allocated(list)) t = list%value + 1000 * len(list%tag) + total(list%next)
  end function total
end module list_mod
program s12
  use list_mod
  implicit none
  type(node), allocatable :: list, other
  integer :: i, k, bad
  bad = 0
  do k = 1, 100
    if (allocated(list)) deallocate(list)
    do i = 1, 6
      call push(list, mod(i * 5, 7))
    end do
    if (total(list) /= 21021) bad = bad + 1
    other = list
    other%next%next%value = 1000
    other%next%tag = other%tag // other%next%next%tag // '123456'
    deallocate(list%next%next%next)
    if (total(list) /= 6006) bad = bad + 1
    if (total(other) /= 21021 + 997 + 8000) bad = bad + 1
    other = other%next
    if (total(other) /= 21021 + 997 + 8000 - 1001) bad = bad + 1
    if (other%value /= 2 .or. other%tag /= '****123456') bad = bad + 1
    list%next = other%next%next
    if (total(list) /= 1001 + 15015) bad = bad + 1
  end do
  if (bad == 0) print *, 'all ok'
end program s12
