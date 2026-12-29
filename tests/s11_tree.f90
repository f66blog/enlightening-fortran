! recursive type: deep copies and assignments of an object to a part of itself.
! Checks itself, because gfortran 13 copies such objects only partly.
module tree_mod
  implicit none
  type :: tree
    integer :: value = -1
    type(tree), allocatable :: child(:)
  end type tree
contains
  recursive subroutine build(t, level, value)
    type(tree), intent(out) :: t
    integer, intent(in) :: level, value
    integer :: i
    t%value = value
    if (level == 0) return
    allocate(t%child(2))
    do i = 1, 2
      call build(t%child(i), level - 1, 10 * value + i)
    end do
  end subroutine build
  recursive integer function total(t) result(s)
    type(tree), intent(in) :: t
    integer :: i
    s = t%value
    if (allocated(t%child)) then
      do i = 1, size(t%child)
        s = s + total(t%child(i))
      end do
    end if
  end function total
  function made(level) result(t)
    integer, intent(in) :: level
    type(tree) :: t
    call build(t, level, 1)
  end function made
end module tree_mod

program s11
  use tree_mod
  implicit none
  type(tree) :: root, copy
  type(tree), allocatable :: forest(:)
  integer :: bad = 0, k
  do k = 1, 200
    root = made(3)
    copy = root
    copy%child(2)%child(1)%value = 0
    call expect(total(root), 9822)
    call expect(total(copy), 9701)
    root = root%child(2)
    call expect(total(root), 5121)
    copy%child(1)%child = copy%child
    call expect(total(copy), 14712)
    copy%child = copy%child(2:1:-1)
    call expect(copy%child(1)%value * 100 + copy%child(2)%value, 1211)
    call expect(total(copy), 14712)
    copy%child = copy%child(2)%child
    call expect(total(copy), 9701)
    forest = [root, copy, made(1)]
    call expect(total(forest(1)) + total(forest(2)) + total(forest(3)), 5121 + 9701 + 24)
    forest = forest([3, 3])
    forest(1)%child(1) = forest(2)
    call expect(total(forest(1)), 1 + 24 + 12)
    call expect(total(made(2)), 490)
    call build(copy, 0, 5)
    call expect(total(copy), 5)
  end do
  if (bad == 0) print *, 'all ok'
contains
  subroutine expect(got, want)
    integer, intent(in) :: got, want
    if (got == want) return
    bad = bad + 1
    if (bad < 10) print *, 'got', got, ' expected', want
  end subroutine expect
end program s11
