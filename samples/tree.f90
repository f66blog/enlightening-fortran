! binary tree with pointers, visited through a procedure pointer
module tree_mod
  implicit none
  type :: tree
    character(len=12) :: word = ' '
    integer :: count = 0
    type(tree), pointer :: left => null(), right => null()
  end type tree
  abstract interface
    subroutine visitor(word, count, depth)
      character(len=*), intent(in) :: word
      integer, intent(in) :: count, depth
    end subroutine visitor
  end interface
contains
  recursive subroutine insert(t, word)
    type(tree), pointer, intent(inout) :: t
    character(len=*), intent(in) :: word
    if (.not. associated(t)) then
      allocate(t)
      t%word = word
      t%count = 1
    else if (word < t%word) then
      call insert(t%left, word)
    else if (word > t%word) then
      call insert(t%right, word)
    else
      t%count = t%count + 1
    end if
  end subroutine insert

  recursive subroutine walk(t, visit, depth)
    type(tree), pointer, intent(in) :: t
    procedure(visitor) :: visit
    integer, intent(in) :: depth
    if (.not. associated(t)) return
    call walk(t%left, visit, depth + 1)
    call visit(t%word, t%count, depth)
    call walk(t%right, visit, depth + 1)
  end subroutine walk

  recursive subroutine fell(t)
    type(tree), pointer, intent(inout) :: t
    if (.not. associated(t)) return
    call fell(t%left)
    call fell(t%right)
    deallocate(t)
  end subroutine fell
end module tree_mod

program tree_sample
  use tree_mod
  implicit none
  character(len=*), parameter :: text = 'the quick brown fox jumps over the lazy dog and the other fox '
  type(tree), pointer :: root
  procedure(visitor), pointer :: show
  integer :: first, last, longest
  nullify(root)
  longest = 0
  first = 1
  do
    last = index(text(first:), ' ')
    if (last < 2) exit
    call insert(root, text(first:first+last-2))
    first = first + last
    if (first > len(text)) exit
  end do
  show => print_word
  call walk(root, show, 0)
  show => measure
  call walk(root, show, 1)
  print '(a, i0)', 'depth of the tree: ', longest
  call fell(root)
contains
  subroutine print_word(word, count, depth)
    character(len=*), intent(in) :: word
    integer, intent(in) :: count, depth
    print '(a, a, i3)', repeat('    ', depth), word, count
  end subroutine print_word
  subroutine measure(word, count, depth)
    character(len=*), intent(in) :: word
    integer, intent(in) :: count, depth
    if (len_trim(word) > 0 .and. count > 0) longest = max(longest, depth)
  end subroutine measure
end program tree_sample
