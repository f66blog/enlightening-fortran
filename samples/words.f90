! counts the words of a text, with deferred-length strings and a growing table
module word_table
  implicit none
  private
  public :: entry, add, sort, next_word, lower
  type :: entry
    character(len=:), allocatable :: word
    integer :: count = 0
  end type entry
contains
  pure function lower(s) result(t)
    character(len=*), intent(in) :: s
    character(len=len(s)) :: t
    character(len=*), parameter :: up = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ', low = 'abcdefghijklmnopqrstuvwxyz'
    integer :: i, k
    t = s
    do i = 1, len(s)
      k = index(up, s(i:i))
      if (k > 0) t(i:i) = low(k:k)
    end do
  end function lower

  ! cuts the first word off the text; word is empty at the end
  subroutine next_word(text, word, letters)
    character(len=:), allocatable, intent(inout) :: text
    character(len=:), allocatable, intent(out) :: word
    character(len=*), intent(in), optional :: letters
    character(len=:), allocatable :: set
    integer :: first, last
    set = 'abcdefghijklmnopqrstuvwxyz'
    if (present(letters)) set = letters
    word = ''
    first = scan(text, set)
    if (first == 0) return
    text = text(first:)
    last = verify(text, set) - 1
    if (last < 0) last = len(text)
    word = text(:last)
    text = text(last+1:)
  end subroutine next_word

  subroutine add(table, word)
    type(entry), allocatable, intent(inout) :: table(:)
    character(len=*), intent(in) :: word
    integer :: i
    do i = 1, size(table)
      if (table(i)%word == word) then
        table(i)%count = table(i)%count + 1
        return
      end if
    end do
    table = [table, entry(word, 1)]
  end subroutine add

  subroutine sort(table)
    type(entry), intent(inout) :: table(:)
    type(entry) :: t
    integer :: i, j
    do i = 2, size(table)
      t = table(i)
      j = i - 1
      do while (j >= 1)
        if (table(j)%count > t%count) exit
        if (table(j)%count == t%count .and. table(j)%word <= t%word) exit
        table(j+1) = table(j)
        j = j - 1
      end do
      table(j+1) = t
    end do
  end subroutine sort
end module word_table

program words
  use word_table
  implicit none
  character(len=*), parameter :: source = &
    'The compiler reads the program, the program describes the machine, ' // &
    'and the machine runs the compiler. A program that compiles the compiler ' // &
    'compiles itself; so the compiler is a program and the program is a compiler.'
  type(entry), allocatable :: table(:)
  character(len=:), allocatable :: text, word
  integer :: i
  allocate(table(0))
  text = lower(source)
  do
    call next_word(text, word)
    if (len(word) == 0) exit
    call add(table, word)
  end do
  call sort(table)
  do i = 1, size(table)
    print *, table(i)%word // repeat(' ', 12 - len(table(i)%word)) // repeat('#', table(i)%count), table(i)%count
  end do
end program words
