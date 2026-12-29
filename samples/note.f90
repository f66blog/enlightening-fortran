! Writes what is typed into a file, at its end if there is one. For the shell of the CoreP4X: the file is on the card.
! enfor -app -o note.app samples/note.f90         then copy note.app to the card and type: note memo.txt
program note
  implicit none
  character(len=100) :: name
  character(len=200) :: line
  integer :: u, ios, n
  call get_command_argument(1, name)
  if (name == ' ') stop 'note FILE'
  open(newunit=u, file=name, status='unknown', position='append', action='write', iostat=ios)
  if (ios /= 0) stop 'the file cannot be opened'
  write(*, '(a)') 'A line with only a point ends it.'
  n = 0
  do
    write(*, '(a)', advance='no') trim(name) // ': '
    read(*, '(a)', iostat=ios) line
    if (ios /= 0 .or. line == '.') exit
    write(u, '(a)') trim(line)
    n = n + 1
  end do
  close(u)
  write(*, '(i0,2a)') n, ' lines written to ', trim(name)
end program note
