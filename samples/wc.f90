! A program for the shell of the CoreP4X (samples/shell.f90): counts the lines, words and characters of a file of the card.
! enfor -app -o wc.app samples/wc.f90         then copy wc.app to the card and type: wc hello.f90
program wc
  implicit none
  character(len=200) :: name, line
  integer :: u, ios, lines, words, k, bytes
  logical :: in_word
  call get_command_argument(1, name)
  if (name == ' ') stop 'wc FILE'
  open(newunit=u, file=name, status='old', action='read', iostat=ios)
  if (ios /= 0) then
    write(*, '(2a)') 'there is no file ', trim(name)
    stop 1, quiet=.true.
  end if
  inquire(unit=u, size=bytes)
  lines = 0
  words = 0
  do
    read(u, '(a)', iostat=ios) line
    if (ios /= 0) exit
    lines = lines + 1
    in_word = .false.
    do k = 1, len(line)
      if (line(k:k) /= ' ' .and. .not. in_word) words = words + 1
      in_word = line(k:k) /= ' '
    end do
  end do
  write(*, '(a,3(1x,i0,a))') trim(name) // ':', lines, ' lines', words, ' words', bytes, ' bytes'
end program wc
