! A small game; as a program for the shell of the CoreP4X it shows how to read from the keyboard.
! enfor samples/guess.f90      or      enfor -app -o guess.app samples/guess.f90
program guess
  implicit none
  integer :: number, n, tries, ios
  real :: r
  call random_init(.false., .false.)
  call random_number(r)
  number = 1 + int(100 * r)
  tries = 0
  write(*, '(a)') 'I have a number from 1 to 100.'
  do
    write(*, '(a)', advance='no') 'Your guess? '
    read(*, *, iostat=ios) n
    if (is_iostat_end(ios)) stop 'good bye'
    if (ios /= 0) then
      write(*, '(a)') 'A number, please.'
      cycle
    end if
    tries = tries + 1
    if (n == number) exit
    if (n < number) write(*, '(a)') 'It is larger.'
    if (n > number) write(*, '(a)') 'It is smaller.'
  end do
  write(*, '(a,i0,a)') 'Yes! You needed ', tries, ' guesses.'
end program guess
