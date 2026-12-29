! reads a text file line by line and prints a table
program report
  use, intrinsic :: iso_fortran_env, only: iostat_end
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  character(len=*), parameter :: file = 'CITIES.TXT'
  character(len=80) :: line, msg
  character(len=12) :: name
  real(dp) :: t(4), total
  integer :: u, ios, n, lineno

  open(newunit=u, file=file, status='replace', action='write')
  write(u, '(a)') '# mean temperature in January, April, July, October'
  write(u, '(a)') 'Sapporo,  -3.2,  7.3, 21.1, 12.1'
  write(u, '(a)') 'Tokyo,     5.4, 14.3, 25.7, 18.0'
  write(u, '(a)') 'Atlantis,  ???'
  write(u, '(a)') 'Naha,     17.3, 21.5, 29.1, 25.5'
  close(u)

  open(newunit=u, file=file, status='old', action='read')
  n = 0
  lineno = 0
  total = 0
  print '(a12,4a8,a10)', 'city        ', 'Jan', 'Apr', 'Jul', 'Oct', 'mean'
  print '(a)', repeat('-', 54)
  do
    read(u, '(a)', iostat=ios) line
    if (ios == iostat_end) exit
    lineno = lineno + 1
    if (line(1:1) == '#') cycle
    read(line, *, iostat=ios, iomsg=msg) name, t
    if (ios /= 0) then
      print '(a,i0,2a)', 'line ', lineno, ': ', trim(msg)
      cycle
    end if
    n = n + 1
    total = total + sum(t) / size(t)
    print '(a12,4f8.1,f10.2)', name, t, sum(t) / size(t)
  end do
  close(u, status='delete')
  print '(a)', repeat('-', 54)
  print '(i0,a,f0.3)', n, ' cities, mean ', total / n
end program report
