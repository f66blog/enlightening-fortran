! files: sequential, stream and direct access, formatted and unformatted
program t18
  use, intrinsic :: iso_fortran_env, only: real64, iostat_end, iostat_eor
  implicit none
  character(len=*), parameter :: name = 'T18TMP.TXT', bin = 'T18TMP.BIN'
  integer :: u, v, w, i, n, ios, k, a(10), length
  integer, allocatable :: big(:), back(:)
  real(real64) :: x, m(3,4), m2(3,4)
  character(len=200) :: line, msg
  character(len=1) :: c
  character(len=12) :: s1, s2, s3
  character(len=:), allocatable :: text
  logical :: there, isopen

  inquire(file=name, exist=there)
  print *, there
  open(newunit=u, file=name, status='replace', action='write', iostat=ios)
  print *, ios, u < 0
  do i = 1, 10
    write(u, '(i3,1x,f8.3)') i, sqrt(real(i, kind=real64))
  end do
  write(u, '(a)', advance='no') 'three '
  write(u, '(a)', advance='no') 'parts '
  write(u, '(a)') 'joined'
  write(u, *) 'last', 1
  close(u)
  inquire(file=name, exist=there, opened=isopen, number=n)
  print *, there, isopen, n
  open(10, file=name, status='old', action='read')
  inquire(file=name, opened=isopen, number=n)
  print *, isopen, n
  inquire(unit=10, name=line, access=s1, form=s2, action=s3, named=there)
  print *, trim(line), ' ', s1, s2, s3, there
  n = 0
  do
    read(10, '(a)', iostat=ios) line
    if (ios == iostat_end) exit
    n = n + 1
    print '(i2,2a)', n, ': ', trim(line)
  end do
  rewind(10)
  read(10, *) i, x
  print *, i, x
  read(10, '(i3)') a(1:3)
  print *, a(1:3)
  backspace 10
  backspace(unit=10)
  read(10, '(i3,f9.0)') i, x
  print '(i3,f9.3)', i, x
  read(10, *)
  read(10, '(tr4,f8.3)') x
  print *, x
  write(10, *, iostat=ios) 'not allowed'
  print *, ios /= 0
  close(10)

  ! non-advancing input: a line of any length
  open(newunit=u, file=name, status='replace')
  write(u, '(a)') repeat('abcdefghij', 30), '', 'short'
  rewind u
  do
    text = ''
    do
      read(u, '(a)', advance='no', iostat=ios, size=length) msg(1:7)
      text = text // msg(1:length)
      if (ios /= 0) exit
    end do
    if (ios /= iostat_eor) exit
    print *, len(text), text(1:min(12, len(text)))
  end do
  print *, ios == iostat_end
  rewind u
  read(u, '(3a1)', advance='no') msg(1:1), msg(2:2), msg(3:3)
  read(u, '(a3)') msg(4:6)
  print *, msg(1:6)
  ! overwriting truncates the file
  rewind u
  write(u, '(a)') 'one', 'two'
  rewind u
  n = 0
  do
    read(u, '(a)', iostat=ios) line
    if (ios /= 0) exit
    n = n + 1
  end do
  print *, n, trim(line)
  close(u)
  open(newunit=u, file=name, position='append', status='old')
  write(u, '(a)') 'three'
  close(u)
  open(newunit=u, file=name, status='old', action='read')
  do i = 1, 3
    read(u, *) line
    print *, trim(line)
  end do
  read(u, *, iostat=ios, iomsg=msg) line
  print *, ios
  close(u, status='delete')
  inquire(file=name, exist=there)
  print *, there

  ! several units, a large file
  open(11, file=name, status='new')
  open(12, file=bin, form='unformatted', status='replace')
  allocate(big(5000))
  big = [(i * i, i = 1, 5000)]
  write(11, '(10i9)') big
  write(12) big
  write(12) 'text', 1.5_real64, .true.
  write(12)
  write(12) (big(i), i = 1, 9, 2)
  rewind 11
  allocate(back(5000))
  back = 0
  read(11, *) back
  print *, all(back == big)
  rewind 11
  back = 0
  read(11, '(10i9)') back
  print *, all(back == big), sum(back(1:100))
  rewind 12
  back = 0
  read(12) back
  print *, all(back == big)
  read(12) line(1:4), x, there
  print *, line(1:4), x, there
  read(12)
  read(12) a(1:3)
  print *, a(1:3)
  read(12, iostat=ios) i
  print *, ios == iostat_end
  backspace 12
  backspace 12
  read(12) i
  print *, i
  read(12, iostat=ios) i
  rewind 12
  read(12)
  read(12) line(1:2)
  print *, line(1:2)
  close(11, status='delete')
  close(12, status='delete')

  ! stream access
  call random(m)
  open(newunit=v, file=bin, access='stream', form='unformatted', status='replace')
  write(v) 7, m, 'ab', 'c', 2.5
  inquire(unit=v, size=n, pos=k)
  print *, n, k
  read(v, pos=5) m2
  print *, all(m == m2)
  read(v) c
  print *, c
  read(v, pos=1) i
  write(v, pos=1) -i
  read(v, pos=1) i
  print *, i
  read(v, pos=n - 4) c
  print *, c
  read(v, iostat=ios) x
  print *, ios == iostat_end
  close(v)
  inquire(file=bin, size=n)
  print *, n
  open(newunit=v, file=bin, access='stream', form='formatted', status='replace')
  write(v, '(a)') 'abc'
  write(v, '(a)', advance='no') 'def'
  close(v)
  open(newunit=v, file=bin, status='old')
  read(v, '(a)') line
  read(v, '(a)') line(11:13)
  print *, trim(line)
  close(v, status='delete')

  ! direct access
  open(newunit=w, file=bin, access='direct', recl=16, form='unformatted', status='replace')
  do i = 5, 1, -1
    write(w, rec=i) i, real(i * i, kind=real64)
  end do
  write(w, rec=2) 22, 0.5_real64
  do i = 1, 5
    read(w, rec=i) n, x
    print *, n, x
  end do
  inquire(w, size=n, recl=k, nextrec=i)
  print *, n, k, i
  write(w, rec=1, iostat=ios) m
  print *, ios /= 0
  close(w, status='delete')
  open(newunit=w, file=bin, access='direct', recl=10, form='formatted', status='replace')
  write(w, '(a,i2)', rec=3) 'rec', 3
  write(w, '(a,i2/a)', rec=1) 'rec', 1, 'rec 2'
  read(w, '(a)', rec=3) line
  print *, '[', trim(line), ']'
  read(w, '(a10)', rec=2) line
  print *, '[', trim(line), ']'
  close(w, status='delete')

  ! scratch files and errors
  open(newunit=u, status='scratch')
  open(newunit=v, status='scratch')
  write(u, *) 1, 2
  write(v, *) 3, 4
  rewind u
  rewind v
  read(u, *) i, k
  read(v, *) n, length
  print *, i, k, n, length
  close(u)
  close(v)
  open(20, file='no such file', status='old', iostat=ios, iomsg=msg)
  print *, ios, len_trim(msg) > 0
  close(77)
  inquire(77, opened=isopen)
  print *, isopen
contains
  subroutine random(a)
    real(real64), intent(out) :: a(:, :)
    integer :: i, j, seed
    seed = 12345
    do j = 1, size(a, dim=2)
      do i = 1, size(a, dim=1)
        seed = mod(seed * 1103 + 12345, 65536)
        a(i, j) = seed / 65536.0_real64
      end do
    end do
  end subroutine random
end program t18
