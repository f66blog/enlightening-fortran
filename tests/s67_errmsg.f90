! errmsg= and iomsg= (gfortran 13 cannot translate or run this); expected output at the end
program p
  implicit none
  type t
    character(len=:), allocatable :: text
    integer :: code = 0
  end type
  integer, allocatable :: a(:), b(:)
  character(len=20) :: msg
  character(len=:), allocatable :: m
  type(t) :: e
  integer :: st, i = 7
  msg = 'nothing'
  allocate (a(3), b(4), stat=st, errmsg=msg)
  print *, st, msg
  allocate (a(3), stat=st, errmsg=msg)
  print *, st > 0, len_trim(msg) > 0
  deallocate (a, b, stat=st, errmsg=msg)
  print *, st
  deallocate (a, errmsg=m, stat=st)
  print *, st > 0, allocated(m)
  if (allocated(m)) print *, m, len(m)
  deallocate (a, errmsg=m, stat=st)
  allocate (a(2), stat=e%code, errmsg=e%text)
  print *, e%code, allocated(e%text)
  allocate (a(2), stat=e%code, errmsg=e%text)
  print *, e%code, e%text
  deallocate (m)
  read (*, *, iostat=st, iomsg=m) i
  print *, st, m, len(m)
  open (10, file='no/such/file', status='old', iostat=e%code, iomsg=e%text)
  print *, e%code, e%text
  msg = 'x'
  m = 'zz'
  read (m, *, iostat=st, iomsg=msg) i
  print *, st, msg, i
end program
! expected:
!           0 nothing             
! T T
!           0
! T T
! variable is not allocated          25
!           0 F
!        5101 variable is already allocated
!          -1 end of file          11
!           2 file not found
!        5010 invalid value in the           7
