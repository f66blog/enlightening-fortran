! translated in place inside of loops: the same symbols in every translation
module m
  implicit none
  type :: t0
    integer :: j
  end type t0
  type :: e1
    type(t0) :: b
  end type e1
contains
  subroutine fill()
    integer :: j
    do j = 1, 3
    end do
  end subroutine fill
  function mk(n) result(b)
    integer, intent(in) :: n
    type(t0) :: b
    b%j = n
  end function mk
  subroutine p0(n, a)
    integer, intent(in) :: n
    type(e1), intent(out) :: a
    a%b = mk(n + 1)
  end subroutine p0
  subroutine c3()
    type(e1) :: oa(3)
    integer :: l
    do l = 1, 3
      call p0(l, oa(2))
    end do
    call fill()
    print *, oa(2)%b%j
  end subroutine c3
end module m
program p
  use m
  implicit none
  call c3()
end program p
