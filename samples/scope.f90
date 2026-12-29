! import controls what a procedure or block may use from its host (Fortran 2018)
module account
  implicit none
  integer :: balance = 100, secret = 42
contains
  subroutine deposit(amount)
    import, only: balance            ! secret is not accessible here
    integer, intent(in) :: amount
    balance = balance + amount
  end subroutine deposit
  pure integer function interest(amount, percent)
    import, none                     ! uses its arguments and nothing else
    integer, intent(in) :: amount, percent
    interest = amount * percent / 100
  end function interest
end module account

program scope
  use account
  implicit none
  integer :: i, k
  call deposit(50)
  print *, balance, interest(balance, 10)

  search: block
    import, only: k, balance
    integer :: i                     ! a new variable, the outer i is untouched
    do i = 2, balance
      if (mod(balance, i) == 0) then
        k = i
        exit search                  ! leaves the loop and the block
      end if
    end do
    print *, 'no divisor'
  end block search

  i = -1
  print *, 'smallest divisor', k, i
end program scope
