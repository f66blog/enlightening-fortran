! import statements in contained procedures and block constructs (Fortran 2018)
! gfortran 13 does not accept them here: compare with its output after removing the import lines.
module physics
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  real(dp), parameter :: g = 9.8_dp
  real(dp) :: scale = 2, offset = 100
  integer :: calls = 0
contains
  real(dp) function weight(m)
    import, only: dp, g, calls
    real(dp), intent(in) :: m
    real(dp) :: offset
    offset = 1
    calls = calls + 1
    weight = m * g + offset
  end function weight
  pure integer function plain(n)
    import, none
    integer, intent(in) :: n
    integer :: scale
    scale = 3
    plain = n * scale + abs(-n) + size([1, 2])
  end function plain
  recursive integer function fact(n) result(f)
    import, none
    integer, intent(in) :: n
    f = 1
    if (n > 1) f = n * fact(n - 1)
  end function fact
  subroutine everything(x)
    import, all
    real(dp), intent(inout) :: x
    x = x * scale + offset
  end subroutine everything
  subroutine listed(x)
    import :: dp
    import scale, everything
    real(dp), intent(inout) :: x
    integer :: calls
    calls = 5
    call everything(x)
    x = x + calls + scale
  end subroutine listed
  subroutine default(x)
    import
    integer :: calls
    real(dp), intent(out) :: x
    calls = 1
    x = scale + calls
  end subroutine default
  integer function nested(n)
    import, only: calls
    integer, intent(in) :: n
    integer :: k, m
    k = n
    m = 7
    nested = 0
    call step()
    call step()
    nested = nested + k + calls
  contains
    subroutine step()
      import, only: k, nested
      integer :: m
      m = 10
      k = k + m
      nested = nested + 1
    end subroutine step
  end function nested
end module physics

program t15
  use physics
  implicit none
  real(dp) :: x
  integer :: i, total, secret
  x = 1.5_dp
  secret = 1
  total = 0
  print *, weight(2.0_dp), plain(4), fact(5), calls
  call everything(x)
  print *, x
  call listed(x)
  print *, x, nested(3)
  call default(x)
  print *, x, calls
  do i = 1, 3
    accumulate: block
      import, only: i, total
      integer :: secret
      secret = i * i
      if (secret == 4) exit accumulate
      total = total + secret
    end block accumulate
  end do
  block
    use, intrinsic :: iso_fortran_env, only: real32
    import, none
    real(real32) :: x
    x = 0.25
    print *, x, max(x, 0.5)
  end block
  print *, total, secret, x
end program t15
