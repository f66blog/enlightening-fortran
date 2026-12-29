module heat_mod
  use, intrinsic :: iso_fortran_env, only: dp => real64
  implicit none
  private
  integer, parameter, public :: n = 40
  real(dp), public, protected :: u(0:n) = 0.0_dp
  integer, public, protected :: nstep = 0
  public :: dp, init, advance
contains
  subroutine init(left, right)
    real(dp), intent(in) :: left, right
    u = 0.0_dp
    u(0) = left
    u(n) = right
    nstep = 0
  end subroutine init

  subroutine advance(steps, c)
    integer, intent(in) :: steps
    real(dp), intent(in) :: c
    integer :: k
    do k = 1, steps
      call one_step()
    end do
    nstep = nstep + steps
  contains
    subroutine one_step()
      real(dp) :: v(0:n)
      integer :: i
      v = u
      do i = 1, n - 1
        u(i) = v(i) + c * (v(i-1) - 2 * v(i) + v(i+1))
      end do
    end subroutine one_step
  end subroutine advance
end module heat_mod
