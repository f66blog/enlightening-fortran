! planets around the sun, with derived types and the leapfrog method
module bodies
  use, intrinsic :: iso_fortran_env, only: dp => real64
  implicit none
  private
  public :: dp, body, system, step, energy
  type :: body
    character(len=8) :: name = ' '
    real(dp) :: mass = 0.0_dp
    real(dp) :: x(2) = 0.0_dp, v(2) = 0.0_dp
  end type body
  type :: system
    type(body), allocatable :: b(:)
    real(dp) :: time = 0.0_dp
  end type system
  real(dp), parameter :: g = 4 * (4 * atan(1.0_dp))**2     ! AU, year, solar mass
contains
  pure function acceleration(s, i) result(a)
    type(system), intent(in) :: s
    integer, intent(in) :: i
    real(dp) :: a(2), d(2)
    integer :: j
    a = 0
    do j = 1, size(s%b)
      if (j == i) cycle
      d = s%b(j)%x - s%b(i)%x
      a = a + g * s%b(j)%mass * d / sum(d**2)**1.5_dp
    end do
  end function acceleration

  subroutine step(s, h)
    type(system), intent(inout) :: s
    real(dp), intent(in) :: h
    integer :: i
    do i = 1, size(s%b)
      s%b(i)%v = s%b(i)%v + 0.5_dp * h * acceleration(s, i)
    end do
    do i = 1, size(s%b)
      s%b(i)%x = s%b(i)%x + h * s%b(i)%v
    end do
    do i = 1, size(s%b)
      s%b(i)%v = s%b(i)%v + 0.5_dp * h * acceleration(s, i)
    end do
    s%time = s%time + h
  end subroutine step

  pure real(dp) function energy(s)
    type(system), intent(in) :: s
    integer :: i, j
    energy = 0
    do i = 1, size(s%b)
      energy = energy + 0.5_dp * s%b(i)%mass * sum(s%b(i)%v**2)
      do j = i + 1, size(s%b)
        energy = energy - g * s%b(i)%mass * s%b(j)%mass / norm2(s%b(i)%x - s%b(j)%x)
      end do
    end do
  end function energy
end module bodies

program orbit
  use bodies
  implicit none
  type(system) :: sun
  real(dp) :: e0
  integer :: i, k
  sun%b = [body('Sun', 1.0_dp), &
           body('Earth', 3.0e-6_dp, [1.0_dp, 0.0_dp], [0.0_dp, 6.2831853_dp]), &
           body('Mars', 3.2e-7_dp, [1.524_dp, 0.0_dp], [0.0_dp, 5.0898_dp]), &
           body('Jupiter', 9.5e-4_dp, [5.203_dp, 0.0_dp], [0.0_dp, 2.7546_dp])]
  e0 = energy(sun)
  do k = 1, 4
    do i = 1, 250
      call step(sun, 0.001_dp)
    end do
    print *, 'time', real(sun%time), ' relative energy error', real(abs(energy(sun) / e0 - 1)) < 1.0e-6
    do i = 1, size(sun%b)
      print *, sun%b(i)%name, real(sun%b(i)%x)
    end do
  end do
end program orbit
