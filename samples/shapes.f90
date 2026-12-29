! abstract type, type-bound procedures, a list of objects of different types
module shape_mod
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type, abstract :: shape
    character(len=12) :: name = ' '
  contains
    procedure(area_of), deferred :: area
    procedure :: show
  end type shape
  abstract interface
    pure real(dp) function area_of(self)
      import :: shape, dp
      class(shape), intent(in) :: self
    end function area_of
  end interface
  type, extends(shape) :: circle
    real(dp) :: r = 1
  contains
    procedure :: area => circle_area
  end type circle
  type, extends(shape) :: polygon
    real(dp), allocatable :: x(:), y(:)
  contains
    procedure :: area => polygon_area
  end type polygon
  type :: item                             ! an element that can hold any shape
    class(shape), allocatable :: s
  end type item
contains
  subroutine show(self)
    class(shape), intent(in) :: self
    print '(a, a, f10.4)', self%name, ' area =', self%area()
  end subroutine show
  pure real(dp) function circle_area(self)
    class(circle), intent(in) :: self
    circle_area = acos(-1.0_dp) * self%r**2
  end function circle_area
  pure real(dp) function polygon_area(self)
    class(polygon), intent(in) :: self
    integer :: n
    n = size(self%x)
    polygon_area = self%x(n) * self%y(1) - self%x(1) * self%y(n)
    polygon_area = polygon_area + sum(self%x(:n-1) * self%y(2:) - self%x(2:) * self%y(:n-1))
    polygon_area = abs(polygon_area) / 2
  end function polygon_area
end module shape_mod

program shapes
  use shape_mod
  implicit none
  type(item), allocatable :: list(:)
  integer :: i, corners
  real(dp) :: total
  allocate(list(3))
  allocate(list(1)%s, source=circle('circle', 1.5_dp))
  allocate(list(2)%s, source=polygon('square', [0, 2, 2, 0] * 1.0_dp, [0, 0, 2, 2] * 1.0_dp))
  allocate(list(3)%s, source=polygon('triangle', [0, 4, 0] * 1.0_dp, [0, 0, 3] * 1.0_dp))
  total = 0
  corners = 0
  do i = 1, size(list)
    call list(i)%s%show()                  ! the type decides which area is computed
    total = total + list(i)%s%area()
    select type (s => list(i)%s)
    type is (polygon)
      corners = corners + size(s%x)
    end select
  end do
  print '(a, f10.4, a, i0)', 'total       area =', total, ', corners: ', corners
end program shapes
