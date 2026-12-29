! simple procedures (Fortran 2023): no side effects and no use of outer variables.
! gfortran 13 does not know them: compare with its output after replacing simple by pure.
module numeric
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  real(dp), parameter :: pi = 3.14159265358979_dp, coeff(3) = [1.0_dp, 0.5_dp, 0.25_dp]
  integer :: counter = 0
  type :: circle
    real(dp) :: r = 1
  end type circle
contains
  simple real(dp) function area(c)               ! constants and types of the module may be used
    type(circle), intent(in) :: c
    area = pi * c%r**2
  end function area
  simple elemental real(dp) function poly(x)
    real(dp), intent(in) :: x
    integer :: i
    poly = 0
    do i = size(coeff), 1, -1
      poly = poly * x + coeff(i)
    end do
  end function poly
  recursive simple integer function gcd(a, b) result(g)
    integer, intent(in) :: a, b
    g = a
    if (b /= 0) g = gcd(b, mod(a, b))
  end function gcd
  simple subroutine normalize(v, length)
    real(dp), intent(inout) :: v(:)
    real(dp), intent(out) :: length
    real(dp) :: work(size(v))
    work = v
    length = root(sum(work * work))
    v = work / length
  contains
    simple real(dp) function root(s)
      real(dp), intent(in) :: s
      root = sqrt(s)
    end function root
  end subroutine normalize
  simple function text(i) result(r)
    integer, intent(in) :: i
    character(len=:), allocatable :: r
    character(len=12) :: buffer
    write(buffer, '(i0)') i                       ! internal files are allowed
    r = trim(buffer)
  end function text
  pure integer function next(k)                  ! pure: reading counter is allowed
    integer, intent(in) :: k
    next = gcd(k, 12) + counter
  end function next
end module numeric

program s20
  use numeric
  implicit none
  integer :: simple
  real(dp) :: v(2), l
  simple = 5                                      ! simple is not a reserved word
  counter = 100
  v = [3.0_dp, 4.0_dp]
  call normalize(v, l)
  print *, v, l
  print *, area(circle(2.0_dp)), poly([0.0_dp, 1.0_dp, 2.0_dp])
  print *, gcd(84, 36), next(18), text(42) // '!', simple
end program s20
