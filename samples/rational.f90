! exact fractions: defined operators, assignment and a procedure as argument
module fractions
  implicit none
  private
  type, public :: frac
    integer :: num = 0, den = 1
  end type frac
  interface frac
    procedure :: reduced
  end interface frac
  interface operator(+)
    procedure :: add
  end interface operator(+)
  interface operator(-)
    procedure :: subtract, negate
  end interface operator(-)
  interface operator(*)
    procedure :: multiply
  end interface operator(*)
  interface operator(/)
    procedure :: divide
  end interface operator(/)
  interface operator(==)
    procedure :: equal
  end interface operator(==)
  interface assignment(=)
    procedure :: from_integer
  end interface assignment(=)
  abstract interface
    pure type(frac) function term(k)
      import :: frac
      integer, intent(in) :: k
    end function term
  end interface
  public :: operator(+), operator(-), operator(*), operator(/), operator(==), assignment(=)
  public :: text, term, series
contains
  elemental type(frac) function reduced(a, b) result(r)
    integer, intent(in) :: a, b
    integer :: x, y, t
    x = abs(a)
    y = abs(b)
    do while (y /= 0)
      t = mod(x, y)
      x = y
      y = t
    end do
    r%num = sign(1, b) * a / max(x, 1)
    r%den = abs(b) / max(x, 1)
  end function reduced
  elemental type(frac) function add(a, b)
    type(frac), intent(in) :: a, b
    add = frac(a%num * b%den + b%num * a%den, a%den * b%den)
  end function add
  elemental type(frac) function subtract(a, b)
    type(frac), intent(in) :: a, b
    subtract = a + (-b)
  end function subtract
  elemental type(frac) function negate(a)
    type(frac), intent(in) :: a
    negate%num = -a%num
    negate%den = a%den
  end function negate
  elemental type(frac) function multiply(a, b)
    type(frac), intent(in) :: a, b
    multiply = frac(a%num * b%num, a%den * b%den)
  end function multiply
  elemental type(frac) function divide(a, b)
    type(frac), intent(in) :: a, b
    divide = frac(a%num * b%den, a%den * b%num)
  end function divide
  elemental logical function equal(a, b)
    type(frac), intent(in) :: a, b
    equal = a%num == b%num .and. a%den == b%den
  end function equal
  elemental subroutine from_integer(a, i)
    type(frac), intent(out) :: a
    integer, intent(in) :: i
    a%num = i
    a%den = 1
  end subroutine from_integer
  pure function text(a) result(r)
    type(frac), intent(in) :: a
    character(len=:), allocatable :: r
    character(len=25) :: buffer
    if (a%den == 1) then
      write(buffer, '(i0)') a%num
    else
      write(buffer, '(i0,"/",i0)') a%num, a%den
    end if
    r = trim(buffer)
  end function text
  pure type(frac) function series(f, n) result(s)
    procedure(term) :: f
    integer, intent(in) :: n
    integer :: k
    s = 0
    do k = 1, n
      s = s + f(k)
    end do
  end function series
end module fractions

program rational
  use fractions
  implicit none
  type(frac) :: a, b, v(3)
  integer :: i
  a = frac(1, 6)
  b = frac(-3, 4)
  print '(9a)', text(a), ' and ', text(b), ': ', text(a + b), '  ', text(a - b), '  ', text(a * b)
  print '(2a)', 'quotient: ', text(a / b)
  print '(2a)', '1 + 1/2 + ... + 1/12 = ', text(series(harmonic, 12))
  print '(2a)', '1/(1*2) + ... + 1/(20*21) = ', text(series(telescope, 20))
  a = 1
  do i = 1, 10                                    ! convergents of the golden ratio
    a = frac(1, 1) + frac(1, 1) / a
  end do
  print '(2a,f10.7)', text(a), ' = ', real(a%num, kind=kind(1.0d0)) / a%den
  v = [frac(1, 2), frac(1, 3), frac(1, 6)]
  v = v * frac(2, 1)
  print '(5(a,1x),l1)', (text(v(i)), i = 1, 3), 'sum', text(v(1) + v(2) + v(3)), v(1) + v(2) + v(3) == frac(4, 2)
contains
  pure type(frac) function harmonic(k)
    integer, intent(in) :: k
    harmonic = frac(1, k)
  end function harmonic
  pure type(frac) function telescope(k)
    integer, intent(in) :: k
    telescope = frac(1, k * (k + 1))
  end function telescope
end program rational
