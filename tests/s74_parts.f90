! components of temporary arrays: vector subscripts, results of functions, constructors
module m
  implicit none
  type :: p_t
    integer :: n = 1
    real :: x = 2
  end type p_t
  type :: s_t
    character(len=5) :: name = 'none'
    integer :: rank = 0
    type(p_t) :: p
    integer, allocatable :: list(:)
  end type s_t
contains
  function some(n) result(r)
    integer, intent(in) :: n
    type(s_t), allocatable :: r(:)
    integer :: i
    allocate(r(n))
    do i = 1, n
      r(i)%rank = 10 * i
      r(i)%p%x = 0.5 * i
      r(i)%name = 'n' // achar(48 + i)
      r(i)%list = [i, i]
    end do
  end function some
  function fixed(k) result(r)
    integer, intent(in) :: k
    type(p_t) :: r(2, 3)
    r%n = k
    r(2, 3)%x = k
  end function fixed
end module m
program s74_parts
  use m
  implicit none
  type(s_t), allocatable :: sy(:)
  type(p_t) :: g(4, 5)
  integer :: r(8) = [3, 6, 7, 9, 10, 12, 1, 2], i, j, n, k(8)
  sy = some(50)
  do i = 1, 50
    sy(i)%rank = i
    sy(i)%p%n = 100 + i
  end do
  do j = 1, 5
    do i = 1, 4
      g(i, j) = p_t(i, 10 * j)
    end do
  end do
  n = 5
  do i = 1, 3                                ! more often: errors in the management of memory show up later
    print '(8i4)', sy(r)%rank
    print '(8i4)', sy(r(1:n))%p%n
    print '(8a6)', sy(r(n:1:-1))%name
    k = sy(r)%rank
    k(1:n) = k(1:n) + sy(r(1:n))%p%n
    print '(8i4)', k
    print '(4i4)', sum(sy(r)%rank), count(sy(r(1:min(n, 8)))%rank > 6), count(sy(r(1:0))%rank == 0), maxval(sy(r)%p%n)
    print '(5f6.1)', g([4, 1], [2, 5, 3])%x
    print '(5i4)', g(2:3, [2, 5, 3])%n, sum(g([1, 1, 2], 1)%n)
    n = n - 1
  end do
  associate (f => some(4))
    print '(4i4,4f6.1)', f%rank, f%p%x
  end associate
  print '(6f6.1)', reshape(fixed_x(7), [6])
contains
  function fixed_x(k) result(x)
    integer, intent(in) :: k
    real :: x(2, 3)
    type(p_t) :: t(2, 3)
    t = fixed(k)
    x = t%x + t%n
  end function fixed_x
end program s74_parts
