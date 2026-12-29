! s58 - intrinsic procedures without a comparison with gfortran 13: random numbers, clocks, reduce, out_of_range
module m58
  implicit none
  private
  public :: total, longest
  interface total
    module procedure total_1
  end interface total
contains
  pure integer function add(a, b) result(c)
    integer, intent(in) :: a, b
    c = a + b
  end function add
  integer function total_1(v)
    integer, intent(in) :: v(:)
    total_1 = reduce(v, add)
  end function total_1
  pure real(8) function longest(a, b) result(c)
    real(8), intent(in) :: a, b
    c = merge(a, b, abs(a) >= abs(b))
  end function longest
end module m58

program s58
  use m58
  implicit none
  integer :: failed = 0
  call random()
  call clocks()
  call others()
  print '(a, i0)', 'failed: ', failed
contains
  subroutine check(ok, what)
    logical, intent(in) :: ok
    character(len=*), intent(in) :: what
    if (ok) return
    failed = failed + 1
    print '(2a)', 'wrong: ', what
  end subroutine check

  subroutine random()
    real(8), allocatable :: x(:), y(:,:)
    real :: s(4, 5)
    integer :: n, i, bins(10)
    integer, allocatable :: seed(:)
    allocate(x(20000), y(3, 4))
    call random_number(x)
    call check(minval(x) >= 0 .and. maxval(x) < 1, 'range')
    call check(abs(sum(x) / size(x) - 0.5d0) < 0.01d0, 'mean')
    call check(abs(sum((x - 0.5d0)**2) / size(x) * 12 - 1) < 0.03d0, 'variance')
    call check(abs(sum(x(1:size(x)-1) * x(2:)) / size(x) - 0.25d0) < 0.01d0, 'correlation')
    bins = 0
    do i = 1, size(x)
      n = int(10 * x(i)) + 1
      bins(n) = bins(n) + 1
    end do
    call check(all(abs(bins - 2000) < 250), 'distribution')
    call random_number(s)
    call random_number(y(2, :))
    call check(all(s >= 0 .and. s < 1) .and. any(s > 0.5) .and. any(s < 0.5), 'real(4)')
    call random_seed(size=n)
    allocate(seed(n))
    call random_seed(get=seed)
    call random_number(x(1:5))
    call random_seed(put=seed)
    call random_number(x(6:10))
    call check(all(abs(x(1:5) - x(6:10)) <= 0), 'get and put')
    seed = [(i, i = 1, n)]
    call random_seed(put=seed)
    seed = 0
    call random_seed(get=seed)
    call check(all(seed == [(i, i = 1, n)]), 'the seed')
    call random_init(.true., .true.)
    call random_number(x(1))
    call random_init(repeatable=.true., image_distinct=.false.)
    call random_number(x(2))
    call check(abs(x(1) - x(2)) <= 0, 'repeatable')
    call random_seed()
    call random_number(x(3))
    call random_init(.false., .false.)
    call random_number(x(4))
    call check(abs(x(1) - x(3)) > 0 .and. abs(x(3) - x(4)) > 0, 'by the clock')
  end subroutine random

  subroutine clocks()
    integer :: c, r, m
    integer(8) :: c8, r8, m8
    real(8) :: rate
    call system_clock(c, r, m)
    call check(c >= 0 .and. c <= m .and. r == 1000 .and. m == huge(m), 'system_clock 1')
    call system_clock(c8, r8, m8)
    call check(c8 >= 0 .and. c8 <= m8 .and. r8 >= 1000 .and. m8 == huge(m8), 'system_clock 2')
    call system_clock(count=c8, count_rate=rate)
    call check(abs(rate - r8) <= 0, 'system_clock 3')
    call system_clock(count_rate=r8)
    call system_clock(count_max=m, count=c)
    call system_clock(m8)
    call check(m8 >= c8 .and. r8 >= 1000 .and. m == huge(m), 'system_clock 4')
  end subroutine clocks

  subroutine others()
    integer :: v(5) = [3, 1, 4, 1, 5], a(2,3) = reshape([1, 5, 3, 7, 7, 2], [2, 3]), n
    real(8) :: x(4) = [1.0d0, -8.0d0, 3.0d0, 7.5d0]
    character(len=300) :: line
    call check(total(v) == 14, 'reduce 1')
    call check(all(reduce(a, times, dim=1) == [5, 21, 14]), 'reduce 2')
    call check(all(reduce(a, times, dim=2, mask=a > 2) == [21, 35]), 'reduce 3')
    call check(reduce(v, times, mask=v > 9, identity=1) == 1 .and. reduce(a, times) == 1470, 'reduce 4')
    call check(abs(reduce(x, longest) + 8) <= 0, 'reduce 5')
    call check(out_of_range(3.0d9, 1) .and. .not. out_of_range(-2147483648.5d0, 1), 'out_of_range 1')
    call check(out_of_range(-2147483648.5d0, 1, .true.) .and. out_of_range(1.0d300, 1.0), 'out_of_range 2')
    call check(out_of_range(3000000000_8, 1) .and. .not. out_of_range(3.0e9, 1_8), 'out_of_range 3')
    call check(all(out_of_range([1.0e10, -1.0e10, 5.0], 1) .eqv. [.true., .true., .false.]), 'out_of_range 4')
    call get_command(line, n)
    call check(n >= 0 .and. n <= 300, 'get_command')
    call check(compiler_version() /= ' ', 'compiler_version')
  end subroutine others

  pure integer function times(a, b) result(c)
    integer, intent(in) :: a, b
    c = a * b
  end function times
end program s58
