! x113_ieee.f90 - ieee_is_nan and ieee_is_finite on the CPU and in do concurrent, with every option; without -fast also
! x /= x, x - x == 0 and so on (they need a GPU that can preserve NaN and infinity). enfor -gpu-always x113_ieee.f90
! Some drivers calculate 0 * (1 / 0) as 1 and 0.0 - x as -x, although they must not (Intel Iris Xe, 32.0.101.7095, for
! Windows): this gives a note, but no error. With -fast all drivers may do that, and 0 / 0 may be 1
module tests
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, is_finite => ieee_is_finite
  implicit none
  integer, parameter :: nv = 13, nform = 19, many = 40
  ! the values: 0/0  0*inf  sqrt(-1)  inf-(big+big)  inf  -inf  big*big  -0  0  1  -big  tiny  inf-inf
  logical, parameter :: nan(nv) = [.true., .true., .true., .true., .false., .false., .false., .false., .false., .false., &
    .false., .false., .true.]
  logical, parameter :: finite(nv) = [.false., .false., .false., .false., .false., .false., .false., .true., .true., .true., &
    .true., .true., .false.]
  integer :: bad = 0
  logical :: simplified = .false.
contains
  pure real function made(how, zero, one, big) result(x)   ! calculates the value
    integer, intent(in) :: how
    real, intent(in) :: zero, one, big
    select case (how)
    case (1)
      x = zero / zero
    case (2)
      x = zero * (one / zero)
    case (3)
      x = sqrt(-one)
    case (4)
      x = one / zero - (big + big)
    case (5)
      x = one / zero
    case (6)
      x = -one / zero
    case (7)
      x = big * big
    case (8)
      x = -zero
    case (9)
      x = zero
    case (10)
      x = one
    case (11)
      x = -big
    case (12)
      x = 1.2e-38 * one
    case default
      x = big * big
      x = x - x
    end select
  end function made

  pure logical function form(k, x, zero, inf) result(r)    ! 1, 2: always right
    integer, intent(in) :: k
    real, intent(in) :: x, zero, inf
    r = .false.
    select case (k)
    case (1)
      r = ieee_is_nan(x)
    case (2)
      r = is_finite(x)
    case (3)
      r = x /= x
    case (4)
      r = .not. x == x
    case (5)
      if (x /= x) r = .true.
    case (6)
      r = abs(x) > huge(x)
    case (7)
      r = .not. abs(x) <= huge(x)
    case (8)
      r = abs(x) == inf
    case (9)
      r = x - x == 0
    case (10)
      r = x - x /= x - x
    case (11)
      r = zero * x == 0
    case (12)
      r = 0.0 * x /= 0.0 * x
    case (13)
      r = ieee_is_nan(x - x)
    case (14)
      r = ieee_is_nan(0.0 * x)
    case (15)
      r = is_finite(x + 0.0) .neqv. is_finite(x * 1.0)
    case (16)
      r = ieee_is_nan((x + x) - x)
    case (17)
      r = transfer(x + 0.0, 0) == transfer(-0.0, 0)
    case (18)
      r = transfer(0.0 - x, 0) == transfer(-0.0, 0)
    case (19)
      r = x < 0 .or. x >= 0
    end select
  end function form

  pure logical function right(k, v)
    integer, intent(in) :: k, v
    select case (k)
    case (1, 3, 4, 5)
      right = nan(v)
    case (2, 9, 11)
      right = finite(v)
    case (6, 8)
      right = .not. finite(v) .and. .not. nan(v)
    case (7, 10, 12, 13, 14, 16)
      right = .not. finite(v)
    case (19)
      right = .not. nan(v)
    case default
      right = .false.
    end select
  end function right

  subroutine compare(text, r, n, fast)
    character(len=*), intent(in) :: text
    logical, intent(in) :: r(:, :, :)
    integer, intent(in) :: n                               ! so many forms must be right
    logical, intent(in) :: fast
    logical :: there
    integer :: k, v
    there = text == 'calculated there'
    do k = 1, n
      do v = 1, nv
        if (k == 16 .and. v == 11) cycle                   ! big + big is infinite, but nothing is NaN here
        if (all(r(k, v, :) .eqv. right(k, v))) cycle
        if (there .and. fast .and. (v <= 2 .or. v == 13)) cycle              ! 0/0 may be 1, x - x may be 0
        if (there .and. v == 2 .or. text /= 'ordinary loop' .and. k == 18 .and. v == 9) then
          simplified = .true.
          cycle
        end if
        bad = bad + 1
        write (*, '(2a,i0,a,i0)') text, ': form ', k, ' value ', v
      end do
    end do
  end subroutine compare
end module tests

program x113
  use, intrinsic :: iso_fortran_env, only: compiler_options
  use tests
  implicit none
  real, allocatable :: x(:, :), num(:), z(:)
  logical, allocatable :: r(:, :, :), l(:)
  real(8), allocatable :: d(:)
  real :: inf
  integer :: k, v, c, n
  logical :: fast
  fast = index(compiler_options(), '-fast') > 0
  n = merge(2, nform, fast)
  allocate (x(nv, many), num(3), r(nform, nv, many))
  num = [0.0, 1.0, 3.0e38]
  do v = 1, nv
    x(v, :) = made(v, num(1), num(2), num(3))
  end do
  inf = x(5, 1)
  do c = 1, many
    do v = 1, nv
      do k = 1, nform
        r(k, v, c) = form(k, x(v, c), num(1), inf)
      end do
    end do
  end do
  call compare('ordinary loop', r, nform, fast)
  do concurrent (k = 1:nform, v = 1:nv, c = 1:many)
    r(k, v, c) = form(k, x(v, c), num(1), inf)
  end do
  call compare('from an array', r, n, fast)
  do concurrent (k = 1:nform, v = 1:nv, c = 1:many)
    r(k, v, c) = form(k, made(v, num(1), num(2), num(3)), num(1), inf)
  end do
  call compare('calculated there', r, n, fast)
  ! --- whole arrays, real(8), long enough for vectors
  allocate (z(1000), l(1000), d(1000))
  do k = 1, 1000
    z(k) = x(1 + mod(k, nv), 1)
    d(k) = z(k)
  end do
  l = ieee_is_nan(z)
  if (any(l .neqv. [(nan(1 + mod(k, nv)), k = 1, 1000)])) call wrong('array, real(4)')
  l = is_finite(z)
  if (any(l .neqv. [(finite(1 + mod(k, nv)), k = 1, 1000)])) call wrong('finite, array, real(4)')
  l = ieee_is_nan(d)
  if (any(l .neqv. [(nan(1 + mod(k, nv)), k = 1, 1000)])) call wrong('array, real(8)')
  l = is_finite(d)
  if (any(l .neqv. [(finite(1 + mod(k, nv)), k = 1, 1000)])) call wrong('finite, array, real(8)')
  if (.not. is_finite(huge(1.0d0)) .or. ieee_is_nan(huge(1.0d0))) call wrong('huge')
  if (count(ieee_is_nan(z)) /= count(ieee_is_nan(d))) call wrong('count')
  where (.not. is_finite(z)) z = 0
  if (.not. all(is_finite(z)) .or. any(ieee_is_nan(z))) call wrong('where')
  do concurrent (k = 1:1000)                               ! real(8): the CPU
    l(k) = ieee_is_nan(d(k)) .or. .not. is_finite(d(k))
  end do
  if (any(l .neqv. [(.not. finite(1 + mod(k, nv)), k = 1, 1000)])) call wrong('loop, real(8)')
  call all_names()
  if (simplified) write (*, '(a)') 'note: this driver calculates 0 * (1 / 0) as 1 or 0.0 - x as -x'
  if (bad == 0) write (*, '(a)') 'all ok'
  if (bad > 0) error stop 1
contains
  subroutine wrong(text)
    character(len=*), intent(in) :: text
    bad = bad + 1
    write (*, '(2a)') 'wrong: ', text
  end subroutine wrong

  subroutine all_names()                                   ! without only
    use ieee_arithmetic
    if (.not. ieee_is_finite(1.0) .or. ieee_is_nan(1.0)) call wrong('constants')
  end subroutine all_names
end program x113
