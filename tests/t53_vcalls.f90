! loops and array assignments with functions and conditions, done for several elements at once
module m_vcalls
  implicit none
  private
  public :: f, clip, wave, opt, first, table_at, poly, gain, nearby, calls, noted, safe
  real(8) :: gain = 0.25d0
  real(8) :: table(20) = 1.5d0
  integer :: calls = 0
  type :: poly
    real(8) :: a = 1, b = 0.5d0, c = 0.125d0
  contains
    procedure :: at
  end type poly
contains
  elemental real(8) function f(x, y) result(r)
    real(8), intent(in) :: x, y
    real(8) :: t
    t = x * x + y
    r = t * gain + square(t - 1)
  end function f
  elemental real(8) function square(x)
    real(8), intent(in) :: x
    square = x * x
  end function square
  elemental real(8) function clip(x, lo, hi) result(r)
    real(8), intent(in) :: x, lo, hi
    r = x
    if (x < lo) then
      r = lo
      return
    end if
    if (x > hi) r = hi
  end function clip
  elemental real(4) function wave(x) result(r)
    real(4), intent(in) :: x
    if (x < 0.25) then
      r = 4 * x
    else if (x <= 0.5) then
      r = 1
    else
      r = 2 * (1 - x)
      if (r < 0.125 .and. .not. (x > 0.96 .or. x == 0.75)) r = 0.125
    end if
  end function wave
  elemental real(8) function opt(x, s)
    real(8), intent(in) :: x
    real(8), intent(in), optional :: s
    opt = x
    if (.not. present(s)) return
    opt = x * s
  end function opt
  elemental real(8) function first(a, b, c) result(r)      ! returns in nested constructs
    real(8), intent(in) :: a, b, c
    r = -1
    if (a > 0) then
      if (b > 0) then
        r = a + b
        if (c > 0) return
        r = r + 100
      else if (c < 0) then
        r = c
        return
      end if
      r = r * 2
    else if (b >= c) then
      return
    end if
    r = r + 1000
  end function first
  elemental real(8) function safe(x)                       ! the branches only make sense where they are used
    real(8), intent(in) :: x
    if (x > 0) then
      safe = 1 / sqrt(x)
    else if (x == 0) then
      safe = 0
    else
      safe = sqrt(-x)
    end if
  end function safe
  pure real(8) function table_at(i)
    integer, intent(in) :: i
    table_at = table(i)
  end function table_at
  pure real(8) function at(self, x)
    class(poly), intent(in) :: self
    real(8), intent(in) :: x
    at = self%a + x * (self%b + x * self%c)
  end function at
  pure real(8) function nearby(u, i)
    real(8), intent(in) :: u(:)
    integer, intent(in) :: i
    nearby = 0.5d0 * (u(i - 1) + u(i + 1))
  end function nearby
  real(8) function noted(x)                                ! with a side effect
    real(8), intent(in) :: x
    calls = calls + 1
    noted = x + calls
  end function noted
end module m_vcalls
program t53
  use m_vcalls
  implicit none
  integer :: n
  do n = 0, 11
    call loops(n)
  end do
  call arrays()
  call conditions()
  call order()
contains
  subroutine loops(n)
    integer, intent(in) :: n
    real(8) :: a(20), b(20), c(20), s
    type(poly) :: p
    integer :: i
    do i = 1, 20
      a(i) = 0.375d0 * i - 3
      b(i) = 1 / real(i, kind=8)
    end do
    c = -1
    s = 7
    p%c = 0.3d0
    do i = 1, n
      c(i) = f(a(i), b(i)) + a(i)
    end do
    do i = 1, n
      s = p%at(a(i) - b(i))
      c(i + 1) = s * table_at(i + 2) + c(i + 1)
    end do
    do i = 2, n - 1
      b(i) = nearby(a, i) + clip(c(i), -2.0d0, 2.0d0)
    end do
    do concurrent (i = 1:n)
      c(20 - i) = opt(c(20 - i)) + opt(a(i), 0.5d0)
    end do
    print '(i3,es24.16)', n, s
    print '(5es24.16)', b, c
  end subroutine loops
  subroutine arrays()
    real(8) :: a(9), b(9, 3), s
    real(8), allocatable :: c(:)
    real(4) :: w(13)
    integer :: i
    a = [(0.5d0 * i, i = 1, 9)]
    s = 0.25d0
    c = f(a, s) + a
    print '(5es24.16)', c
    b(:, 1) = f(a(9:1:-1), c)
    b(:, 2:) = 1
    b(2:8, 2) = f(b(1:7, 1), b(3:9, 1)) * s
    b(2:, 3) = f(b(:8, 3), a(2:))
    print '(5es24.16)', b
    a(2:) = f(a(:8), s)                    ! the old elements
    a(:8) = opt(a(2:)) + opt(a(:8), s)
    print '(5es24.16)', a
    w = [(0.0833 * i, i = 0, 12)]
    print '(5es16.8)', wave(w) + w
    w(::2) = wave(w(::2))
    print '(5es16.8)', w
    c = clip(c, 1.0d0, 3.0d0)
    print '(5es24.16)', c, sum(clip(a, s, 2 * s))
  end subroutine arrays
  subroutine conditions()
    real(8) :: a(11), b(11), c(11), d(4), s, big
    integer :: i, k
    do i = 1, 11
      a(i) = mod(i * 7, 11) * 0.25d0 - 1
      b(i) = mod(i * 5, 7) - 3
      c(i) = mod(i * 3, 5) - 2
    end do
    print '(5es24.16)', first(a, b, c), safe(a + 0.25d0)
    do i = 1, 11
      s = a(i) - c(i)
      if (s < 0) s = -s
      if (s > 1.5d0) then
        c(i) = c(i) * 0.75d0
      else if (.not. b(i) /= 0) then
        b(i) = merge(opt(b(i)), opt(b(i), 0.5d0), b(i) < 0.25d0) + 0.125d0
      else
        a(i) = first(s, b(i), c(i))
      end if
    end do
    print '(5es24.16)', a, b, c, s
    d = 0
    do i = 1, 11                           ! d(5) and so on do not exist
      if (a(i) > 1.0d10) d(i) = a(i)
    end do
    do i = 1, 4
      if (a(i) > 0) then
        d(i) = sqrt(a(i))
      else
        d(i) = -1
      end if
    end do
    print '(5es24.16)', d
    big = -10                              ! needs the value of the turn before
    do i = 1, 11
      if (b(i) > big) big = b(i)
    end do
    do k = 1, 3
      if (k == 2) cycle
      do i = 1, 11
        if (b(i) == c(i)) exit
        a(i) = a(i) + k
      end do
    end do
    print '(5es24.16)', big, a
  end subroutine conditions
  subroutine order()
    real(8) :: a(12), b(12)
    integer :: i
    a = 1
    b = 2
    do i = 2, 12                           ! one after the other
      a(i) = f(a(i - 1), 0.5d0) * 0.25d0
    end do
    do i = 1, 10
      b(i) = noted(b(i + 1))
    end do
    do i = 1, 9
      a(i + 3) = clip(a(i), 0.1d0, 0.9d0) + a(i + 3)
    end do
    print '(5es24.16)', a, b
    print *, calls
  end subroutine order
end program t53
