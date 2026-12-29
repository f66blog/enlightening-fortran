! situations in which several elements at once must not change the result: order of uses and assignments,
! functions in conditions, dead branches with loops, absent and unallocated variables, side effects
module m1
  implicit none
contains
  real(8) function f(x, w) result(r)
    real(8), intent(in) :: x
    real(8), intent(in), optional :: w
    integer :: k
    r = x + 1
    if (present(w)) then
      do k = 1, 3
        r = r + w
      end do
    end if
  end function f
end module m1
module m2
  implicit none
  real(8) :: last = 0
contains
  impure elemental real(8) function f(x) result(r)
    real(8), intent(in) :: x
    last = x
    r = x + 1
  end function f
end module m2
module m3
  implicit none
contains
  subroutine s(y, a, w)
    real(8), intent(inout) :: y(:)
    real(8), intent(in) :: a(:)
    real(8), intent(in), optional :: w
    integer :: i
    do i = 1, size(y)
      y(i) = a(i)
      if (a(i) > 100) y(i) = w*a(i)
    end do
  end subroutine
end module m3
module m4
  implicit none
  real(8) :: g = 10
contains
  real(8) function h(x) result(r)
    real(8), intent(in) :: x
    r = x + g
  end function h
  real(8) function f(x, w) result(r)
    real(8), intent(in) :: x
    real(8), intent(in), optional :: w
    r = 5
    if (present(w)) then
      r = w
    else if (h(x) > 3) then
      r = 1
    end if
  end function f
end module m4
module m5
  implicit none
  real(8) :: a(9)
contains
  real(8) function g(i) result(r)
    integer, intent(in) :: i
    r = a(i+1)
  end function g
end module m5
module m6
  implicit none
  type t
    real(8) :: a(4) = 1
  end type
contains
  elemental real(8) function f(x, y) result(r)
    type(t), intent(in) :: x
    real(8), intent(in) :: y
    r = x%a(1) + y
  end function f
end module m6
module m7
  implicit none
contains
  pure real(8) function add(s, x) result(r)
    real(8), intent(in) :: s, x
    r = s + x
  end function
end module m7
module m7b
  implicit none
  real(8) :: st = 1
contains
  real(8) function step(x) result(r)
    real(8), intent(in) :: x
    r = st*0.5d0 + x
  end function
end module m7b
module m8
  implicit none
contains
  subroutine never(y, a)
    real(8), intent(inout) :: y(:)
    real(8), intent(in) :: a(:)
    real(8), allocatable :: loc(:)
    integer :: i
    do i = 1, size(y)
      y(i) = a(i)
      if (a(i) > 100.0d0) y(i) = loc(i)
    end do
    print *, 'never allocated ok'
  end subroutine
  subroutine dirty(k)
    integer, intent(in) :: k
    integer(8) :: z(400)
    z = k
    if (sum(z) > 0) print *, z(3)
  end subroutine
end module m8
program t54
  implicit none
  call case1()
  call case2()
  call case3()
  call case4()
  call case5()
  call case6()
  call case7()
  call case7b()
  call case8()
contains
  subroutine case1()
    use m1
    implicit none
    real(8) :: a(9), b(9), c(9), d(9)
    integer :: i
    b = 1; c = 1; d = 0
    do i = 1, 9
      a(i) = f(b(i))
    end do
    do i = 2, 9
      c(i) = c(i-1) + b(i)
    end do
    do i = 2, 9
      d(i) = c(i) + c(i-1) + b(i)
    end do
    print '(9f6.1)', a, c, d
  end subroutine case1
  subroutine case2()
    use m2
    implicit none
    real(8) :: a(8), b(8)
    b = 5
    a = f(b)
    print '(f6.1)', last
  end subroutine case2
  subroutine case3()
    use m3
    implicit none
    real(8) :: y(8), a(8)
    a = 1.5d0
    call s(y, a)
    print '(8f5.1)', y
  end subroutine case3
  subroutine case4()
    use m4
    implicit none
    real(8) :: a(8), b(8)
    integer :: i
    b = [(i*1.0d0, i=1,8)]
    do i = 1, 8
      a(i) = f(b(i))
      g = -b(i)*b(i)
    end do
    print '(8f5.1)', a
  end subroutine case4
  subroutine case5()
    use m5
    implicit none
    real(8) :: b(8), c(8)
    integer :: i
    a = 1
    b = [-1, 1, -1, 1, -1, 1, -1, 1]
    do i = 1, 8
      c(i) = a(i)
      if (b(i) > 0) then
        a(i) = -1
      else if (g(i) > 0) then
        c(i) = 7
      end if
    end do
    print '(8f5.1)', c
  end subroutine case5
  subroutine case6()
    use m6
    implicit none
    type(t) :: x
    real(8) :: b(4) = [1, 2, 3, 4]
    x%a = f(x, b)
    print '(4f6.1)', x%a
  end subroutine case6
  subroutine case7()
    use m7
    implicit none
    real(8) :: a(9), b(9), s
    integer :: i
    a = [(i*0.5d0, i=1,9)]
    s = 0
    do i = 1, 9
      s = add(s, a(i))
      b(i) = s
    end do
    print '(9f8.2)', b
  end subroutine case7
  subroutine case7b()
    use m7b
    implicit none
    real(8) :: a(8), b(8)
    integer :: i
    a = 1
    do i = 1, 8
      st = step(a(i))
      b(i) = st
    end do
    print '(8f7.3)', b
  end subroutine case7b
  subroutine case8()
    use m8
    implicit none
    real(8) :: y(20), a(20)
    a = 1.5d0
    call dirty(-1000)
    call never(y, a)
  end subroutine case8
end program t54
