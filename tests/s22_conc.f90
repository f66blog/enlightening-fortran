! do concurrent with locality (Fortran 2018) and reduce (Fortran 2023), and associate names for
! function results of variable length. gfortran 13 fails on both, so the program checks itself.
module m22
  implicit none
  type :: bag
    integer, allocatable :: it(:)
    character(len=:), allocatable :: tag
  end type bag
contains
  function word(s) result(r)
    character(len=*), intent(in) :: s
    character(len=:), allocatable :: r
    r = '<' // trim(s) // '>'
  end function word
  function make(n) result(b)
    integer, intent(in) :: n
    type(bag) :: b
    integer :: i
    b%it = [(i * i, i = 1, n)]
    b%tag = repeat('t', n)
  end function make
  simple integer function twice(k)
    integer, intent(in) :: k
    twice = 2 * k
  end function twice
  integer function leave(n) result(r)
    integer, intent(in) :: n
    integer :: i
    r = 0
    do i = 1, n
      associate (w => word(repeat('a', i)), b => make(i))
        if (len(w) == 6) cycle
        r = r + len(w) + b%it(i)
        if (i == 5) return
      end associate
    end do
  end function leave
end module m22

program s22
  use m22
  implicit none
  integer :: i, j, n, s, t, a(10), m(3, 4), bad, tmp, w(3)
  logical :: seen
  bad = 0
  n = 10
  do concurrent (integer :: i = 1:n) shared(a)
    a(i) = twice(i)
  end do
  call check(all(a == [(2 * i, i = 1, 10)]), 1)

  ! locality: the outer variables keep their values
  t = 77
  tmp = 5
  w = [1, 2, 3]
  i = -3
  do concurrent (i = 1:n) default(none) shared(a) local(t) local_init(tmp, w)
    t = a(i) + tmp
    tmp = tmp + 1
    w(1) = w(1) + 1
    a(i) = t * w(1) + w(3)
  end do
  call check(all(a == [((2 * i + 5) * 2 + 3, i = 1, 10)]), 2)
  call check(t == 77 .and. tmp == 5 .and. all(w == [1, 2, 3]) .and. i == -3, 3)

  s = 0
  t = -huge(1)
  do concurrent (i = 1:n, mod(i, 2) == 0) reduce(+: s) reduce(max: t)
    s = s + i
    t = max(t, mod(i * 7, 10))
  end do
  call check(s == 30 .and. t == 8, 4)

  ! the mask is evaluated before the first iteration
  a = [1, 0, 0, 0, 1, 0, 0, 0, 0, 1]
  do concurrent (i = 2:n, a(i-1) == 1)
    a(i) = 1
  end do
  call check(all(a == [1, 1, 0, 0, 1, 1, 0, 0, 0, 1]), 5)

  ! cycle, inner loops, inner constructs
  m = 0
  do concurrent (i = 1:3, j = 4:1:-1)
    if (i == j) cycle
    m(i, j) = 1
    do t = 1, 5
      if (t == i) exit
      m(i, j) = m(i, j) + 10
    end do
  end do
  call check(all(m == reshape([0, 11, 21, 1, 0, 21, 1, 11, 0, 1, 11, 21], [3, 4])), 6)
  seen = .false.
  rows: do concurrent (integer :: r = 1:3)
    do concurrent (integer :: c = 1:4) local(tmp)
      tmp = r * 10 + c
      block
        integer :: k
        k = tmp + 1
        if (k > 33) cycle
        m(r, c) = k
      end block
    end do
  end do rows
  call check(all(m(3, :) == [32, 33, 0, 21]) .and. m(2, 4) == 25, 7)
  do concurrent (i = 5:1)
    seen = .true.
  end do
  do concurrent (i = 1:3, .false.)
    seen = .true.
  end do
  call check(.not. seen, 8)

  associate (u => word('abc'), b => make(4), v => trim(word('x')) // '!')
    do i = 1, 3
      if (word('zz') == u) seen = .true.
    end do
    call check(u == '<abc>' .and. len(u) == 5 .and. size(b%it) == 4 .and. b%tag == 'tttt' .and. v == '<x>!', 9)
  end associate
  call check(.not. seen .and. leave(5) == 58 .and. leave(3) == 26, 10)

  ! both sides through different names; an expression keeps its value
  a = [(i, i = 1, 10)]
  associate (part => a(1:4), sum1 => a + 1)
    a(2:5) = part
    call check(all(a == [1, 1, 2, 3, 4, 6, 7, 8, 9, 10]) .and. sum1(5) == 6, 11)
    part(2:) = a(1:3)
    call check(all(part == [1, 1, 1, 2]), 12)
  end associate
  m = reshape([(i, i = 1, 12)], [3, 4])
  associate (tr => transpose(m), row => m(2, :))
    row = row * 100
    call check(tr(1, 2) == 2 .and. m(2, 1) == 200, 13)
  end associate
  if (bad == 0) print *, 'all ok'
contains
  subroutine check(ok, k)
    logical, intent(in) :: ok
    integer, intent(in) :: k
    if (ok) return
    bad = bad + 1
    print *, 'wrong:', k
  end subroutine check
end program s22
