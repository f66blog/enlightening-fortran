! the associate construct
module shapes21
  implicit none
  type :: vec
    real :: x = 0, y = 0
  end type vec
  type :: body
    type(vec) :: pos, vel
    character(len=8) :: name = 'none'
    integer, allocatable :: tags(:)
  end type body
contains
  function make(n) result(b)
    integer, intent(in) :: n
    type(body) :: b
    integer :: i
    b%name = 'made'
    b%tags = [(i * i, i = 1, n)]
  end function make
  function word(s) result(r)
    character(len=*), intent(in) :: s
    character(len=:), allocatable :: r
    r = '<' // trim(s) // '>'
  end function word
  subroutine move(b, dt)
    type(body), intent(inout) :: b(:)
    real, intent(in) :: dt
    integer :: i
    do i = 1, size(b)
      associate (p => b(i)%pos, v => b(i)%vel)
        p%x = p%x + dt * v%x
        p%y = p%y + dt * v%y
        if (p%x > 100) cycle
        v = vec(v%x * 0.5, -v%y)
      end associate
    end do
  end subroutine move
  integer function early(a) result(r)
    integer, intent(in) :: a(:)
    associate (big => a * 10)
      r = sum(big) + 5
      if (r > 100) return
      r = -r
    end associate
  end function early
end module shapes21

program t21
  use shapes21
  implicit none
  integer :: i, k, n, m(3, 4), a(0:5)
  integer, allocatable :: w(:)
  real :: x, y
  character(len=12) :: s, names(3)
  type(body) :: b(3), one
  integer, parameter :: table(3) = [7, 8, 9]

  ! scalars
  x = 3
  y = 4
  associate (r => sqrt(x**2 + y**2), z => x, n => 10)
    print *, r, z, n
    z = 100
    print *, r, x, n * 2
  end associate
  i = 2
  a = [0, 1, 2, 3, 4, 5]
  associate (e => a(i))
    i = 5
    e = -e
    print *, a, e
    a = a * e                                 ! e is one of the elements
    print *, a
  end associate

  ! arrays
  a = [0, 1, 2, 3, 4, 5]
  associate (all => a, part => a(1:4), odd => a(1::2), tab => table)
    print *, lbound(all, dim=1), ubound(all, dim=1), lbound(part, dim=1), ubound(part, dim=1), size(odd), tab(2)
    part(1) = 50
    odd(2) = 60
    print *, all
    all(1:4) = part                            ! overlapping
  end associate
  a = [0, 1, 2, 3, 4, 5]
  associate (part => a(0:3))
    part = part(4:1:-1)
    print *, a
  end associate
  m = reshape([(i, i = 1, 12)], [3, 4])
  associate (row => m(2, :), t => transpose(m), sub => m(1:2, 2:3))
    row = row * 100
    print *, row, sum(sub), shape(t)
    call fill(sub)
    call fill(m(:, 4))
    print '(4i5)', transpose(m)
  end associate
  associate (v => a([5, 1, 3]) + 1, e => [1, 2, 3])
    a = 0
    print *, v, e, dot_product(v, e)
  end associate
  allocate(w(3))
  w = [4, 5, 6]
  associate (q => w)
    q = q + 1
    q(2:) = q(:2)
    print *, w, size(q)
  end associate

  ! characters
  s = 'hello world'
  names = [character(len=12) :: 'ab', 'cdef', 'g']
  associate (h => s(1:5), t => s(1:3) // '!', nm => names(2), all => names, first => names(:)(1:2))
    h = 'HE'
    do i = 1, 3
      n = i
      print *, t, '|', h, '|', len(h), len(t), trim(all(i)) // first(i)
    end do
    nm = 'new'
  end associate
  print *, s, names

  ! derived types
  do i = 1, 3
    b(i) = make(i)
    b(i)%pos%x = i * 45
    b(i)%vel = vec(10.0, 1.0)
  end do
  call move(b, 1.0)
  call move(b, 1.0)
  print '(4f8.2)', (b(i)%pos, b(i)%vel, i = 1, 3)
  associate (c => b(2), xs => b%pos%x, tg => b(3)%tags, f => b(3), lit => vec(1.0, 2.0))
    c%name = 'second'
    xs = xs + 0.5
    tg(3) = 0
    c%tags = [c%tags, tg]
    print *, b(2)%name, b(2)%tags, xs, size(f%tags), f%tags(2), lit%y
    one = c
    c = b(1)
  end associate
  print *, one%name, one%tags, b(2)%name, b(2)%tags

  ! nesting, exit, cycle
  n = 0
  outer: do k = 1, 5
    associate (sq => k * k, t => k + 0)
      find: associate (lim => sq + 1, d => [sq, k])
        if (lim == 5) cycle outer
        if (lim == 17) exit outer
        if (d(1) == 1) exit find
        n = n + sum(d) + t
      end associate find
      n = n + sq
    end associate
  end do outer
  print *, n, k, early([1, 2, 3]), early([10, 20])
contains
  subroutine fill(v)
    integer, intent(inout) :: v(*)
    v(1) = -1
    v(2) = -2
  end subroutine fill
end program t21
