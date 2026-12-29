! generated: nested loops, branches, arguments, internal procedures, blocks; for variables in registers
module g
  implicit none
  type :: inner_t
    integer :: j = 0
    real(8) :: g = 0
  end type inner_t
  type :: box
    integer :: k = 1
    type(inner_t) :: in
    real(8) :: h = 0
  end type box
contains
  subroutine obj(o)
    type(box), intent(inout) :: o
    o%k = mod(o%k + o%in%j, 1009)
    o%in%j = mod(o%in%j * 3 + 1, 1009)
    o%h = o%h * 0.5d0 + o%k
    o%in%g = o%in%g * 0.25d0 + o%h
  end subroutine obj
  pure integer function cut(k)
    integer, intent(in) :: k
    cut = mod(k, 1009)
  end function cut
  pure real(8) function rcut(q)
    real(8), intent(in) :: q
    rcut = q
    if (abs(q) > 1d3) rcut = q / 1024 - int(q / 1048576)
    if (abs(rcut) > 1d6) rcut = 1
  end function rcut
  pure integer function f1(p, q)
    integer, intent(in) :: p, q
    integer :: k, t
    t = 0
    do k = 1, 3
      t = mod(t * 7 + p - q * k, 511)
    end do
    f1 = t
  end function f1
  pure real(8) function f2(p)
    real(8), intent(in) :: p
    real(8) :: t, h
    integer :: k
    t = p; h = 1
    do k = 1, 3
      h = h * 0.5d0
      t = t * 0.75d0 + h * k
    end do
    f2 = t
  end function f2
  subroutine byref(p, q)
    integer, intent(inout) :: p
    real(8), intent(inout) :: q
    p = mod(p + 1, 1009)
    q = q * 0.5d0 + p
  end subroutine byref

  subroutine work0()
  type(box) :: o, t(2)
  integer :: a, b, c, d, e, i1, i2, i3
  integer :: m(8)
  integer(8) :: l1
  real(8) :: x, y, z, w, v(8), u(5,6)
  real(4) :: r, s
  a = 1; b = 2; c = 3; d = 4; e = 5
  i1 = 0; i2 = 0; i3 = 0
  m = [3, 1, 4, 1, 5, 9, 2, 6]
  l1 = 12345
  x = 1; y = 2; z = 0.5d0; w = 3; r = 1.5; s = 2.5
  v = [1, 2, 3, 4, 5, 6, 7, 8]
  u = 0.25d0
  o = box(3, inner_t(4, 0.5d0), 1.5d0)
  t = o
    o%in%g = rcut(((v(1 + modulo(c, 8)) + o%h) + (o%in%g - w)))
    if (c >= e) then
      t(2)%k = cut((o%k + (o%in%j / 3)))
    else
      call byref(o%in%j, z)
    end if
    e = cut(((c * a) * (0 - m(1 + modulo(d, 8)))))
    if (8 <= merge(o%in%j, a, (0 + o%in%j) >= (o%in%j / 7))) then
      u(1 + modulo(e, 5), 1 + modulo(e, 6)) = rcut(v(1 + modulo(o%in%j, 8)))
      do i1 = 1, modulo((1 * c), 5)
        z = rcut(o%in%g)
        v(1 + modulo(1, 8)) = rcut(((o%h - 0.5d0) * t(1)%h))
        y = rcut(y)
      end do
      call byref(b, y)
    else
      if (x < (y + w)) then
        r = real(rcut((w + u(1 + modulo(c, 5), 1 + modulo(b, 6)))))
        a = cut(7)
      end if
      y = rcut(((o%h + w) - z))
    end if
    x = rcut(0.5d0)
    v(1 + modulo(a, 8)) = rcut(real(s, kind=8))
    call byref(d, x)
    call byref(o%k, z)
    r = real(rcut(merge(y, y, (a - o%k) == (0 - m(1 + modulo(a, 8))))))
    v(1 + modulo(a, 8)) = rcut((y - (y * u(1 + modulo(b, 5), 1 + modulo(c, 6)))))
    z = rcut(y)
  print *, 0, a, b, c, d, e, m, l1, x, y, z, w, r, s, sum(v), sum(u), o%k, o%in%j, o%h, o%in%g, t%k, t%h, t%in%j
  end subroutine work0
  subroutine work1()
  type(box) :: o, t(2)
  integer :: a, b, c, d, e, i1, i2, i3
  integer :: m(8)
  integer(8) :: l1
  real(8) :: x, y, z, w, v(8), u(5,6)
  real(4) :: r, s
  a = 1; b = 2; c = 3; d = 4; e = 5
  i1 = 0; i2 = 0; i3 = 0
  m = [3, 1, 4, 1, 5, 9, 2, 6]
  l1 = 12345
  x = 1; y = 2; z = 0.5d0; w = 3; r = 1.5; s = 2.5
  v = [1, 2, 3, 4, 5, 6, 7, 8]
  u = 0.25d0
  o = box(3, inner_t(4, 0.5d0), 1.5d0)
  t = o
    do i1 = 5, 1, -1
      if (o%h < o%h) then
        t(1)%h = rcut(sqrt(abs(0.5d0)))
      end if
      t(2)%k = cut(t(2)%k)
      o%in%j = cut(o%in%j)
    end do
    o%h = rcut(merge(merge(w, 0.5d0, (a + 5) <= (c - t(2)%k)), (w - o%in%g), int(l1 / 1000) > (a + t(2)%k)))
    if (b /= a) then
      do i1 = 1, 4, 2
        block
          integer :: q1
          q1 = ieor(m(1 + modulo(t(2)%k, 8)), a)
          q1 = cut((m(1 + modulo(c, 8)) / 3))
        end block
        t(2)%k = cut((f1(t(2)%k, i1) - i1))
      end do
      call byref(a, x)
      c = cut(modulo((b - e), 7))
    end if
    v = v * 0.5d0 + x
    do i1 = 1, 0
      call byref(t(2)%k, o%in%g)
    end do
    v(1 + modulo(o%in%j, 8)) = rcut((x - x))
    y = rcut(f2((o%h * real(r, kind=8))))
    a = cut((t(2)%k * (m(1 + modulo(e, 8)) - t(2)%k)))
  print *, 1, a, b, c, d, e, m, l1, x, y, z, w, r, s, sum(v), sum(u), o%k, o%in%j, o%h, o%in%g, t%k, t%h, t%in%j
  contains
    subroutine inner(k)
      integer, intent(in) :: k
      integer :: a
      a = k
      c = cut(b + a)
      y = rcut(x * 0.5d0 + a)
      o%h = rcut(o%h + a)
      t(2)%k = cut(o%k + 1)
    end subroutine inner
  end subroutine work1
end module g
program p
  use g
  implicit none
  type(box) :: o, t(2)
  integer :: a, b, c, d, e, i1, i2, i3
  integer :: m(8)
  integer(8) :: l1
  real(8) :: x, y, z, w, v(8), u(5,6)
  real(4) :: r, s
  a = 1; b = 2; c = 3; d = 4; e = 5
  i1 = 0; i2 = 0; i3 = 0
  m = [3, 1, 4, 1, 5, 9, 2, 6]
  l1 = 12345
  x = 1; y = 2; z = 0.5d0; w = 3; r = 1.5; s = 2.5
  v = [1, 2, 3, 4, 5, 6, 7, 8]
  u = 0.25d0
  o = box(3, inner_t(4, 0.5d0), 1.5d0)
  t = o

  v(1 + modulo(o%k, 8)) = rcut((f2(real(r, kind=8)) - 1.25d0))
  v(1 + modulo(b, 8)) = rcut(x)
  x = rcut((sqrt(abs(u(1 + modulo(4, 5), 1 + modulo(m(1 + modulo(b, 8)), 6)))) * t(1)%h))
  d = cut(c)
  z = rcut(real(s, kind=8))
  a = cut(a)
  t(2)%k = cut(modulo(e, 7))
  call byref(a, x)
  if (c == o%in%j) then
    o%in%j = cut((1 * a))
    b = cut((e / (1 + abs(modulo(t(2)%k, 9)))))
  end if
  o%in%j = cut(m(1 + modulo(b, 8)))
  t(2)%k = cut(modulo((a / 3), 10))
  y = rcut(((real(s, kind=8) + v(1 + modulo(0, 8))) - (t(1)%h + o%in%g)))
  e = cut(mod(modulo(t(2)%k, 13), 13))
  l1 = modulo(l1 * 31 + merge(o%in%j, o%k, m(1 + modulo(a, 8)) > m(1 + modulo(d, 8))), 1000003_8)
  y = rcut((f2(real(s, kind=8)) + t(1)%h))
  o%in%j = cut(c)
  do i1 = 1, modulo(int(l1 / 1000), 5)
    do i2 = 1, modulo(d, 5)
      t(2)%k = cut(t(2)%k)
      o%in%j = cut(i1)
      if (x < (o%in%g - t(1)%h)) then
        d = cut(m(1 + modulo(e, 8)))
      end if
      if (t(2)%k == c) exit
      s = real(rcut((0.5d0 * v(1 + modulo(i1, 8)))))
    end do
  end do
  print *, 9, a, b, c, d, e, m, l1, x, y, z, w, r, s, sum(v), sum(u), o%k, o%in%j, o%h, o%in%g, t%k, t%h, t%in%j
  call work0()
  call work1()
contains
  subroutine inner(k)
    integer, intent(in) :: k
    integer :: i1
    i1 = k
    o%k = cut(b + i1)
    z = rcut(w + i1)
  end subroutine inner
end program p
