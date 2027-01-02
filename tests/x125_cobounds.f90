! image dimensions like [2,*], this_image(t), image_index, lcobound, ucobound; there must be no line with "wrong"
module grid
  implicit none
contains
  subroutine fill(a, p)
    integer, intent(in) :: p
    integer, intent(inout) :: a(:)[p,*]
    integer :: me(2)
    me = this_image(a)
    a = 100 * me(1) + me(2)
    sync all
    if (a(1)[1,1] /= 101) print *, 'wrong fill', a(1)[1,1]
    sync all
  end subroutine fill
  subroutine odd(a, lo)
    integer, intent(in) :: lo
    integer, intent(in) :: a(3)[lo:lo+1,-1:*]
    integer :: s(2)
    s = this_image(a)
    if (image_index(a, s) /= this_image()) print *, 'wrong odd'
    if (a(2)[s(1),s(2)] /= a(2)) print *, 'wrong odd 2'
    if (lcobound(a, dim=1) /= lo .or. lcobound(a, dim=2) /= -1) print *, 'wrong odd 3'
  end subroutine odd
end module grid
program x125_cobounds
  use grid
  implicit none
  integer :: x(3)[2,*], y[0:*], c(3)[2,2,*]
  integer, codimension[2,*] :: u, v[*], w
  integer, allocatable :: d(:,:)[:,:], e[:,:]
  integer :: me, np, k, p, s(2)
  me = this_image(); np = num_images()
  x = me; y = me; c = me; u = 10 * me; v = 20 * me; w = 30 * me
  sync all
  do k = 1, np
    s = [1 + mod(k - 1, 2), 1 + (k - 1) / 2]
    if (image_index(x, s) /= k) print *, 'wrong 1', k
    if (x(2)[s(1),s(2)] /= k .or. y[k-1] /= k) print *, 'wrong 2', k
    if (u[s(1),s(2)] /= 10 * k .or. v[k] /= 20 * k .or. w[s(1),s(2)] /= 30 * k) print *, 'wrong 3'
    if (sum(x(:)[s(1),s(2)]) /= 3 * k) print *, 'wrong 4'
  end do
  s = this_image(x)
  if (this_image(x, dim=1) /= s(1) .or. this_image(x, dim=2) /= s(2) .or. image_index(x, s) /= me) print *, 'wrong 5'
  if (this_image(y, dim=1) /= me - 1 .or. this_image(v, dim=1) /= me) print *, 'wrong 6'
  if (image_index(x, [3, 1]) /= 0 .or. image_index(x, [1, 100]) /= 0 .or. image_index(x, [0, 1]) /= 0) print *, 'wrong 7'
  if (size(this_image(c)) /= 3 .or. image_index(c, this_image(c)) /= me) print *, 'wrong 8'
  if (me == 1) print *, lcobound(x), ucobound(x), lcobound(y, dim=1), ucobound(y, dim=1), ucobound(c, dim=3), ucobound(v)
  p = merge(2, 1, np > 1)
  do k = 1, 2
    allocate(d(2, 2)[0:p-1,*], e[p,0:*])
    s = this_image(d)
    d = me; e = me
    sync all
    if (d(1,2)[s(1),s(2)] /= me .or. d(1,1)[0,1] /= 1 .or. e[1,0] /= 1) print *, 'wrong 9'
    if (e[p,0] /= p .or. image_index(e, this_image(e)) /= me) print *, 'wrong 10'
    sync all
    deallocate(d, e)
    p = np
  end do
  sync all
  call fill(x, 2)
  call fill(x, 1)
  call fill(x, np)
  call odd(x, 5)
  call odd(x, -3)
  sync all
  if (me == np) print *, 'ok'
end program x125_cobounds
