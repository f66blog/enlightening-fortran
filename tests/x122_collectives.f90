! co_sum, co_max, co_min, co_broadcast; the output depends on the number of images and, in the last digits of the last line, on ENFOR_SEED
program x122_collectives
  implicit none
  integer :: me, np, i, k(3), m(2,2), big(3000)
  integer(8) :: l
  real :: r
  real(8) :: d(2,2,2), x
  complex(8) :: z
  logical :: f
  character(len=6) :: name, list(2)
  integer :: c(4)[*]
  me = this_image(); np = num_images()
  k = [me, 10 * me, -me]
  call co_sum(k)
  if (any3(k, [1, 10, -1] * np * (np + 1) / 2)) print *, 'wrong 1', k
  k = [me, 10 * me, -me]
  call co_max(k)
  if (any3(k, [np, 10 * np, -1])) print *, 'wrong 2', k
  k = [me, 10 * me, -me]
  call co_min(k, result_image=np)
  if (me == np) print *, 'min', k
  m = me
  call co_sum(m, 1)
  if (me == 1) print *, 'matrix', m
  l = 10_8**12 * me
  call co_sum(l)
  if (l /= 10_8**12 * (np * (np + 1) / 2)) print *, 'wrong 3', l
  r = me * 0.5
  call co_max(r)
  if (r /= np * 0.5) print *, 'wrong 4'
  d = me
  call co_sum(d)
  if (abs(sum(d) - 4 * np * (np + 1)) > 1d-12) print *, 'wrong 5'
  z = cmplx(me, 1, kind=8)
  call co_sum(z)
  if (me == np) print *, 'z', z
  big = [(i * me, i = 1, 3000)]
  call co_sum(big)
  if (count(big /= [(i * (np * (np + 1) / 2), i = 1, 3000)]) > 0) print *, 'wrong 6'
  f = me == np
  call co_broadcast(f, np)
  if (.not. f) print *, 'wrong 7'
  name = 'image' // achar(48 + me)
  list = name
  call co_broadcast(name, source_image=np)
  call co_broadcast(list, 1)
  if (me == 1) print *, name, list
  c = me
  sync all
  call co_sum(c)
  sync all
  if (me == 1) print *, c(:)[np]
  x = 1d0 / (me * 3)
  call co_sum(x)
  if (me == 1) print '(f22.18)', x
contains
  logical function any3(a, b)
    integer, intent(in) :: a(3), b(3)
    any3 = count(a /= b) > 0
  end function any3
end program x122_collectives
