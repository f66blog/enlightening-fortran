! constant expressions: arrays, sections, reductions, functions, objects
module mk
  implicit none
  type p2
    integer :: x = 1, y = 2
  end type
  type u
    character(len=6) :: s(2) = ['alp', 'bet']
    integer :: k(2,2) = reshape([1,2,3,4], [2,2])
    type(p2) :: a(2) = [p2(5,6), p2(7,8)]
    type(p2) :: b(3) = p2(9)
    real :: r(3) = 2*[1,2,3]
    character(len=2) :: c = 'xyz'(2:3)
    logical :: q(4) = [.true., .false., .true., .true.] .neqv. .true.
  end type
  integer, private :: i, j, k
  integer, parameter :: ar(0:4) = [(i*i, i=0,4)]
  integer, parameter :: rev(5) = ar(4:0:-1), odd(2) = ar([1,3]), two(2,3) = reshape(ar, [2,3], pad=[77])
  integer, parameter :: tw(3,2) = transpose(two), col(2) = two(:,2), row(3) = two(2,:), el = two(2,3), n1 = size(two(:,1:2))
  integer, parameter :: mm(2,2) = matmul(two, tw), dv = dot_product(row, [1,2,3])
  integer, parameter :: sd1(3) = sum(two, dim=1), sd2(2) = sum(two, dim=2), pr = product(ar(1:)), cnt = count(ar > 3), &
    mx = maxval(ar)
  integer, parameter :: mn(2) = minval(two, dim=2), ml(1) = maxloc(ar), ml2 = minloc(ar, dim=1), pk(3) = pack(ar, ar > 1)
  integer, parameter :: sp(2,5) = spread(ar, dim=1, ncopies=2), sq(3) = spread(4, dim=1, ncopies=3), fl = findloc(ar, 9, dim=1)
  logical, parameter :: an = any(ar == 9), al = all(ar >= 0), bt(5) = btest(ar, 0)
  character(len=*), parameter :: names(3) = [character(len=5) :: 'one', 'two', 'three'], nn = names(3)(2:4), bang(3) = names // '!'
  integer, parameter :: lt(3) = len_trim(names), ix = index(nn, 're'), vf = verify('  a', ' ') 
  integer, parameter :: sc = scan('hello', 'lo', back=.true.)
  character(len=*), parameter :: tr = trim(names(1)) // '|', aj = adjustr(names(1)), rp = repeat('ab', 3)
  integer, parameter :: mg(5) = merge(ar, -ar, ar > 3), sh(2) = shape(two), ub = ubound(two, dim=2), lb = lbound(ar, dim=1), si &
    = size(ar)
  real, parameter :: rt(3) = sqrt(real(ar(1:3))), fr = sum(rt), pi = 4 * atan(1.0), mxr = maxval(rt) 
  real, parameter :: hy(2) = hypot([3., 5.], [4., 12.])
  complex, parameter :: z(2) = [(1., 2.), (3., 4.)], zc(2) = conjg(z), zs = sum(z)
  real, parameter :: zr(2) = real(z), zi(2) = aimag(z)
  real(8), parameter :: d(2) = [1.5d0, 2.5d0], e(2) = d**2 + 1
  integer, parameter :: fx(3) = floor([1.5, -1.5, 2.0]), nx(2) = nint([2.5, -2.5]), cx(2) = ceiling([1.2, -1.2])
  integer, parameter :: ti = transfer(1.0, 1), ab(2) = abs([-1, 2]), md(3) = mod([7,8,9], 4), ia(3) = iachar(['a','b','c'])
  character, parameter :: ch(3) = achar([65, 66, 67])
  integer(8), parameter :: big(2) = 2_8**[40, 50], sg = sum(big)
  type(p2), parameter :: tp(2) = [p2(1,2), p2(3,4)], t1 = tp(2), t0(0) = [p2 ::]
  integer :: v(3) = ar(1:3), w(maxval(ar)), m2(2,2) = mm
  integer, parameter :: nest(4) = [((j*k, j=1,2), k=1,2)], ord(2,3) = reshape([1,2,3,4,5,6], [2,3], order=[2,1])
  integer, parameter :: im = maxval([(sum(ar(0:i)), i=0,4)])
  integer(kind=maxval([4,8])) :: long
  character(len=sum([1,2,3])) :: six
end module
program p
  use mk
  implicit none
  type(u) :: o
  integer :: s
  print *, o
  print *, rev; print *, odd; print *, two; print *, tw; print *, col, row, el, n1
  print *, mm, dv; print *, sd1, sd2, pr, cnt, mx; print *, mn, ml, ml2, pk
  print *, sp, sq, fl; print *, an, al, bt; print *, names, nn, bang; print *, lt, ix, vf, sc
  print *, tr, aj, rp; print *, mg, sh, ub, lb, si; print *, rt, fr, pi, mxr, hy
  print *, z, zc, zs, zr, zi; print *, d, e; print *, fx, nx, cx; print *, ti, ab, md, ia, ch
  print *, big, sg; print *, tp, t1, size(t0); print *, v, size(w), m2; print *, nest, ord, im
  print *, kind(long), len(six)
  s = 25
  select case (s)
  case (sum([1,2])); print *, 'three'
  case (maxval(ar)+1:minval([30,40])); print *, 'range'
  end select
end program
