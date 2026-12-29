! calls by the rules of C without any DLL: every procedure is reached through its address (c_funloc, c_f_procpointer)
module c_test
  use, intrinsic :: iso_c_binding
  implicit none
  type, bind(c) :: mixed                                   ! 32 bytes
    integer(c_int) :: i
    real(c_double) :: d
    real(c_float) :: f
    character(kind=c_char) :: c(5)
  end type mixed
  type, bind(c) :: pair
    real(c_float) :: x, y
  end type pair
  type, bind(c) :: two
    character(kind=c_char) :: a, b
  end type two
  type, bind(c) :: vec
    real(c_double) :: x, y, z
  end type vec
  type, bind(c) :: outer
    character(kind=c_char) :: tag
    type(vec) :: v
    character(kind=c_char) :: last
  end type outer
  abstract interface
    function many_i(a, b, i, l, c, d, j, m, p, q, v, ch, s) bind(c) result(r)
      import :: c_double, c_float, c_int, c_long_long, c_char, pair, mixed, vec
      real(c_double), value :: a, c
      real(c_float), value :: b, d
      integer(c_int), value :: i, j
      integer(c_long_long), value :: l, m
      type(pair), value :: p
      type(mixed), value :: q
      type(vec), intent(in) :: v
      character(kind=c_char), value :: ch
      character(kind=c_char), intent(in) :: s(*)
      real(c_double) :: r
    end function many_i
    function mixed_i(k, m) bind(c) result(r)
      import :: c_int, mixed
      integer(c_int), value :: k
      type(mixed), value :: m
      type(mixed) :: r
    end function mixed_i
    function pair_i(p) bind(c) result(r)
      import :: pair
      type(pair), value :: p
      type(pair) :: r
    end function pair_i
    function two_i(p) bind(c) result(r)
      import :: two
      type(two), value :: p
      type(two) :: r
    end function two_i
    function step_i(x) bind(c) result(r)
      import :: c_int
      integer(c_int), value :: x
      integer(c_int) :: r
    end function step_i
    function half_i(x) bind(c) result(r)
      import :: c_double
      real(c_double), value :: x
      real(c_double) :: r
    end function half_i
    function float_i(x) bind(c) result(r)
      import :: c_float
      real(c_float), value :: x
      real(c_float) :: r
    end function float_i
    function long_i(x, y) bind(c) result(r)
      import :: c_long_long
      integer(c_long_long), value :: x
      integer(c_long_long), intent(in), optional :: y
      integer(c_long_long) :: r
    end function long_i
    subroutine change_i(n, x) bind(c)
      import :: c_int, c_double
      integer(c_int), value :: n
      real(c_double), intent(inout) :: x(n)
    end subroutine change_i
    function user_i(f, x) bind(c) result(r)
      import :: c_double, half_i
      procedure(half_i) :: f
      real(c_double), value :: x
      real(c_double) :: r
    end function user_i
  end interface
contains
  function many(a, b, i, l, c, d, j, m, p, q, v, ch, s) bind(c) result(r)
    real(c_double), value :: a, c
    real(c_float), value :: b, d
    integer(c_int), value :: i, j
    integer(c_long_long), value :: l, m
    type(pair), value :: p
    type(mixed), value :: q
    type(vec), intent(in) :: v
    character(kind=c_char), value :: ch
    character(kind=c_char), intent(in) :: s(*)
    real(c_double) :: r
    integer :: n
    n = 0
    do while (s(n + 1) /= c_null_char)
      n = n + 1
    end do
    print '(2f6.2,2i4,2f6.2,2i4)', a, b, i, l, c, d, j, m
    print '(2f6.2,i4,2f6.2,5(1x,a),3f6.2,1x,a,i4,20a)', p, q, v, ch, n, s(1:n)
    q%d = 0
    p%x = 0
    r = a + b + i + l + c + d + j + m + v%z
  end function many
  function change_mixed(k, m) bind(c) result(r)
    integer(c_int), value :: k
    type(mixed), value :: m
    type(mixed) :: r
    r = m
    r%i = k + m%i
    r%c(1) = 'X'
    m%d = 0
  end function change_mixed
  function swap(p) bind(c) result(r)
    type(pair), value :: p
    type(pair) :: r
    r = pair(p%y + 1, p%x + 1)
  end function swap
  function swap_two(p) bind(c) result(r)
    type(two), value :: p
    type(two) :: r
    r = two(p%b, p%a)
  end function swap_two
  function step(x) bind(c) result(r)
    integer(c_int), value :: x
    integer(c_int) :: r
    integer :: i, j, k, l
    r = x
    j = 1; k = 2; l = 3
    do i = 1, 10                                           ! variables in registers, which the caller uses, too
      j = j + k; k = k + l; l = l + i
      r = r + mod(j + k + l, 2) * 0
    end do
    r = r + 1
  end function step
  function half(x) bind(c) result(r)
    real(c_double), value :: x
    real(c_double) :: r
    real(c_double) :: a, b, c, d
    integer :: i
    a = 1; b = 2; c = 3; d = 4
    do i = 1, 10
      a = a + b; b = b + c; c = c + d
    end do
    r = x / 2 + 0 * (a + b + c + d)
  end function half
  function twice(x) bind(c) result(r)
    real(c_float), value :: x
    real(c_float) :: r
    r = 2 * x
  end function twice
  function long_sum(x, y) bind(c) result(r)
    integer(c_long_long), value :: x
    integer(c_long_long), intent(in), optional :: y
    integer(c_long_long) :: r
    r = -x
    if (present(y)) r = x + y
  end function long_sum
  subroutine change(n, x) bind(c)
    integer(c_int), value :: n
    real(c_double), intent(inout) :: x(n)
    x = 10 * x
  end subroutine change
  recursive function user(f, x) bind(c) result(r)
    procedure(half_i) :: f
    real(c_double), value :: x
    real(c_double) :: r
    procedure(user_i), pointer :: again
    r = f(x)
    if (x < 1) return
    call c_f_procpointer(c_funloc(user), again)
    r = r + again(f, x - 1)
  end function user
end module c_test
program x73
  use c_test
  implicit none
  procedure(many_i), pointer :: p_many
  procedure(mixed_i), pointer :: p_mixed
  procedure(pair_i), pointer :: p_pair
  procedure(two_i), pointer :: p_two
  procedure(step_i), pointer :: p_step
  procedure(half_i), pointer :: p_half
  procedure(float_i), pointer :: p_float
  procedure(long_i), pointer :: p_long
  procedure(change_i), pointer :: p_change
  procedure(user_i), pointer :: p_user
  type(mixed) :: m
  type(two) :: t
  type(outer), target :: o(3)
  type(outer), pointer :: po(:)
  type(c_ptr) :: ptrs(3) = c_null_ptr
  real(c_double), target :: x(6)
  real(c_double), pointer :: grid(:, :), one
  character(kind=c_char), pointer :: ch(:)
  integer :: a, b, c, d, e, f, i
  real(8) :: p, q, r, s, u
  call c_f_procpointer(c_funloc(many), p_many)
  call c_f_procpointer(c_funloc(change_mixed), p_mixed)
  call c_f_procpointer(c_funloc(swap), p_pair)
  call c_f_procpointer(c_funloc(swap_two), p_two)
  call c_f_procpointer(c_funloc(half), p_half)
  call c_f_procpointer(c_funloc(twice), p_float)
  call c_f_procpointer(c_funloc(long_sum), p_long)
  p_step => step
  p_change => change
  p_user => user
  m = mixed(3, 4.5d0, 5.5, ['a', 'b', 'c', 'd', 'e'])
  print '(f10.2)', p_many(1.0d0, 2.0, 3, 4_c_long_long, 5.0d0, 6.0, 7, 8_c_long_long, pair(1.5, 2.5), m, &
                          vec(1.0d0, 2.0d0, 3.0d0), 'q', 'Fortran' // c_null_char)
  m = p_mixed(5, m)
  print '(i4,2f6.2,5(1x,a))', m
  print '(2f6.2)', p_pair(p_pair(pair(1.0, 2.0)))
  t = p_two(two('a', 'b'))
  print '(2a)', t
  print '(i4,2f6.2)', p_step(41), p_half(5.0d0), p_float(1.25)
  print '(2i14)', p_long(5000000000_c_long_long), p_long(1_c_long_long, 5000000000_c_long_long)
  x = [1, 2, 3, 4, 5, 6]
  call p_change(3, x(1:6:2))
  print '(6f6.1)', x
  print '(f8.2)', p_user(half, 5.0d0)
  a = 1; b = 2; c = 3; d = 4; e = 5; f = 6
  p = 1; q = 2; r = 3; s = 4; u = 5
  do i = 1, 300
    a = mod(a + p_step(b) - mod(c, 5), 10007)
    b = mod(b + mod(a, 3) + p_step(i) * 2, 10007)
    c = mod(c + d - p_step(e + p_step(f)), 10007)
    d = d + 1
    e = mod(e * 3 + p_step(d), 1000)
    f = mod(f + p_step(p_step(e)), 777)
    p = mod(p + p_half(q) * r - p_half(s + p_half(u)), 1000.0d0)
    q = q * 0.9d0 + p_half(u) * 0.1d0
    r = r * 0.8d0 + s * 0.1d0
    s = s * 0.7d0 + p_half(1.0d0) + p_step(i) * 0.01d0
    u = u * 0.5d0 + p_half(q) * p_half(r + 1) * 1d-3
  end do
  print '(6i7)', a, b, c, d, e, f
  print '(5f14.6)', p, q, r, s, u
  do i = 1, 3
    o(i) = outer(achar(64 + i), vec(1.0d0 * i, 2.0d0 * i, 3.0d0), achar(96 + i))
    ptrs(i) = c_loc(o(4 - i))
  end do
  print '(4i5)', storage_size(o) / 8, storage_size(m) / 8, storage_size(t) / 8, int(c_sizeof(x))
  call c_f_pointer(ptrs(3), po, [3])
  print '(3(a,3f5.1,a))', po
  po(2)%v%y = 77
  call c_f_pointer(ptrs(2), po, [1])
  print '(f6.1,2i3)', po(1)%v%y, lbound(po), ubound(po)
  call c_f_pointer(c_loc(x), grid, [2, 3])
  print '(3f6.1)', grid(2, :), grid(1, :)
  call c_f_pointer(c_loc(grid(2, 2)), one)
  one = -1
  print '(6f6.1)', x
  call c_f_pointer(c_loc(x), ch, [c_sizeof(x)])
  print '(i4,3l2)', size(ch), c_associated(c_null_ptr), c_associated(c_loc(x), c_loc(x(1))), c_associated(c_loc(x), c_loc(x(2)))
end program x73
