! m_const - values of constant expressions that m_expr leaves as they are: arrays, reductions, sections,
! string functions
!
! The parser combines constant scalars at once; other expressions become a tree. If a constant is needed
! (named constants, initial values, bounds, kinds, case), constant_value calculates the tree. The result is a
! constant node, or a named constant without a name for an array or an object.
module m_const
  use m_lex
  use m_emit
  use m_expr
  implicit none
  private
  public :: constant_value, compare_strings

  type :: list_t                           ! linked constants
    integer :: first = 0, last = 0, count = 0
  end type list_t
  integer, parameter :: ANY_KIND(22) = [I_ABS, I_MOD, I_MODULO, I_MIN, I_MAX, I_NINT, I_FLOOR, I_CEIL, I_SIGN, I_IAND, I_IOR, &
    I_IEOR, I_NOT, I_ISHFT, I_LEN, I_MERGE, I_BTEST, I_REAL, I_AIMAG, I_CONJG, I_AINT, I_ANINT]
  integer, parameter :: OF_REALS(13) = [I_SQRT, I_SIN, I_COS, I_TAN, I_ASIN, I_ACOS, I_ATAN, I_ATAN2, I_EXP, I_LOG, I_LOG10, &
    I_SINH, I_COSH]
  integer, parameter :: OF_STRINGS(9) = [I_TRIM, I_ADJUSTL, I_ADJUSTR, I_INDEX, I_SCAN, I_VERIFY, I_REPEAT, I_LEN_TRIM, I_IACHAR]

contains

  ! n itself, if it is a constant already or cannot become one
  integer function constant_value(n) result(r)
    integer, intent(in) :: n
    integer :: v
    r = n
    if (n == 0) return
    if (is_constant(n)) return
    if (.not. foldable(n)) return
    v = eval(n)
    r = mk(nd(v)%op, nd(v)%ty, nd(v)%kd)   ! not a node of the tree
    nd(r) = nd(v)
    nd(r)%next = 0
  end function constant_value

  recursive logical function foldable(n) result(r)
    integer, intent(in) :: n
    integer :: i, k
    r = .false.
    select case (nd(n)%op)
    case (N_ICON, N_RCON, N_LCON, N_SCON)
      r = .true.
    case (N_VAR)
      if (nd(n)%bind /= 0) then
        r = foldable(nd(n)%bind)
      else
        r = sy(nd(n)%sym)%cls == C_PARAM .or. sy(nd(n)%sym)%name == '(implied do)'
      end if
    case (N_ELEM, N_SECT)
      r = sy(nd(n)%sym)%cls == C_PARAM
      if (nd(n)%bind /= 0) r = foldable(nd(n)%bind)
      if (r) r = foldable_list(nd(n)%a)
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_CMP, N_AND, N_OR, N_EQV, N_NEQV, N_CAT, N_CPX, N_TRIP, N_SUBSTR)
      r = .true.
      if (nd(n)%a /= 0) r = foldable(nd(n)%a)
      if (r .and. nd(n)%b /= 0) r = foldable(nd(n)%b)
      if (r .and. nd(n)%c /= 0 .and. (nd(n)%op == N_TRIP .or. nd(n)%op == N_SUBSTR)) r = foldable(nd(n)%c)
    case (N_NEG, N_NOT, N_CVT, N_PAREN, N_SIZE, N_COMP)
      r = foldable(nd(n)%a)
    case (N_ARRC)
      r = nd(n)%b == 0                     ! no variable length
      if (r) r = foldable_list(nd(n)%a)
    case (N_IDO)
      r = foldable_list(nd(n)%a)
      if (r) r = foldable_list(nd(n)%b)
    case (N_INTR)
      k = nd(n)%ival
      r = any(ANY_KIND == k) .or. any(OF_STRINGS == k) .or. k == I_ACHAR
      if (any(OF_REALS == k) .or. k == I_TANH) r = nd(n)%ty == TY_REAL
      if (r) r = foldable_list(nd(n)%a)
    case (N_RED)
      r = nd(n)%ty /= TY_DER
      if (r) r = foldable(nd(n)%a)
      if (r .and. nd(n)%b /= 0) r = foldable(nd(n)%b)
    case (N_XFORM)
      if (nd(n)%ival == I_TRANSFER) return
      r = foldable(nd(n)%a)
      if (r .and. nd(n)%b /= 0) r = foldable(nd(n)%b)
    case (N_TRANSFER)
      i = nd(n)%a
      r = nd(i)%rank == 0 .and. any(nd(i)%ty == [TY_INT, TY_REAL, TY_LOG]) .and. nd(i)%kd == nd(n)%kd .and. &
          any(nd(n)%ty == [TY_INT, TY_REAL, TY_LOG])
      if (r) r = foldable(i)
    case (N_CALL)                          ! an intrinsic function of the library
      if (.not. any(lib_scope(1:nlibrary) == sy(nd(n)%sym)%scope)) return
      if (.not. pr(sy(nd(n)%sym)%proc)%elemental .and. sy(nd(n)%sym)%name(1:7) /= 'reshape') return
      r = .true.
      i = nd(n)%a
      do while (i /= 0 .and. r)
        if (nd(i)%op /= N_ABSENT) r = foldable(i)
        i = nd(i)%next
      end do
    case (N_STRUCT)
      r = .true.
      i = nd(n)%a
      do while (i /= 0 .and. r)
        k = nd(i)%a
        r = is_constant(k)
        if (.not. r) r = foldable(k)
        i = nd(i)%next
      end do
    end select
  end function foldable

  recursive logical function foldable_list(first) result(r)
    integer, intent(in) :: first
    integer :: i
    r = .true.
    i = first
    do while (i /= 0 .and. r)
      r = foldable(i)
      i = nd(i)%next
    end do
  end function foldable_list

  ! ---------------------------------------------------------------- lists and arrays
  subroutine append(l, n)
    type(list_t), intent(inout) :: l
    integer, intent(in) :: n
    integer :: c
    if (l%count == 10000000) call fail('this constant is too large')
    call reserve()
    nnode = nnode + 1
    c = nnode
    nd(c) = nd(n)
    nd(c)%next = 0
    if (l%last == 0) then
      l%first = c
    else
      nd(l%last)%next = c
    end if
    l%last = c
    l%count = l%count + 1
  end subroutine append

  integer function elements(c)             ! of a constant
    integer, intent(in) :: c
    elements = 1
    if (nd(c)%rank > 0) elements = product(sy(nd(c)%sym)%ext(1:nd(c)%rank))
  end function elements

  integer function extent(c, d)
    integer, intent(in) :: c, d
    extent = sy(nd(c)%sym)%ext(d)
  end function extent

  integer function item(c, e) result(r)          ! element number e, from 0, of a constant
    integer, intent(in) :: c, e
    r = c
    if (nd(c)%rank == 0) return
    r = value_at(nd(c)%sym, e)
  end function item

  integer function array_of(l, rank, ext, ty, kd, clen) result(r)
    type(list_t), intent(in) :: l
    integer, intent(in) :: rank, ext(MAXRANK), ty, kd, clen
    integer :: s, n, k, length
    logical :: together
    length = clen
    if (ty == TY_CHR .and. l%count > 0) then
      if (length < 0) length = nd(l%first)%clen
    end if
    call more_symbols()
    nsym = nsym + 1
    s = nsym
    sy(s)%name = '(constant)'
    sy(s)%scope = curscope
    sy(s)%cls = C_PARAM
    sy(s)%ty = ty
    sy(s)%kd = kd
    sy(s)%clen = max(length, 0)
    sy(s)%rank = rank
    sy(s)%ext(1:rank) = ext(1:rank)
    sy(s)%store = S_DATA
    together = ty == TY_CHR .and. l%count > 0              ! do the strings lie one after the other already?
    n = l%first
    do k = 0, l%count - 1
      if (.not. together) exit
      together = nd(n)%clen == length .and. nd(n)%ival == nd(l%first)%ival + k * length
      n = nd(n)%next
    end do
    if (together) then
      sy(s)%addr = nd(l%first)%ival
    else
      call data_align(8)
      sy(s)%addr = ndata
      n = l%first
      do k = 1, l%count
        call emit_value(s, n)
        n = nd(n)%next
      end do
    end if
    r = mk(N_VAR, ty, kd)
    nd(r)%sym = s
    nd(r)%rank = rank
    nd(r)%clen = sy(s)%clen
  end function array_of

  integer function array_like(l, x, n) result(r)           ! l in the shape of x, with the type of n
    type(list_t), intent(in) :: l
    integer, intent(in) :: x, n
    integer :: ext(MAXRANK)
    ext = sy(nd(x)%sym)%ext
    r = array_of(l, nd(x)%rank, ext, nd(n)%ty, nd(n)%kd, nd(n)%clen)
  end function array_like

  subroutine need_same_shape(x, y)
    integer, intent(in) :: x, y
    integer :: d
    if (nd(x)%rank == 0 .or. nd(y)%rank == 0) return
    do d = 1, nd(x)%rank
      if (extent(x, d) /= extent(y, d)) call fail('array shapes differ')
    end do
  end subroutine need_same_shape

  ! ---------------------------------------------------------------- the tree
  recursive integer function eval(n0) result(r)
    integer, intent(in) :: n0
    integer :: n, x, y, z, s, e
    type(list_t) :: l
    n = n0                                 ! n0 may lie in a table that moves
    r = n
    select case (nd(n)%op)
    case (N_ICON, N_RCON, N_LCON, N_SCON)
      return
    case (N_VAR)
      s = base(n)
      if (sy(s)%rank > 0 .or. sy(s)%ty == TY_DER) then
        if (nd(n)%bind == 0) return
        r = whole_node(s)
        return
      end if
      select case (sy(s)%ty)
      case (TY_INT);  r = mk_integer(sy(s)%lval, sy(s)%kd)
      case (TY_REAL); r = mk_real(sy(s)%rval, sy(s)%kd)
      case (TY_LOG);  r = mk_log(sy(s)%ival /= 0)
      case default;   r = constant_at(s, 0)
      end select
    case (N_ELEM, N_SECT)
      r = section(n)
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_CMP, N_AND, N_OR, N_EQV, N_NEQV, N_CAT, N_CPX)
      x = eval(nd(n)%a)
      y = eval(nd(n)%b)
      if (nd(x)%rank == 0 .and. nd(y)%rank == 0) then
        r = combine(n, x, y)
        return
      end if
      call need_same_shape(x, y)
      z = merge(x, y, nd(x)%rank > 0)
      do e = 0, elements(z) - 1
        call append(l, combine(n, item(x, e), item(y, e)))
      end do
      r = array_like(l, z, n)
    case (N_NEG, N_NOT, N_CVT)
      x = eval(nd(n)%a)
      if (nd(x)%rank == 0) then
        r = change(n, x)
        return
      end if
      do e = 0, elements(x) - 1
        call append(l, change(n, item(x, e)))
      end do
      r = array_like(l, x, n)
    case (N_PAREN)
      r = eval(nd(n)%a)
    case (N_COMP)
      r = part(n, eval(nd(n)%a))
    case (N_SUBSTR)
      r = part_of_strings(n)
    case (N_ARRC)
      call items(nd(n)%a, l)
      r = array_of(l, 1, two_places(l%count, 0), nd(n)%ty, nd(n)%kd, nd(n)%clen)
    case (N_INTR, N_CALL)
      r = intrinsic(n)
    case (N_RED)
      x = eval(nd(n)%a)
      y = 0
      if (nd(n)%b /= 0) y = eval(nd(n)%b)
      if (y /= 0) call need_same_shape(x, y)
      r = reduction(n, x, y, 0, 1, elements(x))
    case (N_XFORM)
      r = transformed(n)
    case (N_SIZE)
      x = eval(nd(n)%a)
      e = elements(x)
      if (nd(n)%ival > 0) e = extent(x, nd(n)%ival)
      r = mk_int(e)
    case (N_TRANSFER)
      r = bits_as(eval(nd(n)%a), nd(n)%ty, nd(n)%kd)
    case (N_STRUCT)
      r = object(n)
    end select
  end function eval

  ! the symbol of a constant; an array in an element of an array belongs to the object nd(n)%bind
  recursive integer function base(n) result(s)
    integer, intent(in) :: n
    integer :: c, x
    s = nd(n)%sym
    if (nd(n)%bind == 0) return
    c = sy(s)%comp
    x = eval(nd(n)%bind)
    x = nd(x)%sym
    s = clone_component(x, c)
  end function base

  integer function part(n, x) result(r)    ! the component n of the constant x
    integer, intent(in) :: n, x
    integer :: s, m, e, step
    type(list_t) :: l
    if (is_const(x)) then                  ! of a complex number
      r = mk_part(x, merge(0, 1, nd(n)%ival == 0))
      return
    end if
    s = nd(x)%sym
    step = type_size(sy(s)%ty, sy(s)%kd, sy(s)%clen)
    call more_symbols()
    nsym = nsym + 1
    m = nsym
    sy(m)%name = '(constant)'
    sy(m)%scope = curscope
    sy(m)%cls = C_PARAM
    sy(m)%ty = nd(n)%ty
    sy(m)%kd = nd(n)%kd
    sy(m)%clen = nd(n)%clen
    sy(m)%store = S_DATA
    do e = 0, elements(x) - 1
      sy(m)%addr = sy(s)%addr + e * step + nd(n)%ival
      call append(l, value_at(m, 0))
    end do
    r = l%first
    if (nd(x)%rank > 0) r = array_like(l, x, n)
  end function part

  integer function combine(n, x, y) result(r)              ! two scalars with the operation of n
    integer, intent(in) :: n, x, y
    select case (nd(n)%op)
    case (N_CMP)
      if (nd(x)%ty == TY_CHR) then
        r = mk_log(ordered(nd(n)%ival, compare(x, y)))
      else
        r = mk_cmp(nd(n)%ival, x, y)
      end if
    case (N_AND, N_OR, N_EQV, N_NEQV)
      r = mk_logic(nd(n)%op, x, y)
    case (N_CAT)
      r = mk_cat(x, y)
    case (N_CPX)
      r = mk_cpx(x, y)
    case default
      r = mk_bin(nd(n)%op, x, y)
    end select
  end function combine

  integer function change(n, x) result(r)
    integer, intent(in) :: n, x
    select case (nd(n)%op)
    case (N_NEG); r = mk_neg(x)
    case (N_NOT); r = mk_logic(N_NOT, x, 0)
    case default; r = convert(x, nd(n)%ty, nd(n)%kd)
    end select
  end function change

  recursive subroutine items(first, l)     ! of an array constructor
    integer, intent(in) :: first
    type(list_t), intent(inout) :: l
    integer :: i, x, e, s, a, b, c, v, cls
    i = first
    do while (i /= 0)
      if (nd(i)%op == N_IDO) then
        s = nd(i)%sym
        a = nd(i)%b
        b = nd(a)%next
        c = nd(b)%next
        a = whole_number(a)
        b = whole_number(b)
        c = merge(1, c, c == 0)
        if (nd(nd(i)%b)%next /= 0) then
          if (nd(nd(nd(i)%b)%next)%next /= 0) c = whole_number(nd(nd(nd(i)%b)%next)%next)
        end if
        if (c == 0) call fail('do step is zero')
        cls = sy(s)%cls
        sy(s)%cls = C_PARAM
        do v = a, b, c
          sy(s)%ival = v
          sy(s)%lval = v
          call items(nd(i)%a, l)
        end do
        sy(s)%cls = cls
      else
        x = eval(i)
        do e = 0, elements(x) - 1
          call append(l, item(x, e))
        end do
      end if
      i = nd(i)%next
    end do
  end subroutine items

  integer function whole_number(n)
    integer, intent(in) :: n
    integer :: x
    x = narrow(eval(n))
    if (nd(x)%op /= N_ICON) call fail('integer constant expected')
    whole_number = nd(x)%ival
  end function whole_number

  ! an element or a section of a named constant
  recursive integer function section(n) result(r)
    integer, intent(in) :: n
    integer :: s, i, d, k, x, lo, hi, st, total, e, rank, at(MAXRANK), ext(MAXRANK), many(MAXRANK), step(MAXRANK)
    integer, allocatable :: place(:, :)
    type(list_t) :: l
    s = base(n)
    allocate (place(max(1, maxval(sy(s)%ext(1:sy(s)%rank))) + longest(nd(n)%a), sy(s)%rank))
    rank = 0
    step(1) = 1
    i = nd(n)%a
    do d = 1, sy(s)%rank
      if (d > 1) step(d) = step(d-1) * sy(s)%ext(d-1)
      if (nd(i)%op == N_TRIP) then
        st = 1
        if (nd(i)%c /= 0) st = whole_number(nd(i)%c)
        if (st == 0) call fail('the step of a section is zero')
        lo = sy(s)%lb(d)
        hi = lo + sy(s)%ext(d) - 1
        if (st < 0) then
          lo = hi
          hi = sy(s)%lb(d)
        end if
        if (nd(i)%a /= 0) lo = whole_number(nd(i)%a)
        if (nd(i)%b /= 0) hi = whole_number(nd(i)%b)
        many(d) = max(0, (hi - lo + st) / st)
        do k = 1, many(d)
          place(k, d) = checked(s, d, lo + (k - 1) * st)
        end do
        rank = rank + 1
        ext(rank) = many(d)
      else
        x = eval(i)
        many(d) = elements(x)
        do k = 1, many(d)
          place(k, d) = checked(s, d, nd(narrow(item(x, k - 1)))%ival)
        end do
        if (nd(x)%rank > 0) then
          rank = rank + 1
          ext(rank) = many(d)
        end if
      end if
      i = nd(i)%next
    end do
    total = product(many(1:sy(s)%rank))
    x = mk(N_VAR, sy(s)%ty, sy(s)%kd)
    nd(x)%sym = s
    nd(x)%rank = sy(s)%rank
    at = 1
    do k = 1, total
      e = 0
      do d = 1, sy(s)%rank
        e = e + place(at(d), d) * step(d)
      end do
      call append(l, item(x, e))
      do d = 1, sy(s)%rank
        at(d) = at(d) + 1
        if (at(d) <= many(d)) exit
        at(d) = 1
      end do
    end do
    if (rank == 0) then
      r = l%first
    else
      r = array_of(l, rank, ext, sy(s)%ty, sy(s)%kd, sy(s)%clen)
    end if
  end function section

  recursive integer function longest(first) result(r)      ! of the vector subscripts
    integer, intent(in) :: first
    integer :: i
    r = 0
    i = first
    do while (i /= 0)
      if (nd(i)%rank > 0) r = max(r, elements(eval(i)))
      i = nd(i)%next
    end do
  end function longest

  integer function checked(s, d, i)        ! subscript i as a distance from the start
    integer, intent(in) :: s, d, i
    checked = i - sy(s)%lb(d)
    if (checked < 0 .or. checked >= sy(s)%ext(d)) call fail('subscript out of bounds')
  end function checked

  ! ---------------------------------------------------------------- strings
  integer function compare(x, y)           ! -1, 0, 1; the shorter one is filled with blanks
    integer, intent(in) :: x, y
    compare = compare_strings(nd(x)%ival, nd(x)%clen, nd(y)%ival, nd(y)%clen)
  end function compare

  integer function compare_strings(x, lx, y, ly) result(r)
    integer, intent(in) :: x, lx, y, ly    ! places and lengths
    integer :: k
    character(len=1) :: a, b
    r = 0
    do k = 1, max(lx, ly)
      a = ' '
      b = ' '
      if (k <= lx) a = data_char(x + k)
      if (k <= ly) b = data_char(y + k)
      if (a == b) cycle
      r = merge(-1, 1, iachar(a) < iachar(b))
      return
    end do
  end function compare_strings

  logical function ordered(k, c)
    integer, intent(in) :: k, c
    select case (k)
    case (K_EQ);  ordered = c == 0
    case (K_NE);  ordered = c /= 0
    case (K_LT);  ordered = c < 0
    case (K_LE);  ordered = c <= 0
    case (K_GT);  ordered = c > 0
    case default; ordered = c >= 0
    end select
  end function ordered

  integer function piece(x, first, length) result(r)       ! of the string x
    integer, intent(in) :: x, first, length
    r = mk(N_SCON, TY_CHR, 1)
    nd(r)%ival = nd(x)%ival + first - 1
    nd(r)%clen = length
  end function piece

  recursive integer function part_of_strings(n) result(r)
    integer, intent(in) :: n
    integer :: x, a, b, e
    type(list_t) :: l
    x = eval(nd(n)%a)
    a = whole_number(nd(n)%b)
    b = nd(x)%clen
    if (nd(n)%c /= 0) b = whole_number(nd(n)%c)
    if (b >= a .and. (a < 1 .or. b > nd(x)%clen)) call fail('substring out of bounds')
    if (b < a) a = 1
    do e = 0, elements(x) - 1
      call append(l, piece(item(x, e), a, max(0, b - a + 1)))
    end do
    r = l%first
    if (nd(x)%rank > 0) r = array_of(l, nd(x)%rank, sy(nd(x)%sym)%ext, TY_CHR, 1, max(0, b - a + 1))
  end function part_of_strings

  integer function position(id, x, y, back) result(p)      ! index, scan, verify
    integer, intent(in) :: id, x, y
    logical, intent(in) :: back
    integer :: k, i, last
    logical :: found
    last = nd(x)%clen
    if (id == I_INDEX) last = last - nd(y)%clen + 1
    p = 0
    do k = 1, last
      if (id == I_INDEX) then
        found = .true.
        do i = 1, nd(y)%clen
          if (data_char(nd(x)%ival + k + i - 1) /= data_char(nd(y)%ival + i)) found = .false.
        end do
      else
        found = .false.
        do i = 1, nd(y)%clen
          if (data_char(nd(x)%ival + k) == data_char(nd(y)%ival + i)) found = .true.
        end do
        if (id == I_VERIFY) found = .not. found
      end if
      if (.not. found) cycle
      p = k
      if (.not. back) return
    end do
  end function position

  integer function adjusted(x, left) result(r)
    integer, intent(in) :: x
    logical, intent(in) :: left
    integer :: k, n, first
    n = nd(x)%clen
    first = 1
    if (left) then
      do while (first <= n)
        if (data_char(nd(x)%ival + first) /= ' ') exit
        first = first + 1
      end do
    else
      k = trimmed(x)
      first = 1 - (n - k)
    end if
    r = mk(N_SCON, TY_CHR, 1)
    nd(r)%clen = n
    nd(r)%ival = ndata
    do k = first, first + n - 1
      if (k >= 1 .and. k <= n) then
        call data_byte(data_char(nd(x)%ival + k))
      else
        call data_byte(' ')
      end if
    end do
  end function adjusted

  ! ---------------------------------------------------------------- functions
  recursive integer function intrinsic(n) result(r)
    integer, intent(in) :: n
    integer :: a(MAXARG), b(MAXARG), na, i, k, e, z
    type(list_t) :: l
    a = 0
    na = 0
    i = nd(n)%a
    do while (i /= 0)
      if (nd(i)%op /= N_ABSENT) a(na + 1) = eval(i)
      na = na + 1
      i = nd(i)%next
    end do
    if (nd(n)%op == N_CALL) then           ! not with .and.: ifx calculates both sides, and sym has other values here
      if (sy(nd(n)%sym)%name(1:7) == 'reshape') then
        r = reshaped(n, a)
        return
      end if
    end if
    z = 0
    do k = 1, na
      if (a(k) == 0) cycle
      if (nd(a(k))%rank == 0) cycle
      if (z /= 0) call need_same_shape(z, a(k))
      z = a(k)
    end do
    if (z == 0) then
      r = apply_intrinsic(n, a, na)
      return
    end if
    do e = 0, elements(z) - 1
      b = 0
      do k = 1, na
        if (a(k) /= 0) b(k) = item(a(k), e)
      end do
      call append(l, apply_intrinsic(n, b, na))
    end do
    r = array_like(l, z, n)
  end function intrinsic

  integer function apply_intrinsic(n, a, na) result(r)     ! to constant scalars
    integer, intent(in) :: n, a(MAXARG), na
    integer :: id, x, y, k, i
    real(dp) :: v
    type(list_t) :: l
    if (nd(n)%op == N_CALL) then
      do k = 1, na
        if (a(k) /= 0) call append(l, a(k))
      end do
      r = fold_library(nd(n)%sym, l%first)
      if (r == 0) call fail("the function '" // trim(sy(nd(n)%sym)%name) // "' is not supported in constant expressions yet")
      return
    end if
    id = nd(n)%ival
    x = a(1)
    y = a(2)
    r = 0
    select case (id)
    case (I_MERGE)
      r = merge(x, y, nd(a(3))%ival /= 0)
    case (I_BTEST)
      if (nd(y)%lval < 0 .or. nd(y)%lval >= 8 * nd(x)%kd) call fail('bit number out of range')
      r = mk_log(btest(nd(x)%lval, nd(y)%ival))
    case (I_NINT, I_FLOOR, I_CEIL)
      v = nd(x)%rval
      if (id == I_NINT) then
        v = anint(v)
      else if (id == I_FLOOR) then
        if (aint(v) > v) v = v - 1
        v = aint(v)
      else
        if (aint(v) < v) v = v + 1
        v = aint(v)
      end if
      r = mk_integer(int_check(v, nd(n)%kd), nd(n)%kd)
    case (I_REAL);  r = mk_part(x, 0)
    case (I_AIMAG); r = mk_part(x, 1)
    case (I_CONJG); r = mk_cpx(nd(x)%a, mk_neg(nd(x)%b))
    case (I_LEN);   r = mk_int(nd(x)%clen)
    case (I_ACHAR)
      r = mk(N_SCON, TY_CHR, 1)
      nd(r)%ival = ndata
      nd(r)%clen = 1
      if (nd(x)%ival < 0 .or. nd(x)%ival > 255) call fail('character code out of range')
      call data_byte(achar(nd(x)%ival))
    case (I_IACHAR)
      if (nd(x)%clen /= 1) call fail('a single character is needed')
      r = mk_int(iachar(data_char(nd(x)%ival + 1)))
    case (I_LEN_TRIM); r = mk_int(trimmed(x))
    case (I_TRIM);     r = piece(x, 1, trimmed(x))
    case (I_ADJUSTL, I_ADJUSTR)
      r = adjusted(x, id == I_ADJUSTL)
    case (I_INDEX, I_SCAN, I_VERIFY)
      k = 0
      if (na > 2) k = nd(a(3))%ival
      r = mk_int(position(id, x, y, k /= 0))
    case (I_REPEAT)
      r = mk(N_SCON, TY_CHR, 1)
      nd(r)%ival = ndata
      nd(r)%clen = nd(x)%clen * max(0, nd(y)%ival)
      do k = 1, nd(y)%ival
        do i = 1, nd(x)%clen
          call data_byte(data_char(nd(x)%ival + i))
        end do
      end do
    case default
      if (nd(x)%ty == TY_CPX) then         ! abs
        v = max(abs(nd(nd(x)%a)%rval), abs(nd(nd(x)%b)%rval))
        if (v > 0) v = v * sqrt((nd(nd(x)%a)%rval / v)**2 + (nd(nd(x)%b)%rval / v)**2)
        r = mk_real(v, nd(x)%kd)
      else if (nd(x)%ty == TY_INT) then
        r = mk_integer(fold_int(id, a, na), nd(x)%kd)
      else
        r = mk_real(fold_real(id, a, na), nd(x)%kd)
      end if
    end select
  end function apply_intrinsic

  ! the reduction n of the elements first, first + step, ... of x where the mask y (or 0) is true
  integer function reduction(n, x, y, first, step, many) result(r)
    integer, intent(in) :: n, x, y, first, step, many
    integer :: id, k, e, v, pair(MAXARG), found
    logical :: better
    id = nd(n)%ival
    r = 0
    found = 0
    select case (id)
    case (I_SUM);     r = convert(mk_int(0), nd(n)%ty, nd(n)%kd)
    case (I_PRODUCT); r = convert(mk_int(1), nd(n)%ty, nd(n)%kd)
    case (I_ANY);     r = mk_log(.false.)
    case (I_ALL);     r = mk_log(.true.)
    case (I_MAXVAL, I_MINVAL)
      if (nd(n)%ty == TY_REAL) then
        r = mk_real(merge(real(huge(1.0), kind=dp), huge(1.0_dp), nd(n)%kd == 4), nd(n)%kd)
      else if (nd(n)%kd == 8) then
        r = mk_long(huge(1_i8))
      else
        r = mk_int(huge(1))
      end if
      if (id == I_MAXVAL) then
        r = mk_neg(r)
        if (nd(n)%ty == TY_INT) r = mk_bin(N_SUB, r, mk_integer(1_i8, nd(n)%kd))
      end if
    end select
    do k = 1, many
      e = first + (k - 1) * step
      if (y /= 0) then
        if (nd(item(y, e))%ival == 0) cycle
      end if
      v = item(x, e)
      select case (id)
      case (I_SUM);     r = mk_bin(N_ADD, r, v)
      case (I_PRODUCT); r = mk_bin(N_MUL, r, v)
      case (I_COUNT);   if (nd(v)%ival /= 0) found = found + 1
      case (I_ANY);     if (nd(v)%ival /= 0) r = v
      case (I_ALL);     if (nd(v)%ival == 0) r = v
      case (I_MAXVAL, I_MINVAL)
        pair = 0
        pair(1) = r
        pair(2) = v
        if (nd(v)%ty == TY_INT) then
          r = mk_integer(fold_int(merge(I_MAX, I_MIN, id == I_MAXVAL), pair, 2), nd(v)%kd)
        else
          r = mk_real(fold_real(merge(I_MAX, I_MIN, id == I_MAXVAL), pair, 2), nd(v)%kd)
        end if
      case (I_FINDLOC)
        if (nd(v)%ival == 0) cycle
        found = k
        if (nd(n)%c == 0) exit
      case (I_MAXLOC, I_MINLOC)
        better = r == 0
        if (.not. better) better = nd(mk_cmp(merge(K_GT, K_LT, id == I_MAXLOC), v, r))%ival /= 0
        if (.not. better) cycle
        r = v
        found = k
      end select
    end do
    if (id == I_COUNT .or. id == I_FINDLOC .or. id == I_MAXLOC .or. id == I_MINLOC) r = mk_int(found)
  end function reduction

  recursive integer function transformed(n) result(r)
    integer, intent(in) :: n
    integer :: id, x, y, d, k, i, j, e, before, along, behind, rank, ext(MAXRANK), v
    type(list_t) :: l
    id = nd(n)%ival
    x = eval(nd(n)%a)
    y = 0
    if (nd(n)%b /= 0) y = eval(nd(n)%b)
    rank = nd(x)%rank
    ext = sy(nd(x)%sym)%ext
    select case (id)
    case (I_TRANSPOSE)
      do i = 0, ext(1) - 1
        do j = 0, ext(2) - 1
          call append(l, item(x, i + j * ext(1)))
        end do
      end do
      ext(1:2) = ext([2, 1])
    case (I_RESHAPE)
      rank = elements(y)
      do d = 1, rank
        ext(d) = max(0, nd(narrow(item(y, d - 1)))%ival)
      end do
      if (elements(x) < product(ext(1:rank))) call fail('not enough values for this shape')
      do e = 0, product(ext(1:rank)) - 1
        call append(l, item(x, e))
      end do
    case (I_PACK)
      if (nd(y)%rank > 0) call need_same_shape(x, y)
      do e = 0, elements(x) - 1
        if (nd(item(y, e))%ival /= 0) call append(l, item(x, e))
      end do
      rank = 1
      ext(1) = l%count
    case (I_SPREAD)
      d = nd(n)%c
      along = max(0, nd(narrow(y))%ival)
      if (d < 0) then                      ! a scalar
        do e = 1, along
          call append(l, item(x, 0))
        end do
        ext(1) = along
      else
        before = product(ext(1:d-1))
        behind = product(ext(d:rank))
        do j = 0, behind - 1
          do k = 1, along
            do i = 0, before - 1
              call append(l, item(x, i + j * before))
            end do
          end do
        end do
        ext(d+1:rank+1) = ext(d:rank)
        ext(d) = along
        rank = rank + 1
      end if
    case (I_MATMUL)
      call multiply(n, x, y, l, rank, ext)
    case default                           ! reduction along dimension d
      d = nd(n)%c
      if (y /= 0) call need_same_shape(x, y)
      before = product(ext(1:d-1))
      along = ext(d)
      behind = product(ext(d+1:rank))
      do j = 0, behind - 1
        do i = 0, before - 1
          v = reduction(n, x, y, i + j * before * along, before, along)
          call append(l, v)
        end do
      end do
      ext(d:rank-1) = ext(d+1:rank)
      rank = rank - 1
    end select
    r = array_of(l, rank, ext, nd(n)%ty, nd(n)%kd, nd(x)%clen)
  end function transformed

  ! reshape(a(1), a(2), a(3) = pad, a(4) = order)
  integer function reshaped(n, a) result(r)
    integer, intent(in) :: n, a(MAXARG)
    integer :: rank, ext(MAXRANK), order(MAXRANK), at(MAXRANK), step(MAXRANK), d, e, k, given, total
    integer, allocatable :: from(:)
    type(list_t) :: l
    rank = elements(a(2))
    do d = 1, rank
      ext(d) = max(0, nd(narrow(item(a(2), d - 1)))%ival)
      order(d) = d
      if (a(4) /= 0) order(d) = nd(narrow(item(a(4), d - 1)))%ival
      if (order(d) < 1 .or. order(d) > rank) call fail("wrong argument 'order' of 'reshape'")
      if (any(order(1:d-1) == order(d))) call fail("wrong argument 'order' of 'reshape'")
    end do
    total = product(ext(1:rank))
    given = elements(a(1))
    k = 0
    if (a(3) /= 0) k = elements(a(3))
    if (given < total .and. k == 0) call fail('not enough values for this shape')
    step(1) = 1
    do d = 2, rank
      step(d) = step(d-1) * ext(d-1)
    end do
    allocate (from(0:total))               ! which value belongs to an element
    at = 0
    do e = 0, total - 1
      from(sum(at(1:rank) * step(1:rank))) = e
      do d = 1, rank
        at(order(d)) = at(order(d)) + 1
        if (at(order(d)) < ext(order(d))) exit
        at(order(d)) = 0
      end do
    end do
    do e = 0, total - 1
      if (from(e) < given) then
        call append(l, item(a(1), from(e)))
      else
        call append(l, item(a(3), mod(from(e) - given, k)))
      end if
    end do
    r = array_of(l, rank, ext, nd(n)%ty, nd(n)%kd, nd(n)%clen)
  end function reshaped

  subroutine multiply(n, x, y, l, rank, ext)
    integer, intent(in) :: n, x, y
    type(list_t), intent(inout) :: l
    integer, intent(out) :: rank, ext(MAXRANK)
    integer :: rows, many, columns, i, j, k, v
    rows = 1
    if (nd(x)%rank == 2) rows = extent(x, 1)
    many = extent(x, nd(x)%rank)
    columns = 1
    if (nd(y)%rank == 2) columns = extent(y, 2)
    if (extent(y, 1) /= many) call fail("shapes do not fit for 'matmul'")
    do j = 0, columns - 1
      do i = 0, rows - 1
        v = convert(mk_int(0), nd(n)%ty, nd(n)%kd)
        do k = 0, many - 1
          v = mk_bin(N_ADD, v, mk_bin(N_MUL, item(x, i + k * rows), item(y, k + j * many)))
        end do
        call append(l, v)
      end do
    end do
    rank = nd(n)%rank
    ext = 0
    ext(1) = merge(rows, columns, nd(x)%rank == 2)
    if (rank == 2) ext(2) = columns
  end subroutine multiply

  integer function bits_as(x, ty, kd) result(r)            ! transfer between numbers of the same size
    integer, intent(in) :: x, ty, kd
    integer(i8) :: w
    if (nd(x)%ty /= TY_REAL) then
      w = nd(x)%lval
      if (nd(x)%ty == TY_LOG) w = nd(x)%ival
    else if (kd == 8) then
      w = transfer(nd(x)%rval, w)
    else
      w = transfer(real(nd(x)%rval), 0)
    end if
    select case (ty)
    case (TY_REAL)
      if (kd == 8) r = mk_real(transfer(w, 1.0_dp), 8)
      if (kd /= 8) r = mk_real(real(transfer(int(w), 1.0), kind=dp), 4)
    case (TY_LOG)
      r = mk_log(w /= 0)
    case default
      r = mk_integer(w, kd)
    end select
  end function bits_as

  recursive integer function object(n) result(r)           ! structure constructor
    integer, intent(in) :: n
    integer :: i, v
    type(list_t) :: l
    i = nd(n)%a
    do while (i /= 0)
      v = nd(i)%a
      if (.not. is_constant(v)) v = eval(v)
      call append(l, i)
      nd(l%last)%a = v
      i = nd(i)%next
    end do
    nnode = nnode + 1
    r = nnode
    nd(r) = nd(n)
    nd(r)%a = l%first
    nd(r)%ival = 1
  end function object
end module m_const
