! m_generic - generic subprograms of the draft of Fortran 2028 (J3/26-007r1, 15.6.2.4)
!
! A subprogram with the prefix generic stands for one procedure for every combination of the types, kinds and
! ranks of its arguments. The specification part is read once for each of them (see contained in m_stmt): every
! list of types or ranks is a factor, and choice says which entry holds this time. Then the tokens of the
! executable part are copied without the blocks of select generic that do not belong to this combination.
! From there on it is an ordinary procedure, and its name is known to the compiler only.
submodule (m_stmt) m_generic
  use m_const, only: constant_value
  implicit none

  integer, parameter :: MAXFACTOR = 2 * MAXARG, MAXTYPES = 200
  integer :: nchoice = 0, choice(MAXFACTOR) = 0         ! those that are fixed
  integer :: nfactor = 0, ways(MAXFACTOR) = 0           ! those that were met in the specification part
  type :: some_type
    integer :: ty = 0, kd = 0, clen = 1
  end type some_type

contains

  module subroutine first_choice()
    nchoice = 0
    nfactor = 0
  end subroutine first_choice

  module subroutine start_choices()
    nfactor = 0
  end subroutine start_choices

  module logical function next_choice()    ! the next combination, the last factor changes fastest
    next_choice = .false.
    do while (nfactor > 0)
      if (choice(nfactor) < ways(nfactor)) then
        choice(nfactor) = choice(nfactor) + 1
        nchoice = nfactor
        next_choice = .true.
        return
      end if
      nfactor = nfactor - 1
    end do
  end function next_choice

  integer function chosen(n)               ! one of n possibilities
    integer, intent(in) :: n
    if (n == 0) call fail('this list is empty; there would be no procedure at all')
    if (nfactor == MAXFACTOR) call fail('too many generic arguments')
    nfactor = nfactor + 1
    ways(nfactor) = n
    if (nfactor > nchoice) then
      nchoice = nfactor
      choice(nfactor) = 1
    end if
    chosen = choice(nfactor)
  end function chosen

  logical function intrinsic_type(i)       ! does token i begin the name of an intrinsic type?
    integer, intent(in) :: i
    intrinsic_type = .false.
    if (tk_type(i) /= T_NAME) return
    intrinsic_type = any(tk_text(i) == [character(len=15) :: 'integer', 'real', 'complex', 'logical', 'character', &
      'double', 'doubleprecision'])
  end function intrinsic_type

  ! The type of a declaration in a generic subprogram, if it is written in one of the generic ways; else ip stays.
  ! generic: it is a list
  module subroutine generic_type(ty, kd, clen, generic, done)
    integer, intent(out) :: ty, kd, clen
    logical, intent(out) :: generic, done
    type(some_type) :: list(MAXTYPES)
    integer :: n, k, start, close, entries
    logical :: many, poly, strings
    integer :: lens
    ts_lens = 0
    lens = 0
    ty = TY_NONE
    kd = 4
    clen = 1
    generic = .false.
    done = .false.
    ts_class = .false.
    start = ip
    n = 0
    if (tk_text(ip+1) /= '(') return
    if (is_name('type') .or. is_name('class')) then
      poly = is_name('class')
      close = match_paren(ip + 1)
      if (tk_text(ip+2) == '*') return
      if (.not. intrinsic_type(ip + 2) .and. tk_text(ip+3) == ')') return                ! an ordinary derived type
      ip = ip + 2
      entries = 0
      do
        entries = entries + 1
        if (poly .and. intrinsic_type(ip)) call fail('class needs types that can be extended')
        call one_type(list, n, many, poly, .true.)
        if (ts_lens /= 0) lens = ts_lens     ! only * is possible
        generic = generic .or. many
        if (.not. accept(',')) exit
      end do
      if (ip /= close) call fail(', or ) expected' // found())
      ip = ip + 1
      if (entries > 1) generic = .true.
      if (.not. generic) then              ! type(integer)
        ip = start
        return
      end if
    else if (is_name('character')) then
      strings = .false.                    ! is there len=* or len=: ?
      do k = ip + 2, match_paren(ip + 1) - 1
        if ((tk_text(k) == '*' .or. tk_text(k) == ':') .and. any(tk_text(k-1) == ['(', ',', '='])) strings = .true.
      end do
      if (.not. strings) return
      call one_type(list, n, generic, .false., .false.)
      poly = .false.
    else if (intrinsic_type(ip)) then
      call one_type(list, n, generic, .false., .false.)
      poly = .false.
    else
      return
    end if
    done = .true.
    k = 1
    if (generic) k = chosen(n)
    ty = list(k)%ty
    kd = list(k)%kd
    clen = list(k)%clen
    ts_class = poly
    ts_lens = 0
    if (ty == TY_DER) then
      if (td(kd)%nlen > 0) ts_lens = lens
    end if
  end subroutine generic_type

  ! Adds the types that one entry of a list means; many: its kind is an array. checked: the length must be * or :
  subroutine one_type(list, n, many, poly, checked)
    type(some_type), intent(inout) :: list(MAXTYPES)
    integer, intent(inout) :: n
    logical, intent(out) :: many
    logical, intent(in) :: poly, checked
    type(some_type) :: t
    character(len=NAMELEN) :: nm
    integer :: kinds, k, place, m
    logical :: words, given(2)
    many = .false.
    kinds = 0
    t = some_type(ty=TY_NONE, kd=4, clen=1)
    if (tk_type(ip) /= T_NAME) call fail('type expected' // found())
    nm = get_name()
    select case (nm)
    case ('integer'); t%ty = TY_INT
    case ('real');    t%ty = TY_REAL
    case ('complex'); t%ty = TY_CPX
    case ('logical'); t%ty = TY_LOG
    case ('double', 'doubleprecision')
      if (nm == 'double') then
        if (.not. accept_name('precision')) call fail("'double precision' expected")
      end if
      t%ty = TY_REAL
      t%kd = 8
    case ('character')
      t%ty = TY_CHR
      t%kd = 1
      given = .false.
      words = .false.
      if (accept('(')) then
        place = 0
        do
          place = place + 1
          k = place
          if (tk_type(ip) == T_NAME .and. tk_text(ip+1) == '=') then
            k = 1
            if (is_name('kind')) k = 2
            if (k == 1 .and. .not. is_name('len')) call fail("'len=' or 'kind=' expected" // found())
            ip = ip + 2
            words = .true.
          else if (words) then
            call fail("'len=' or 'kind=' expected" // found())
          end if
          if (k > 2) call fail(') expected' // found())
          if (given(k)) call fail("the " // trim(merge('length', 'kind  ', k == 1)) // ' is given twice')
          given(k) = .true.
          if (k == 2) then
            kinds = kind_list()
          else if (accept('*')) then
            t%clen = -1
          else if (accept(':')) then
            t%clen = -2
          else
            call fail('the length must be * or : in a list of types')
          end if
          if (.not. accept(',')) exit
        end do
        call expect(')')
      end if
      if (.not. given(1) .and. (checked .or. nd(max(kinds, 1))%rank > 0)) &
        call fail('the length must be given as * or : in a list of types')
    case default
      k = lookup(nm)
      if (k == 0) call fail("type '" // trim(nm) // "' is not defined")
      if (sy(k)%cls /= C_TYPE) call fail("'" // trim(nm) // "' is not a type")
      t%ty = TY_DER
      if (td(sy(k)%kd)%nparam > 0 .and. is_op('(')) then
        call kinds_of_type((sy(k)%kd))
        return
      end if
      t%kd = with_parameters((sy(k)%kd))
      if (td(t%kd)%abstract .and. .not. poly) call fail("type '" // trim(nm) // "' is abstract; use class")
      if ((td(t%kd)%bindc .or. td(t%kd)%sequence) .and. poly) call fail("type '" // trim(nm) // "' cannot be extended; use type")
    end select
    if (t%ty /= TY_DER .and. t%ty /= TY_CHR .and. is_op('*')) call fail('use type(kind) instead of type*n')
    if (any(t%ty == [TY_INT, TY_REAL, TY_CPX, TY_LOG]) .and. nm(1:6) /= 'double') then
      if (accept('(')) then
        if (is_name('kind') .and. tk_text(ip+1) == '=') ip = ip + 2
        kinds = kind_list()
        call expect(')')
      end if
    end if
    if (kinds == 0) then
      call add_type()
    else if (nd(kinds)%rank == 0) then
      t%kd = nd(kinds)%ival
      call check_kind(t%ty, t%kd)
      call add_type()
    else
      many = .true.
      m = nd(kinds)%sym
      do k = 1, sy(m)%ext(1)
        t%kd = nd(narrow(constant_at(m, k - 1)))%ival
        call check_kind(t%ty, t%kd)
        call add_type()
      end do
    end if

  contains

    subroutine add_type()                  ! the same type and kind count once
      integer :: i
      do i = 1, n
        if (list(i)%ty == t%ty .and. list(i)%kd == t%kd) return
      end do
      if (n == MAXTYPES) call fail('too many types')
      n = n + 1
      list(n) = t
    end subroutine add_type

    subroutine kinds_of_type(t0)           ! type(t(k=[4, 8])): one type for each combination
      integer, intent(in) :: t0
      integer :: values(MAXPARAM), nodes(MAXPARAM), at(MAXPARAM), size(MAXPARAM), j, np, lens
      logical :: given(MAXPARAM)
      values = td(t0)%pval
      given = td(t0)%pgiven
      call parameter_values(t0, values, given, .true., nodes)
      lens = ts_lens
      np = td(t0)%nparam
      size = 1
      do j = 1, np
        if (nodes(j) == 0) cycle
        many = .true.
        nodes(j) = constant_value(nodes(j))
        if (.not. is_constant(nodes(j))) call fail('the values must be constant')
        size(j) = sy(nd(nodes(j))%sym)%ext(1)
      end do
      at = 1
      do
        if (any(size(1:np) == 0)) exit
        do j = 1, np
          if (nodes(j) /= 0) values(j) = nd(narrow(constant_at(nd(nodes(j))%sym, at(j) - 1)))%ival
        end do
        t%kd = instance(t0, values, given)
        if (td(t%kd)%abstract .and. .not. poly) call fail("type '" // trim(td(t%kd)%name) // "' is abstract; use class")
        if (td(t%kd)%sequence .and. poly) call fail("type '" // trim(td(t%kd)%name) // "' cannot be extended; use type")
        call add_type()
        do j = np, 1, -1                   ! the last one changes fastest
          at(j) = at(j) + 1
          if (at(j) <= size(j)) exit
          at(j) = 1
        end do
        if (j == 0) exit
      end do
      ts_lens = lens
    end subroutine kinds_of_type
  end subroutine one_type

  integer function kind_list() result(n)   ! a constant integer or an array of them
    n = folded(expr())
    if (nd(n)%ty /= TY_INT .or. nd(n)%rank > 1) call fail('the kind must be an integer or an array with one dimension')
    if (nd(n)%rank == 1) n = constant_value(n)
    if (.not. is_constant(n)) call fail('the kind must be a constant expression')
    if (nd(n)%rank == 0) n = narrow(n)
  end function kind_list

  ! rank ( 0, 2:4 ): ip is behind the parenthesis. generic: a range or several values
  subroutine rank_list(set, most, generic)
    integer, intent(in) :: most
    logical, intent(out) :: set(0:), generic
    integer :: a, b
    set = .false.
    generic = .false.
    do
      a = const_int('the rank')
      b = a
      if (accept(':')) then
        b = const_int('the rank')
        generic = .true.
      end if
      if (a < 0 .or. b < 0) call fail('a rank cannot be negative')
      if (max(a, b) > most) call fail('the rank is too large; the maximum is ' // digits(MAXRANK))
      if (a <= b) set(a:min(b, ubound(set, dim=1))) = .true.
      if (.not. accept(',')) exit
      generic = .true.
    end do
    call expect(')')
  end subroutine rank_list

  function digits(k) result(r)
    integer, intent(in) :: k
    character(len=:), allocatable :: r
    character(len=12) :: s
    write (s, '(i0)') k
    r = trim(s)
  end function digits

  ! the attribute rank(...) of a declaration
  module subroutine rank_clause(t, generic)
    type(symbol), intent(out) :: t
    logical, intent(out) :: generic
    logical :: set(0:MAXRANK)
    integer :: r, k
    call expect('(')
    call rank_list(set, MAXRANK, generic)
    if (generic) then
      if (.not. in_generic()) call fail('several ranks are only possible for an argument of a generic procedure')
      k = chosen(count(set))
      r = -1
      do while (k > 0)
        r = r + 1
        if (set(r)) k = k - 1
      end do
    else
      r = 0
      do while (.not. set(r))
        r = r + 1
      end do
    end if
    t%rank = r
    if (r == 0) return
    t%deferred = .true.
    t%constshape = .false.
  end subroutine rank_clause

  module logical function in_generic()     ! the specification part of a generic subprogram?
    in_generic = .false.
    if (sc(curscope)%kind == SC_PROC) in_generic = pr(sc(curscope)%proc)%generic
  end function in_generic

  ! which of them is p?
  module subroutine say_version(p)
    integer, intent(in) :: p
    integer :: i, s
    character(len=20) :: w
    context = "in the version of '" // trim(pr(p)%name) // "' for"
    if (.not. any(sy(pr(p)%arg(1:pr(p)%nargs))%typegen .or. sy(pr(p)%arg(1:pr(p)%nargs))%rankgen)) then
      context = "in '" // trim(pr(p)%name) // "'"
      return
    end if
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      if (.not. (sy(s)%typegen .or. sy(s)%rankgen)) cycle
      if (len_trim(context) > len(context) - 2 * NAMELEN) exit
      if (tail(context) /= 'for') context = trim(context) // ','
      context = trim(context) // ' ' // trim(sy(s)%name) // ':'
      if (sy(s)%typegen) then
        select case (sy(s)%ty)
        case (TY_INT);  w = 'integer(' // digits(sy(s)%kd) // ')'
        case (TY_REAL); w = 'real(' // digits(sy(s)%kd) // ')'
        case (TY_CPX);  w = 'complex(' // digits(sy(s)%kd) // ')'
        case (TY_LOG);  w = 'logical'
        case (TY_CHR);  w = 'character'
        case default;   w = td(sy(s)%kd)%name
        end select
        context = trim(context) // ' ' // w
      end if
      if (sy(s)%rankgen) context = trim(context) // ' rank ' // digits(sy(s)%rank)
    end do
  end subroutine say_version

  function tail(s) result(r)               ! the last three characters
    character(len=*), intent(in) :: s
    character(len=3) :: r
    r = s(max(1, len_trim(s) - 2):)
  end function tail

  ! ip is at the first executable statement of the version p: a copy of the rest becomes its body
  module subroutine copy_specific(p)
    integer, intent(in) :: p
    integer :: from, to, line
    from = ip
    line = tk_line(ip)
    call skip_proc()
    to = ip
    call add_token(T_EOS, ' ', line)
    pr(p)%body = ntok + 1
    call copy_statements(p, from, to - 1)
    ip = pr(p)%body
  end subroutine copy_specific

  integer function end_of(i) result(e)     ! the end of the statement at token i
    integer, intent(in) :: i
    e = i
    do while (tk_type(e) /= T_EOS)
      if (tk_type(e) == T_EOF) call fail("'end select' is missing")
      e = e + 1
    end do
  end function end_of

  integer function behind_name(i) result(k)                ! name : statement
    integer, intent(in) :: i
    k = i
    if (tk_type(i) == T_NAME .and. tk_type(i+1) == T_OP) then
      if (tk_text(i+1) == ':') k = i + 2
    end if
  end function behind_name

  logical function selects(i)              ! select case, type, rank or generic; i is behind the name
    integer, intent(in) :: i
    selects = .false.
    if (tk_type(i) /= T_NAME .or. tk_type(i+1) == T_EOS) return
    if (tk_text(i) == 'selectcase' .and. tk_text(i+1) == '(') selects = is_statement(i + 1)
    if (tk_text(i) /= 'select' .or. tk_type(i+1) /= T_NAME) return
    selects = any(tk_text(i+1) == [character(len=7) :: 'case', 'type', 'rank', 'generic'])
  end function selects

  logical function is_statement(i)         ! the parenthesis at i ends the statement
    integer, intent(in) :: i
    is_statement = tk_type(match_paren(i) + 1) == T_EOS
  end function is_statement

  recursive subroutine copy_statements(p, from, to)
    integer, intent(in) :: p, from, to
    integer :: i, k, e
    i = from
    do while (i <= to)
      k = behind_name(i)
      if (tk_text(k) == 'select' .and. tk_text(k+1) == 'generic' .and. tk_type(k+1) == T_NAME) then
        call select_generic(p, i, k, e)
      else
        e = end_of(i)
        do k = i, e
          call copy_token(k)
        end do
      end if
      i = e + 1
    end do
  end subroutine copy_statements

  ! [name :] select generic rank|type (argument) at token i; k: behind the name; e: the end of the construct
  recursive subroutine select_generic(p, i, k, e)
    integer, intent(in) :: p, i, k
    integer, intent(out) :: e
    integer :: s, j, m, depth, first, last, first_other, last_other, line, n, seen, q
    logical :: ranks, set(0:15), generic, hit, other, many, open_hit, open_other
    type(some_type) :: list(MAXTYPES), old(MAXTYPES)
    character(len=NAMELEN) :: name
    line = tk_line(i)
    name = ' '
    if (k > i) name = tk_text(i)
    ip = k + 2
    ranks = is_name('rank')
    if (.not. ranks .and. .not. is_name('type')) call fail("'select generic type' or 'select generic rank' expected" // found())
    ip = ip + 1
    call expect('(')
    s = 0
    if (tk_type(ip) == T_NAME .and. tk_text(ip+1) == ')') s = find_in(tk_text(ip), pr(p)%scope)
    if (s /= 0) then
      if (sy(s)%value > 0) s = sy(s)%value ! an argument with the attribute value
      if (.not. merge(sy(s)%rankgen, sy(s)%typegen, ranks)) s = 0
    end if
    if (s == 0 .and. ranks) call fail('the name of an argument with several ranks expected' // found())
    if (s == 0) call fail('the name of an argument with several types expected' // found())
    ip = ip + 2
    call expect_eos()
    first = 0
    last = -1
    first_other = 0
    last_other = -1
    open_hit = .false.
    open_other = .false.
    other = .false.
    seen = 0
    depth = 0
    j = ip
    do
      e = end_of(j)
      if (tk_text(j) == 'endselect' .or. (tk_text(j) == 'end' .and. tk_text(j+1) == 'select')) then
        if (depth == 0) exit
        depth = depth - 1
      else if (selects(behind_name(j))) then
        depth = depth + 1
      else if (depth == 0 .and. guard(j)) then
        if (open_hit) last = j - 1
        if (open_other) last_other = j - 1
        open_hit = .false.
        open_other = .false.
        ip = j + 1
        if (.not. ranks) ip = j + 2        ! declared type ...
        if (accept_name('default')) then
          if (other) call fail('there is more than one default block')
          other = .true.
          open_other = .true.
          first_other = e + 1
          last_other = e
        else
          if (.not. ranks) then
            if (.not. accept_name('is')) call fail("'is' or 'default' expected" // found())
          end if
          call expect('(')
          if (ranks) then
            call rank_list(set, 15, generic)
            hit = set(sy(s)%rank)
          else
            m = ip
            n = 0
            call one_type(list, n, many, .false., .false.)      ! no abstract type
            if (many) then
              ip = m
              call fail('one type and one kind expected here')
            end if
            if (list(1)%ty == TY_CHR .and. list(1)%clen /= -1) then
              ip = m
              call fail('the length must be * here')
            end if
            do q = 1, seen
              if (old(q)%ty == list(1)%ty .and. old(q)%kd == list(1)%kd) then
                ip = m
                call fail('there is already a block for this type')
              end if
            end do
            if (seen == MAXTYPES) call fail('too many blocks')
            seen = seen + 1
            old(seen) = list(1)
            call expect(')')
            hit = list(1)%ty == sy(s)%ty .and. list(1)%kd == sy(s)%kd
          end if
          if (hit) then
            if (first /= 0) then
              ip = j
              call fail('there is already a block for rank ' // digits(sy(s)%rank))
            end if
            open_hit = .true.
            first = e + 1
            last = e
          end if
        end if
        call block_name()
        call expect_eos()
      else if (depth == 0 .and. j == ip) then
        if (first == 0 .and. seen == 0 .and. .not. other .and. .not. any_guard(j)) then
          if (ranks) call fail("'rank (...)' or 'rank default' expected" // found())
          call fail("'declared type is (...)' or 'declared type default' expected" // found())
        end if
      end if
      j = e + 1
    end do
    if (open_hit) last = j - 1
    if (open_other) last_other = j - 1
    ip = j + 1
    if (tk_text(j) == 'end') ip = ip + 1
    call block_name()
    if (name /= ' ' .and. tk_text(ip-1) /= name) call fail("the name '" // trim(name) // "' expected")
    call expect_eos()
    if (first == 0) then
      first = first_other
      last = last_other
    end if
    if (name /= ' ') then                  ! exit name must remain possible
      call copy_token(i)
      call add_token(T_OP, ':', line)
      call add_token(T_NAME, 'block', line)
      call add_token(T_EOS, ' ', line)
    end if
    if (first > 0) call copy_statements(p, first, last)
    if (name /= ' ') then
      line = tk_line(j)
      call add_token(T_NAME, 'end', line)
      call add_token(T_NAME, 'block', line)
      call add_token(T_NAME, name, line)
      call add_token(T_EOS, ' ', line)
    end if

  contains

    logical function guard(j)              ! rank (..), rank default, declared type ..
      integer, intent(in) :: j
      integer :: c
      guard = .false.
      if (tk_type(j) /= T_NAME) return
      if (.not. ranks) then
        guard = tk_text(j) == 'declared' .and. tk_type(j+1) == T_NAME .and. tk_text(j+1) == 'type'
        return
      end if
      if (tk_text(j) /= 'rank') return
      if (tk_type(j+1) == T_NAME) guard = tk_text(j+1) == 'default'
      if (tk_text(j+1) /= '(') return
      c = match_paren(j + 1) + 1
      guard = tk_type(c) == T_EOS .or. tk_type(c) == T_NAME
    end function guard

    logical function any_guard(j)          ! was there a block before, although none that is needed?
      integer, intent(in) :: j
      integer :: a
      any_guard = .false.
      a = end_of(k) + 1
      do while (a < j)
        if (guard(a)) any_guard = .true.
        a = end_of(a) + 1
      end do
    end function any_guard

    subroutine block_name()
      if (tk_type(ip) /= T_NAME) return
      if (name == ' ') call fail('this construct has no name' // found())
      if (tk_text(ip) /= name) call fail("name does not match '" // trim(name) // "'")
      ip = ip + 1
    end subroutine block_name
  end subroutine select_generic
end submodule m_generic
