! m_io - input/output statements
module m_io
  use m_lex
  use m_x86
  use m_expr
  use m_gen
  implicit none
  private
  public :: print_stmt, transfer_stmt, file_stmt, do_control, int_expr

  logical :: reading = .false.             ! direction of the statement being translated

  ! specifiers; the slot numbers are those of rt/io.asm
  integer, parameter :: V_INT = 1, V_STR = 2, V_INTVAR = 3, V_LOGVAR = 4, V_STRVAR = 5
  type :: spec_t
    character(len=9) :: name
    integer :: slot, val                   ! val: kind of value
    character(len=6) :: stmts              ! w(rite) r(ead) o(pen) c(lose) i(nquire) p(osition)
  end type spec_t
  integer, parameter :: S_UNIT = 0, S_INT = 1, S_INTN = 2, S_FMT = 3, S_STAT = 4, S_MSG = 5, S_ADV = 6, S_LIST = 26
  type(spec_t), parameter :: specs(32) = [ &
    spec_t('unit', 0, V_INT, 'wrocip'), spec_t('iostat', 4, V_INTVAR, 'wrocip'), &
    spec_t('iomsg', 5, V_STRVAR, 'wrocip'), spec_t('fmt', 3, V_STR, 'wr'), &
    spec_t('advance', 6, V_STR, 'wr'), spec_t('rec', 8, V_INT, 'wr'), spec_t('pos', 9, V_INT, 'wr'), &
    spec_t('size', 7, V_INTVAR, 'r'), spec_t('file', 10, V_STR, 'oi'), spec_t('status', 11, V_STR, 'oc'), &
    spec_t('action', 12, V_STR, 'o'), spec_t('access', 13, V_STR, 'o'), spec_t('form', 14, V_STR, 'o'), &
    spec_t('position', 15, V_STR, 'o'), spec_t('recl', 16, V_INT, 'o'), &
    spec_t('newunit', 17, V_INTVAR, 'o'), spec_t('exist', 18, V_LOGVAR, 'i'), &
    spec_t('opened', 19, V_LOGVAR, 'i'), spec_t('number', 20, V_INTVAR, 'i'), &
    spec_t('named', 21, V_LOGVAR, 'i'), spec_t('name', 22, V_STRVAR, 'i'), &
    spec_t('size', 23, V_INTVAR, 'i'), spec_t('pos', 24, V_INTVAR, 'i'), &
    spec_t('nextrec', 25, V_INTVAR, 'i'), spec_t('recl', 27, V_INTVAR, 'i'), &
    spec_t('action', 12, V_STRVAR, 'i'), spec_t('access', 13, V_STRVAR, 'i'), &
    spec_t('form', 14, V_STRVAR, 'i'), &
    spec_t('err', -1, 0, 'wrocip'), spec_t('end', -1, 0, 'r'), spec_t('eor', -1, 0, 'r'), &
    spec_t('nml', -2, 0, 'wr')]

contains

  subroutine set_spec(slot)                ! value in eax (and edx)
    integer, intent(in) :: slot
    call load_imm(ECX, slot)
    call callrt(RT_IOSET)
  end subroutine set_spec

  subroutine no_pure()                     ! external files in a pure procedure
    if (in_pure()) call fail('a pure procedure can only read and write internal files')
  end subroutine no_pure

  subroutine new_statement()
    call load_imm(ECX, mod(check_line, LINEBASE))
    call callrt(RT_IONEW)
  end subroutine new_statement

  subroutine go(op)
    integer, intent(in) :: op
    call load_imm(ECX, op)
    call callrt(RT_IOGO)
  end subroutine go

  ! print fmt [, items]
  subroutine print_stmt()
    integer :: n
    reading = .false.
    call no_pure()
    if (accept('*')) then
      call callrt(RT_PBEGIN)
    else
      call new_statement()
      call load_imm(EAX, 6)
      call set_spec(S_UNIT)
      n = expr()
      call format_value(n)
      call go(0)
    end if
    if (accept(',')) call item_list(0)
    call callrt(RT_PEND)
  end subroutine print_stmt

  ! write (...) items, read (...) items, read fmt [, items]; ip is behind the keyword
  subroutine transfer_stmt(input)
    logical, intent(in) :: input
    integer :: n
    logical :: seen(0:31)
    reading = input
    call new_statement()
    if (input .and. .not. is_op('(')) then
      call no_pure()
      call load_imm(EAX, 5)
      call set_spec(S_UNIT)
      if (accept('*')) then
        call set_spec(S_LIST)
      else
        n = expr()
        call format_value(n)
      end if
      call go(1)
      if (accept(',')) call item_list(0)
      call callrt(RT_PEND)
      return
    end if
    if (input) then
      call spec_list('r', seen)
    else
      call spec_list('w', seen)
    end if
    if (.not. seen(S_UNIT) .and. .not. seen(S_INT)) call fail('unit missing')
    if (seen(S_UNIT)) call no_pure()
    if (seen(S_INT) .and. .not. seen(S_FMT) .and. .not. seen(S_LIST)) &
      call fail('internal files need a format')
    if (seen(S_ADV) .and. .not. seen(S_FMT)) call fail('advance= needs a format')
    if (seen(S_ADV) .and. seen(S_INT)) call fail('advance= is not possible for internal files')
    if (seen(S_ADV) .and. conc_depth > 0) call fail('advance= is not allowed inside do concurrent')
    if (input) then
      call go(1)
    else
      call go(0)
    end if
    if (tk_type(ip) /= T_EOS) call item_list(0)
    call callrt(RT_PEND)
    reading = .false.
  end subroutine transfer_stmt

  ! open, close, inquire, and the statements that position a file
  subroutine file_stmt(name)
    character(len=*), intent(in) :: name
    character(len=9), parameter :: names(7) = [character(len=9) :: 'open', 'close', 'inquire', &
      'rewind', 'backspace', 'endfile', 'flush']
    integer :: n, k
    logical :: seen(0:31)
    call no_pure()
    k = findloc(names, name, dim=1)
    call new_statement()
    if (k > 3 .and. .not. is_op('(')) then
      n = int_expr()
      call gen_int(n)
      call set_spec(S_UNIT)
    else
      if (k > 3) then
        call spec_list('p', seen)
      else
        call spec_list(name(1:1), seen)
      end if
      if (k == 1) then
        if (seen(0) .eqv. seen(17)) call fail('open needs either a unit number or newunit=')
      else if (k == 3) then
        if (seen(0) .eqv. seen(10)) call fail('inquire needs either a unit number or file=')
      else if (.not. seen(0)) then
        call fail('unit missing')
      end if
    end if
    call go(k + 1)
  end subroutine file_stmt

  subroutine spec_list(stmt, seen)
    character(len=1), intent(in) :: stmt
    logical, intent(out) :: seen(0:31)
    integer :: k, count, slot, n
    character(len=NAMELEN) :: nm
    seen = .false.
    count = 0
    call expect('(')
    do
      count = count + 1
      if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=') then
        nm = tk_text(ip)
        do k = 1, size(specs)
          if (specs(k)%name == nm .and. index(specs(k)%stmts, stmt) > 0) exit
        end do
        if (k > size(specs)) call fail("specifier '" // trim(nm) // "=' is not supported in this statement")
        if (specs(k)%slot == -1) &
          call fail("'" // trim(nm) // "=' needs a statement label; use iostat= instead")
        if (specs(k)%slot == -2) call fail('namelist is not supported')
        ip = ip + 2
        count = 3
      else if (count == 1) then
        k = 1
      else if (count == 2 .and. (stmt == 'w' .or. stmt == 'r')) then
        k = 4
      else
        call fail('keyword= expected' // found())
      end if
      slot = specs(k)%slot
      if (seen(slot)) call fail("'" // trim(specs(k)%name) // "' is given twice")
      seen(slot) = .true.
      if (slot == S_UNIT .and. is_op('*')) then
        ip = ip + 1
        if (stmt /= 'w' .and. stmt /= 'r') call fail('a unit number is required here')
        call load_imm(EAX, merge(5, 6, stmt == 'r'))
        call set_spec(S_UNIT)
      else if (slot == S_FMT .and. is_op('*')) then
        ip = ip + 1
        seen(S_FMT) = .false.
        if (seen(S_LIST)) call fail("'fmt' is given twice")
        seen(S_LIST) = .true.
        call set_spec(S_LIST)
      else
        n = expr()
        if (slot == S_UNIT .and. nd(n)%ty == TY_CHR .and. (stmt == 'w' .or. stmt == 'r')) then
          seen(S_UNIT) = .false.
          seen(S_INT) = .true.
          call internal_unit(n)
        else if (slot == S_FMT) then
          call format_value(n)
        else
          call spec_value(specs(k), n, stmt)
        end if
      end if
      if (.not. accept(',')) exit
    end do
    if (seen(S_MSG) .and. .not. seen(S_STAT)) call fail(no_status('iomsg', 'iostat'))
    call expect(')')
  end subroutine spec_list

  subroutine spec_value(s, n, stmt)
    type(spec_t), intent(in) :: s
    character(len=1), intent(in) :: stmt
    integer, intent(in) :: n
    type(opnd) :: o
    integer :: ty
    ty = TY_INT
    if (s%val == V_STR .or. s%val == V_STRVAR) ty = TY_CHR
    if (s%val == V_LOGVAR) ty = TY_LOG
    call need_scalar(n)
    if (nd(n)%ty /= ty) then
      if (ty == TY_INT) call fail("'" // trim(s%name) // "' must be an integer")
      if (ty == TY_CHR) call fail("'" // trim(s%name) // "' must be a character string")
      call fail("'" // trim(s%name) // "' must be a logical variable")
    end if
    if (s%val >= V_INTVAR) call check_definable(n)
    if (s%val >= V_INTVAR .and. is_long(n) .and. all(s%slot /= [23, 24, 25, 27])) &
      call fail("'" // trim(s%name) // "' must be a default integer variable")
    if (s%val == V_STR .and. nd(n)%op == N_SCON) call check_word(s, n, stmt)
    if (s%val == V_STRVAR) then
      call gen_text_place(n)
    else if (ty == TY_CHR) then
      call gen_chr(n)
    else if (s%val == V_INT) then
      call gen_index(n)
    else
      call gen_addr(n, o)
      call lea(EAX, o)
    end if
    call set_spec(s%slot + merge(32, 0, s%val == V_INTVAR .and. is_long(n)))
  end subroutine spec_value

  subroutine check_word(s, n, stmt)        ! the constant n as value of the specifier s
    type(spec_t), intent(in) :: s
    integer, intent(in) :: n
    character(len=1), intent(in) :: stmt
    character(len=12) :: w
    character(len=40) :: words
    integer :: k, last
    select case (s%name)
    case ('status');   words = merge('keep delete                    ', 'old new scratch replace unknown', stmt == 'c')
    case ('action');   words = 'read write readwrite'
    case ('access');   words = 'sequential direct stream'
    case ('form');     words = 'formatted unformatted'
    case ('position'); words = 'asis rewind append'
    case ('advance');  words = 'yes no'
    case default;      return
    end select
    last = trimmed(n)
    w = ' '
    do k = 1, min(last, len(w))
      w(k:k) = data_char(nd(n)%ival + k)
      if (w(k:k) >= 'A' .and. w(k:k) <= 'Z') w(k:k) = achar(iachar(w(k:k)) + 32)
    end do
    if (last == 0 .or. last > len(w) - 1 .or. index(' ' // words, ' ' // trim(w) // ' ') == 0) &
      call fail("wrong value of '" // trim(s%name) // "='")
  end subroutine check_word

  ! a character variable as unit; every element of an array is a record
  subroutine internal_unit(n)
    integer, intent(in) :: n
    type(nest_t) :: c
    integer :: d
    if (.not. is_variable(n)) call fail('the unit must be an integer or a character variable')
    if (.not. reading) call check_definable(n)
    if (nd(n)%rank == 0) then
      call gen_chr(n)
      call set_spec(S_INT)
      return
    end if
    if (nd(n)%rank > 1) call fail('an internal file must be a scalar or an array of rank 1')
    if (has_vector(n)) call fail('an internal file cannot have a vector subscript')
    d = arr_desc(n, c, .false.)
    call gen_len(n)
    call load_word(EAX, frame(d))
    call set_spec(S_INT)
    call load_word(EAX, frame(d + ext_at(1)))
    call load_word(EDX, frame(d + stride_at(1)))
    call set_spec(S_INTN)
  end subroutine internal_unit

  subroutine format_value(n)
    integer, intent(in) :: n
    if (nd(n)%ty /= TY_CHR) call fail('the format must be * or a character string')
    call need_scalar(n)
    if (nd(n)%op == N_SCON) call check_format(nd(n)%ival, nd(n)%clen)
    call gen_chr(n)
    call set_spec(S_FMT)
  end subroutine format_value

  ! diagnoses errors in a constant format; the runtime library repeats the analysis
  subroutine check_format(pos, length)
    integer, intent(in) :: pos, length
    integer :: i, depth, n, start
    character(len=1) :: c, q
    logical :: num, neg, data
    character(len=:), allocatable :: f
    allocate(character(len=length) :: f)
    do i = 1, length
      f(i:i) = data_char(pos + i)
    end do
    i = 0
    depth = 0
    data = .false.
    c = next()
    if (c /= '(') call fail("a format must start with '('")
    depth = 1
    do while (depth > 0)
      start = i + 1
      c = next()
      if (c == ',' .or. c == ':' .or. c == ' ') then
        if (c == ' ') call fail("format: ')' is missing")
        cycle
      end if
      if (c == "'" .or. c == '"') then
        q = c
        if (reading) call fail('format: character literals are not allowed for input')
        do
          i = i + 1
          if (i > length) call fail('format: unterminated character literal')
          if (f(i:i) /= q) cycle
          if (i == length) exit
          if (f(i+1:i+1) /= q) exit
          i = i + 1
        end do
        cycle
      end if
      neg = c == '-' .or. c == '+'
      if (neg) c = next()
      num = c >= '0' .and. c <= '9'
      n = 1
      if (num) then
        i = i - 1
        n = number()
        c = next()
      end if
      if (neg .and. (c /= 'P' .or. .not. num)) call bad()
      select case (c)
      case ('*')
        if (num .or. next() /= '(') call bad()
        depth = depth + 1
      case ('(')
        if (num .and. n == 0) call bad()
        depth = depth + 1
        if (depth > 20) call fail('format: parentheses nested too deeply')
      case (')')
        if (num) call bad()
        depth = depth - 1
      case ('/', 'X')
      case ('P')
        if (.not. num) call bad()
      case ('T')
        if (num) call bad()
        if (peek() == 'L' .or. peek() == 'R') c = next()
        n = number()
        if (n < 1) call bad()
      case ('S')
        if (num) call bad()
        if (peek() == 'P' .or. peek() == 'S') c = next()
      case ('R')
        if (num .or. next() /= 'N') call bad()
      case ('I', 'B', 'O', 'Z', 'F', 'E', 'D', 'G', 'A', 'L')
        if (num .and. n == 0) call bad()
        if ((c == 'B' .and. peek() == 'N') .or. (c == 'D' .and. peek() == 'P')) then
          c = next()
          cycle
        end if
        data = .true.
        if (c == 'E' .and. (peek() == 'N' .or. peek() == 'S')) q = next()
        n = number()
        if (n < 0 .and. c /= 'A' .and. c /= 'L') &
          call fail("format: '" // f(start:min(i, length)) // "' needs a field width")
        if (reading .and. n == 0) call fail('format: the field width must be positive for input')
        if (peek() == '.') then
          if (c == 'A' .or. c == 'L') call bad()
          q = next()
          if (number() < 0) call bad()
          if (peek() == 'E' .and. index('EGD', c) > 0) then
            q = next()
            if (number() < 0) call bad()
          end if
        else if (index('FED', c) > 0) then
          call fail("format: '" // f(start:min(i, length)) // "' needs a number of digits, as in F8.3")
        end if
      case default
        call bad()
      end select
    end do
  contains
    character(len=1) function next()       ! in upper case, blank at the end
      do
        i = i + 1
        next = ' '
        if (i > length) return
        next = f(i:i)
        if (next /= ' ') exit
      end do
      if (next >= 'a' .and. next <= 'z') next = achar(iachar(next) - 32)
    end function next
    character(len=1) function peek()
      integer :: save_i
      save_i = i
      peek = next()
      i = save_i
    end function peek
    integer function number()              ! -1 if there is none
      character(len=1) :: d
      number = -1
      do
        d = peek()
        if (d < '0' .or. d > '9') exit
        d = next()
        number = min(max(number, 0) * 10 + iachar(d) - iachar('0'), 10000000)
      end do
    end function number
    subroutine bad()
      call fail("error in the format at '" // f(start:length) // "'")
    end subroutine bad
  end subroutine check_format

  ! ---------------------------------------------------------------- items
  recursive subroutine item_list(stopat)   ! stopat: token index ending an implied do, or 0
    integer, intent(in) :: stopat
    integer :: n, close, comma, save_top, first
    type(count_t) :: c
    do
      save_top = ftop
      comma = 0
      if (is_op('(')) then
        close = match_paren(ip)
        comma = implied_do(ip, close)
      end if
      if (comma /= 0) then
        first = ip + 1
        ip = comma + 1
        call do_control(c)
        if (ip /= close) call fail(') expected' // found())
        ip = first
        call item_list(comma)
        call do_finish(c)
        ip = close + 1
      else
        n = expr()
        if (reading) then
          call check_definable(n)
          if (nd(n)%rank == 0 .and. nd(n)%op == N_VAR) call need_allocated(nd(n)%sym)
        end if
        call print_value(n)
      end if
      ftop = save_top
      if (ip == stopat) exit
      if (.not. accept(',')) exit
    end do
    if (stopat /= 0 .and. ip /= stopat) call fail("',' expected" // found())
  end subroutine item_list

  recursive subroutine print_value(n)
    integer, intent(in) :: n
    integer :: c, save_top
    logical :: owned, final
    type(nest_t) :: nest
    if (nd(n)%rank > 0) then
      nest%rank = nd(n)%rank
      call prepare(n, nest)
      call nest_start(nest)
      if (nd(n)%ty == TY_DER) then
        c = copy_leaf_node(n)
        call print_value(c)
      else
        call print_scalar(n)
      end if
      call nest_end(nest)
      call nest_free(nest)
    else if (nd(n)%ty == TY_DER) then      ! the components one after the other
      if (is_class(n)) call fail('a polymorphic object cannot be transferred; use select type')
      owned = nd(n)%op == N_CALL .or. nd(n)%op == N_STRUCT
      final = nd(n)%op == N_CALL .and. td(nd(n)%kd)%has_final
      if (owned) call hoist(n)
      c = td(nd(n)%kd)%first
      do while (c /= 0)
        if (sy(c)%lenpar) then
          c = sy(c)%nextcomp
          cycle
        end if
        call check_member_access(nd(n)%kd, c)
        if (sy(c)%pointer) call fail('objects with pointer components cannot be transferred as a whole')
        if (grows(c)) call fail('objects with allocatable components cannot be transferred as a whole')
        save_top = ftop
        call print_value(comp_of(n, c))
        ftop = save_top
        c = sy(c)%nextcomp
      end do
      if (final) call free_object(nd(n)%cur, nd(n)%kd, .true.)
    else
      call print_scalar(n)
    end if
  end subroutine print_value

  integer function copy_leaf_node(n)       ! the current element as a scalar
    integer, intent(in) :: n
    integer :: m
    m = mk(nd(n)%op, nd(n)%ty, nd(n)%kd)
    nd(m) = nd(n)
    nd(m)%rank = 0
    copy_leaf_node = m
  end function copy_leaf_node

  recursive subroutine print_scalar(n)
    integer, intent(in) :: n
    type(opnd) :: o
    if (reading) then                      ! the runtime stores the value
      if (nd(n)%ty == TY_CHR) then
        call gen_chr(n)
        call callrt(RT_RSTR)
        return
      end if
      call gen_addr(n, o)
      call lea(EAX, o)
      if (nd(n)%ty == TY_CPX) call load_imm(ECX, nd(n)%kd)
      if (nd(n)%ty == TY_CPX) call callrt(RT_RCPX)
      if (nd(n)%ty == TY_INT) call callrt(merge(RT_RLONG, RT_RINT, is_long(n)))
      if (nd(n)%ty == TY_LOG) call callrt(RT_RLOG)
      if (nd(n)%ty == TY_REAL .and. nd(n)%kd == 8) call callrt(RT_RR8)
      if (nd(n)%ty == TY_REAL .and. nd(n)%kd /= 8) call callrt(RT_RR4)
      return
    end if
    select case (nd(n)%ty)
    case (TY_INT)
      if (is_long(n)) then
        call gen_long(n)
        call callrt(RT_PLONG)
      else
        call gen_int(n)
        call callrt(RT_PINT)
      end if
    case (TY_LOG)
      call gen_int(n)
      call callrt(RT_PLOG)
    case (TY_CPX)
      call gen_addr(n, o)
      call lea(EAX, o)
      call load_imm(ECX, nd(n)%kd)
      call callrt(RT_PCPX)
    case (TY_REAL)
      call gen_real(n, .true.)
      if (nd(n)%kd == 8) call callrt(RT_PR8)
      if (nd(n)%kd /= 8) call callrt(RT_PR4)
    case default
      call gen_chr(n)
      call callrt(RT_PSTR)
    end select
  end subroutine print_scalar

  ! ---------------------------------------------------------------- counted loops
  ! parses "i = a, b [, c]" and generates the loop head
  recursive subroutine do_control(c)
    type(count_t), intent(out) :: c
    integer :: a, b, st
    character(len=NAMELEN) :: nm
    nm = get_name()
    c%s = lookup(nm)
    if (c%s == 0) call fail("'" // trim(nm) // "' is not declared")
    if (sy(c%s)%cls /= C_VAR .or. sy(c%s)%ty /= TY_INT .or. sy(c%s)%rank > 0) &
      call fail('do variable must be a scalar integer variable')
    if (sy(c%s)%intent == 1) call fail('intent(in) argument cannot be a do variable')
    if (sy(c%s)%loopvar) call fail("'" // trim(nm) // "' is already the do variable of an outer loop")
    if (sy(c%s)%pointer) call fail("pointer '" // trim(nm) // "' cannot be a do variable")
    if (sy(c%s)%assoc) call fail("associate name '" // trim(nm) // "' cannot be a do variable")
    if (none_scope /= 0) call check_locality(c%s)
    call define(c%s)
    call expect('=')
    a = convert(int_expr(), TY_INT, sy(c%s)%kd)
    call expect(',')
    b = convert(int_expr(), TY_INT, sy(c%s)%kd)
    st = 0
    c%step = 1
    if (accept(',')) then
      st = narrow(int_expr())
      if (nd(st)%op == N_ICON) then
        c%step = nd(st)%ival
        if (c%step == 0) call fail('do step is zero')
        st = 0
      end if
    end if
    call do_head(c, a, b, st)
  end subroutine do_control

  integer function int_expr()
    int_expr = expr()
    call need_scalar(int_expr)
    if (nd(int_expr)%ty /= TY_INT) call fail('integer expression expected')
  end function int_expr
end module m_io
