! m_gen - code generation for expressions
!   integer/logical results in EAX, reals in ST(0), characters EAX=address EDX=length.
!   The x87 runs with 53-bit precision and real(4) results are rounded after every
!   operation, so arithmetic gives the same bits as IEEE single/double hardware.
module m_gen
  use m_lex
  use m_x86
  use m_expr
  use m_loop
  use m_vec
  implicit none
  public
  integer :: ftop = 0                     ! bytes of frame in use (below ebp)
  integer :: fmax = 0                     ! high-water mark
  integer :: fdepth = 0                   ! x87 registers holding pending operands
  logical :: opt_check = .false.
  integer :: co_note = 0                   ! label of co_access in lib/f_coarray.f90
  integer :: part_first = 0, part_bytes = 0          ! see note_component
  logical :: co_quiet = .false.            ! a coarray becomes an argument: the procedure notes what it does with it
  integer :: check_line = 0
  ! temporary strings live on the string stack of the runtime library; its pointer is
  ! reset to the value in frame word strmark by loops and to exitmark at the end of a procedure
  ! Assigning finalizes the old value. fresh: 1 there is none, 2 the flags for the runtime library
  ! are in frame word fresh_slot, 3 like 1 and the result of a function is moved to its new place
  integer, parameter :: FL_ARRAY = 1073741824, FL_NOFINAL = 536870912
  integer :: fresh = 0, fresh_slot = 0
  logical :: may_vectorize = .false.      ! the next loop is a statement that can be translated twice
  logical :: independent = .false.        ! and it is do concurrent
  ! ---- calls that are replaced by the body of the procedure (64-bit programs), see inline_call in m_stmt.
  ! What becomes of an argument: the name stands for the variable itself (number: symbol), for a
  ! constant logical (its value), for an object or a value in the frame (place), for an object whose
  ! address is in the frame (place), or nothing is there
  integer, parameter :: AS_PUSH = 0, AS_NAME = 1, AS_CONSTANT = 2, AS_PLACE = 3, AS_REFERENCE = 4, AS_ABSENCE = 5, &
    AS_ADDRESS = 6                         ! like AS_REFERENCE, but the type is known
  integer, parameter :: MAXDEPTH = 6, MAXTOKEN = 160, MAXSPENT = 600
  logical :: inlining = .false.            ! allowed at all?
  integer :: active(MAXDEPTH) = 0          ! procedures that are translated in place at the moment
  integer :: spent = 0                     ! tokens translated in place during the present statement
  integer :: spent_total = 0               ! and in the present procedure
  logical :: in_loop = .false.
  integer :: destination = 0, destination_mode = 0        ! variable that gets the result of the next call
  abstract interface
    subroutine inline_i(p, how, what, result_at, target)
      integer, intent(in) :: p, how(:), what(:), result_at, target
    end subroutine inline_i
  end interface
  procedure(inline_i), pointer :: inline_call => null()
  type :: vector_t                        ! loop with several elements at once in front of the usual one
    integer :: top = 0, cnt = 0, scalar = 0, width = 0, copies = 1
  end type vector_t
  integer :: nstr = 0                     ! number of places that use the string stack
  integer :: strmark = 0, exitmark = 0
  type :: count_t                         ! state of a counted loop
    integer :: s = 0, top = 0, cyc = 0, done = 0, cnt = 0, step = 0, stepslot = 0
    logical :: conststep = .true.
    integer :: nstr = -1                  ! statement loops: value of nstr at the start
    integer :: no = 0, outer = 0          ! number of the loop, and of the one around it
    integer :: turns = 1000                   ! number of iterations, if it is known
    logical :: vec = .false.                  ! several elements at once, see m_vec
    logical :: guarded = .false., dead = .false.
  end type count_t
  ! loop nest over the elements of an array expression. Every array operand has a
  ! descriptor in the frame (d) and a pointer to its current element (cur).
  integer, parameter :: MAXLEAF = 40
  type :: nest_t
    integer :: rank = 0, n = 0, nheap = 0, cnt = 0, done = 0
    integer :: d(MAXLEAF) = 0, cur(MAXLEAF) = 0, adj(MAXLEAF) = 0
    integer :: cs(MAXLEAF) = 0            ! first stride if known at compile time
    logical :: broadcast(MAXLEAF) = .false.
    logical :: same(MAXLEAF) = .false.    ! stride 0 in the first dimension
    integer :: nsame = 0, same_node(4) = 0                 ! nodes of such operands
    integer :: heap(MAXLEAF) = 0          ! descriptors of temporary arrays to be freed
    logical :: final(MAXLEAF) = .false.   ! results of functions are finalized, other temporaries not
    integer :: hrank(MAXLEAF) = 0, htype(MAXLEAF) = 0   ! derived type with allocatable components
    integer :: top(MAXRANK) = 0
    integer :: inner = 0                  ! label behind the innermost loop
    integer :: no = 0, outer = 0          ! see m_vec: number, if functions are called
    logical :: in_loop = .false., guarded = .false., dead = .false.
  end type nest_t

  type :: pieces_t                         ! an argument of a C function, see c_pieces
    integer :: n = 0
    integer, dimension(4) :: class = 1, size = 8, off = 0, reg = 0, at = 0
  end type pieces_t

contains

  subroutine set_line(line)                ! the code that follows belongs to this line (tk_line)
    integer, intent(in) :: line
    check_line = line
    call note_event(EV_LINE, mod(line, LINEBASE), 0)
  end subroutine set_line

  integer function shown(line)             ! the line for run time messages; 0 in the runtime library
    integer, intent(in) :: line
    shown = mod(line, LINEBASE)
    if (library) shown = 0
  end function shown

  integer function temp(n)                ! frame offset of n fresh bytes
    integer, intent(in) :: n
    ftop = ftop + (n + WORD - 1) / WORD * WORD
    if (ftop > fmax) fmax = ftop
    temp = -ftop
    if (x64) call note_storage(owner(curscope), temp, n)
  end function temp

  ! operand for the start of a variable; dummies load their address into ECX
  type(opnd) function base_op(s)
    integer, intent(in) :: s
    type(opnd) :: o
    if (has_desc(s)) then                 ! address from the descriptor
      base_op = through(desc_op(s, 0), 0)
      return
    end if
    select case (sy(s)%store)
    case (S_DATA)
      o%seg = SEG_DATA
      o%disp = sy(s)%addr
    case (S_BSS)
      o%seg = SEG_BSS
      o%disp = sy(s)%addr
    case (S_FRAME)
      o = frame_op(s, sy(s)%addr)
    case (S_DUMMY)
      if (opt_check) call need_present(s)
      o = through(frame_op(s, sy(s)%addr), 0)
    case (S_BASED)
      o = through(frame_op(s, sy(s)%bslot), sy(s)%addr)
    case default
      call fail_at(check_line, "internal error: no storage for '" // trim(sy(s)%name) // "'")
    end select
    base_op = o
  end function base_op

  ! word at offset off of the descriptor of s; may load ECX
  type(opnd) function desc_op(s, off)
    integer, intent(in) :: s, off
    type(opnd) :: o
    if (sy(s)%ashape) then
      o = frame_op(s, sy(s)%dslot + off)
    else if (sy(s)%store == S_FRAME) then
      o = frame_op(s, sy(s)%addr + off)
    else if (sy(s)%store == S_DUMMY) then
      o = through(frame_op(s, sy(s)%addr), off)
    else if (sy(s)%store == S_BASED) then
      o = through(frame_op(s, sy(s)%bslot), sy(s)%addr + off)
    else
      o%seg = SEG_BSS
      if (sy(s)%store == S_DATA) o%seg = SEG_DATA
      o%disp = sy(s)%addr + off
    end if
    desc_op = o
  end function desc_op

  ! a symbol inside an array element: evaluates the element's address into a frame word
  recursive subroutine bind_node(n)
    integer, intent(in) :: n
    integer :: t, s
    type(opnd) :: o
    if (nd(n)%bind == 0) return
    call gen_addr(nd(n)%bind, o)
    call lea(EAX, o)
    t = temp(WORD)
    call store_word(EAX, frame(t))
    s = nd(n)%sym
    sy(s)%bslot = t
    sy(s)%scope = curscope
  end subroutine bind_node

  subroutine load_type_info(reg, t)
    integer, intent(in) :: reg, t
    type(opnd) :: o
    o%seg = SEG_DATA
    o%disp = type_info(t)
    call lea(reg, o)
  end subroutine load_type_info

  ! lower bound (what = 0) or extent (what = 1) of a dimension of an array whose
  ! shape is only known at run time; may load ECX
  type(opnd) function dim_op(s, d, what)
    integer, intent(in) :: s, d, what
    if (has_desc(s)) then
      dim_op = desc_op(s, lb_at(d) + WORD * what)
    else
      dim_op = frame_op(s, sy(s)%slot(d) + WORD * what)
    end if
  end function dim_op

  ! address of a descriptor for the whole array s into EAX (built in temporaries if s has none)
  subroutine gen_desc(s)
    integer, intent(in) :: s
    integer :: t
    if (has_desc(s)) then
      call lea(EAX, desc_op(s, 0))
    else
      t = build_desc(s)
      call lea(EAX, frame(t))
    end if
  end subroutine gen_desc

  ! descriptor for an array without one, in the frame
  integer function build_desc(s)
    integer, intent(in) :: s
    integer :: t, d
    t = temp(desc_size(sy(s)%rank))
    call lea(EAX, base_op(s))
    call store_word(EAX, frame(t))
    call store_word(EAX, frame(t + WORD))
    if (sy(s)%clen < 0 .and. sy(s)%ty == TY_CHR) then
      call load_word(EAX, frame_op(s, sy(s)%addr + WORD))
    else
      call load_imm(EAX, esize(s))
    end if
    do d = 1, sy(s)%rank
      call store_word(EAX, frame(t + stride_at(d)))
      if (sy(s)%constshape) then
        call load_imm(EDX, sy(s)%lb(d))
      else
        call load_word(EDX, dim_op(s, d, 0))
      end if
      call store_word(EDX, frame(t + lb_at(d)))
      call mul_word(EDX, EAX)
      call store_op_word(OP_SUB, EDX, frame(t + WORD))
      if (sy(s)%constshape) then
        call load_imm(EDX, sy(s)%ext(d))
      else
        call load_word(EDX, dim_op(s, d, 1))
      end if
      call store_word(EDX, frame(t + ext_at(d)))
      call mul_word(EAX, EDX)
    end do
    build_desc = t
  end function build_desc

  ! runtime error if eax (a status) is not zero
  subroutine check_status(line)
    integer, intent(in) :: line
    integer :: l
    l = newlabel()
    call test_reg(EAX)
    call jcc(CC_E, l)
    call load_imm(ECX, shown(line))
    call callrt(RT_ERROR)
    call setlabel(l)
  end subroutine check_status

  ! word at offset off in the frame that holds symbol s; for a variable of the
  ! host procedure ECX is loaded with the static link
  type(opnd) function frame_op(s, off)
    integer, intent(in) :: s, off
    frame_op = frame(off)
    if (owner(sy(s)%scope) /= owner(curscope)) then
      call load_word(ECX, frame(ARG1))
      frame_op%base = ECX
    end if
  end function frame_op

  ! may be used directly as a memory/immediate operand
  logical function is_leaf(n)
    integer, intent(in) :: n
    is_leaf = nd(n)%op == N_ICON .or. (nd(n)%op == N_VAR .and. nd(n)%bind == 0) .or. &
              nd(n)%op == N_LCON .or. nd(n)%op == N_TMP
    if (opt_check .and. nd(n)%op == N_VAR) then      ! allocated? associated?
      if (has_desc(nd(n)%sym)) is_leaf = .false.
    end if
  end function is_leaf

  type(opnd) function leaf_op(n)          ! memory operand of a leaf that is not a constant
    integer, intent(in) :: n
    if (nd(n)%op == N_TMP) then
      leaf_op = frame(nd(n)%cur)
    else
      leaf_op = base_op(nd(n)%sym)
    end if
  end function leaf_op

  ! eax = eax op leaf
  subroutine alu_leaf(op, n)
    integer, intent(in) :: op, n
    if (nd(n)%op == N_VAR .or. nd(n)%op == N_TMP) then
      if (x64 .and. is_long(n)) then
        call load_op_word(op, EAX, leaf_op(n))
      else
        call load_op_int(op, EAX, leaf_op(n))
      end if
    else
      call op_const_int(op, nd(n)%ival)
    end if
  end subroutine alu_leaf

  ! ---- subscripts, bounds: integer(8) is used completely if the program can have arrays that need it
  recursive subroutine gen_index(n)        ! into EAX
    integer, intent(in) :: n
    if (x64 .and. is_long(n)) then
      call gen_long(n)
    else
      call gen_int(n)
    end if
  end subroutine gen_index

  logical function easy_index(n)           ! for alu_leaf and load_leaf
    integer, intent(in) :: n
    easy_index = is_leaf(n)
    if (easy_index .and. nd(n)%op == N_ICON .and. nd(n)%kd == 8) easy_index = below(nd(n)%lval, 2147483647_i8)
  end function easy_index

  ! ---------------------------------------------------------------- addresses
  ! operand of a variable or array element; uses EAX (index) and ECX (base)
  ! Coarrays with -check: lib/f_coarray.f90 gets every access, to find accesses of two images without a sync between them.
  ! A component: the part of the object that is used
  subroutine note_component(n)
    integer, intent(in) :: n
    if (.not. opt_check) return
    if (part_bytes == 0) then
      part_first = 0
      part_bytes = 1
      if (nd(n)%ty == TY_DER) then
        part_bytes = td(nd(n)%kd)%size
      else if (nd(n)%ty == TY_CHR) then
        part_bytes = max(1, nd(n)%clen)
      else
        part_bytes = merge(2, 1, nd(n)%ty == TY_CPX) * nd(n)%kd
      end if
    end if
    part_first = part_first + nd(n)%ival
  end subroutine note_component

  integer function access_info(n, first, bytes) result(at)           ! data words: first byte, bytes, line (< 0: changed), rank
    integer, intent(in) :: n, first, bytes
    call data_align(8)
    at = ndata
    call data_int(merge(first, 0, bytes > 0))
    call data_int(merge(bytes, max(1, esize(nd(n)%sym)), bytes > 0))
    call data_int(merge(-check_line, check_line, nd(n)%changed))
    call data_int(nd(n)%rank)
  end function access_info

  logical function noted(n)
    integer, intent(in) :: n
    noted = .false.
    if (.not. opt_check .or. co_note == 0 .or. co_quiet) return
    noted = sy(nd(n)%sym)%co /= 0 .or. sy(nd(n)%sym)%images
    if (noted) noted = .not. is_event(sy(nd(n)%sym)%ty, sy(nd(n)%sym)%kd)
  end function noted

  subroutine note_element(n, o, first, bytes)        ! of a scalar or an array element at o, which changes
    integer, intent(in) :: n, first, bytes
    type(opnd), intent(inout) :: o
    integer :: t
    type(opnd) :: q
    if (.not. noted(n)) return
    t = temp(PAIR)
    call lea(EAX, o)
    call store_word(EAX, frame(t))
    q%seg = SEG_DATA
    q%disp = access_info(n, first, bytes)
    call push_op(q)
    call push_op(frame(t))
    call calllab(co_note)
    call drop_arguments(2 * WORD)
    call load_word(ECX, frame(t))
    o = through(frame(t), 0)
  end subroutine note_element

  subroutine note_array(n, d, first, bytes)          ! with the descriptor d in the frame
    integer, intent(in) :: n, d, first, bytes
    type(opnd) :: q
    if (.not. noted(n)) return
    q%seg = SEG_DATA
    q%disp = access_info(n, first, bytes)
    call push_op(q)
    call push_op(frame(d))
    call calllab(co_note)
    call drop_arguments(2 * WORD)
  end subroutine note_array

  recursive subroutine gen_addr(n, o)
    integer, intent(in) :: n
    type(opnd), intent(out) :: o
    integer :: s, r, d, k, i, es, off, stride
    integer :: ix(MAXRANK), c(MAXRANK)
    logical :: dynamic
    integer :: first, bytes
    if (nd(n)%ty == TY_CPX) then          ! values of expressions are put into a temporary
      select case (nd(n)%op)
      case (N_VAR, N_ELEM, N_CUR, N_TMP, N_COMP, N_PTR, N_PAREN)
        continue
      case default
        d = temp(16)
        call gen_cpx(n, d)
        o = frame(d)
        return
      end select
    end if
    select case (nd(n)%op)
    case (N_COMP)
      call note_component(n)
      call gen_addr(nd(n)%a, o)
      o%disp = o%disp + nd(n)%ival
      return
    case (N_PAREN)
      call gen_addr(nd(n)%a, o)
      return
    case (N_STRUCT)
      call build_struct(n, d)
      o = frame(d)
      return
    case (N_PTR)
      if (owned_result(n)) call fail_at(nd(n)%line, &
        'the result of an allocatable function can only be assigned or passed as an argument here')
      d = ptr_desc(n)
      call need_target(d)
      call load_word(ECX, frame(d))
      o%base = ECX
      return
    case (N_CALL)                         ! function of derived type: result in a temporary
      d = temp(td(nd(n)%kd)%size)
      call gen_call(nd(n)%sym, nd(n)%a, d)
      o = frame(d)
      return
    end select
    if (planning /= PLAN_OFF .and. cur_loop > 0 .and. nd(n)%op == N_ELEM) then
      if (planning == PLAN_COLLECT) then
        call collect(n)
      else
        call find_stream(n, k, d)
        if (k > 0) then
          o = through(frame(plans(k)%slot), d)
          return
        end if
      end if
    end if
    first = part_first                    ! of the object; the subscripts may have other components
    bytes = part_bytes
    part_bytes = 0
    call bind_node(n)
    s = nd(n)%sym
    if (nd(n)%op == N_VAR) then
      if (sy(s)%rank == 0) call need_allocated(s)
      o = base_op(s)
      if (sy(s)%rank == 0) call note_element(n, o, first, bytes)
      return
    end if
    if (nd(n)%op == N_TMP) then
      o = frame(nd(n)%cur)
      return
    end if
    if (nd(n)%op == N_CUR .and. nd(n)%a == 0) then
      o = through(frame(nd(n)%cur), 0)
      return
    end if
    if (nd(n)%op == N_CUR) then           ! current element of an array operand
      call load_word(ECX, frame(nd(n)%cur))
      i = nd(n)%a
      do while (i /= 0)                   ! vector subscripts
        call load_word(EAX, frame(nd(i)%cur))
        if (x64 .and. is_long(i)) then
          call load_word(EAX, indirect(EAX, 0))
        else
          call load_int(EAX, indirect(EAX, 0))
        end if
        call load_mul_word(EAX, frame(nd(i)%ival))
        call op_word(OP_ADD, ECX, EAX)
        i = nd(i)%next
      end do
      o%base = ECX
      return
    end if
    if (has_desc(s)) then
      call gen_desc_addr(n, o)
      if (nd(n)%op == N_ELEM) call note_element(n, o, first, bytes)
      return
    end if
    r = sy(s)%rank
    es = esize(s)
    i = nd(n)%a
    dynamic = .false.
    off = 0
    stride = 1
    do d = 1, r
      ix(d) = i
      c(d) = 0
      i = nd(i)%next
      if (sy(s)%constshape) then
        if (.not. opt_check) call peel(ix(d), c(d), huge(1))
        off = off + (c(d) - sy(s)%lb(d)) * stride
        stride = stride * sy(s)%ext(d)
      end if
    end do
    do d = r, 1, -1
      if (dynamic) then
        if (sy(s)%constshape) then
          call mul_const_word(sy(s)%ext(d))
        else
          o = dim_op(s, d, 1)
          call load_mul_word(EAX, o)
        end if
      end if
      if (ix(d) == 0) cycle               ! constant subscript, already in off
      if (opt_check .or. .not. sy(s)%constshape) then
        if (dynamic) call push(EAX)
        call gen_index(ix(d))
        if (opt_check) call bound_check(s, d)
        if (.not. sy(s)%constshape) call load_op_word(OP_SUB, EAX, dim_op(s, d, 0))
        if (dynamic) then
          call pop(ECX)
          call op_word(OP_ADD, EAX, ECX)
        end if
      else if (.not. dynamic) then
        call gen_index(ix(d))
      else if (easy_index(ix(d))) then
        call alu_leaf(OP_ADD, ix(d))
      else
        call push(EAX)
        call gen_index(ix(d))
        call pop(ECX)
        call op_word(OP_ADD, EAX, ECX)
      end if
      dynamic = .true.
    end do
    k = es
    if (dynamic) then
      if (k /= 1 .and. k /= 2 .and. k /= 4 .and. k /= 8) then
        call mul_const_word(k)
        k = 1
      end if
    end if
    o = base_op(s)
    o%disp = o%disp + off * es
    if (dynamic) then
      o%idx = EAX
      o%scale = k
    end if
  end subroutine gen_addr

  ! element of an array with a descriptor: virtual origin + sum(subscript*stride)
  ! own descriptor at d (lower bounds are there) for the array described at [eax], 0: absent argument;
  ! the same as RT_ASHAPE, but its words can live in registers
  subroutine take_shape(d, rank)
    integer, intent(in) :: d, rank
    integer :: k, l, absent
    absent = newlabel()
    call mov(ESI, EAX)
    call store_word(EAX, frame(d))
    call test_reg(EAX)
    call jcc(CC_E, absent)
    call load_word(EDX, indirect(ESI, 0))
    call store_word(EDX, frame(d))
    do k = 1, rank
      call load_word(EAX, indirect(ESI, ext_at(k)))
      call store_word(EAX, frame(d + ext_at(k)))
      l = newlabel()
      call test_reg(EAX)                   ! empty: the lower bound is 1
      call jcc(CC_NE, l)
      call store_const_word(frame(d + lb_at(k)), 1)
      call setlabel(l)
      call load_word(EAX, indirect(ESI, stride_at(k)))
      call store_word(EAX, frame(d + stride_at(k)))
      call load_mul_word(EAX, frame(d + lb_at(k)))
      call op_word(OP_SUB, EDX, EAX)
    end do
    call store_word(EDX, frame(d + WORD))
    call setlabel(absent)
  end subroutine take_shape

  subroutine load_leaf(reg, n)
    integer, intent(in) :: reg, n
    if (nd(n)%op == N_ICON .or. nd(n)%op == N_LCON) then
      call load_imm(reg, nd(n)%ival)
    else if (x64 .and. is_long(n)) then
      call load_word(reg, leaf_op(n))
    else
      call load_int(reg, leaf_op(n))
    end if
  end subroutine load_leaf

  recursive subroutine gen_desc_addr(n, o)
    integer, intent(in) :: n
    type(opnd), intent(out) :: o
    integer :: s, r, d, i, es, c, last
    integer :: ix(MAXRANK)
    logical :: have
    type(opnd) :: q
    s = nd(n)%sym
    r = sy(s)%rank
    i = nd(n)%a
    do d = 1, r
      ix(d) = i
      i = nd(i)%next
    end do
    call need_allocated(s)
    ! the first stride of allocatable and automatic arrays is the element size
    last = 2
    if (strided(s)) last = 1
    have = .false.
    do d = r, last, -1
      if (have .and. x64 .and. easy_index(ix(d)) .and. .not. opt_check) then
        call load_leaf(EDX, ix(d))         ! not ECX, which dim_op needs for an array of the host
        call load_mul_word(EDX, dim_op(s, d, 2))
        call op_word(OP_ADD, EAX, EDX)
        cycle
      end if
      if (have) call push(EAX)
      call gen_index(ix(d))
      if (opt_check) call bound_check(s, d)
      q = dim_op(s, d, 2)
      call load_mul_word(EAX, q)
      if (have) then
        call pop(ECX)
        call op_word(OP_ADD, EAX, ECX)
      end if
      have = .true.
    end do
    c = 0
    es = 1
    if (last == 2) then
      es = esize(s)
      if (.not. opt_check) call peel(ix(1), c, 2000000000 / es)
      if (ix(1) /= 0) then
        if (have .and. x64 .and. (es == 4 .or. es == 8) .and. .not. opt_check) then
          if (easy_index(ix(1))) then
            call load_leaf(EDX, ix(1))
            call load_word(ECX, desc_op(s, WORD))
            call op_word(OP_ADD, ECX, EAX)
            call mov(EAX, EDX)
            o%base = ECX
            o%idx = EAX
            o%scale = es
            o%disp = c * es
            return
          end if
        end if
        if (have) call push(EAX)
        call gen_index(ix(1))
        if (opt_check) call bound_check(s, 1)
        if (es /= 1 .and. es /= 2 .and. es /= 4 .and. es /= 8) then
          call mul_const_word(es)
          o%scale = 1
        else
          o%scale = es
        end if
        o%idx = EAX
        call load_word(ECX, desc_op(s, WORD))
        if (have) then
          call pop(EDX)
          call op_word(OP_ADD, ECX, EDX)
        end if
        o%base = ECX
        o%disp = c * es
        return
      end if
    end if
    call load_word(ECX, desc_op(s, WORD))
    o%base = ECX
    if (have) o%idx = EAX
    o%disp = c * es
  end subroutine gen_desc_addr

  ! split "i + const": n becomes 0 for a constant
  subroutine peel(n, c, most)
    integer, intent(inout) :: n, c
    integer, intent(in) :: most            ! for the constant
    integer :: b
    if (nd(n)%op == N_ICON) then
      if (x64) then
        if (.not. below(merge(nd(n)%lval, int(nd(n)%ival, kind=i8), nd(n)%kd == 8), int(most, kind=i8))) return
      end if
      c = nd(n)%ival
      n = 0
    else if (nd(n)%op == N_ADD .or. nd(n)%op == N_SUB) then
      b = nd(n)%b
      if (nd(b)%op == N_ICON) then
        if (abs(nd(b)%ival) < 1000000 .and. below(nd(b)%lval, 1000000_i8)) then
          c = nd(b)%ival
          if (nd(n)%op == N_SUB) c = -c
          n = nd(n)%a
        end if
      end if
    end if
  end subroutine peel

  subroutine bound_check(s, d)            ! eax = subscript
    integer, intent(in) :: s, d
    integer :: bad, ok
    bad = newlabel()
    ok = newlabel()
    if (sy(s)%constshape) then
      call op_const_word(OP_CMP, sy(s)%lb(d))
    else
      call load_op_word(OP_CMP, EAX, dim_op(s, d, 0))
    end if
    call jcc(CC_L, bad)
    if (sy(s)%assumed_size .and. d == sy(s)%rank) then
      call jmp(ok)
    else if (sy(s)%constshape) then
      call op_const_word(OP_CMP, sy(s)%lb(d) + sy(s)%ext(d) - 1)
      call jcc(CC_LE, ok)
    else
      call mov(EDX, EAX)
      call load_op_word(OP_SUB, EDX, dim_op(s, d, 0))
      call load_op_word(OP_CMP, EDX, dim_op(s, d, 1))
      call jcc(CC_L, ok)
    end if
    call setlabel(bad)
    call load_imm(ECX, shown(check_line))
    call callrt(RT_BOUNDS)
    call setlabel(ok)
  end subroutine bound_check

  ! ---------------------------------------------------------------- integers and logicals
  recursive subroutine gen_int(n)
    integer, intent(in) :: n
    integer :: a, b, l, l2, t
    type(opnd) :: o
    a = nd(n)%a
    b = nd(n)%b
    if (is_long(n)) then                  ! the lower 32 bits; variables have them in front
      select case (nd(n)%op)
      case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_NEG, N_CVT, N_INTR)
        call gen_long(n)
        return
      end select
    end if
    select case (nd(n)%op)
    case (N_ICON, N_LCON)
      call load_imm(EAX, nd(n)%ival)
    case (N_VAR, N_ELEM, N_CUR, N_TMP, N_COMP, N_PTR)
      call gen_addr(n, o)
      call load_int(EAX, o)
    case (N_RED)
      call gen_red(n)
    case (N_SIZE)
      call gen_size(n)
    case (N_TRANSFER)
      call gen_transfer(n)
    case (N_PAREN)
      call gen_int(a)
    case (N_EXT)
      call bind_node(n)
      call need_allocated(nd(n)%sym)
      call load_word(EAX, dim_op(nd(n)%sym, nd(n)%ival, 1))
    case (N_LBD)
      call bind_node(n)
      call need_allocated(nd(n)%sym)
      call load_word(EAX, dim_op(nd(n)%sym, nd(n)%ival, 0))
    case (N_ADD, N_MUL)
      if (is_leaf(a) .and. .not. is_leaf(b)) then
        t = a
        a = b
        b = t
      end if
      if (nd(a)%op == N_ICON) then
        t = a
        a = b
        b = t
      end if
      call gen_int(a)
      if (nd(n)%op == N_ADD) then
        if (is_leaf(b)) then
          call alu_leaf(OP_ADD, b)
        else
          call second(b)
          call op_int(OP_ADD, EAX, ECX)
        end if
      else if (nd(b)%op == N_ICON) then
        call mul_const_int(nd(b)%ival)
      else if (is_leaf(b)) then
        o = leaf_op(b)
        call load_mul_int(EAX, o)
      else
        call second(b)
        call mul_int(EAX, ECX)
      end if
    case (N_SUB)
      call gen_int(a)
      if (is_leaf(b)) then
        call alu_leaf(OP_SUB, b)
      else
        call second(b)
        call op_int(OP_SUB, EAX, ECX)
      end if
    case (N_DIV)
      call gen_div(a, b)
    case (N_POW)
      if (nd(b)%op == N_ICON .and. nd(b)%ival == 2) then
        call gen_int(a)
        call mul_int(EAX, EAX)
      else
        call gen_int(a)
        call second(b)
        call callrt(RT_IPOW)
      end if
    case (N_NEG)
      call gen_int(a)
      call neg_int(EAX)
    case (N_CVT)
      if (nd(n)%ival == MUST_FIT .and. x64) then
        call gen_long(a)
        t = temp(WORD)
        call store_word(EAX, frame(t))
        call load_int(ECX, frame(t))
        call op_word(OP_CMP, EAX, ECX)
        l = newlabel()
        call jcc(CC_E, l)
        call load_imm(EAX, 8)
        call check_status(check_line)
        call setlabel(l)
      else if (nd(a)%ty == TY_INT) then
        call gen_int(a)
      else
        call gen_real(a, .true.)
        call callrt(RT_TRUNC)
      end if
    case (N_CALL)
      call gen_call(nd(n)%sym, nd(n)%a, 0)
    case (N_INTR)
      call gen_int_intr(n)
    case (N_CMP, N_AND, N_OR, N_NOT)
      l = newlabel()
      l2 = newlabel()
      call gen_cond(n, l, .false.)
      call load_imm(EAX, 1)
      call jmp(l2)
      call setlabel(l)
      call load_imm(EAX, 0)
      call setlabel(l2)
    case (N_EQV, N_NEQV)
      call gen_int(a)
      call second(b)
      call op_int(OP_XOR, EAX, ECX)
      if (nd(n)%op == N_EQV) call op_const_int(OP_XOR, 1)
    case default
      call fail_at(nd(n)%line, 'internal error: gen_int')
    end select
  end subroutine gen_int

  recursive subroutine second(b)          ! keeps eax, puts b into ecx
    integer, intent(in) :: b
    if (nd(b)%op == N_ICON .or. nd(b)%op == N_LCON) then
      call load_imm(ECX, nd(b)%ival)
    else if (is_leaf(b)) then
      call load_int(ECX, leaf_op(b))
    else
      call push(EAX)
      call gen_int(b)
      call mov(ECX, EAX)
      call pop(EAX)
    end if
  end subroutine second

  recursive subroutine gen_div(a, b)      ! eax = a/b, edx = mod, ecx = b
    integer, intent(in) :: a, b
    call gen_int(a)
    if (x64 .and. nd(b)%op == N_ICON) then
      if (abs(nd(b)%ival) >= 2 .and. abs(nd(b)%ival) < 1073741824) then
        call divide_const(nd(b)%ival)
        return
      end if
    end if
    call second(b)
    call divide_int(ECX)
  end subroutine gen_div

  recursive subroutine gen_int_intr(n)
    integer, intent(in) :: n
    integer :: t
    integer :: a, b, l, l2, id
    if (nd(n)%ival == I_ARGC) then
      call callrt(RT_ARGC)
      return
    end if
    a = nd(n)%a
    b = nd(a)%next
    id = nd(n)%ival
    select case (id)
    case (I_ABS)
      call gen_int(a)
      call abs_int()
    case (I_MOD, I_MODULO)
      call gen_div(a, b)
      call mov(EAX, EDX)
      if (id == I_MODULO) then
        l = newlabel()
        call test_reg(EAX)
        call jcc(CC_E, l)
        call op_int(OP_XOR, EDX, ECX)
        call jcc(CC_NS, l)
        call op_int(OP_ADD, EAX, ECX)
        call setlabel(l)
      end if
    case (I_MIN, I_MAX)
      call gen_int(a)
      do while (b /= 0)
        call second(b)
        call op_int(OP_CMP, EAX, ECX)
        l = newlabel()
        if (id == I_MIN) call jcc(CC_LE, l)
        if (id == I_MAX) call jcc(CC_GE, l)
        call mov(EAX, ECX)
        call setlabel(l)
        b = nd(b)%next
      end do
    case (I_SIGN)
      call gen_int(a)
      call abs_int()
      call second(b)
      call test_reg(ECX)
      l = newlabel()
      call jcc(CC_NS, l)
      call neg_int(EAX)
      call setlabel(l)
    case (I_IAND, I_IOR, I_IEOR)
      call gen_int(a)
      call second(b)
      if (id == I_IAND) call op_int(OP_AND, EAX, ECX)
      if (id == I_IOR)  call op_int(OP_OR, EAX, ECX)
      if (id == I_IEOR) call op_int(OP_XOR, EAX, ECX)
    case (I_NOT)
      call gen_int(a)
      call invert(EAX)
    case (I_ISHFT)
      call gen_int(a)
      if (nd(b)%op == N_ICON) then
        l = nd(b)%ival
        if (abs(l) >= 32) then
          call load_imm(EAX, 0)
        else
          call shift_const_int(l)
        end if
      else
        l = newlabel()
        l2 = newlabel()
        call second(b)
        call test_reg(ECX)
        call jcc(CC_NS, l)
        call neg_int(ECX)
        call shift_right_int()
        call jmp(l2)
        call setlabel(l)
        call shift_left_int()
        call setlabel(l2)
        l = newlabel()                    ! shift by 32 gives 0
        call compare_byte(ECX, 32)
        call jcc(CC_L, l)
        call load_imm(EAX, 0)
        call setlabel(l)
      end if
    case (I_BTEST)
      if (is_long(a)) then
        call shift_count(a, b)
        call neg_int(ECX)
        call callrt(RT_LSHIFT)
        call op_const_int(OP_AND, 1)
        return
      end if
      call gen_int(a)
      call second(b)
      call shift_right_int()
      call op_const_int(OP_AND, 1)
    case (I_NINT, I_FLOOR, I_CEIL)
      call gen_real(a, .true.)
      if (id == I_NINT)  call callrt(RT_NINT)
      if (id == I_FLOOR) call callrt(RT_FLOOR)
      if (id == I_CEIL)  call callrt(RT_CEIL)
    case (I_LEN)
      call gen_len(a)
      call mov(EAX, EDX)
    case (I_LEN_TRIM)
      call gen_chr(a)
      call callrt(RT_TRIM)
      call mov(EAX, EDX)
    case (I_IACHAR)
      call gen_byte(a)
    case (I_INDEX, I_SCAN, I_VERIFY)
      l = temp(PAIR)
      call gen_int(nd(b)%next)
      call push(EAX)
      call gen_chr(b)
      call store_word(EAX, frame(l))
      call store_word(EDX, frame(l + WORD))
      call gen_chr(a)
      call mov(ESI, EAX)
      call mov(ECX, EDX)
      call load_word(EDI, frame(l))
      call load_word(EDX, frame(l + WORD))
      call pop(EAX)
      if (id == I_INDEX)  call callrt(RT_INDEX)
      if (id == I_SCAN)   call callrt(RT_SCAN)
      if (id == I_VERIFY) call callrt(RT_VERIFY)
    case (I_PRESENT)
      l = newlabel()
      call load_word(EAX, frame_op(nd(a)%sym, arg_slot(nd(a)%sym)))
      call test_reg(EAX)
      call jcc(CC_E, l)
      call load_imm(EAX, 1)
      call setlabel(l)
    case (I_SAME_TYPE, I_EXTENDS)
      if (nd(a)%rank > 0 .or. nd(b)%rank > 0) then
        t = temp(WORD)
        call type_word(a)
        call store_word(EAX, frame(t))
        call type_word(b)
        call mov(EBX, EAX)
        call load_word(EAX, frame(t))
      else
        t = object_desc(a)
        l = object_desc(b)
        call load_word(EAX, frame(t + WORD))
        call load_word(EBX, frame(l + WORD))
      end if
      if (id == I_SAME_TYPE) then
        call equal_to_one()
      else
        call callrt(RT_EXTENDS)
      end if
    case (I_ASSOCIATED)
      if (is_proc_pointer(a)) then
        call compare_procedures(a, b)
        return
      end if
      t = ptr_desc(a)
      if (b == 0) then
        call load_word(EAX, frame(t))
        call nonzero_to_one()
      else
        l = ptr_desc(b)
        call lea(EAX, frame(t))
        call lea(EBX, frame(l))
        call load_imm(ECX, nd(a)%rank)
        call callrt(RT_ASSOCIATED)
      end if
    case (I_ALLOCATED)
      call bind_node(a)
      call load_word(EAX, desc_op(nd(a)%sym, 0))
      call nonzero_to_one()
    case (I_MERGE)
      l = newlabel()
      l2 = newlabel()
      call gen_cond(nd(b)%next, l, .false.)
      call gen_int(a)
      call jmp(l2)
      call setlabel(l)
      call gen_int(b)
      call setlabel(l2)
    case (I_LOC)
      call array_start(a)
    case default
      call fail_at(nd(n)%line, 'internal error: gen_int_intr')
    end select
  end subroutine gen_int_intr

  ! ---------------------------------------------------------------- integer(8) in edx:eax
  recursive subroutine gen_long(n)
    integer, intent(in) :: n
    integer :: a, b
    type(opnd) :: o
    a = nd(n)%a
    b = nd(n)%b
    select case (nd(n)%op)
    case (N_ICON)
      call load_long_const(low_word(nd(n)%lval), high_word(nd(n)%lval))
    case (N_VAR, N_ELEM, N_CUR, N_TMP, N_COMP, N_PTR)
      call gen_addr(n, o)
      call load_long(o)
    case (N_RED)
      call gen_red(n)
    case (N_SIZE, N_EXT, N_LBD)            ! only for x64, see widened
      call gen_int(n)
    case (N_TRANSFER)
      call gen_transfer(n)
    case (N_CALL)
      call gen_call(nd(n)%sym, nd(n)%a, 0)
    case (N_PAREN)
      call gen_long(a)
    case (N_ADD)
      call long_operation(OP_ADD, a, b)
    case (N_SUB)
      call long_operation(OP_SUB, a, b)
    case (N_MUL)
      call long_operands(a, b)
      if (x64) then
        call multiply_long()
      else
        call callrt(RT_LMUL)
      end if
    case (N_DIV)
      call long_operands(a, b)
      if (x64) then
        call divide_long()
      else
        call callrt(RT_LDIV)
      end if
    case (N_POW)
      call long_operands(a, b)
      call callrt(RT_LPOW)
    case (N_NEG)
      call gen_long(a)
      call neg_long()
    case (N_CVT)
      if (nd(a)%ty == TY_INT) then
        call gen_int(a)
        call extend_to_long()
      else
        call gen_real(a, .true.)
        if (x64) then
          call truncate_long()
        else
          call load_imm(ECX, 0)
          call callrt(RT_LROUND)
        end if
      end if
    case (N_INTR)
      call gen_long_intr(n)
    case default
      call fail_at(nd(n)%line, 'internal error: gen_long')
    end select
  end subroutine gen_long

  recursive subroutine long_operation(op, a, b)            ! add, sub, and, or, xor
    integer, intent(in) :: op, a, b
    if (x64 .and. nd(b)%op == N_ICON .and. below(nd(b)%lval, 2147483647_i8)) then
      call gen_long(a)
      call op_const_word(op, int(nd(b)%lval))
    else if (x64 .and. nd(b)%op /= N_ICON .and. is_leaf(b)) then
      call gen_long(a)
      call load_op_word(op, EAX, leaf_op(b))
    else
      call long_operands(a, b)
      call op_long(op)
    end if
  end subroutine long_operation

  recursive subroutine long_operands(a, b)       ! a into edx:eax, b into ebx:ecx
    integer, intent(in) :: a, b
    call gen_long(a)
    call second_long(b)
  end subroutine long_operands

  recursive subroutine second_long(b)
    integer, intent(in) :: b
    if (nd(b)%op == N_ICON) then
      call load_other_const(low_word(nd(b)%lval), high_word(nd(b)%lval))
    else if (is_leaf(b)) then
      call load_other_long(leaf_op(b))
    else
      call push_long()
      call gen_long(b)
      call long_to_other()
      call pop_long()
    end if
  end subroutine second_long

  recursive subroutine shift_count(a, b)         ! a into edx:eax, the shift b into ecx
    integer, intent(in) :: a, b
    call gen_long(a)
    if (nd(b)%op == N_ICON) then
      call load_imm(ECX, nd(b)%ival)
    else
      call push_long()
      call gen_int(b)
      call mov(ECX, EAX)
      call pop_long()
    end if
  end subroutine shift_count

  recursive subroutine gen_long_intr(n)
    integer, intent(in) :: n
    integer :: a, b, id, l, l2
    a = nd(n)%a
    b = nd(a)%next
    id = nd(n)%ival
    select case (id)
    case (I_ABS, I_SIGN)
      l = newlabel()
      call gen_long(a)
      call test_long_sign()
      call jcc(CC_NS, l)
      call neg_long()
      call setlabel(l)
      if (id == I_ABS) return
      l = newlabel()
      call second_long(b)
      call test_other_sign()
      call jcc(CC_NS, l)
      call neg_long()
      call setlabel(l)
    case (I_MOD)
      call long_operands(a, b)
      if (x64) then
        call divide_long()
      else
        call callrt(RT_LDIV)
      end if
      call other_to_long()
    case (I_MODULO)
      call long_operands(a, b)
      call callrt(RT_LMODULO)
    case (I_MIN, I_MAX)
      call gen_long(a)
      do while (b /= 0)
        call second_long(b)
        call compare_longs_less()
        l = newlabel()
        if (id == I_MIN) call jcc(CC_L, l)
        if (id == I_MAX) call jcc(CC_GE, l)
        call other_to_long()
        call setlabel(l)
        b = nd(b)%next
      end do
    case (I_IAND, I_IOR, I_IEOR)
      if (id == I_IAND) call long_operation(OP_AND, a, b)
      if (id == I_IOR)  call long_operation(OP_OR, a, b)
      if (id == I_IEOR) call long_operation(OP_XOR, a, b)
    case (I_NOT)
      call gen_long(a)
      call invert_long()
    case (I_ISHFT)
      if (x64 .and. nd(b)%op == N_ICON .and. abs(nd(b)%ival) < 64) then
        call gen_long(a)
        call shift_const_long(nd(b)%ival)
        return
      end if
      call shift_count(a, b)
      call callrt(RT_LSHIFT)
    case (I_NINT, I_FLOOR, I_CEIL)
      call gen_real(a, .true.)
      call load_imm(ECX, id - I_NINT + 1)
      call callrt(RT_LROUND)
    case (I_MERGE)
      l = newlabel()
      l2 = newlabel()
      call gen_cond(nd(b)%next, l, .false.)
      call gen_long(a)
      call jmp(l2)
      call setlabel(l)
      call gen_long(b)
      call setlabel(l2)
    case (I_LOC)
      call array_start(a)
    case (I_FUNLOC)
      call procedure_value(a)
    case default
      call fail_at(nd(n)%line, 'internal error: gen_long_intr')
    end select
  end subroutine gen_long_intr

  ! ---------------------------------------------------------------- conditions
  ! jump to l if the value of n equals sense, else fall through
  recursive subroutine gen_cond(n, l, sense)
    integer, intent(in) :: n, l
    logical, intent(in) :: sense
    integer :: a, b, k, cc, skip
    logical :: both
    a = nd(n)%a
    b = nd(n)%b
    select case (nd(n)%op)
    case (N_LCON)
      if ((nd(n)%ival /= 0) .eqv. sense) call jmp(l)
    case (N_NOT)
      call gen_cond(a, l, .not. sense)
    case (N_PAREN)
      call gen_cond(a, l, sense)
    case (N_AND, N_OR)
      both = nd(n)%op == N_AND
      if (sense .eqv. both) then
        skip = newlabel()
        call gen_cond(a, skip, .not. both)
        call gen_cond(b, l, sense)
        call setlabel(skip)
      else
        call gen_cond(a, l, sense)
        call gen_cond(b, l, sense)
      end if
    case (N_CMP)
      k = nd(n)%ival
      if (is_long(a)) then
        call long_operands(a, b)
        cc = compare_longs(int_cc(k))
        if (.not. sense) cc = ieor(cc, 1)
        call jcc(cc, l)
        return
      end if
      if (nd(a)%ty == TY_CPX) then
        call compare_cpx(a, b, l, sense .eqv. k == K_EQ)
        return
      end if
      select case (nd(a)%ty)
      case (TY_REAL)
        call gen_two(a, b)                ! st1 = a, st0 = b
        if (k == K_GT .or. k == K_GE) call fswap()
        call fcompare(k == K_EQ .or. k == K_NE)
        select case (k)
        case (K_EQ);       cc = CC_E
        case (K_NE);       cc = CC_NE
        case (K_LE, K_GE); cc = CC_AE
        case default;      cc = CC_A
        end select
      case (TY_CHR)
        if (nd(a)%clen == 1 .and. nd(b)%clen == 1) then
          if (nd(b)%op == N_SCON) then
            call gen_byte(a)
            call op_const_int(OP_CMP, iachar(data_char(nd(b)%ival + 1)))
          else
            call gen_byte(b)
            call push(EAX)
            call gen_byte(a)
            call pop(ECX)
            call op_int(OP_CMP, EAX, ECX)
          end if
          cc = int_cc(k)
          if (.not. sense) cc = ieor(cc, 1)
          call jcc(cc, l)
          return
        end if
        call gen_chr(b)
        call push(EDX)
        call push(EAX)
        call gen_chr(a)
        call mov(ESI, EAX)
        call mov(ECX, EDX)
        call pop(EDI)
        call pop(EDX)
        call callrt(RT_CCOMP)
        call test_reg(EAX)
        cc = int_cc(k)
      case default
        call gen_int(a)
        if (nd(b)%op == N_ICON .and. nd(b)%ival == 0) then
          call test_reg(EAX)
        else if (is_leaf(b)) then
          call alu_leaf(OP_CMP, b)
        else
          call second(b)
          call op_int(OP_CMP, EAX, ECX)
        end if
        cc = int_cc(k)
      end select
      if (.not. sense) cc = ieor(cc, 1)
      call jcc(cc, l)
    case default
      call gen_int(n)
      call test_reg(EAX)
      cc = CC_E
      if (sense) cc = CC_NE
      call jcc(cc, l)
    end select
  end subroutine gen_cond

  integer function int_cc(k)
    integer, intent(in) :: k
    integer, parameter :: t(6) = [CC_E, CC_NE, CC_L, CC_LE, CC_G, CC_GE]
    int_cc = t(k)
  end function int_cc

  subroutine round4()
    integer :: t, save_top
    if (x64) then
      call fround4()
      return
    end if
    save_top = ftop
    t = temp(4)
    call fstore(4, frame(t))
    call fload(4, frame(t))
    ftop = save_top
  end subroutine round4

  type(opnd) function real_const(n)
    integer, intent(in) :: n
    integer :: w(2)
    if (nd(n)%kd == 8) then
      w = transfer(nd(n)%rval, w)
      call data_align(8)
      real_const%disp = ndata
      call data_int(w(1))
      call data_int(w(2))
    else
      w(1) = transfer(real(nd(n)%rval), w(1))
      call data_align(4)
      real_const%disp = ndata
      call data_int(w(1))
    end if
    real_const%seg = SEG_DATA
  end function real_const

  recursive logical function gen_fused(n) result(done)     ! c + a * b with one rounding, if possible
    integer, intent(in) :: n
    integer :: a, b, c, op
    type(opnd) :: o
    done = .false.
    if (fdepth > 2) return
    if (.not. fusible(n, a, b, c, op)) return
    if (nd(a)%call) return
    if (b /= 0) then
      if (nd(b)%call) return
    end if
    call gen_real(c, .true.)
    fdepth = fdepth + 1
    call gen_real(a, .true.)
    fdepth = fdepth + 1
    if (b == 0) then
      call fused(nd(n)%kd, op, .false., .true.)
    else if (any(nd(b)%op == [N_VAR, N_CUR, N_TMP]) .or. ((nd(b)%op == N_ELEM .or. nd(b)%op == N_COMP))) then
      call gen_addr(b, o)
      call fused(nd(n)%kd, op, .false., .false., o)
    else
      call gen_real(b, .true.)
      call fused(nd(n)%kd, op, .false., .false.)
    end if
    fdepth = fdepth - 2
    done = .true.
  end function gen_fused

  ! a into st1, b into st0
  recursive subroutine gen_two(a, b)
    integer, intent(in) :: a, b
    integer :: t, save_top
    call gen_real(a, .true.)
    if (nd(b)%call .or. fdepth >= 3) then
      save_top = ftop
      t = temp(8)
      call fstore(8, frame(t))
      call gen_real(b, .true.)
      call fload(8, frame(t))
      call fswap()
      ftop = save_top
    else
      fdepth = fdepth + 1
      call gen_real(b, .true.)
      fdepth = fdepth - 1
    end if
  end subroutine gen_two

  recursive subroutine two_reals(kd, op, a, b)             ! a op b in 64-bit programs; b is not simple
    integer, intent(in) :: kd, op, a, b
    integer :: t, save_top
    type(opnd) :: o
    logical :: either
    either = op == F_ADD .or. op == F_MUL
    if (either .and. .not. nd(b)%call .and. (nd(a)%op == N_RCON .or. nd(a)%op == N_TMP .or. &
        (nd(a)%op == N_VAR .and. nd(a)%bind == 0))) then
      call gen_real(b, .true.)
      if (nd(a)%op == N_RCON) then
        o = real_const(a)
      else
        fdepth = fdepth + 1
        call gen_addr(a, o)
        fdepth = fdepth - 1
      end if
      call fload_op(kd, op, o)
    else if (nd(b)%call .or. fdepth >= 4) then
      save_top = ftop
      t = temp(8)
      call gen_real(a, .true.)
      call fstore(kd, frame(t))
      call gen_real(b, .true.)
      if (either) then
        call fload_op(kd, op, frame(t))
      else
        call fload(kd, frame(t))
        call fop_reversed(kd, op)
      end if
      ftop = save_top
    else
      call gen_real(a, .true.)
      fdepth = fdepth + 1
      call gen_real(b, .true.)
      fdepth = fdepth - 1
      call fop(kd, op)
    end if
  end subroutine two_reals

  ! exact = .true.: the value must be rounded to its kind (real(4) only)
  recursive subroutine gen_real(n, exact)
    integer, intent(in) :: n
    logical, intent(in) :: exact
    integer :: a, b, t, ext, save_top
    logical :: is8, inexact
    type(opnd) :: o
    a = nd(n)%a
    b = nd(n)%b
    is8 = nd(n)%kd == 8
    inexact = .false.
    if (fma) then
      if (gen_fused(n)) return
    end if
    select case (nd(n)%op)
    case (N_RCON)
      if (nd(n)%rval == 1 .and. .not. (x64 .and. nd(n)%kd == 4)) then
        call fload_one()
      else if (nd(n)%rval == 0 .and. sign(1.0_dp, nd(n)%rval) > 0) then
        call fload_zero()
      else
        call fload(nd(n)%kd, real_const(n))
      end if
    case (N_VAR, N_ELEM, N_CUR, N_TMP, N_COMP, N_PTR)
      call gen_addr(n, o)
      call fload(nd(n)%kd, o)
    case (N_RED)
      call gen_red(n)
    case (N_PAREN)
      call gen_real(a, exact)
      return
    case (N_ADD, N_SUB, N_MUL, N_DIV)
      select case (nd(n)%op)
      case (N_ADD); ext = F_ADD
      case (N_MUL); ext = F_MUL
      case (N_SUB); ext = F_SUB
      case default; ext = F_DIV
      end select
      if (.not. nd(b)%call .and. any(nd(b)%op == [N_RCON, N_VAR, N_CUR, N_TMP, N_ELEM, N_COMP])) then
        call gen_real(a, .true.)
        if (nd(b)%op == N_RCON) then
          o = real_const(b)
        else
          fdepth = fdepth + 1
          call gen_addr(b, o)
          fdepth = fdepth - 1
        end if
        call fload_op(nd(n)%kd, ext, o)
      else if (x64) then
        call two_reals(nd(n)%kd, ext, a, b)
      else
        call gen_two(a, b)
        call fop(nd(n)%kd, ext)
      end if
      inexact = .true.
    case (N_POW)
      if (nd(b)%ty == TY_INT) then
        if (nd(b)%op == N_ICON .and. nd(b)%lval == 2) then
          call gen_real(a, .true.)
          call fsquare(nd(n)%kd)
        else
          save_top = ftop
          if (nd(b)%call) then
            t = temp(8)
            call gen_real(a, .true.)
            call fstore(8, frame(t))
            call gen_exponent(b)
            call fload(8, frame(t))
          else
            call gen_real(a, .true.)
            fdepth = fdepth + 1
            call gen_exponent(b)
            fdepth = fdepth - 1
          end if
          ftop = save_top
          if (is_long(b)) then
            call callrt(merge(RT_POWL8, RT_POWL4, is8))
          else if (is8) then
            call callrt(RT_POWI8)
          else
            call callrt(RT_POWI4)
          end if
        end if
      else
        call gen_two(a, b)
        call callrt(RT_POWR)
      end if
      inexact = .true.
    case (N_NEG)
      call gen_real(a, exact)
      call fneg()
      return
    case (N_CVT)
      if (is_long(a)) then
        save_top = ftop
        t = temp(8)
        call gen_long(a)
        call save_long(frame(t))
        call fload_long(frame(t), nd(n)%kd)
        if (.not. x64) then               ! round it
          call fstore(nd(n)%kd, frame(t))
          call fload(nd(n)%kd, frame(t))
        end if
        ftop = save_top
        return
      else if (nd(a)%ty == TY_INT) then
        if (is_leaf(a) .and. nd(a)%op /= N_ICON) then
          call fload_int(leaf_op(a))
        else
          call gen_int(a)
          save_top = ftop
          t = temp(4)
          call store_int(EAX, frame(t))
          call fload_int(frame(t))
          ftop = save_top
        end if
      else
        call gen_real(a, .true.)
      end if
      inexact = .true.
    case (N_CALL)
      call gen_call(nd(n)%sym, nd(n)%a, 0)
    case (N_TRANSFER)
      call gen_transfer(n)
    case (N_INTR)
      call gen_real_intr(n, inexact)
    case default
      call fail_at(nd(n)%line, 'internal error: gen_real')
    end select
    if (inexact .and. exact .and. .not. is8) call round4()
  end subroutine gen_real

  recursive subroutine gen_exponent(b)
    integer, intent(in) :: b
    if (is_long(b)) then
      call gen_long(b)
    else
      call gen_int(b)
    end if
  end subroutine gen_exponent

  recursive subroutine gen_real_intr(n, inexact)
    integer, intent(in) :: n
    logical, intent(out) :: inexact
    integer :: a, b, id, t, l, l2, save_top
    type(opnd) :: o
    a = nd(n)%a
    b = nd(a)%next
    id = nd(n)%ival
    inexact = .true.
    select case (id)
    case (I_ABS)
      if (nd(a)%ty == TY_CPX) then
        save_top = ftop
        t = temp(16)
        call gen_cpx(a, t)
        call fload(nd(a)%kd, frame(t))
        call fload(nd(a)%kd, frame(t + nd(a)%kd))
        call callrt(RT_HYPOT)
        ftop = save_top
        return
      end if
      call gen_real(a, .true.)
      call fabs()
      inexact = .false.
    case (I_REAL, I_AIMAG)                 ! part of a complex expression
      save_top = ftop
      t = temp(16)
      call gen_cpx(a, t)
      call fload(nd(a)%kd, frame(t + merge(nd(a)%kd, 0, id == I_AIMAG)))
      ftop = save_top
      inexact = .false.
    case (I_SQRT)
      call gen_real(a, .true.)
      call fsqrt(nd(n)%kd)
    case (I_SIGN)
      save_top = ftop
      t = temp(8)
      call gen_real(b, .true.)
      call fstore(8, frame(t))
      call gen_real(a, .true.)
      call fabs()
      call test_real_sign(frame(t))
      l = newlabel()
      call jcc(CC_E, l)
      call fneg()
      call setlabel(l)
      ftop = save_top
      inexact = .false.
    case (I_MIN, I_MAX)
      save_top = ftop
      t = temp(8)
      o = frame(t)
      call gen_real(a, .true.)
      do while (b /= 0)
        call fstore(8, o)
        call gen_real(b, .true.)
        call settle(8)
        call fcompare_at(o)
        l = newlabel()
        if (id == I_MIN) call jcc(CC_BE, l)
        if (id == I_MAX) call jcc(CC_AE, l)
        call fdrop()
        call fload(8, o)
        call setlabel(l)
        b = nd(b)%next
      end do
      ftop = save_top
      inexact = .false.
    case (I_MERGE)
      l = newlabel()
      l2 = newlabel()
      call gen_cond(nd(b)%next, l, .false.)
      call gen_real(a, .true.)
      call settle(nd(n)%kd)
      call jmp(l2)
      call other_path()
      call setlabel(l)
      call gen_real(b, .true.)
      call settle(nd(n)%kd)
      call setlabel(l2)
      inexact = .false.
    case (I_MOD, I_MODULO, I_ATAN2)
      call gen_two(a, b)
      if (id == I_MOD)    call callrt(RT_FMOD)
      if (id == I_MODULO) call callrt(RT_FMODULO)
      if (id == I_ATAN2)  call callrt(RT_ATAN2)
    case default
      call gen_real(a, .true.)
      select case (id)
      case (I_SIN);   call callrt(RT_SIN)
      case (I_COS);   call callrt(RT_COS)
      case (I_TAN);   call callrt(RT_TAN)
      case (I_ASIN);  call callrt(RT_ASIN)
      case (I_ACOS);  call callrt(RT_ACOS)
      case (I_ATAN);  call callrt(RT_ATAN)
      case (I_EXP);   call callrt(RT_EXP)
      case (I_LOG);   call callrt(RT_LOG)
      case (I_LOG10); call callrt(RT_LOG10)
      case (I_SINH);  call callrt(RT_SINH)
      case (I_COSH);  call callrt(RT_COSH)
      case (I_TANH);  call callrt(RT_TANH)
      case (I_AINT);  call callrt(RT_AINT)
      case (I_ANINT); call callrt(RT_ANINT)
      case default;   call fail_at(nd(n)%line, 'internal error: gen_real_intr')
      end select
    end select
  end subroutine gen_real_intr

  ! ---------------------------------------------------------------- characters
  ! ---------------------------------------------------------------- complex numbers
  ! The value goes into the frame at offset t. The parts are computed by real expressions on
  ! temporaries, so they are rounded like all other reals.
  recursive subroutine gen_cpx(n, t)
    integer, intent(in) :: n, t
    integer :: a, b, x, y, kd, save_top
    type(opnd) :: o
    a = nd(n)%a
    b = nd(n)%b
    kd = nd(n)%kd
    save_top = ftop
    select case (nd(n)%op)
    case (N_VAR, N_ELEM, N_CUR, N_TMP, N_COMP, N_PTR)
      call gen_addr(n, o)
      call fetch_cpx(o, t, kd)
    case (N_PAREN)
      call gen_cpx(a, t)
    case (N_CALL)
      call gen_call(nd(n)%sym, a, t)
    case (N_RED, N_TRANSFER)
      if (nd(n)%op == N_RED) call gen_red(n)
      if (nd(n)%op == N_TRANSFER) call gen_transfer(n)
      call fetch_cpx(indirect(ESI, 0), t, kd)
    case (N_CPX)
      call put_real(a, kd, t)
      call put_real(b, kd, t + kd)
    case (N_CVT)
      if (nd(a)%ty == TY_CPX) then
        x = temp(16)
        call gen_cpx(a, x)
        call put_real(part(x, nd(a)%kd, 0), kd, t)
        call put_real(part(x, nd(a)%kd, 1), kd, t + kd)
      else
        call put_real(convert(a, TY_REAL, kd), kd, t)
        call put_real(mk_real(0.0_dp, kd), kd, t + kd)
      end if
    case (N_NEG)
      x = temp(16)
      call gen_cpx(a, x)
      call put_real(raw(N_NEG, TY_REAL, kd, part(x, kd, 0), 0), kd, t)
      call put_real(raw(N_NEG, TY_REAL, kd, part(x, kd, 1), 0), kd, t + kd)
    case (N_ADD, N_SUB, N_MUL, N_DIV)
      x = temp(16)
      call gen_cpx(a, x)
      y = temp(16)
      call gen_cpx(b, y)
      select case (nd(n)%op)
      case (N_MUL)
        call multiply_cpx(t, x, y, kd)
      case (N_DIV)
        call divide_cpx(t, x, y, kd)
      case default
        call put_real(raw(nd(n)%op, TY_REAL, kd, part(x, kd, 0), part(y, kd, 0)), kd, t)
        call put_real(raw(nd(n)%op, TY_REAL, kd, part(x, kd, 1), part(y, kd, 1)), kd, t + kd)
      end select
    case (N_POW)
      x = temp(16)
      call gen_cpx(a, x)
      if (nd(b)%ty == TY_INT) then
        call power_cpx(t, x, b, kd)
      else                                 ! exp(b * log(a)); 0 if a is 0
        call put_real(mk_real(0.0_dp, kd), kd, t)
        call put_real(mk_real(0.0_dp, kd), kd, t + kd)
        a = newlabel()
        call jump_if_zero(x, kd, a)
        y = temp(16)
        call gen_cpx(b, y)
        call function_cpx(I_LOG, x, 8, x, kd)
        call put_pair(raw(N_CVT, TY_REAL, 8, part(y, kd, 1), 0), raw(N_CVT, TY_REAL, 8, part(y, kd, 0), 0), y + 8, y, 8)
        call multiply_cpx(x, x, y, 8)
        call function_cpx(I_EXP, t, kd, x, 8)
        call setlabel(a)
      end if
    case (N_INTR)
      call gen_cpx_intr(n, t)
    case default
      call fail_at(nd(n)%line, 'internal error: gen_cpx')
    end select
    ftop = save_top
  end subroutine gen_cpx

  subroutine fetch_cpx(o, t, kd)
    type(opnd), intent(in) :: o
    integer, intent(in) :: t, kd
    type(opnd) :: h
    integer :: i
    h = o
    if (x64) then
      call copy_cpx(o, frame(t), kd)
      return
    end if
    do i = 0, 2 * kd - 4, 4
      call load_int(EDX, h)
      call store_int(EDX, frame(t + i))
      h%disp = h%disp + 4
    end do
  end subroutine fetch_cpx

  subroutine copy_cpx(from, to, kd)        ! as two real numbers, so that they can be in registers
    type(opnd), intent(in) :: from, to
    integer, intent(in) :: kd
    type(opnd) :: f, t
    f = from
    t = to
    f%disp = f%disp + kd
    t%disp = t%disp + kd
    call fload(kd, from)
    call fload(kd, f)
    call fstore(kd, t)
    call fstore(kd, to)
  end subroutine copy_cpx

  logical function steady(o)               ! an address without registers that are used for something else soon
    type(opnd), intent(in) :: o
    steady = (o%base < 0 .or. o%base == EBP .or. o%base >= 10) .and. (o%idx < 0 .or. o%idx >= 10)
  end function steady

  integer function part(t, kd, k)          ! real (0) or imaginary part (1) of the temporary at t
    integer, intent(in) :: t, kd, k
    part = leaf_node(N_TMP, TY_REAL, kd, 0, t + k * kd)
  end function part

  recursive subroutine put_real(n, kd, t)
    integer, intent(in) :: n, kd, t
    call gen_real(n, .false.)
    call fstore(kd, frame(t))
  end subroutine put_real

  recursive subroutine put_pair(a, b, ta, tb, kd)        ! both are evaluated before one is stored
    integer, intent(in) :: a, b, ta, tb, kd
    integer :: h
    h = temp(8)
    call put_real(a, kd, h)
    call put_real(b, kd, tb)
    call fload(kd, frame(h))
    call fstore(kd, frame(ta))
  end subroutine put_pair

  recursive subroutine multiply_cpx(t, x, y, kd)
    integer, intent(in) :: t, x, y, kd
    integer :: p, q, r, s
    p = raw(N_MUL, TY_REAL, kd, part(x, kd, 0), part(y, kd, 0))
    q = raw(N_MUL, TY_REAL, kd, part(x, kd, 1), part(y, kd, 1))
    r = raw(N_MUL, TY_REAL, kd, part(x, kd, 0), part(y, kd, 1))
    s = raw(N_MUL, TY_REAL, kd, part(x, kd, 1), part(y, kd, 0))
    call put_pair(raw(N_SUB, TY_REAL, kd, p, q), raw(N_ADD, TY_REAL, kd, r, s), t, t + kd, kd)
  end subroutine multiply_cpx

  recursive subroutine divide_cpx(t, x, y, kd)   ! by the ratio of the parts of y (Smith's method)
    integer, intent(in) :: t, x, y, kd
    integer :: q, d, n, l, l2, k, p, r
    q = temp(8)
    d = temp(8)
    l = newlabel()
    l2 = newlabel()
    n = raw(N_CMP, TY_LOG, 4, real_function(I_ABS, part(y, kd, 0), kd), real_function(I_ABS, part(y, kd, 1), kd))
    nd(n)%ival = K_LT
    call gen_cond(n, l, .false.)
    do k = 1, 0, -1                        ! k: the larger part of y
      call put_real(raw(N_DIV, TY_REAL, kd, part(y, kd, 1 - k), part(y, kd, k)), kd, q)
      n = raw(N_MUL, TY_REAL, kd, part(y, kd, 1 - k), part(q, kd, 0))
      call put_real(raw(N_ADD, TY_REAL, kd, n, part(y, kd, k)), kd, d)
      p = raw(N_MUL, TY_REAL, kd, part(x, kd, 1 - k), part(q, kd, 0))
      p = raw(N_ADD, TY_REAL, kd, p, part(x, kd, k))
      if (k == 1) then
        r = raw(N_SUB, TY_REAL, kd, raw(N_MUL, TY_REAL, kd, part(x, kd, 1), part(q, kd, 0)), part(x, kd, 0))
      else
        r = raw(N_SUB, TY_REAL, kd, part(x, kd, 1), raw(N_MUL, TY_REAL, kd, part(x, kd, 0), part(q, kd, 0)))
      end if
      call put_pair(raw(N_DIV, TY_REAL, kd, p, part(d, kd, 0)), raw(N_DIV, TY_REAL, kd, r, part(d, kd, 0)), t, t + kd, kd)
      if (k == 1) call jmp(l2)
      if (k == 1) call setlabel(l)
    end do
    call setlabel(l2)
  end subroutine divide_cpx

  recursive subroutine power_cpx(t, x, b, kd)    ! t = x**b by repeated squaring; changes x
    integer, intent(in) :: t, x, b, kd
    integer :: e, one, l, top, done, k
    logical :: first
    one = temp(16)
    if (nd(b)%op == N_ICON) then
      if (below(nd(b)%lval, 65_i8)) then
        k = nd(b)%ival
        if (k <= 0) call put_one(merge(t, one, k == 0), kd)
        if (k < 0) call divide_cpx(x, one, x, kd)
        k = abs(k)
        first = .true.
        do while (k > 0)
          if (mod(k, 2) == 1) then
            if (first) call fetch_cpx(frame(x), t, kd)
            if (.not. first) call multiply_cpx(t, t, x, kd)
            first = .false.
          end if
          k = k / 2
          if (k > 0) call multiply_cpx(x, x, x, kd)
        end do
        return
      end if
    end if
    e = temp(8)
    call gen_exponent(b)
    if (.not. is_long(b)) call extend_to_long()
    call save_long(frame(e))
    call put_one(t, kd)
    l = newlabel()
    top = newlabel()
    done = newlabel()
    call compare_long_zero(frame(e))             ! negative: (1/x)**(-b)
    call jcc(CC_GE, top)
    call load_long(frame(e))
    call neg_long()
    call save_long(frame(e))
    call put_one(one, kd)
    call divide_cpx(x, one, x, kd)
    call setlabel(top)
    call load_long(frame(e))
    call halve_long()
    call save_long(frame(e))
    call jcc(CC_AE, l)
    call multiply_cpx(t, t, x, kd)
    call setlabel(l)
    call test_long_at(frame(e))
    call jcc(CC_E, done)
    call multiply_cpx(x, x, x, kd)
    call jmp(top)
    call setlabel(done)
  end subroutine power_cpx

  subroutine put_one(t, kd)
    integer, intent(in) :: t, kd
    call put_real(mk_real(1.0_dp, kd), kd, t)
    call put_real(mk_real(0.0_dp, kd), kd, t + kd)
  end subroutine put_one

  subroutine jump_if_zero(x, kd, l)
    integer, intent(in) :: x, kd, l
    integer :: one
    one = temp(16)
    call put_real(mk_real(0.0_dp, kd), kd, one)
    call put_real(mk_real(0.0_dp, kd), kd, one + kd)
    call compare_temps(x, one, kd, l, .true.)
  end subroutine jump_if_zero

  recursive subroutine compare_cpx(a, b, l, equal)       ! jump to l if a and b are equal, or if not
    integer, intent(in) :: a, b, l
    logical, intent(in) :: equal
    integer :: x, y, save_top
    save_top = ftop
    x = temp(16)
    call gen_cpx(a, x)
    y = temp(16)
    call gen_cpx(b, y)
    call compare_temps(x, y, nd(a)%kd, l, equal)
    ftop = save_top
  end subroutine compare_cpx

  recursive subroutine compare_temps(x, y, kd, l, equal)
    integer, intent(in) :: x, y, kd, l
    logical, intent(in) :: equal
    integer :: p, q
    p = raw(N_CMP, TY_LOG, 4, part(x, kd, 0), part(y, kd, 0))
    nd(p)%ival = K_EQ
    q = raw(N_CMP, TY_LOG, 4, part(x, kd, 1), part(y, kd, 1))
    nd(q)%ival = K_EQ
    call gen_cond(raw(N_AND, TY_LOG, 4, p, q), l, equal)
  end subroutine compare_temps

  integer function real_function(id, x, kd)
    integer, intent(in) :: id, x, kd
    real_function = raw(N_INTR, TY_REAL, kd, x, 0)
    nd(real_function)%ival = id
  end function real_function

  recursive subroutine gen_cpx_intr(n, t)
    integer, intent(in) :: n, t
    integer :: a, b, x, l, l2, kd, id
    a = nd(n)%a
    b = nd(a)%next
    kd = nd(n)%kd
    id = nd(n)%ival
    select case (id)
    case (I_MERGE)
      l = newlabel()
      l2 = newlabel()
      call gen_cond(nd(b)%next, l, .false.)
      call gen_cpx(a, t)
      call jmp(l2)
      call setlabel(l)
      call gen_cpx(b, t)
      call setlabel(l2)
    case (I_CONJG)
      x = temp(16)
      call gen_cpx(a, x)
      call put_real(part(x, kd, 0), kd, t)
      call put_real(raw(N_NEG, TY_REAL, kd, part(x, kd, 1), 0), kd, t + kd)
    case default
      x = temp(16)
      call gen_cpx(a, x)
      call function_cpx(id, t, kd, x, kd)
    end select
  end subroutine gen_cpx_intr

  ! elementary function of the temporary x (kind kx) into t; everything is computed with kind 8
  recursive subroutine function_cpx(id, t, kd, x, kx)
    integer, intent(in) :: id, t, kd, x, kx
    integer :: f(4), re, im, d, n
    if (id == I_SQRT) then
      call sqrt_cpx(t, kd, x, kx)
      return
    end if
    select case (id)
    case (I_LOG)
      call fload(kx, frame(x))
      call fload(kx, frame(x + kx))
      call callrt(RT_LOGABS)
      f(1) = temp(8)
      call fstore(8, frame(f(1)))
      re = part(f(1), 8, 0)
      n = wide(1)
      im = real_function(I_ATAN2, n, 8)
      nd(n)%next = wide(0)
    case (I_EXP)
      call value(1, I_EXP, 0)
      re = times(part(f(1), 8, 0), real_function(I_COS, wide(1), 8))
      im = times(part(f(1), 8, 0), real_function(I_SIN, wide(1), 8))
    case (I_SIN, I_COS, I_TAN)
      call value(1, I_SIN, 0)
      call value(2, I_COS, 0)
      call value(3, I_SINH, 1)
      call value(4, I_COSH, 1)
      if (id == I_SIN) then
        re = times(part(f(1), 8, 0), part(f(4), 8, 0))
        im = times(part(f(2), 8, 0), part(f(3), 8, 0))
      else if (id == I_COS) then
        re = times(part(f(2), 8, 0), part(f(4), 8, 0))
        im = raw(N_NEG, TY_REAL, 8, times(part(f(1), 8, 0), part(f(3), 8, 0)), 0)
      else
        call quotient(1, 2, 3, 4)
      end if
    case default                           ! sinh, cosh, tanh
      call value(1, I_SINH, 0)
      call value(2, I_COSH, 0)
      call value(3, I_SIN, 1)
      call value(4, I_COS, 1)
      if (id == I_SINH) then
        re = times(part(f(1), 8, 0), part(f(4), 8, 0))
        im = times(part(f(2), 8, 0), part(f(3), 8, 0))
      else if (id == I_COSH) then
        re = times(part(f(2), 8, 0), part(f(4), 8, 0))
        im = times(part(f(1), 8, 0), part(f(3), 8, 0))
      else
        call quotient(1, 2, 3, 4)
      end if
    end select
    call put_pair(re, im, t, t + kd, kd)

  contains

    integer function wide(k)               ! part k of x with kind 8
      integer, intent(in) :: k
      wide = part(x, kx, k)
      if (kx == 4) wide = raw(N_CVT, TY_REAL, 8, wide, 0)
    end function wide

    integer function times(a, b)
      integer, intent(in) :: a, b
      times = raw(N_MUL, TY_REAL, 8, a, b)
    end function times

    subroutine value(i, fun, k)            ! f(i) = fun(part k of x)
      integer, intent(in) :: i, fun, k
      f(i) = temp(8)
      call put_real(real_function(fun, wide(k), 8), 8, f(i))
    end subroutine value

    ! tan(x+iy) = (sin x cos x + i sinh y cosh y) / (cos**2 x + sinh**2 y), tanh alike
    subroutine quotient(i, j, k, m)
      integer, intent(in) :: i, j, k, m
      integer :: p, q
      p = j
      q = k
      if (id == I_TANH) p = i
      if (id == I_TANH) q = m
      d = temp(8)
      call put_real(raw(N_ADD, TY_REAL, 8, times(part(f(p), 8, 0), part(f(p), 8, 0)), &
                        times(part(f(q), 8, 0), part(f(q), 8, 0))), 8, d)
      re = raw(N_DIV, TY_REAL, 8, times(part(f(i), 8, 0), part(f(j), 8, 0)), part(d, 8, 0))
      im = raw(N_DIV, TY_REAL, 8, times(part(f(k), 8, 0), part(f(m), 8, 0)), part(d, 8, 0))
    end subroutine quotient
  end subroutine function_cpx

  recursive subroutine sqrt_cpx(t, kd, x, kx)
    integer, intent(in) :: t, kd, x, kx
    integer :: w, d, r, k, n, l, l2, l3, m
    w = temp(16)
    do k = 0, 1
      call put_real(raw(N_CVT, TY_REAL, 8, part(x, kx, k), 0), 8, w + 8 * k)
    end do
    l2 = newlabel()
    l3 = newlabel()
    call put_real(mk_real(0.0_dp, 8), kd, t)
    call put_real(part(w, 8, 1), kd, t + kd)
    call jump_if_zero(w, 8, l2)
    d = temp(8)
    r = temp(16)
    call fload(8, frame(w))
    call fload(8, frame(w + 8))
    call callrt(RT_HYPOT)
    call fstore(8, frame(d))
    l = newlabel()
    n = raw(N_CMP, TY_LOG, 4, part(w, 8, 0), mk_real(0.0_dp, 8))
    nd(n)%ival = K_GE
    call gen_cond(n, l, .false.)
    do k = 0, 1                            ! the part without cancellation comes first
      n = raw(merge(N_ADD, N_SUB, k == 0), TY_REAL, 8, part(d, 8, 0), part(w, 8, 0))
      n = raw(N_MUL, TY_REAL, 8, n, mk_real(0.5_dp, 8))
      call put_real(real_function(I_SQRT, n, 8), 8, r + 8 * k)
      n = raw(N_DIV, TY_REAL, 8, part(w, 8, 1), part(r, 8, k))
      n = raw(N_MUL, TY_REAL, 8, n, mk_real(0.5_dp, 8))
      if (k == 1) n = real_function(I_ABS, n, 8)
      call put_real(n, 8, r + 8 - 8 * k)
      if (k == 0) then
        call jmp(l3)
        call setlabel(l)
      end if
    end do
    m = part(r, 8, 1)
    n = real_function(I_SIGN, m, 8)
    nd(m)%next = part(w, 8, 1)
    call put_real(n, 8, r + 8)
    call setlabel(l3)
    call put_real(part(r, 8, 0), kd, t)
    call put_real(part(r, 8, 1), kd, t + kd)
    call setlabel(l2)
  end subroutine sqrt_cpx

  recursive subroutine gen_byte(n)         ! code of the first character of n, which is not empty -> eax
    integer, intent(in) :: n
    if (nd(n)%op == N_SCON) then
      call load_imm(EAX, iachar(data_char(nd(n)%ival + 1)))
      return
    else if (nd(n)%op == N_INTR) then
      if (nd(n)%ival == I_ACHAR) then
        call gen_int(nd(n)%a)
        return
      end if
    end if
    call gen_chr(n)
    call load_byte(EAX, indirect(EAX, 0))
  end subroutine gen_byte

  recursive subroutine gen_chr(n)
    integer, intent(in) :: n
    integer :: t, k, m, l, l2, a, b
    integer :: parts(100)
    type(opnd) :: o
    a = nd(n)%a
    select case (nd(n)%op)
    case (N_SCON)
      o%seg = SEG_DATA
      o%disp = nd(n)%ival
      call lea(EAX, o)
      call load_imm(EDX, nd(n)%clen)
    case (N_PAREN)
      call gen_chr(a)
    case (N_VAR, N_ELEM, N_CUR, N_COMP)
      call gen_addr(n, o)
      call lea(EAX, o)
      if (nd(n)%clen >= 0) then
        call load_imm(EDX, nd(n)%clen)
      else if (nd(n)%op == N_CUR .and. nd(n)%ls /= 0) then
        call load_word(EDX, frame(nd(n)%ls))
      else
        call load_word(EDX, len_op(nd(n)%sym))
      end if
    case (N_PTR)
      t = ptr_desc(n)
      call need_target(t)
      call load_word(EAX, frame(t))
      call load_word(EDX, frame(t + WORD))
      if (nd(n)%clen >= 0) call load_imm(EDX, nd(n)%clen)
    case (N_TSTR)
      call load_word(EAX, frame(nd(n)%cur))
      call load_word(EDX, frame(nd(n)%cur + WORD))
    case (N_CAT)
      m = 0
      call flatten(n, parts, m)
      t = temp(PAIR * m)
      do k = 1, m
        call gen_chr(parts(k))
        call store_word(EAX, frame(t + PAIR * (k - 1)))
        call store_word(EDX, frame(t + PAIR * (k - 1) + WORD))
      end do
      call lea(EAX, frame(t))
      call load_imm(ECX, m)
      call callrt(RT_CONCAT)
      nstr = nstr + 1
    case (N_SUBSTR)
      call gen_substring(n)
    case (N_TRANSFER)
      call gen_transfer(n)
    case (N_CALL)
      t = temp(PAIR)
      call gen_call(nd(n)%sym, a, t)
      call load_word(EAX, frame(t))
      call load_word(EDX, frame(t + WORD))
      nstr = nstr + 1
    case (N_INTR)
      b = nd(a)%next
      select case (nd(n)%ival)
      case (I_TRIM)
        call gen_chr(a)
        call callrt(RT_TRIM)
      case (I_ADJUSTL, I_ADJUSTR)
        call gen_chr(a)
        if (nd(n)%ival == I_ADJUSTL) call callrt(RT_ADJUSTL)
        if (nd(n)%ival == I_ADJUSTR) call callrt(RT_ADJUSTR)
        nstr = nstr + 1
      case (I_REPEAT)
        t = temp(WORD)
        call gen_int(b)
        call store_word(EAX, frame(t))
        call gen_chr(a)
        call load_word(ECX, frame(t))
        call callrt(RT_REPEAT)
        nstr = nstr + 1
      case (I_ACHAR)
        call gen_int(a)
        call push(EAX)
        call load_imm(EAX, 1)
        call callrt(RT_SALLOC)
        call pop(ECX)
        call store_byte(ECX, indirect(EAX, 0))
        call load_imm(EDX, 1)
        nstr = nstr + 1
      case (I_MERGE)
        l = newlabel()
        l2 = newlabel()
        call gen_cond(nd(b)%next, l, .false.)
        call gen_chr(a)
        call jmp(l2)
        call setlabel(l)
        call gen_chr(b)
        call setlabel(l2)
      case default
        call fail_at(nd(n)%line, 'internal error: gen_chr')
      end select
    case default
      call fail_at(nd(n)%line, 'internal error: gen_chr')
    end select
  end subroutine gen_chr

  recursive subroutine flatten(n, parts, m)      ! operands of a chain of //
    integer, intent(in) :: n
    integer, intent(inout) :: parts(100), m
    if (nd(n)%op == N_CAT) then
      call flatten(nd(n)%a, parts, m)
      call flatten(nd(n)%b, parts, m)
    else
      if (m == 100) call fail_at(nd(n)%line, 'too many operands of //')
      m = m + 1
      parts(m) = n
    end if
  end subroutine flatten

  recursive subroutine gen_substring(n)
    integer, intent(in) :: n
    integer :: a, lo, hi, tlo, thi, l
    a = nd(n)%a
    lo = nd(n)%b
    hi = nd(n)%c
    tlo = 0
    thi = 0
    if (nd(lo)%op /= N_ICON) then
      tlo = temp(WORD)
      call gen_int(lo)
      call store_word(EAX, frame(tlo))
    end if
    if (hi /= 0 .and. (nd(n)%clen < 0 .or. opt_check)) then
      if (nd(hi)%op /= N_ICON) then
        thi = temp(WORD)
        call gen_int(hi)
        call store_word(EAX, frame(thi))
      end if
    end if
    call gen_chr(a)
    if (opt_check) then                    ! 1 <= lo and hi <= length unless empty
      call store_word(EAX, frame(temp(WORD)))
      l = ftop
      call mov(ECX, EDX)
      if (hi == 0) then
        call mov(EAX, EDX)
      else if (thi /= 0) then
        call load_word(EAX, frame(thi))
      else
        call load_imm(EAX, nd(hi)%ival)
      end if
      call check_range(lo, tlo)
      call load_word(EAX, frame(-l))
    end if
    if (nd(n)%clen >= 0) then
      call load_imm(EDX, nd(n)%clen)
    else
      if (hi /= 0) then
        if (thi /= 0) then
          call load_word(EDX, frame(thi))
        else
          call load_imm(EDX, nd(hi)%ival)
        end if
      end if
      if (tlo /= 0) then                   ! edx = max(edx - lo + 1, 0)
        call load_op_word(OP_SUB, EDX, frame(tlo))
        call inc_reg(EDX)
      else if (nd(lo)%ival /= 1) then
        call sub_const(EDX, nd(lo)%ival - 1)
      end if
      l = newlabel()
      call test_reg(EDX)
      call jcc(CC_NS, l)
      call load_imm(EDX, 0)
      call setlabel(l)
    end if
    if (tlo /= 0) then
      call load_op_word(OP_ADD, EAX, frame(tlo))
      call dec_reg(EAX)
    else
      call op_const_word(OP_ADD, nd(lo)%ival - 1)
    end if
  end subroutine gen_substring

  subroutine check_range(lo, tlo)          ! eax = last position, ecx = length
    integer, intent(in) :: lo, tlo
    integer :: ok, bad
    ok = newlabel()
    bad = newlabel()
    if (tlo /= 0) then
      call load_op_word(OP_CMP, EAX, frame(tlo))
    else
      call op_const_word(OP_CMP, nd(lo)%ival)
    end if
    call jcc(CC_L, ok)
    call op_word(OP_CMP, EAX, ECX)
    call jcc(CC_G, bad)
    if (tlo /= 0) then
      call load_word(EAX, frame(tlo))
    else
      call load_imm(EAX, nd(lo)%ival)
    end if
    call test_reg(EAX)
    call jcc(CC_G, ok)
    call setlabel(bad)
    call load_imm(ECX, shown(check_line))
    call callrt(RT_BOUNDS)
    call setlabel(ok)
  end subroutine check_range

  ! frame word with the length of a character variable whose length is not constant
  type(opnd) function len_op(s)
    integer, intent(in) :: s
    if (own_length(s)) then
      len_op = desc_op(s, stride_at(1))
    else if (sy(s)%deflen) then
      len_op = desc_op(s, WORD)
    else
      len_op = frame_op(s, sy(s)%addr + WORD)
    end if
  end function len_op

  ! where a message is stored (iomsg=, errmsg= and the like): address in EAX, length in EDX. For
  ! character(len=:), allocatable, which gets the length of the message, the address of the descriptor and -1
  subroutine gen_text_place(n)
    integer, intent(in) :: n
    if (nd(n)%op == N_VAR) then
      if (sy(nd(n)%sym)%alloc .and. sy(nd(n)%sym)%deflen) then
        call bind_node(n)
        call lea(EAX, desc_op(nd(n)%sym, 0))
        call load_imm(EDX, -1)
        return
      end if
    end if
    call gen_chr(n)
  end subroutine gen_text_place

  recursive subroutine gen_len(n)          ! length of a character expression into EDX
    integer, intent(in) :: n
    if (nd(n)%clen >= 0) then
      call load_imm(EDX, nd(n)%clen)
    else if (nd(n)%ls /= 0 .and. nd(n)%rank > 0) then
      call load_word(EDX, frame(nd(n)%ls))
    else if (nd(n)%rank > 0 .and. nd(n)%op == N_CAT) then
      call gen_len(nd(n)%a)
      call push(EDX)
      call gen_len(nd(n)%b)
      call pop(EAX)
      call op_word(OP_ADD, EDX, EAX)
    else if (nd(n)%rank > 0 .and. (nd(n)%op == N_PAREN .or. nd(n)%op == N_XFORM .or. nd(n)%op == N_INTR)) then
      call gen_len(nd(n)%a)
    else if (nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM .or. nd(n)%op == N_SECT .or. nd(n)%op == N_CUR .or. &
             nd(n)%op == N_COMP) then
      call bind_node(n)
      call load_word(EDX, len_op(nd(n)%sym))
    else
      call gen_chr(n)
    end if
  end subroutine gen_len

  integer function arg_slot(s)             ! frame word that holds the address of argument s
    integer, intent(in) :: s
    arg_slot = sy(s)%addr
  end function arg_slot

  subroutine save_mark(slot)
    integer, intent(in) :: slot
    call load_word(EAX, string_pointer())
    call store_word(EAX, frame(slot))
  end subroutine save_mark

  subroutine release_strings(slot)
    integer, intent(in) :: slot
    call load_word(EAX, frame(slot))
    call callrt(RT_SRELEASE)
  end subroutine release_strings

  ! ---------------------------------------------------------------- calls
  ! arguments are pushed right to left as addresses (characters: address, length);
  ! allocatable and assumed-shape arguments as address of a descriptor. rd: frame offset of
  ! the descriptor for an array result, or 0
  subroutine push_link(p)                     ! static link: frame of the host procedure of p
    integer, intent(in) :: p
    if (owner(curscope) == pr(pr(p)%hostproc)%scope) then
      call push(EBP)
    else
      call push_at(frame(ARG1))
    end if
  end subroutine push_link

  ! word of the pair (address, static link) of a dummy procedure or procedure pointer; may load ECX
  type(opnd) function proc_op(s, off)
    integer, intent(in) :: s, off
    if (sy(s)%isdummy) then
      proc_op = frame_op(s, sy(s)%addr + off)
    else
      proc_op = desc_op(s, off)
    end if
  end function proc_op

  ! a procedure as argument: address and static link. Such a procedure is called with the link in
  ! EDX; internal procedures are entered through an adapter that puts it where they expect it
  subroutine push_procedure(s)
    integer, intent(in) :: s
    integer :: p, l
    if (is_indirect(s)) then
      if (opt_check .and. sy(s)%pointer) call error_if_zero(proc_op(s, 0), 5)
      call push_at(proc_op(s, WORD))
      call push_at(proc_op(s, 0))
      return
    end if
    p = sy(s)%proc
    if (pr(p)%bindc) then                     ! as C knows it
      call push_zero()
      if (pr(p)%external) then
        call push_import(import_of(p))
      else
        call push_code(pr(p)%centry)
      end if
      return
    end if
    if (pr(p)%hostproc == 0) then
      call push_zero()
      call push_code(pr(p)%label)
      return
    end if
    if (pr(p)%adapter == 0) then
      pr(p)%adapter = newlabel()
      l = newlabel()
      call jmp(l)
      call setlabel(pr(p)%adapter)
      call pop(EAX)
      call push(EDX)
      call push(EAX)
      call jmp(pr(p)%label)
      call setlabel(l)
    end if
    call push_link(p)
    call push_code(pr(p)%adapter)
  end subroutine push_procedure

  recursive subroutine gen_call(s, first, rd)
    integer, intent(in) :: s, first, rd
    integer :: p, k, n, i, bytes, t, save_top, save_depth, npack, d
    logical :: was_quiet
    integer :: args(MAXARG), pk(MAXARG), pd(MAXARG), pn(MAXARG), pa(MAXARG)
    integer :: nown, own(MAXARG), ownt(MAXARG), labsent, lpresent, saved_sp, atpass
    integer :: how(MAXARG), what(MAXARG), dest, dest_mode, vslot
    logical :: ownf(MAXARG), inl, in_register
    logical :: to_c                           ! a C function: one word for each argument
    integer :: volatile, words, kinds(4)
    type(opnd) :: o
    type(nest_t) :: c
    p = sy(s)%proc
    dest = destination
    dest_mode = destination_mode
    destination = 0
    vslot = sy(s)%vslot
    if (inlining .and. vslot >= 0) then      ! does the type matter at all?
      k = only_version(nd(sy(s)%selector)%kd, trim(sy(s)%name))
      if (k > 0) then
        p = k
        vslot = -1
      end if
    end if
    n = first
    do k = 1, pr(p)%nargs
      if (nd(n)%op == N_VAR .and. nd(n)%bind == 0) then    ! absent in a body that is translated in place
        if (sy(nd(n)%sym)%given == 2) nd(n)%op = N_ABSENT
      end if
      args(k) = n
      n = nd(n)%next
    end do
    bytes = 0
    npack = 0
    nown = 0
    atpass = 0
    save_top = ftop
    save_depth = fdepth
    fdepth = 0
    saved_sp = 0
    if (sy(s)%pointer .and. sy(s)%selector /= 0) call bind_node(sy(s)%selector)      ! object%pointer(...)
    if (opt_check .and. sy(s)%pointer) call error_if_zero(proc_op(s, 0), 5)
    to_c = pr(p)%bindc .and. (pr(p)%external .or. is_indirect(s))
    words = pr(p)%nargs
    kinds = 0
    volatile = 0
    if (to_c) then
      volatile = temp(PAIR)
      if (target_linux) volatile = temp(PAIR + 6 * 16)
      if (rd /= 0) then
        if (.not. fits_register(pr(p)%result)) words = words + 1
      end if
    end if
    if (is_indirect(s) .or. to_c) then        ! the callee may leave one word more on the stack
      saved_sp = temp(WORD)
      call store_word(ESP, frame(saved_sp))
    end if
    if (to_c .and. .not. target_linux) call align_stack(words)
    how = AS_PUSH
    what = 0
    inl = .false.
    if (inlining .and. .not. is_indirect(s) .and. .not. to_c .and. vslot < 0) inl = can_inline(p, args)
    was_quiet = co_quiet
    do i = pr(p)%nargs, 1, -1
      n = args(i)
      k = pr(p)%arg(i)
      co_quiet = was_quiet .or. sy(k)%co /= 0
      labsent = 0
      if (nd(n)%op == N_PAREN .and. nd(n)%rank == 0) then                  ! (x) is not the variable x
        if (nd(n)%ty == TY_DER .and. has_alloc_comp(nd(n)%ty, nd(n)%kd)) then
          nown = nown + 1
          own(nown) = object_copy(n)
          ownt(nown) = nd(n)%kd
          ownf(nown) = .false.
        else
          call hoist(n)
        end if
      end if
      if (inl) then
        call bind_argument(k, n, how(i), what(i), nown, own, ownt, ownf)
        if (how(i) /= AS_PUSH) cycle
      end if
      if (to_c .and. nd(n)%op == N_PROC) then
        call procedure_value(n)
        call push(EAX)
        cycle
      else if (to_c .and. sy(k)%value /= 0) then
        if (i + words - pr(p)%nargs <= 4 .and. nd(n)%ty == TY_REAL) kinds(i + words - pr(p)%nargs) = nd(n)%kd
        call push_value(n)
        cycle
      end if
      if (nd(n)%op == N_PROC) then
        call bind_node(n)
        call push_procedure(nd(n)%sym)
        bytes = bytes + PAIR
        cycle
      end if
      if (nd(n)%op == N_ABSENT) then
        call push_zero()
        bytes = bytes + WORD
        if (two_words(k) .and. .not. to_c) then
          call push_zero()
          bytes = bytes + WORD
        end if
        cycle
      end if
      if (sy(k)%optional .and. nd(n)%op == N_VAR .and. nd(n)%bind == 0) then
        if (sy(nd(n)%sym)%optional) then      ! pass on an argument that may be absent
          if (sy(k)%rank > 0 .and. .not. has_desc(k) .and. .not. contiguous(n)) &
            call fail_at(nd(n)%line, 'passing this optional argument on is not supported yet')
          labsent = newlabel()
          lpresent = newlabel()
          call const_op_word(OP_CMP, frame_op(nd(n)%sym, arg_slot(nd(n)%sym)), 0)
          call jcc(CC_NE, lpresent)
          call push_zero()
          if (two_words(k) .and. .not. to_c) call push_zero()
          call jmp(labsent)
          call setlabel(lpresent)
        end if
      end if
      if (may_be_missing(k, n)) then          ! an unallocated variable or null pointer
        call bind_node(n)
        if (labsent == 0) labsent = newlabel()
        lpresent = newlabel()
        call const_op_word(OP_CMP, desc_op(nd(n)%sym, 0), 0)
        call jcc(CC_NE, lpresent)
        call push_zero()
        if (two_words(k) .and. .not. to_c) call push_zero()
        call jmp(labsent)
        call setlabel(lpresent)
      end if
      if (owned_result(n) .and. .not. two_words(k)) then
        d = object_desc(n)
        nown = nown + 1
        own(nown) = d
        ownt(nown) = 0
        ownf(nown) = .true.
        call push_at(frame(d))
        bytes = bytes + WORD
        cycle
      end if
      if (sy(k)%poly .and. two_words(k)) then ! type, address
        if (sy(k)%rank == 0 .and. nd(n)%ty == TY_CHR) then
          d = any_object(n)
          call push_at(frame(d + WORD))
          call push_at(frame(d))
          bytes = bytes + PAIR
          if (labsent /= 0) call setlabel(labsent)
          cycle
        end if
        if (sy(k)%rank == 0 .and. (is_class(n) .or. owned_result(n))) then
          d = object_desc(n)
          if (owned_result(n)) then
            nown = nown + 1
            own(nown) = d
            ownt(nown) = 0
            ownf(nown) = .true.
          end if
          call push_at(frame(d + WORD))
          call push_at(frame(d))
          bytes = bytes + PAIR
          if (labsent /= 0) call setlabel(labsent)
          if (i == sy(s)%vpass) atpass = bytes
          cycle
        end if
        call type_word(n)
        call push(EAX)
        bytes = bytes + WORD
      end if
      if (sy(k)%pointer) then
        if (nd(n)%ty == TY_CHR) then
          call load_imm(EDX, max(nd(n)%clen, 0))
          call push(EDX)
          bytes = bytes + WORD
        end if
        t = 0
        if (nd(n)%op == N_VAR) then
          if (sy(nd(n)%sym)%pointer) t = 1
          if (sy(k)%poly .and. .not. is_class(n)) t = 0
        end if
        if (t == 1) then
          call bind_node(n)
          call gen_desc(nd(n)%sym)
        else if (sy(k)%poly) then
          d = typed_desc(n)
          call lea(EAX, frame(d))
        else
          d = ptr_desc(n)
          call lea(EAX, frame(d))
        end if
        call push(EAX)
        bytes = bytes + WORD
      else if (sy(k)%alloc .or. sy(k)%ashape) then
        d = 0
        if (nd(n)%op /= N_VAR) d = arr_desc(n, c, .false.)
        if (nd(n)%ty == TY_CHR .and. .not. sy(k)%poly) then          ! length, descriptor
          call gen_len(n)
          call push(EDX)
          bytes = bytes + WORD
        end if
        if (nd(n)%op == N_VAR) then
          call bind_node(n)
          if (sy(k)%ashape) call need_allocated(nd(n)%sym)
          if (noted(n)) d = arr_desc(n, c, .false.)
          call gen_desc(nd(n)%sym)
        else
          call lea(EAX, frame(d))
        end if
        call push(EAX)
        bytes = bytes + WORD
      else if (sy(k)%rank > 0 .and. nd(n)%rank > 0 .and. .not. contiguous(n)) then
        d = arr_desc(n, c, .false.)           ! pass a packed copy if necessary
        if (nd(n)%ty == TY_CHR) then
          call gen_len(n)
          if (.not. to_c) call push(EDX)
          bytes = bytes + WORD
        end if
        npack = npack + 1
        pd(npack) = d
        pn(npack) = n
        pa(npack) = k
        pk(npack) = temp(WORD)
        call load_elem_size(n)
        call lea(EAX, frame(d))
        call load_imm(ECX, nd(n)%rank)
        call callrt(RT_PACK)
        call store_word(EAX, frame(pk(npack)))
        call push(EAX)
        bytes = bytes + WORD
      else if (nd(n)%ty == TY_CHR) then
        if (shares_text(n, args(1:pr(p)%nargs), i)) call hoist(n)
        call gen_chr(n)
        if (.not. to_c) call push(EDX)
        call push(EAX)
        bytes = bytes + PAIR
      else
        if (.not. better_copied(k, n) .and. (nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM .or. nd(n)%op == N_CUR .or. &
            nd(n)%op == N_TMP .or. nd(n)%op == N_COMP .or. nd(n)%op == N_PTR .or. by_address(nd(n)%ty))) then
          t = 0
          if (nd(n)%op == N_VAR) then
            if (sy(nd(n)%sym)%store == S_DUMMY .and. .not. has_desc(nd(n)%sym)) t = 1
          end if
          if (t == 1) then
            call push_at(frame_op(nd(n)%sym, sy(nd(n)%sym)%addr))
          else
            call gen_addr(n, o)
            if ((nd(n)%op == N_CALL .or. nd(n)%op == N_STRUCT) .and. has_alloc_comp(nd(n)%ty, nd(n)%kd)) then
              nown = nown + 1                 ! a temporary object to be freed after the call
              own(nown) = o%disp
              ownt(nown) = nd(n)%kd
              ownf(nown) = nd(n)%op == N_CALL
            end if
            call push_op(o)
          end if
        else
          t = temp(8)
          if (nd(n)%ty == TY_REAL) then
            call gen_real(n, .false.)
            call fstore(nd(n)%kd, frame(t))
          else if (is_long(n)) then
            call gen_long(n)
            call save_long(frame(t))
          else
            call gen_int(n)
            call store_int(EAX, frame(t))
          end if
          call push_op(frame(t))
        end if
        bytes = bytes + WORD
      end if
      if (labsent /= 0) call setlabel(labsent)
    end do
    co_quiet = was_quiet
    if (inl) then                             ! what is on the stack goes into the frame
      do i = 1, pr(p)%nargs
        if (how(i) /= AS_PUSH) cycle
        how(i) = AS_REFERENCE
        what(i) = temp(PAIR)
        call pop(EAX)
        call store_word(EAX, frame(what(i)))
        if (.not. two_words(pr(p)%arg(i))) cycle
        call pop(EAX)
        call store_word(EAX, frame(what(i) + WORD))
      end do
      bytes = 0
    end if
    if (dest /= 0) call clear_destination(dest, dest_mode)
    in_register = rd == 0 .and. dest == 0
    if (inl) then
      n = rd
      if (in_register .and. pr(p)%result /= 0) n = temp(8)
      call inline_call(p, how, what, n, dest)
      if (in_register .and. pr(p)%result /= 0) then
        k = pr(p)%result
        if (sy(k)%ty == TY_REAL) then
          call fload(sy(k)%kd, frame(n))
        else if (sy(k)%kd == 8) then
          call load_long(frame(n))
        else
          call load_int(EAX, frame(n))
        end if
      end if
    else
    if (dest /= 0) then
      call gen_addr(dest, o)
      call lea(EAX, o)
      call push(EAX)
      bytes = bytes + WORD
    end if
    if (rd /= 0) then
      call lea(EAX, frame(rd))
      call push(EAX)
      bytes = bytes + WORD
    end if
    if (to_c .and. target_wasm .and. is_indirect(s) .and. .not. in_own_text()) &
      call fail('C functions cannot be called with -wasm')
    if (to_c .and. target_linux) then
      if (rd /= 0) call pop(EAX)
      if (is_indirect(s)) call load_word(EAX, proc_op(s, 0))
      if (target_arm) then
        call call_arm(p, is_indirect(s), rd, volatile, saved_sp)
      else
        call call_linux(p, is_indirect(s), rd, volatile, saved_sp)
      end if
      bytes = 0
    else if (to_c) then
      if (rd /= 0 .and. words == pr(p)%nargs) call pop(EAX)          ! the result comes in a register
      if (is_indirect(s)) call load_word(EAX, proc_op(s, 0))
      call keep_volatile(volatile, .true.)
      call load_arguments(words, kinds)
      if (is_indirect(s)) then
        call call_eax()
      else
        call call_import(import_of(p))
      end if
      call keep_volatile(volatile, .false.)
      call load_word(ESP, frame(saved_sp))
      if (rd /= 0 .and. words == pr(p)%nargs) call store_small(frame(rd), c_size(pr(p)%result))
      if (in_register .and. pr(p)%result /= 0) then
        k = pr(p)%result
        if (sy(k)%ty == TY_INT .and. sy(k)%kd == 4) call extend_int()
      end if
      bytes = 0
    else if (is_indirect(s)) then
      call load_word(EDX, proc_op(s, WORD))
      call call_at(proc_op(s, 0))
      call load_word(ESP, frame(saved_sp))
      bytes = 0
    else if (vslot >= 0) then                 ! by the table in front of the type information
      if (atpass > 0) then
        call load_stack_word(EAX, bytes - atpass + WORD)   ! the type passed with the object
      else
        call type_word(sy(s)%selector)
      end if
      call call_entry(EAX, -20 - 4 * vslot)
    else
      if (pr(p)%hostproc > 0) then
        call push_link(p)
        bytes = bytes + WORD
      end if
      call calllab(pr(p)%label)
    end if
    if (bytes > 0) then
      call drop_arguments(bytes)
    end if
    n = pr(p)%result
    if (n /= 0 .and. in_register) then
      if (sy(n)%ty == TY_REAL) call real_result(sy(n)%kd)
    end if
    end if
    if (npack > 0 .or. c%nheap > 0 .or. nown > 0) then      ! keep the result while cleaning up
      t = 0
      n = pr(p)%result
      if (n /= 0 .and. in_register) then
        t = temp(8)
        if (sy(n)%ty == TY_REAL) then
          call fstore(8, frame(t))
        else
          call save_long(frame(t))
        end if
      end if
      do i = 1, npack
        call load_elem_size(pn(i))
        call lea(EAX, frame(pd(i)))
        call load_word(EBX, frame(pk(i)))
        call load_imm(ECX, nd(pn(i))%rank)
        k = 1
        if (sy(pa(i))%intent == 1) k = 0
        if (nd(pn(i))%op /= N_VAR .and. nd(pn(i))%op /= N_SECT) k = 0
        call load_imm(ESI, k)
        call callrt(RT_UNPACK)
      end do
      do i = 1, nown
        if (ownt(i) == 0) then
          call free_result(own(i))
        else
          call free_object(own(i), ownt(i), ownf(i))
        end if
      end do
      call nest_free(c)
      if (t /= 0) then
        if (sy(n)%ty == TY_REAL) then
          call fload(8, frame(t))
        else
          call load_long(frame(t))
        end if
      end if
    end if
    ftop = save_top
    fdepth = save_depth
  end subroutine gen_call

  ! ---------------------------------------------------------------- C
  integer function c_size(s)                  ! bytes of the argument or result s
    integer, intent(in) :: s
    c_size = type_size(sy(s)%ty, sy(s)%kd, sy(s)%clen)
  end function c_size

  logical function fits_register(s)           ! or is the object s passed by its address?
    integer, intent(in) :: s
    fits_register = any(c_size(s) == [1, 2, 4, 8])
  end function fits_register

  recursive subroutine push_value(n)          ! an argument with the attribute value for a C function
    integer, intent(in) :: n
    integer :: t, bytes
    type(opnd) :: o
    if (nd(n)%ty == TY_CHR) then
      call gen_byte(n)
    else if (nd(n)%ty == TY_REAL) then
      t = temp(8)
      call gen_real(n, .false.)
      call fstore(nd(n)%kd, frame(t))
      call push_at(frame(t))
      return
    else if (by_address(nd(n)%ty)) then       ! a copy
      bytes = type_size(nd(n)%ty, nd(n)%kd, 0)
      t = temp((bytes + 7) / 8 * 8)
      call gen_addr(n, o)
      call lea(ESI, o)
      call lea(EDI, frame(t))
      call copy_size(bytes)
      if (any(bytes == [1, 2, 4, 8]) .and. .not. target_linux) then
        call push_at(frame(t))
      else
        call push_op(frame(t))
      end if
      return
    else if (is_long(n)) then
      call gen_long(n)
    else
      call gen_int(n)
    end if
    call push(EAX)
  end subroutine push_value

  ! ---- the calling convention of Linux (System V). Objects up to 16 bytes are divided into parts of 8 bytes, for general
  ! registers (1) or XMM registers (2); n = 0: larger ones, which are on the stack
  subroutine parts_of(ty, kd, n, class)
    integer, intent(in) :: ty, kd
    integer, intent(out) :: n, class(2)
    integer :: bytes
    class = 0
    bytes = type_size(ty, kd, 1)
    n = (bytes + 7) / 8
    if (n > 2) then
      n = 0
      return
    end if
    call look(ty, kd, 0)
  contains
    recursive subroutine look(ty, kd, at)
      integer, intent(in) :: ty, kd, at
      integer :: c, i
      select case (ty)
      case (TY_REAL)
        if (class(at/8+1) == 0) class(at/8+1) = 2
      case (TY_CPX)
        call look(TY_REAL, kd, at)
        call look(TY_REAL, kd, at + kd)
      case (TY_DER)
        c = td(kd)%first
        do while (c /= 0)
          do i = 0, product(sy(c)%ext(1:sy(c)%rank)) - 1
            call look(sy(c)%ty, sy(c)%kd, at + sy(c)%addr + i * type_size(sy(c)%ty, sy(c)%kd, max(sy(c)%clen, 1)))
          end do
          c = sy(c)%nextcomp
        end do
      case default
        class(at/8+1) = 1
      end select
    end subroutine look
  end subroutine parts_of

  ! the function p, or the one at the address in EAX. The arguments are on the stack: values, or addresses of objects
  subroutine call_linux(p, indirect_call, rd, volatile, saved_sp)
    integer, intent(in) :: p, rd, volatile, saved_sp
    logical, intent(in) :: indirect_call
    integer :: i, k, s, n, class(2), bytes, room, general, real_ones, reg(2, MAXARG), parts(MAXARG), classes(2, MAXARG), t, r
    logical :: object(MAXARG)
    r = pr(p)%result
    call keep_volatile_linux(volatile, .true.)
    if (indirect_call) call mov_high(11, EAX)
    call mov(EBX, ESP)
    general = 0
    real_ones = 0
    room = 0
    if (rd /= 0) then
      call parts_of(sy(r)%ty, sy(r)%kd, n, class)
      if (n == 0) general = 1              ! the address of the result
    end if
    do i = 1, pr(p)%nargs                  ! reg: number of the register, or place on the stack if parts = 0
      s = pr(p)%arg(i)
      object(i) = .false.
      n = 1
      class = 1
      if (sy(s)%cls /= C_PROC .and. sy(s)%value /= 0) then
        call parts_of(sy(s)%ty, sy(s)%kd, n, class)
        object(i) = by_address(sy(s)%ty)
      end if
      if (n > 0) then
        if (general + count(class(1:n) == 1) > 6 .or. real_ones + count(class(1:n) == 2) > 8) n = 0
      end if
      parts(i) = n
      classes(:, i) = class
      do k = 1, n
        if (class(k) == 1) then
          general = general + 1
          reg(k, i) = general
        else
          reg(k, i) = real_ones
          real_ones = real_ones + 1
        end if
      end do
      if (n > 0) cycle
      reg(1, i) = room
      bytes = 8
      if (object(i)) bytes = (type_size(sy(s)%ty, sy(s)%kd, 1) + 7) / 8 * 8
      room = room + bytes
    end do
    call align_down()
    room = (room + 15) / 16 * 16
    if (room > 0) call drop_arguments(-room)
    do i = 1, pr(p)%nargs                  ! those on the stack
      if (parts(i) > 0) cycle
      call load_word(EAX, indirect(EBX, 8 * i - 8))
      if (.not. object(i)) then
        call store_word(EAX, indirect(ESP, reg(1, i)))
        cycle
      end if
      s = pr(p)%arg(i)
      do k = 0, type_size(sy(s)%ty, sy(s)%kd, 1) - 1, 8
        call load_word(ECX, indirect(EAX, k))
        call store_word(ECX, indirect(ESP, reg(1, i) + k))
      end do
    end do
    do i = 1, pr(p)%nargs
      if (parts(i) == 0) cycle
      if (object(i)) call load_word(EAX, indirect(EBX, 8 * i - 8))
      do k = 1, parts(i)
        if (object(i)) then
          call load_c_register(classes(k, i), reg(k, i), indirect(EAX, 8 * k - 8))
        else
          call load_c_register(classes(k, i), reg(k, i), indirect(EBX, 8 * i - 8))
        end if
      end do
    end do
    if (rd /= 0) then
      call parts_of(sy(r)%ty, sy(r)%kd, n, class)
      if (n == 0) call lea(EDI, frame(rd))
    end if
    call load_imm(EAX, real_ones)          ! for functions with a variable number of arguments
    if (indirect_call) then
      call call_r11()
    else
      call call_import(import_of(p))
    end if
    call keep_volatile_linux(volatile, .false.)
    call load_word(ESP, frame(saved_sp))
    if (rd /= 0) then
      if (n == 0) return
      t = temp(16)
      general = 0
      real_ones = 0
      do k = 1, n
        if (class(k) == 1) then
          call store_word(merge(EAX, EDX, general == 0), frame(t + 8 * k - 8))
          general = 1
        else
          call store_c_real(real_ones, frame(t + 8 * k - 8), 8)
          real_ones = 1
        end if
      end do
      call lea(ESI, frame(t))
      call lea(EDI, frame(rd))
      call copy_size(c_size(r))
    else if (r /= 0) then
      if (sy(r)%ty == TY_INT .and. sy(r)%kd == 4) call extend_int()
    end if
  end subroutine call_linux

  ! the same as entry_for_c, which see
  subroutine entry_for_linux(p)
    integer, intent(in) :: p
    integer, parameter :: RESULT_AT = -80, HIDDEN_AT = -88
    integer :: i, k, s, r, n, class(2), general, real_ones, above, below, at(MAXARG)
    logical :: large
    r = pr(p)%result
    large = .false.
    call new_block()
    call setlabel(pr(p)%centry)
    call push(EBP)
    call mov(EBP, ESP)
    below = -HIDDEN_AT                     ! room for all arguments
    do i = 1, pr(p)%nargs
      below = below + 16
    end do
    call drop_arguments(-(below + 15) / 16 * 16)
    general = 0
    real_ones = 0
    if (r /= 0) then
      if (by_address(sy(r)%ty)) then
        call parts_of(sy(r)%ty, sy(r)%kd, n, class)
        large = n == 0
      end if
    end if
    if (large) then
      general = 1
      call store_word(EDI, frame(HIDDEN_AT))
    end if
    above = 16
    below = HIDDEN_AT
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      n = 1
      class = 1
      if (sy(s)%cls /= C_PROC .and. sy(s)%value /= 0) call parts_of(sy(s)%ty, sy(s)%kd, n, class)
      if (n > 0) then
        if (general + count(class(1:n) == 1) > 6 .or. real_ones + count(class(1:n) == 2) > 8) n = 0
      end if
      if (n == 0) then
        at(i) = above
        above = above + 8
        if (sy(s)%cls /= C_PROC .and. sy(s)%value /= 0) above = at(i) + (c_size(s) + 7) / 8 * 8
        cycle
      end if
      below = below - 8 * n
      at(i) = below
      do k = 1, n
        if (class(k) == 1) then
          general = general + 1
          call store_c_register(general, below + 8 * k - 8)
        else
          call store_c_real(real_ones, frame(below + 8 * k - 8), 8)
          real_ones = real_ones + 1
        end if
      end do
    end do
    call store_word(EBX, frame(-8))        ! what C expects unchanged
    do k = 12, 15
      call move_high(k, 64 - 8 * k, .true.)
    end do
    do i = pr(p)%nargs, 1, -1
      s = pr(p)%arg(i)
      if (sy(s)%cls == C_PROC) then
        call push_zero()
        call push_at(frame(at(i)))
        cycle
      end if
      if (sy(s)%ty == TY_CHR) then
        call load_imm(EAX, 1)
        call push(EAX)
      end if
      if (sy(s)%value /= 0) then
        call push_op(frame(at(i)))
      else
        call push_at(frame(at(i)))
      end if
    end do
    if (r /= 0) then
      if (large) then
        call push_at(frame(HIDDEN_AT))
      else if (by_address(sy(r)%ty)) then
        call push_op(frame(RESULT_AT))
      end if
    end if
    call calllab(pr(p)%label)
    if (r /= 0) then
      if (large) then
        call load_word(EAX, frame(HIDDEN_AT))
      else if (by_address(sy(r)%ty)) then
        call parts_of(sy(r)%ty, sy(r)%kd, n, class)
        do k = n, 1, -1
          if (class(k) == 2) then
            call load_c_register(2, count(class(1:k-1) == 2), frame(RESULT_AT + 8 * k - 8))
          else
            call load_word(merge(EAX, EDX, count(class(1:k-1) == 1) == 0), frame(RESULT_AT + 8 * k - 8))
          end if
        end do
      end if
    end if
    do k = 12, 15
      call move_high(k, 64 - 8 * k, .false.)
    end do
    call load_word(EBX, frame(-8))
    call leave_entry()
  end subroutine entry_for_linux

  ! ---- the calling conventions of AArch64 (AAPCS64) and RISC-V (LP64D). An argument has up to 4 pieces, each in a
  ! register (reg: from 1) or on the stack (reg 0, at: offset). class 1: a word in a general register, 2: a real number.
  ! no pieces: a large object, passed by the address of a copy.
  ! AArch64: up to four real numbers of one kind are in a register each, other objects up to 16 bytes in general ones.
  ! RISC-V: an object of one or two numbers is in registers of their kind, if there are enough; real numbers go to
  ! general registers when the others are used up; two words can be half in a register and half on the stack.
  ! rdi to r9 are the first six general registers of the convention (see m_arm64, m_riscv64); the other two are the first
  ! two words on the stack here, rt/arm64.s and rt/riscv64.s put them into the registers and back
  subroutine c_pieces(ty, kd, t)
    integer, intent(in) :: ty, kd
    type(pieces_t), intent(out) :: t
    integer :: bytes, count, reals, at, k, off(5), size(5), class(5)
    bytes = type_size(ty, kd, 1)
    count = 0
    at = 0
    call look(ty, kd, at)
    reals = 0
    if (count <= 4) reals = count_true(class(1:count) == 2)
    if (target_riscv) then
      if (count <= 2 .and. reals > 0) t%n = count
    else if (count <= 4 .and. reals == count) then
      if (all(size(1:count) == size(1))) t%n = count
    end if
    if (t%n > 0) then
      t%off(1:count) = off(1:count)
      t%size(1:count) = size(1:count)
      t%class(1:count) = class(1:count)
      return
    end if
    if (bytes > 16) return
    t%n = (bytes + 7) / 8
    do k = 1, t%n
      t%off(k) = 8 * k - 8
      t%size(k) = 8
      t%class(k) = 1
    end do

  contains

    recursive subroutine look(ty, kd, at)      ! at: offset of the object
      integer, intent(in) :: ty, kd, at
      integer :: c, i
      if (count >= 5) return
      select case (ty)
      case (TY_CPX)
        call look(TY_REAL, kd, at)
        call look(TY_REAL, kd, at + kd)
      case (TY_DER)
        c = td(kd)%first
        do while (c /= 0)
          do i = 1, min(product(sy(c)%ext(1:sy(c)%rank)), 5)
            call look(sy(c)%ty, sy(c)%kd, at + sy(c)%addr + (i - 1) * type_size(sy(c)%ty, sy(c)%kd, 1))
          end do
          c = sy(c)%nextcomp
        end do
      case default
        count = count + 1
        off(count) = at
        class(count) = merge(2, 1, ty == TY_REAL)
        size(count) = merge(kd, 8, ty == TY_REAL)
      end select
    end subroutine look
  end subroutine c_pieces

  pure integer function count_true(l)
    logical, intent(in) :: l(:)
    count_true = count(l)
  end function count_true

  ! places of the arguments of p. object: passed by its value, and it is an object here; hidden: the first general register
  ! holds the address of the result
  subroutine c_places(p, a, object, room, hidden)
    integer, intent(in) :: p
    type(pieces_t), intent(out) :: a(MAXARG)
    logical, intent(out) :: object(MAXARG)
    integer, intent(out) :: room
    logical, intent(in) :: hidden
    type(pieces_t) :: t
    integer :: used(2), i, k, s, need(2)
    used = [merge(1, 0, hidden), 0]
    room = 16
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      object(i) = .false.
      t = pieces_t(n=1, class=1, size=8, off=0)
      if (sy(s)%cls /= C_PROC .and. sy(s)%value /= 0) then
        call c_pieces(sy(s)%ty, sy(s)%kd, t)
        object(i) = by_address(sy(s)%ty) .and. t%n > 0
        if (t%n == 0) t = pieces_t(n=1, class=1, size=8, off=0)              ! the address
      end if
      need = [count_true(t%class(1:t%n) == 1), count_true(t%class(1:t%n) == 2)]
      if (target_riscv .and. need(2) > 0 .and. any(used + need > 8)) then       ! as if they were integers
        k = 1
        if (object(i)) k = (type_size(sy(s)%ty, sy(s)%kd, 1) + 7) / 8
        t = pieces_t(n=k, class=1, size=8, off=[0, 8, 0, 0])
        need = [k, 0]
      end if
      if (all(used + need <= 8)) then
        do k = 1, t%n
          used(t%class(k)) = used(t%class(k)) + 1
          t%reg(k) = used(t%class(k))
        end do
      else
        if (.not. target_riscv) used(t%class(1)) = 8
        if (object(i) .and. t%class(1) == 2) then          ! on the stack it has its own form
          k = (type_size(sy(s)%ty, sy(s)%kd, 1) + 7) / 8
          t = pieces_t(n=k, class=1, size=8, off=[0, 8, 16, 24])
        end if
        do k = 1, t%n
          if (target_riscv .and. used(1) < 8) then
            used(1) = used(1) + 1
            t%reg(k) = used(1)
          else
            t%at(k) = room
            room = room + 8
          end if
        end do
      end if
      a(i) = t
    end do
  end subroutine c_places

  subroutine call_arm(p, indirect_call, rd, volatile, saved_sp)             ! like call_linux
    integer, intent(in) :: p, rd, volatile, saved_sp
    logical, intent(in) :: indirect_call
    type(pieces_t) :: a(MAXARG), t
    logical :: object(MAXARG), hidden
    integer :: room, i, k, r, w, used(2)
    type(opnd) :: o
    r = pr(p)%result
    t%n = 1
    if (rd /= 0) call c_pieces(sy(r)%ty, sy(r)%kd, t)
    hidden = target_riscv .and. t%n == 0
    call keep_volatile_linux(volatile, .true.)
    if (indirect_call) call mov_high(11, EAX)
    call mov(EBX, ESP)
    call c_places(p, a, object, room, hidden)
    call align_down()
    call drop_arguments(-(room + 15) / 16 * 16)
    do i = 1, pr(p)%nargs                  ! those on the stack
      if (object(i)) call load_word(EAX, indirect(EBX, 8 * i - 8))
      do k = 1, a(i)%n
        o = indirect(EBX, 8 * i - 8)
        if (object(i)) o = indirect(EAX, a(i)%off(k))
        if (a(i)%reg(k) == 0) then
          call load_word(ECX, o)
          call store_word(ECX, indirect(ESP, a(i)%at(k)))
        else if (a(i)%class(k) == 1 .and. a(i)%reg(k) > 6) then
          call load_word(ECX, o)
          call store_word(ECX, indirect(ESP, 8 * (a(i)%reg(k) - 7)))
        end if
      end do
    end do
    do i = 1, pr(p)%nargs
      if (all(a(i)%reg == 0)) cycle
      if (object(i)) call load_word(EAX, indirect(EBX, 8 * i - 8))
      do k = 1, a(i)%n
        if (a(i)%reg(k) == 0) cycle
        o = indirect(EBX, 8 * i - 8)
        if (object(i)) o = indirect(EAX, a(i)%off(k))
        if (a(i)%class(k) == 2) call load_c_real(a(i)%reg(k) - 1, o, a(i)%size(k))
        if (a(i)%class(k) == 1 .and. a(i)%reg(k) <= 6) call load_c_register(1, a(i)%reg(k), o)
      end do
    end do
    if (t%n == 0) call lea(merge(EDI, EAX, hidden), frame(rd))           ! x8 or a0: the place of the result
    if (indirect_call) then
      call call_r11()
    else
      call call_import(import_of(p))
    end if
    call keep_volatile_linux(volatile, .false.)
    call load_word(ESP, frame(saved_sp))
    if (rd /= 0) then
      if (t%n == 0) return
      w = temp(40)
      used = 0
      do k = 1, t%n                            ! words first: a small one is followed by the next number
        if (t%class(k) == 1) then
          call store_word(merge(EAX, EDX, used(1) == 0), frame(w + t%off(k)))
          used(1) = 1
        end if
      end do
      do k = 1, t%n
        if (t%class(k) == 2) then
          call store_c_real(used(2), frame(w + t%off(k)), t%size(k))
          used(2) = used(2) + 1
        end if
      end do
      call lea(ESI, frame(w))
      call lea(EDI, frame(rd))
      call copy_size(c_size(r))
    else if (r /= 0) then
      if (sy(r)%ty == TY_INT .and. sy(r)%kd == 4) call extend_int()
    end if
  end subroutine call_arm

  subroutine entry_for_arm(p)                  ! like entry_for_linux
    integer, intent(in) :: p
    integer, parameter :: RESULT_AT = -104, HIDDEN_AT = -112
    type(pieces_t) :: a(MAXARG), t
    logical :: object(MAXARG), result_object, hidden
    integer :: room, i, k, s, r, below, at(MAXARG), used(2), class, round
    r = pr(p)%result
    t%n = 1
    result_object = .false.
    if (r /= 0) then
      result_object = by_address(sy(r)%ty)
      if (result_object) call c_pieces(sy(r)%ty, sy(r)%kd, t)
    end if
    hidden = target_riscv .and. t%n == 0
    call new_block()
    call setlabel(pr(p)%centry)
    call e4(ior(ishft(-5, 24), int(z'1E0FF3')))                    ! endbr32: a mark for m_code
    call push(EBP)
    call mov(EBP, ESP)
    call c_places(p, a, object, room, hidden)
    call drop_arguments(-(-HIDDEN_AT + 40 * pr(p)%nargs + 15) / 16 * 16)
    if (hidden) then
      call store_c_register(1, HIDDEN_AT)
    else if (t%n == 0) then
      call store_word(EAX, frame(HIDDEN_AT))
    end if
    below = HIDDEN_AT
    do round = 1, 2                            ! first those in registers, because EAX is used for the others
      do i = 1, pr(p)%nargs
        if (round == 1) then
          below = below - 40
          at(i) = below
        end if
        do class = 1, 2                        ! words first, see call_arm
          do k = 1, a(i)%n
            if (a(i)%class(k) /= class) cycle
            if (class == 2 .and. a(i)%reg(k) > 0) then
              if (round == 1) call store_c_real(a(i)%reg(k) - 1, frame(at(i) + a(i)%off(k)), a(i)%size(k))
            else if (a(i)%reg(k) > 0 .and. a(i)%reg(k) <= 6) then
              if (round == 1) call store_c_register(a(i)%reg(k), at(i) + a(i)%off(k))
            else if (round == 2) then
              if (a(i)%reg(k) > 6) call load_word(EAX, frame(16 + 8 * (a(i)%reg(k) - 7)))
              if (a(i)%reg(k) == 0) call load_word(EAX, frame(16 + a(i)%at(k)))          ! behind RBP and the address of return
              call store_word(EAX, frame(at(i) + a(i)%off(k)))
            end if
          end do
        end do
      end do
    end do
    do i = pr(p)%nargs, 1, -1
      s = pr(p)%arg(i)
      if (sy(s)%cls == C_PROC) then
        call push_zero()
        call push_at(frame(at(i)))
        cycle
      end if
      if (sy(s)%ty == TY_CHR) then
        call load_imm(EAX, 1)
        call push(EAX)
      end if
      if (sy(s)%value /= 0 .and. .not. (by_address(sy(s)%ty) .and. .not. object(i))) then
        call push_op(frame(at(i)))
      else
        call push_at(frame(at(i)))
      end if
    end do
    if (t%n == 0) then
      call push_at(frame(HIDDEN_AT))
    else if (result_object) then
      call push_op(frame(RESULT_AT))
    end if
    call calllab(pr(p)%label)
    if (t%n == 0) then
      call load_word(EAX, frame(HIDDEN_AT))
    else if (result_object) then
      used = [count_true(t%class(1:t%n) == 1), 0]
      do k = t%n, 1, -1
        if (t%class(k) == 2) then
          i = count_true(t%class(1:k) == 2)
          call load_c_real(i - 1, frame(RESULT_AT + t%off(k)), t%size(k))
        else
          call load_word(merge(EAX, EDX, used(1) == 1), frame(RESULT_AT + t%off(k)))
          used(1) = used(1) - 1
        end if
      end do
    end if
    call leave_entry()
  end subroutine entry_for_arm

  subroutine store_small(o, bytes)            ! the lower bytes of RAX
    type(opnd), intent(in) :: o
    integer, intent(in) :: bytes
    if (bytes == 8) then
      call store_word(EAX, o)
    else if (bytes == 4) then
      call store_int(EAX, o)
    else
      call store_byte(EAX, o)
      if (bytes == 1) return
      call shift_const_long(-8)
      call store_byte(EAX, opnd(o%base, o%idx, o%scale, o%disp + 1, o%seg))
    end if
  end subroutine store_small

  ! The entry of the procedure p for calls from C. The first four arguments come in registers and are stored into
  ! the room that the caller has left for them; then p is called as usual. A value argument is an address for it
  subroutine entry_for_c(p)
    integer, intent(in) :: p
    integer, parameter :: RESULT_AT = -64, XMM_AT = -240, REGS(4) = [ECX, EDX, 0, 0]
    integer :: k, s, first, at, r
    if (target_arm) then
      call entry_for_arm(p)
      return
    end if
    if (target_linux) then
      call entry_for_linux(p)
      return
    end if
    r = pr(p)%result
    first = 0
    if (r /= 0) then
      if (by_address(sy(r)%ty) .and. .not. fits_register(r)) first = 1
    end if
    call new_block()
    call setlabel(pr(p)%centry)
    call push(EBP)
    call mov(EBP, ESP)
    call drop_arguments(XMM_AT)
    do k = 1, min(4, pr(p)%nargs + first)
      s = 0
      if (k > first) s = pr(p)%arg(k - first)
      if (s /= 0) then
        if (sy(s)%cls == C_VAR .and. sy(s)%value /= 0 .and. sy(s)%ty == TY_REAL) then
          call store_real_argument(k, sy(s)%kd)
          cycle
        end if
      end if
      if (k <= 2) call store_word(REGS(k), frame(8 + 8 * k))
      if (k > 2) call move_high(k + 5, 8 + 8 * k, .true.)
    end do
    call store_word(EBX, frame(-8))           ! what C expects unchanged
    call store_word(ESI, frame(-16))
    call store_word(EDI, frame(-24))
    do k = 12, 15
      call move_high(k, 64 - 8 * k, .true.)
    end do
    do k = 6, 15
      call move_xmm(k, XMM_AT + 16 * (k - 6), .true.)
    end do
    do k = pr(p)%nargs, 1, -1
      s = pr(p)%arg(k)
      at = 8 + 8 * (k + first)
      if (sy(s)%cls == C_PROC) then
        call push_zero()
        call push_at(frame(at))
        cycle
      end if
      if (sy(s)%ty == TY_CHR) then
        call load_imm(EAX, 1)
        call push(EAX)
      end if
      if (sy(s)%value /= 0 .and. fits_register(s)) then
        call push_op(frame(at))
      else
        call push_at(frame(at))
      end if
    end do
    if (r /= 0) then
      if (first == 1) call push_at(frame(16))
      if (first == 0 .and. by_address(sy(r)%ty)) call push_op(frame(RESULT_AT))
    end if
    call calllab(pr(p)%label)
    if (r /= 0) then
      if (first == 1) call load_word(EAX, frame(16))
      if (first == 0 .and. by_address(sy(r)%ty)) call load_word(EAX, frame(RESULT_AT))
    end if
    do k = 6, 15
      call move_xmm(k, XMM_AT + 16 * (k - 6), .false.)
    end do
    do k = 12, 15
      call move_high(k, 64 - 8 * k, .false.)
    end do
    call load_word(EBX, frame(-8))
    call load_word(ESI, frame(-16))
    call load_word(EDI, frame(-24))
    call leave_entry()
  end subroutine entry_for_c

  ! c_f_pointer, c_f_procpointer and c_f_strpointer: l => what is at the address a(1); a: the arguments
  recursive subroutine pointer_from_c(id, l, a)
    integer, intent(in) :: id, l, a(MAXARG)
    integer :: s, r, q, t, k, d, p, again, done
    type(nest_t) :: c
    type(opnd) :: o
    s = nd(l)%sym
    r = nd(l)%rank
    q = temp(desc_size(r))
    t = temp(WORD)
    if (nd(a(1))%ty == TY_CHR) then
      call array_start(a(1))
    else
      call gen_addr(a(1), o)
      call load_word(EAX, o)
    end if
    call store_word(EAX, frame(q))
    call store_const_word(frame(q + WORD), 0)
    if (id == CF_STRPOINTER) then             ! up to the null character
      again = newlabel()
      done = newlabel()
      if (a(3) /= 0) then
        call gen_word(a(3))
        call store_word(EAX, frame(t))
      end if
      call load_word(ECX, frame(q))
      call load_imm(EAX, 0)
      call setlabel(again)
      if (a(3) /= 0) then
        call load_op_word(OP_CMP, EAX, frame(t))
        call jcc(CC_GE, done)
      end if
      o = indirect(ECX, 0)
      o%idx = EAX
      call load_byte(EDX, o)
      call test_reg(EDX)
      call jcc(CC_E, done)
      call inc_reg(EAX)
      call jmp(again)
      call setlabel(done)
      call store_word(EAX, frame(q + WORD))
    else if (id == CF_POINTER .and. r == 0) then
      if (nd(l)%ty == TY_CHR) call store_const_word(frame(q + WORD), sy(s)%clen)
      if (nd(l)%ty == TY_DER) then
        call load_type_info(EAX, nd(l)%kd)
        call store_word(EAX, frame(q + WORD))
      end if
    else if (id == CF_POINTER) then
      do k = 1, r
        call store_const_word(frame(q + lb_at(k)), 1)
      end do
      do p = 3, 4                             ! extents, lower bounds
        if (a(p) == 0) cycle
        d = arr_desc(a(p), c, .false.)
        call copy_word(d, t)
        do k = 1, r
          call load_word(ECX, frame(t))
          if (is_long(a(p)) .and. x64) then
            call load_word(EAX, indirect(ECX, 0))
          else
            call load_int(EAX, indirect(ECX, 0))
          end if
          if (p == 3) call clamp_eax()
          call store_word(EAX, frame(q + merge(ext_at(k), lb_at(k), p == 3)))
          call load_word(EAX, frame(d + stride_at(1)))
          call store_op_word(OP_ADD, EAX, frame(t))
        end do
      end do
      call copy_word(q, q + WORD)             ! where the element with the subscripts 0 would be
      do k = 1, r
        if (k == 1) then
          call load_imm(EAX, type_size(sy(s)%ty, sy(s)%kd, sy(s)%clen))
        else
          call load_word(EAX, frame(q + stride_at(k - 1)))
          call load_mul_word(EAX, frame(q + ext_at(k - 1)))
        end if
        call store_word(EAX, frame(q + stride_at(k)))
        call load_mul_word(EAX, frame(q + lb_at(k)))
        call store_op_word(OP_SUB, EAX, frame(q + WORD))
      end do
      call nest_free(c)
    end if
    call bind_node(l)
    if (id == CF_PROCPOINTER) then
      call lea(EDI, proc_op(s, 0))
    else
      call lea(EDI, desc_op(s, 0))
    end if
    call lea(ESI, frame(q))
    call load_imm(ECX, 2 + 3 * r)
    call copy_words()
  end subroutine pointer_from_c

  recursive subroutine gen_word(n)            ! an integer expression of any kind
    integer, intent(in) :: n
    if (is_long(n)) then
      call gen_long(n)
    else
      call gen_int(n)
    end if
  end subroutine gen_word

  recursive subroutine array_start(n)         ! EAX = address of the variable n or its first element
    integer, intent(in) :: n
    integer :: d
    type(opnd) :: o
    if (nd(n)%op == N_VAR .and. nd(n)%rank > 0) then
      if (has_desc(nd(n)%sym)) then
        call bind_node(n)
        call load_word(EAX, desc_op(nd(n)%sym, 0))
      else
        call gen_addr(n, o)
        call lea(EAX, o)
      end if
    else
      d = ptr_desc(n)
      call load_word(EAX, frame(d))
    end if
  end subroutine array_start

  ! trim(x) is a part of x. A copy is needed if the procedure could change x under another name
  logical function shares_text(n, args, i)
    integer, intent(in) :: n, args(:), i      ! n: argument number i
    integer :: x, s, k
    shares_text = .false.
    if (nd(n)%op /= N_INTR .or. nd(n)%ival /= I_TRIM) return
    x = nd(n)%a
    do while (nd(x)%op == N_SUBSTR .or. nd(x)%op == N_PAREN)
      x = nd(x)%a
    end do
    if (nd(x)%op /= N_VAR .and. nd(x)%op /= N_ELEM) then
      shares_text = nd(x)%op == N_COMP .or. nd(x)%op == N_PTR
      return
    end if
    s = root_of(nd(x)%sym)
    shares_text = sy(s)%cls == C_VAR .and. (sy(s)%pointer .or. sy(s)%target .or. sy(s)%intent /= 1)
    if (.not. shares_text) return
    shares_text = sy(s)%pointer .or. sy(s)%target .or. owner(sy(s)%scope) /= owner(curscope) .or. &
                  sc(owner(sy(s)%scope))%kind /= SC_PROC
    do k = 1, size(args)
      if (k /= i .and. .not. shares_text) shares_text = mentions(args(k), s)
    end do
  end function shares_text

  ! A local variable whose address is passed must stay in memory. If the argument k is not changed, a copy is passed
  logical function better_copied(k, n)
    integer, intent(in) :: k, n
    integer :: s
    better_copied = .false.
    if (nd(n)%op /= N_VAR .or. nd(n)%bind /= 0 .or. nd(n)%rank > 0 .or. sy(k)%rank > 0) return
    if (.not. (x64 .and. vectorize) .or. sy(k)%intent /= 1 .or. sy(k)%target .or. by_address(nd(n)%ty)) return
    s = nd(n)%sym
    if (.not. (numeric(nd(n)%ty) .or. nd(n)%ty == TY_LOG) .or. sy(s)%store /= S_FRAME .or. has_desc(s)) return
    better_copied = .not. sy(s)%optional .and. owner(sy(s)%scope) == owner(curscope)
  end function better_copied

  logical function may_be_missing(k, n)       ! passed to the optional argument k, which is no pointer or allocatable
    integer, intent(in) :: k, n
    may_be_missing = .false.
    if (.not. sy(k)%optional .or. sy(k)%alloc .or. sy(k)%pointer .or. nd(n)%op /= N_VAR) return
    may_be_missing = sy(nd(n)%sym)%alloc .or. sy(nd(n)%sym)%pointer
  end function may_be_missing

  integer function object_copy(n) result(t)   ! of the object n in parentheses, with its allocatable components
    integer, intent(in) :: n
    integer :: l, old
    t = temp(td(nd(n)%kd)%size)
    l = leaf_node(N_TMP, TY_DER, nd(n)%kd, 0, t)
    call lea(EAX, frame(t))
    call load_imm(ECX, 1)
    call load_type_info(EDX, nd(n)%kd)
    call callrt(RT_TINIT)
    old = fresh
    fresh = 1
    call store_value(l, nd(n)%a)
    fresh = old
    nd(n)%op = N_TMP
    nd(n)%cur = t
    nd(n)%a = 0
    nd(n)%bind = 0
    nd(n)%call = .false.
  end function object_copy

  ! ---------------------------------------------------------------- the body in place of a call
  logical function can_inline(p, args)
    integer, intent(in) :: p, args(MAXARG)
    integer :: i, k, n, s
    can_inline = .false.
    if (.not. associated(inline_call) .or. inline_depth == MAXDEPTH) return
    if (pr(p)%length == 0) pr(p)%length = body_length(p)
    if (pr(p)%length < 0) return
    if (.not. in_loop .and. (pr(p)%length > 50 .or. inline_depth > 1)) return     ! it is hardly worth it
    if (spent + pr(p)%length > MAXSPENT .or. spent_total + pr(p)%length > 30000) return
    if (any(active(1:inline_depth) == p) .or. sc(owner(curscope))%proc == p) return
    do i = 1, pr(p)%nargs
      n = args(i)
      k = pr(p)%arg(i)
      if (sy(k)%co /= 0) return               ! see coarray_arguments
      if (nd(n)%op == N_ABSENT .or. nd(n)%op /= N_VAR .or. .not. sy(k)%optional) cycle
      if (may_be_missing(k, n)) return
      if (nd(n)%bind /= 0) cycle
      s = nd(n)%sym
      if (sy(s)%optional) return              ! nobody knows if it is there
    end do
    spent = spent + pr(p)%length + pr(p)%nargs
    spent_total = spent_total + pr(p)%length
    can_inline = .true.
  end function can_inline

  integer function body_length(p) result(r)   ! number of tokens, or -1 if it has something difficult
    integer, intent(in) :: p
    integer :: t, k, q, s, last
    r = -1
    if (pr(p)%abstract .or. pr(p)%separate .or. pr(p)%external .or. pr(p)%impl /= 0 .or. pr(p)%hostproc > 0) return
    s = sc(pr(p)%scope)%lastsym
    do while (s /= 0)
      if (sy(s)%cls == C_VAR .and. .not. sy(s)%keep) then
        if (sy(s)%ty == TY_DER) then
          if (td(sy(s)%kd)%creates .and. .not. sy(s)%isdummy) return
        end if
        if (sy(s)%ty == TY_CHR .or. sy(s)%lenn /= 0 .or. sy(s)%pointer .or. sy(s)%automatic) return
        if (sy(s)%poly .and. (sy(s)%rank > 0 .or. sy(s)%alloc .or. sy(s)%kd == ANY_TYPE)) return
        if (any(sy(s)%lbn /= 0) .or. any(sy(s)%ubn /= 0) .or. sy(s)%assumed_size) return
        if (sy(s)%isdummy .and. sy(s)%alloc .and. sy(s)%intent == 2) return
        if (sy(s)%isdummy .and. sy(s)%rank > 0 .and. sy(s)%intent == 2 .and. needs_init(sy(s)%ty, sy(s)%kd)) return
      end if
      s = sy(s)%prevsym
    end do
    do k = 1, pr(p)%nargs
      if (sy(pr(p)%arg(k))%cls /= C_VAR) return
    end do
    s = pr(p)%result
    if (s /= 0) then
      if ((sy(s)%rank > 0 .and. .not. sy(s)%inplace) .or. sy(s)%alloc .or. sy(s)%poly .or. &
          .not. (numeric(sy(s)%ty) .or. sy(s)%ty == TY_LOG .or. sy(s)%ty == TY_DER)) return
    end if
    last = nproc + 1                          ! the next procedure in the text
    do q = 1, nproc
      if (pr(q)%prefix <= pr(p)%body) cycle
      if (last <= nproc) then
        if (pr(q)%prefix > pr(last)%prefix) cycle
      end if
      last = q
    end do
    t = pr(p)%body
    do while (tk_type(t) /= T_EOF)
      if (last <= nproc) then
        if (t >= pr(last)%prefix) exit
      end if
      if (t - pr(p)%body > MAXTOKEN) return
      if (tk_type(t) == T_STR) return
      if (tk_type(t) == T_NAME) then
        select case (tk_text(t))
        case ('print', 'write', 'read', 'open', 'close', 'inquire', 'rewind', 'contains', 'use', 'import', &
              'extends_type_of', 'same_type_as', 'selecttype', 'interface', 'transfer', 'stop', 'type', 'class')
          return
        case ('concurrent')                ! for the GPU it is translated only once; copies do not use several processors
          if (for_gpu .or. for_parallel) return
        case ('end')                       ! of the procedure; a module may go on with other things
          if (tk_text(t + 1) == 'function' .or. tk_text(t + 1) == 'subroutine' .or. tk_text(t + 1) == 'procedure' .or. &
              tk_type(t + 1) == T_EOS) exit
        case ('endfunction', 'endsubroutine', 'endprocedure')
          exit
        case default
          if (tk_text(t) == pr(p)%name .and. pr(p)%result == 0) return
          if (tk_text(t) == pr(p)%name .and. tk_text(t + 1) == '(') return
        end select
      end if
      t = t + 1
    end do
    r = t - pr(p)%body + 1
  end function body_length

  ! may the dummy argument k be another name for the variable n?
  logical function same_variable(k, n) result(same)
    integer, intent(in) :: k, n
    integer :: s
    same = .false.
    if (nd(n)%op /= N_VAR .or. nd(n)%bind /= 0) return
    s = nd(n)%sym
    same = sy(s)%cls == C_VAR .and. nd(n)%ty == sy(k)%ty .and. sy(s)%rank == sy(k)%rank .and. .not. sy(s)%pointer .and. &
           (sy(s)%alloc .eqv. sy(k)%alloc) .and. .not. sy(k)%target
    if (same .and. sy(k)%ty == TY_DER) then
      if (sy(k)%poly) then
        same = extends(nd(n)%kd, sy(k)%kd)
        if (same .and. sy(s)%poly) same = nd(n)%kd == sy(k)%kd
      else
        same = nd(n)%kd == sy(k)%kd .and. .not. sy(s)%poly
      end if
    else if (same) then
      same = nd(n)%kd == sy(k)%kd
    end if
    if (same .and. sy(k)%rank > 0 .and. .not. sy(k)%alloc) then     ! the same bounds?
      if (sy(k)%ashape) then
        same = all(sy(k)%lb == 1) .and. all(sy(s)%lb == 1) .and. all(sy(s)%lbn == 0) .and. &
               (sy(s)%ashape .or. (sy(s)%constshape .and. .not. has_desc(s)))
      else
        same = sy(s)%constshape .and. .not. has_desc(s) .and. all(sy(s)%lb == sy(k)%lb) .and. all(sy(s)%ext == sy(k)%ext)
      end if
    end if
    if (same .and. sy(k)%intent == 2) same = .not. needs_init(sy(k)%ty, sy(k)%kd)
  end function same_variable

  ! ---- calls in loops for several elements at once, see m_vec. The first translation asks if the call n
  ! is possible; the statements of the body are looked at when they are translated
  recursive logical function check_call(n, kd, nest) result(ok)
    integer, intent(in) :: n, kd
    logical, intent(in) :: nest
    integer :: p, i, k, a
    ok = .false.
    p = called_body(n)
    if (p == 0) return
    if (pr(p)%length == 0) pr(p)%length = body_length(p)
    if (pr(p)%length < 0 .or. pr(p)%result == 0) return
    k = pr(p)%result
    if (sy(k)%ty /= TY_REAL .or. sy(k)%kd /= kd .or. sy(k)%rank > 0) return
    a = nd(n)%a
    do i = 1, pr(p)%nargs
      k = pr(p)%arg(i)
      if (nd(a)%op == N_ABSENT .or. same_variable(k, a)) then
        ok = .true.
      else if (nd(a)%ty == TY_LOG .and. nd(a)%op == N_LCON) then
        ok = .true.
      else
        ok = nd(a)%ty == TY_REAL .and. nd(a)%op /= N_VAR .and. (nest .or. nd(a)%rank == 0) .and. sy(k)%rank == 0 .and. &
             sy(k)%intent == 1 .and. .not. sy(k)%target
        if (ok) ok = simple_tree(a, kd, nest)
        if (ok) ok = need(a) <= MAXNEED
      end if
      if (.not. ok) return
      a = nd(a)%next
    end do
    ok = .true.
  end function check_call

  integer function called_body(n) result(p)                ! the procedure of the call n, 0: not known
    integer, intent(in) :: n
    integer :: s
    p = 0
    s = nd(n)%sym
    if (.not. inlining .or. is_indirect(s)) return
    p = sy(s)%proc
    if (sy(s)%vslot >= 0) p = max(0, only_version(nd(sy(s)%selector)%kd, trim(sy(s)%name)))
  end function called_body

  recursive subroutine vector_call(n)
    integer, intent(in) :: n
    integer :: p, i, k, a, how(MAXARG), what(MAXARG), slot
    k = math_function(n)
    if (k /= 0) then
      a = nd(n)%a
      p = nd(a)%next                       ! second argument
      if (nd(n)%op == N_POW) p = nd(n)%b
      call hoist_calls(a)
      if (p /= 0) call hoist_calls(p)
      call gen_vector(a)
      if (p /= 0) call gen_vector(p)
      call vfunction(k)
      slot = temp(vector_bytes)
      call vstore(vec_kind, frame(slot))
      nd(n)%cur = slot
      return
    end if
    p = called_body(n)
    how = AS_ABSENCE
    what = 0
    a = nd(n)%a
    do i = 1, pr(p)%nargs
      k = pr(p)%arg(i)
      if (nd(a)%op == N_ABSENT) then
        continue
      else if (same_variable(k, a)) then
        how(i) = AS_NAME
        what(i) = nd(a)%sym
      else if (nd(a)%ty == TY_LOG) then
        how(i) = AS_CONSTANT
        what(i) = nd(a)%ival
      else
        how(i) = AS_PLACE
        what(i) = temp(vector_bytes)
        call hoist_calls(a)
        call gen_vector(a)
        call vstore(vec_kind, frame(what(i)))
      end if
      a = nd(a)%next
    end do
    slot = temp(vector_bytes)
    call inline_call(p, how, what, slot, 0)
    nd(n)%cur = slot
  end subroutine vector_call

  ! argument n for the dummy argument k of a procedure that is translated in place. If how is AS_PUSH, it
  ! is evaluated like for a call
  recursive subroutine bind_argument(k, n, how, what, nown, own, ownt, ownf)
    integer, intent(in) :: k, n
    integer, intent(out) :: how, what
    integer, intent(inout) :: nown, own(MAXARG), ownt(MAXARG)
    logical, intent(inout) :: ownf(MAXARG)
    integer :: d
    type(opnd) :: o
    how = AS_PUSH
    what = 0
    if (nd(n)%op == N_ABSENT) then
      how = AS_ABSENCE
      return
    end if
    if (same_variable(k, n)) then
      how = AS_NAME
      what = nd(n)%sym
      return
    end if
    if (sy(k)%rank > 0 .or. sy(k)%alloc .or. nd(n)%ty == TY_CHR) return     ! an array n: one element
    if (nd(n)%ty == TY_LOG .and. nd(n)%op == N_LCON) then
      how = AS_CONSTANT
      what = nd(n)%ival
    else if (.not. by_address(nd(n)%ty)) then
      if (sy(k)%intent /= 1 .or. sy(k)%target) return
      how = AS_PLACE
      what = temp(8)
      call store_value(leaf_node(N_TMP, nd(n)%ty, nd(n)%kd, 0, what), n)
    else if (.not. owned_result(n) .and. .not. is_class(n)) then
      if (sy(k)%poly) then
        if (nd(n)%kd /= sy(k)%kd) return
      end if
      call gen_addr(n, o)
      if (o%base == EBP .and. o%idx < 0) then ! a temporary object
        how = AS_PLACE
        what = o%disp
      else
        call lea(EAX, o)
        d = temp(PAIR)
        call store_word(EAX, frame(d))
        how = AS_ADDRESS
        what = d
      end if
      if ((nd(n)%op == N_CALL .or. nd(n)%op == N_STRUCT) .and. has_alloc_comp(nd(n)%ty, nd(n)%kd)) then
        nown = nown + 1
        own(nown) = o%disp
        ownt(nown) = nd(n)%kd
        ownf(nown) = nd(n)%op == N_CALL
      end if
    end if
  end subroutine bind_argument

  ! l = f(...): may the function build its result in l itself? Nobody notices, if l is not used by the
  ! arguments or in f, and no finalization is due
  logical function direct_result(l, r)
    integer, intent(in) :: l, r
    integer :: s, k, p, a, i
    direct_result = .false.
    if (.not. inlining .or. nd(r)%op /= N_CALL .or. nd(l)%op /= N_VAR .or. nd(l)%rank > 0 .or. nd(l)%bind /= 0) return
    if (owned_result(r) .or. pointer_result(r) .or. nd(l)%ty /= TY_DER .or. nd(l)%kd /= nd(r)%kd) return
    if (is_class(l) .or. td(nd(l)%kd)%has_final) return
    s = nd(l)%sym
    k = root_of(s)
    if (sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%target .or. sy(s)%assoc) return
    if (sy(k)%alloc .or. sy(k)%pointer .or. sy(k)%target .or. sy(k)%assoc) return
    if (sy(k)%keep .and. sy(k)%given == 0) return            ! given: an argument, wherever it is
    if (sy(k)%cls /= C_VAR .or. owner(sy(k)%scope) /= owner(curscope)) return
    p = sy(nd(r)%sym)%proc
    if (is_indirect(nd(r)%sym) .or. pr(p)%hostproc > 0 .or. pr(p)%external) return
    i = sc(pr(p)%scope)%parent                ! an internal procedure can see the variables of its host
    if (i == owner(curscope) .or. sc(max(1, i))%kind == SC_MAIN .or. sc(max(1, i))%kind == SC_PROC) return
    a = nd(r)%a
    do while (a /= 0)
      if (mentions(a, k)) then
        if (by_address(nd(a)%ty) .or. nd(a)%rank > 0 .or. is_variable(a) .or. nd(a)%ty == TY_CHR) return
      end if
      a = nd(a)%next
    end do
    direct_result = .true.
  end function direct_result

  subroutine clear_destination(l, mode)       ! the old components
    integer, intent(in) :: l, mode
    type(opnd) :: o
    if (mode == 1 .or. mode == 3 .or. .not. has_alloc_comp(nd(l)%ty, nd(l)%kd)) return
    call gen_addr(l, o)
    call lea(EAX, o)
    call load_imm(ECX, 1 + FL_NOFINAL)
    call load_type_info(EDX, nd(l)%kd)
    call callrt(RT_TFREE)
  end subroutine clear_destination

  ! an object as a variable: of its own, or known by its address
  recursive integer function object_node(n) result(r)
    integer, intent(in) :: n
    integer :: s, t
    type(opnd) :: o
    if (nd(n)%op == N_VAR .and. nd(n)%bind == 0) then
      if (.not. has_desc(nd(n)%sym)) then
        r = n
        return
      end if
    end if
    call gen_addr(n, o)
    call more_symbols()
    nsym = nsym + 1
    s = nsym
    sy(s)%name = '(object)'
    sy(s)%scope = curscope
    sy(s)%ty = TY_DER
    sy(s)%kd = nd(n)%kd
    sy(s)%isclone = .true.
    if (o%base == EBP .and. o%idx < 0) then
      sy(s)%store = S_FRAME
      sy(s)%addr = o%disp
    else
      t = temp(WORD)
      call lea(EAX, o)
      call store_word(EAX, frame(t))
      sy(s)%store = S_BASED
      sy(s)%bslot = t
    end if
    r = whole_node(s)
  end function object_node

  recursive subroutine copy_components(l, r)  ! variables of a type with only_scalars
    integer, intent(in) :: l, r
    integer :: c, a, b
    c = td(nd(l)%kd)%first
    do while (c /= 0)
      a = comp_of(l, c)
      b = comp_of(r, c)
      if (sy(c)%ty == TY_DER) then
        call copy_components(a, b)
      else
        call store_value(a, b)
      end if
      c = sy(c)%nextcomp
    end do
  end subroutine copy_components

  ! default values of a new object with only_scalars; false: not possible this way
  recursive logical function init_components(l, really) result(ok)
    integer, intent(in) :: l
    logical, intent(in) :: really
    integer :: c
    ok = .true.
    c = td(nd(l)%kd)%first
    do while (c /= 0 .and. ok)
      if (sy(c)%ty == TY_DER) then
        ok = sy(c)%initial == 0
        if (ok .and. needs_init(TY_DER, sy(c)%kd)) ok = init_components(comp_of(l, c), really)
      else if (sy(c)%initial /= 0 .and. really) then
        call store_value(comp_of(l, c), convert(sy(c)%initial, sy(c)%ty, sy(c)%kd))
      end if
      c = sy(c)%nextcomp
    end do
  end function init_components

  logical function all_given(n)               ! has the structure constructor values for all components?
    integer, intent(in) :: n
    integer :: c, i
    all_given = .true.
    c = td(nd(n)%kd)%first
    do while (c /= 0)
      i = nd(n)%a
      do while (i /= 0)
        if (nd(i)%sym == c) exit
        i = nd(i)%next
      end do
      if (i == 0) all_given = .false.
      c = sy(c)%nextcomp
    end do
  end function all_given

  ! whole array whose elements are known to be contiguous
  logical function contiguous(n)
    integer, intent(in) :: n
    contiguous = .false.
    if (nd(n)%op == N_VAR) contiguous = .not. strided(nd(n)%sym)
  end function contiguous

  subroutine load_elem_size(n)            ! into EDX
    integer, intent(in) :: n
    if (nd(n)%ty == TY_CHR) then
      call gen_len(n)
    else
      call load_imm(EDX, type_size(nd(n)%ty, nd(n)%kd, 0))
    end if
  end subroutine load_elem_size

  subroutine free_object(t, ty, final)    ! components of the object at frame offset t
    integer, intent(in) :: t, ty
    logical, intent(in) :: final          ! finalize it?
    call lea(EAX, frame(t))
    call load_imm(ECX, merge(1, 1 + FL_NOFINAL, final))
    call load_type_info(EDX, ty)
    call callrt(RT_TFREE)
  end subroutine free_object

  subroutine free_result(d)               ! object with descriptor d returned by an allocatable function
    integer, intent(in) :: d
    call lea(EAX, frame(d))
    call load_imm(ECX, 0)
    call load_word(EDX, frame(d + WORD))
    call callrt(RT_TDEALLOC)
  end subroutine free_result

  ! default values for all elements of the array with the descriptor at frame offset d
  subroutine init_elements(d, rank, ty)
    integer, intent(in) :: d, rank, ty
    integer :: k
    call load_word(ECX, frame(d + ext_at(1)))
    do k = 2, rank
      call load_mul_word(ECX, frame(d + ext_at(k)))
    end do
    call load_word(EAX, frame(d))
    call load_type_info(EDX, ty)
    call callrt(RT_TINIT)
  end subroutine init_elements

  ! structure constructor: a hidden variable is initialized and its components assigned
  recursive subroutine build_struct(n, t)
    integer, intent(in) :: n
    integer, intent(out) :: t
    integer :: s, ty, i, l, h, save_top, mode, slot, a, from, skip, k, d
    integer, parameter :: no_bounds(MAXRANK) = 0
    ty = nd(n)%kd
    t = temp(max(4, td(ty)%size))
    call more_symbols()
    nsym = nsym + 1
    s = nsym
    sy(s)%name = '(object)'
    sy(s)%scope = curscope
    sy(s)%ty = TY_DER
    sy(s)%kd = ty
    sy(s)%isclone = .true.
    sy(s)%store = S_FRAME
    sy(s)%addr = t
    l = 0
    if (inlining) then
      if (only_scalars(ty)) l = merge(1, 0, all_given(n))
    end if
    if (needs_init(TY_DER, ty) .and. l == 0) then
      call lea(EAX, frame(t))
      call load_imm(ECX, 1)
      call load_type_info(EDX, ty)
      call callrt(RT_TINIT)
    end if
    if (td(ty)%creates) then
      call lea(EAX, frame(t))
      call load_imm(ECX, 1)
      call create_objects(ty, nd(n)%b)
    end if
    h = whole_node(s)
    i = nd(n)%a
    mode = fresh
    slot = fresh_slot
    do while (i /= 0)
      fresh = 1
      save_top = ftop
      l = comp_of(h, nd(i)%sym)
      if (sy(nd(i)%sym)%sized) fresh = 0   ! its elements exist
      if (nd(l)%ty == TY_DER .and. nd(l)%rank == 0 .and. .not. has_desc(nd(i)%sym)) then
        if (td(nd(l)%kd)%creates) call clear_destination(l, 0)
      end if
      a = nd(i)%a
      from = 0
      skip = 0
      if (sy(nd(i)%sym)%alloc .and. nd(a)%op == N_VAR) then
        if (sy(nd(a)%sym)%alloc) from = nd(a)%sym
      end if
      if (from /= 0) then                  ! nothing for an unallocated variable
        call bind_node(a)
        skip = newlabel()
        call const_op_word(OP_CMP, desc_op(from, 0), 0)
        call jcc(CC_E, skip)
        if (nd(a)%bind /= 0 .or. sy(from)%poly) from = 0
      end if
      if (is_proc_pointer(l)) then
        call procedure_assign(l, nd(i)%a)
      else if (sy(nd(i)%sym)%pointer) then
        call pointer_assign(l, nd(i)%a, 0, no_bounds, no_bounds)
      else if (nd(l)%rank > 0) then
        call assign_array(l, nd(i)%a, 0, grows(nd(i)%sym))
      else
        call store_value(l, nd(i)%a)
      end if
      if (from /= 0 .and. nd(l)%rank > 0) then             ! the same bounds
        call bind_node(l)
        k = nd(l)%sym
        call load_word(EAX, desc_op(k, 0))
        call load_op_word(OP_ADD, EAX, desc_op(from, WORD))
        call load_op_word(OP_SUB, EAX, desc_op(from, 0))
        call store_word(EAX, desc_op(k, WORD))
        do d = 1, sy(from)%rank
          call load_word(EAX, dim_op(from, d, 0))
          call store_word(EAX, dim_op(k, d, 0))
        end do
      end if
      if (skip /= 0) call setlabel(skip)
      ftop = save_top
      i = nd(i)%next
    end do
    fresh = mode
    fresh_slot = slot
  end subroutine build_struct

  subroutine need_allocated(s)             ! with -check
    integer, intent(in) :: s
    if (.not. opt_check) return
    call need_present(s)
    if (sy(s)%alloc .or. sy(s)%coalloc) call error_if_zero(desc_op(s, 0), 3)
    if (sy(s)%pointer .and. .not. sy(s)%coalloc) call error_if_zero(desc_op(s, 0), 5)
  end subroutine need_allocated

  subroutine need_present(s)               ! with -check, for optional arguments
    integer, intent(in) :: s
    integer :: r
    r = root_of(s)
    if (r == 0) return
    if (sy(r)%optional) call error_if_zero(frame_op(r, arg_slot(r)), 7)
  end subroutine need_present

  subroutine need_target(d)                ! the same for the descriptor of a pointer in the frame
    integer, intent(in) :: d
    if (opt_check) call error_if_zero(frame(d), 5)
  end subroutine need_target

  subroutine error_if_zero(o, status)
    type(opnd), intent(in) :: o
    integer, intent(in) :: status
    integer :: l
    l = newlabel()
    call const_op_word(OP_CMP, o, 0)
    call jcc(CC_NE, l)
    call load_imm(EAX, status)
    call load_imm(ECX, shown(check_line))
    call callrt(RT_ERROR)
    call setlabel(l)
  end subroutine error_if_zero

  ! ---------------------------------------------------------------- pointers
  subroutine type_word(n)                  ! type information of the object n into EAX
    integer, intent(in) :: n
    integer :: s
    if (.not. is_class(n)) then
      if (nd(n)%ty == TY_CHR .and. nd(n)%clen < 0) then
        call gen_len(n)
        call string_type()
      else
        call static_type(EAX, nd(n)%ty, nd(n)%kd, nd(n)%clen)
      end if
      return
    end if
    if (nd(n)%op == N_CUR) then
      call load_word(EAX, frame(nd(n)%c))
      return
    end if
    if (nd(n)%op == N_PTR) call fail_at(nd(n)%line, 'internal error: type_word')
    call bind_node(n)
    s = nd(n)%sym
    if (sy(s)%alloc .or. sy(s)%pointer) then
      call load_word(EAX, desc_op(s, type_at(sy(s)%rank)))
    else
      call load_word(EAX, frame_op(s, sy(s)%addr + WORD))
    end if
  end subroutine type_word

  subroutine static_type(reg, ty, kd, clen)
    integer, intent(in) :: reg, ty, kd, clen
    type(opnd) :: o
    if (ty == TY_DER) then
      call load_type_info(reg, kd)
    else
      o%seg = SEG_DATA
      o%disp = intrinsic_info(ty, kd, clen)
      call lea(reg, o)
    end if
  end subroutine static_type

  subroutine string_type()                 ! type information for strings of length EDX into EAX
    call static_type(EBX, TY_CHR, 1, -1)
    call callrt(RT_CHARTYPE)
  end subroutine string_type

  ! address and type of any scalar in a pair of frame words, for class(*)
  recursive integer function any_object(n) result(d)
    integer, intent(in) :: n
    if (nd(n)%ty == TY_DER) then
      d = object_desc(n)
      return
    end if
    d = temp(PAIR)
    call object_address(n)
    call store_word(EAX, frame(d))
    if (nd(n)%ty == TY_CHR .and. nd(n)%clen < 0 .and. nd(n)%op /= N_CUR) then     ! length in EDX
      call string_type()
    else
      call type_word(n)
    end if
    call store_word(EAX, frame(d + WORD))
  end function any_object

  recursive subroutine object_address(n)   ! of a variable or of the value in a temporary into EAX
    integer, intent(in) :: n
    integer :: t
    type(opnd) :: o
    if (nd(n)%ty == TY_CHR .and. nd(n)%op /= N_CUR) then
      call gen_chr(n)
    else if (nd(n)%ty == TY_DER .and. (owned_result(n) .or. nd(n)%op == N_PTR)) then
      t = object_desc(n)
      call load_word(EAX, frame(t))
    else if (by_address(nd(n)%ty) .or. nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM .or. nd(n)%op == N_CUR .or. &
             nd(n)%op == N_TMP .or. nd(n)%op == N_COMP .or. nd(n)%op == N_PTR) then
      call gen_addr(n, o)
      call lea(EAX, o)
    else
      t = temp(8)
      if (nd(n)%ty == TY_REAL) then
        call gen_real(n, .false.)
        call fstore(nd(n)%kd, frame(t))
      else if (is_long(n)) then
        call gen_long(n)
        call save_long(frame(t))
      else
        call gen_int(n)
        call store_int(EAX, frame(t))
      end if
      call lea(EAX, frame(t))
    end if
  end subroutine object_address

  ! descriptor in the frame for a target: a pointer (or function returning one), a variable or
  ! null(). For scalars it consists of the address and the length of a string or the type
  recursive integer function ptr_desc(n) result(d)
    integer, intent(in) :: n
    integer :: k, q, r, op
    type(nest_t) :: c
    type(opnd) :: o
    r = nd(n)%rank
    op = nd(n)%op
    if (op == N_CUR) r = 0                 ! the current element
    if (op == N_VAR) then
      if (.not. sy(nd(n)%sym)%pointer) op = 0
    end if
    if (op == N_CALL) then
      if (.not. pointer_result(n)) op = 0
    end if
    d = temp(desc_size(r))
    select case (op)
    case (N_NULL)
      call store_const_word(frame(d), 0)
      call store_const_word(frame(d + WORD), 0)
    case (N_VAR)
      call bind_node(n)
      call lea(ESI, desc_op(nd(n)%sym, 0))
      call lea(EDI, frame(d))
      call load_imm(ECX, 2 + 3 * r)
      call copy_words()
    case (N_PTR)
      call gen_call(nd(nd(n)%a)%sym, nd(nd(n)%a)%a, d)
    case (N_CALL)
      call gen_call(nd(n)%sym, nd(n)%a, d)
    case default
      if (r == 0) then
        if (nd(n)%ty == TY_CHR) then
          call gen_chr(n)
          call store_word(EDX, frame(d + WORD))
        else
          call gen_addr(n, o)
          call lea(EAX, o)
        end if
        call store_word(EAX, frame(d))
        if (nd(n)%ty == TY_DER .and. is_class(n)) then
          call type_word(n)
          call store_word(EAX, frame(d + WORD))
        end if
      else
        q = arr_desc(n, c, .false.)
        if (nd(n)%op == N_VAR) then        ! a whole array keeps its bounds
          d = q
          return
        end if
        do k = 1, r
          call store_const_word(frame(d + lb_at(k)), 1)
        end do
        call lea(EAX, frame(q))
        call lea(EBX, frame(d))
        call load_imm(ECX, r)
        call callrt(RT_ASHAPE)
      end if
    end select
    if (r > 0 .or. nd(n)%ty /= TY_DER .or. op == N_NULL) return
    if (is_class(n)) return
    call load_type_info(EAX, nd(n)%kd)
    call store_word(EAX, frame(d + WORD))
  end function ptr_desc

  ! the same with the type behind it, for class pointers and class arrays
  recursive integer function typed_desc(n) result(e)
    integer, intent(in) :: n
    integer :: d, r
    r = nd(n)%rank
    d = ptr_desc(n)
    e = d
    if (r == 0 .and. nd(n)%ty == TY_DER) return
    e = temp(desc_size(r) + WORD)
    call lea(ESI, frame(d))
    call lea(EDI, frame(e))
    call load_imm(ECX, 2 + 3 * r)
    call copy_words()
    if (nd(n)%op == N_NULL) return
    call type_word(n)
    call store_word(EAX, frame(e + type_at(r)))
  end function typed_desc

  ! address and type of the object n; with -check it must exist
  recursive integer function object_desc(n) result(d)
    integer, intent(in) :: n
    d = ptr_desc(n)
    if (is_pointer(n)) call need_target(d)
    if (owned_result(n) .and. opt_check) call error_if_zero(frame(d), 3)
  end function object_desc

  ! new object for the scalar descriptor o (allocatable, or pointer ptr); its type information is in
  ! frame word t. status in eax
  subroutine new_object(o, ptr, t)
    type(opnd), intent(in) :: o
    logical, intent(in) :: ptr
    integer, intent(in) :: t
    call lea(EAX, o)
    call load_imm(EBX, 0)
    call load_imm(ECX, 0)
    call load_word(EDX, frame(t))
    call load_int(EDX, indirect(EDX, 0))
    if (ptr) then
      call callrt(RT_PALLOCATE)
    else
      call callrt(RT_ALLOCATE)
    end if
  end subroutine new_object

  ! l = r for class(...), allocatable :: l; it takes the type of r. An object of the same type keeps
  ! its place. The result of an allocatable function becomes the new object without a copy if there
  ! is nothing to finalize
  recursive subroutine class_assign(l, r)
    integer, intent(in) :: l, r
    integer :: d, q, s, lnew, lstore, ldone, lcopy, lkeep
    logical :: result, move
    result = nd(r)%op == N_CALL .and. nd(r)%ty == TY_DER
    if (result) result = td(nd(r)%kd)%has_final
    move = (nd(r)%op == N_CALL .and. .not. result) .or. nd(r)%op == N_STRUCT
    d = any_object(r)
    q = temp(PAIR)
    lnew = newlabel()
    lstore = newlabel()
    ldone = newlabel()
    call bind_node(l)
    s = nd(l)%sym
    ! --- the same type: a new value
    call lea(EDI, desc_op(s, 0))
    call load_word(EAX, indirect(EDI, 0))
    call test_reg(EAX)
    call jcc(CC_E, lnew)
    call load_word(EDX, indirect(EDI, WORD))
    call load_op_word(OP_CMP, EDX, frame(d + WORD))
    call jcc(CC_NE, lnew)
    call load_word(EBX, frame(d))
    call load_imm(ECX, 1)
    if (owned_result(r)) then
      lkeep = newlabel()
      call skip_if_final(lkeep)
      call callrt(RT_TMOVE)
      call lea(EAX, frame(d))              ! its components have moved
      call callrt(RT_DEALLOC)
      call jmp(ldone)
      call setlabel(lkeep)
    end if
    if (move) then
      call callrt(RT_TMOVE)
    else
      call callrt(RT_TASSIGN)
    end if
    call jmp(ldone)
    ! --- a new object; the old one is still needed while r is copied
    call setlabel(lnew)
    lcopy = newlabel()
    if (owned_result(r)) then
      call load_word(EAX, frame(d))
      call store_word(EAX, frame(q))
      call load_word(EDX, frame(d + WORD))
      call skip_if_final(lcopy)
      call store_const_word(frame(d), 0)
      call jmp(lstore)
    end if
    call setlabel(lcopy)
    call store_const_word(frame(q), 0)
    call new_object(frame(q), .false., d + WORD)
    call check_status(check_line)
    call copy_object(q, d, move)
    call setlabel(lstore)
    call gen_dealloc(s)
    call lea(EDI, desc_op(s, 0))
    call load_word(EAX, frame(q))
    call load_word(EDX, frame(d + WORD))
    call store_word(EAX, indirect(EDI, 0))
    call store_word(EDX, indirect(EDI, WORD))
    call setlabel(ldone)
    if (owned_result(r)) call free_result(d)
    if (result) then                       ! the result of the function is finalized at last
      call load_word(EAX, frame(d))
      call load_imm(ECX, 1)
      call load_word(EDX, frame(d + WORD))
      call callrt(RT_TFREE)
    end if
  end subroutine class_assign

  subroutine skip_if_final(l)              ! jump if an object of the type EDX may need finalization
    integer, intent(in) :: l
    call const_op_int(OP_CMP, indirect(EDX, -16), 0)
    call jcc(CC_NE, l)
  end subroutine skip_if_final

  ! gives the new object, whose address is in frame word q, the value of the object described at d
  subroutine copy_object(q, d, move)
    integer, intent(in) :: q, d
    logical, intent(in) :: move
    call init_new_object(q, d + WORD)
    call load_word(EAX, frame(q))
    call load_word(EBX, frame(d))
    call load_word(EDX, frame(d + WORD))
    call load_imm(ECX, 1 + FL_NOFINAL)
    if (move) then
      call callrt(RT_TMOVE)
    else
      call callrt(RT_TASSIGN)
    end if
  end subroutine copy_object

  subroutine init_new_object(q, t)         ! default values; address and type are in frame words q, t
    integer, intent(in) :: q, t
    call load_word(EAX, frame(q))
    call load_imm(ECX, 1)
    call load_word(EDX, frame(t))
    call callrt(RT_TINIT)
  end subroutine init_new_object

  subroutine load_type(reg, s)             ! type information of allocatable or pointer s
    integer, intent(in) :: reg, s
    if (sy(s)%poly) then
      call load_word(reg, desc_op(s, type_at(sy(s)%rank)))
    else
      call load_type_info(reg, sy(s)%kd)
    end if
  end subroutine load_type

  ! l => r; nb > 0: l(lo:, ...) => r or, if there are upper bounds, l(lo:hi, ...) => r
  recursive subroutine pointer_assign(l, r, nb, lo, hi)
    integer, intent(in) :: l, r, nb, lo(MAXRANK), hi(MAXRANK)
    integer :: d, q, k, s, m, n, lab, ts
    s = nd(l)%sym
    ts = 0
    if (sy(s)%poly .and. nd(r)%op /= N_NULL .and. (sy(s)%rank > 0 .or. nd(r)%ty /= TY_DER)) then
      ts = temp(WORD)
      call type_word(r)
      call store_word(EAX, frame(ts))
    end if
    d = ptr_desc(r)
    if (nb > 0) then
      q = temp(desc_size(nb))
      do k = 1, nb
        call gen_index(lo(k))
        call store_word(EAX, frame(q + lb_at(k)))
        if (hi(1) == 0) cycle
        call gen_index(hi(k))
        call load_op_word(OP_SUB, EAX, frame(q + lb_at(k)))
        call op_const_word(OP_ADD, 1)
        call clamp_eax()
        call store_word(EAX, frame(q + ext_at(k)))
        if (k == 1) then
          call copy_word(d + stride_at(1), q + stride_at(1))
        else
          call load_word(EAX, frame(q + stride_at(k - 1)))
          call load_mul_word(EAX, frame(q + ext_at(k - 1)))
          call store_word(EAX, frame(q + stride_at(k)))
        end if
      end do
      if (hi(1) /= 0) then
        call copy_word(d, q)
        if (opt_check) then                ! the target must have enough elements
          m = temp(WORD)
          call frame_product(q, nb)
          call store_word(EAX, frame(m))
          call frame_product(d, nd(r)%rank)
          call load_op_word(OP_CMP, EAX, frame(m))
          lab = newlabel()
          call jcc(CC_GE, lab)
          call load_imm(EAX, 4)
          call check_status(check_line)
          call setlabel(lab)
        end if
        d = q
      end if
      call lea(EAX, frame(d))
      call lea(EBX, frame(q))
      call load_imm(ECX, nb)
      call callrt(RT_ASHAPE)
      d = q
    end if
    call bind_node(l)
    call lea(EDI, desc_op(s, 0))
    call lea(ESI, frame(d))
    n = 2 + 3 * sy(s)%rank
    call load_imm(ECX, n)
    call copy_words()
    if (ts /= 0) then
      call load_word(EAX, frame(ts))
      call store_word(EAX, desc_op(s, type_at(sy(s)%rank)))
    end if
  end subroutine pointer_assign

  subroutine frame_product(d, rank)        ! number of elements into eax
    integer, intent(in) :: d, rank
    integer :: k
    call load_word(EAX, frame(d + ext_at(1)))
    do k = 2, rank
      call load_mul_word(EAX, frame(d + ext_at(k)))
    end do
  end subroutine frame_product

  subroutine procedure_value(n)            ! address and static link of a procedure into EAX, EDX
    integer, intent(in) :: n
    integer :: s
    s = nd(n)%sym
    if (nd(n)%op == N_NULL) then
      call load_imm(EAX, 0)
      call load_imm(EDX, 0)
    else if (sy(s)%pointer) then
      call bind_node(n)
      call load_word(EDX, proc_op(s, WORD))
      call load_word(EAX, proc_op(s, 0))
    else
      call push_procedure(s)
      call pop(EAX)
      call pop(EDX)
    end if
  end subroutine procedure_value

  subroutine procedure_assign(l, r)        ! l => r for procedure pointers
    integer, intent(in) :: l, r
    integer :: t
    t = temp(PAIR)
    call procedure_value(r)
    call store_word(EAX, frame(t))
    call store_word(EDX, frame(t + WORD))
    call bind_node(l)
    call lea(EDI, proc_op(nd(l)%sym, 0))
    call lea(ESI, frame(t))
    call load_imm(ECX, 2)
    call copy_words()
  end subroutine procedure_assign

  subroutine compare_procedures(a, b)      ! associated(a [, b]) into EAX
    integer, intent(in) :: a, b
    integer :: t, no, done
    no = newlabel()
    done = newlabel()
    t = temp(PAIR)
    call procedure_value(a)
    call test_reg(EAX)
    call jcc(CC_E, no)
    if (b /= 0) then
      call store_word(EAX, frame(t))
      call store_word(EDX, frame(t + WORD))
      call procedure_value(b)
      call load_op_word(OP_CMP, EAX, frame(t))
      call jcc(CC_NE, no)
      call load_op_word(OP_CMP, EDX, frame(t + WORD))
      call jcc(CC_NE, no)
    end if
    call load_imm(EAX, 1)
    call jmp(done)
    call setlabel(no)
    call load_imm(EAX, 0)
    call setlabel(done)
  end subroutine compare_procedures

  subroutine nullify_node(n)
    integer, intent(in) :: n
    call bind_node(n)
    call store_const_word(desc_op(nd(n)%sym, 0), 0)
  end subroutine nullify_node

  ! ---------------------------------------------------------------- counted loops
  recursive subroutine do_head(c, a, b, st)   ! c%s and c%step are set; st: node or 0
    type(count_t), intent(inout) :: c
    integer, intent(in) :: a, b, st
    integer :: t
    type(opnd) :: o
    call note_define(c%s)
    c%conststep = st == 0
    c%top = newlabel()
    c%cyc = newlabel()
    c%done = newlabel()
    if (c%conststep .and. nd(a)%op == N_ICON .and. nd(b)%op == N_ICON) &
      c%turns = int(min(1000_i8, abs(nd(b)%lval - nd(a)%lval) / abs(c%step) + 1))
    if (sy(c%s)%kd == 8) then
      call long_head(c, a, b, st)
      return
    end if
    c%cnt = temp(WORD)
    if (st /= 0) then
      c%stepslot = temp(WORD)
      call gen_int(st)
      call store_word(EAX, frame(c%stepslot))
    end if
    t = temp(WORD)
    call gen_int(a)
    call store_word(EAX, frame(t))
    call gen_int(b)
    call load_op_word(OP_SUB, EAX, frame(t))
    if (c%conststep) then
      call op_const_word(OP_ADD, c%step)
      if (c%step == -1) then
        call neg_word(EAX)
      else if (c%step /= 1) then
        call load_imm(ECX, c%step)
        call divide_word(ECX)
      end if
    else
      call load_op_word(OP_ADD, EAX, frame(c%stepslot))
      call divide_at(frame(c%stepslot))
    end if
    call store_word(EAX, frame(c%cnt))
    call load_word(EDX, frame(t))
    o = base_op(c%s)
    call store_int(EDX, o)
    call test_reg(EAX)
    call jcc(CC_LE, c%done)
    call enter_loop(c)
    if (.not. c%vec) call setlabel(c%top)
    sy(c%s)%loopvar = .true.
  end subroutine do_head

  recursive subroutine long_head(c, a, b, st)    ! the same for a variable of kind 8
    type(count_t), intent(inout) :: c
    integer, intent(in) :: a, b, st
    integer :: first, cnt
    first = leaf_node(N_TMP, TY_INT, 8, 0, temp(8))
    call store_value(first, convert(a, TY_INT, 8))
    c%stepslot = temp(8)
    if (st /= 0) call store_value(long_step(c), convert(st, TY_INT, 8))
    c%cnt = temp(8)
    cnt = raw(N_SUB, TY_INT, 8, convert(b, TY_INT, 8), copy_leaf(first))
    cnt = raw(N_DIV, TY_INT, 8, raw(N_ADD, TY_INT, 8, cnt, long_step(c)), long_step(c))
    call store_value(leaf_node(N_TMP, TY_INT, 8, 0, c%cnt), cnt)
    call store_value(loop_variable(c), first)
    cnt = raw(N_CMP, TY_LOG, 4, leaf_node(N_TMP, TY_INT, 8, 0, c%cnt), mk_long(0_i8))
    nd(cnt)%ival = K_LE
    call gen_cond(cnt, c%done, .true.)
    call enter_loop(c)
    if (.not. c%vec) call setlabel(c%top)
    sy(c%s)%loopvar = .true.
  end subroutine long_head

  recursive subroutine long_finish(c)
    type(count_t), intent(in) :: c
    integer :: cnt
    call store_value(loop_variable(c), raw(N_ADD, TY_INT, 8, loop_variable(c), long_step(c)))
    cnt = leaf_node(N_TMP, TY_INT, 8, 0, c%cnt)
    call store_value(cnt, raw(N_SUB, TY_INT, 8, copy_leaf(cnt), mk_long(1_i8)))
    cnt = raw(N_CMP, TY_LOG, 4, copy_leaf(cnt), mk_long(0_i8))
    nd(cnt)%ival = K_NE
    call gen_cond(cnt, c%top, .true.)
    call setlabel(c%done)
    sy(c%s)%loopvar = .false.
  end subroutine long_finish

  integer function long_step(c)
    type(count_t), intent(in) :: c
    if (c%conststep) then
      long_step = mk_long(int(c%step, kind=i8))
    else
      long_step = leaf_node(N_TMP, TY_INT, 8, 0, c%stepslot)
    end if
  end function long_step

  integer function loop_variable(c)
    type(count_t), intent(in) :: c
    loop_variable = mk(N_VAR, TY_INT, 8)
    nd(loop_variable)%sym = c%s
  end function loop_variable

  recursive subroutine do_finish(c)
    type(count_t), intent(in) :: c
    type(opnd) :: o
    call setlabel(c%cyc)
    if (c%nstr >= 0 .and. nstr > c%nstr) call release_strings(strmark)
    call advance_streams(c)
    if (sy(c%s)%kd == 8) then
      call long_finish(c)
      call end_loop(c)
      return
    end if
    if (c%conststep) then
      o = base_op(c%s)
      call const_op_int(OP_ADD, o, c%step)
    else
      call load_word(EAX, frame(c%stepslot))
      o = base_op(c%s)
      call store_op_int(OP_ADD, EAX, o)
    end if
    call dec_word(frame(c%cnt))
    call jcc(CC_NE, c%top)
    call end_loop(c)
    call setlabel(c%done)
    sy(c%s)%loopvar = .false.
  end subroutine do_finish

  ! ---------------------------------------------------------------- streams, see m_loop
  recursive subroutine enter_loop(c)       ! in front of the first iteration
    type(count_t), intent(inout) :: c
    integer :: k, q, save_nodes
    logical :: possible
    type(opnd) :: o
    c%outer = cur_loop
    c%no = next_loop(c%s, merge(c%step, 0, c%conststep))
    cur_loop = c%no
    c%guarded = guarded                    ! conditions outside do not matter
    c%dead = dead
    guarded = .false.
    dead = .false.
    possible = may_vectorize .and. c%turns > 3
    if (planning == PLAN_COLLECT) counted(c%no)%free = may_vectorize .and. independent
    may_vectorize = .false.
    independent = .false.
    if (planning /= PLAN_USE) return
    save_nodes = nnode
    planning = PLAN_OFF
    do k = 1, nplan
      if (plans(k)%loop /= c%no) cycle
      call reserve()
      plans(k)%slot = temp(WORD)
      call gen_addr(element_node(plans(k)%f, 0, 0), o)
      call lea(EAX, o)
      call store_word(EAX, frame(plans(k)%slot))
      call find_increase(plans(k), c)
      if (plans(k)%incslot == 0) cycle
      do q = 1, k - 1                      ! has another stream the same one?
        if (plans(q)%loop /= c%no .or. plans(q)%incslot == 0) cycle
        if (same_increase(plans(q)%f, plans(k)%f, c%s)) exit
      end do
      if (q < k) then
        plans(k)%incslot = plans(q)%incslot
        cycle
      end if
      plans(k)%incslot = temp(WORD)
      if (c%conststep) then
        q = mk_int(c%step)
      else
        q = leaf_node(N_TMP, TY_INT, sy(c%s)%kd, 0, c%stepslot)
      end if
      call gen_addr(element_node(plans(k)%f, c%s, q), o)
      call lea(EAX, o)
      call load_op_word(OP_SUB, EAX, frame(plans(k)%slot))
      call store_word(EAX, frame(plans(k)%incslot))
    end do
    planning = PLAN_USE
    nnode = save_nodes
    if (possible) c%vec = can_vectorize(c%no) .and. c%turns >= vector_bytes / max(4, counted(c%no)%kd)
  end subroutine enter_loop

  ! the loop for several elements at once; it ends with pack_end
  subroutine pack_start(c, v)
    type(count_t), intent(in) :: c
    type(vector_t), intent(out) :: v
    integer :: k, kd
    type(opnd) :: o
    kd = counted(c%no)%kd
    v%copies = 1
    if (c%turns >= 2 * counted(c%no)%copies * vector_bytes / kd) v%copies = counted(c%no)%copies
    v%width = v%copies * vector_bytes / kd
    v%scalar = newlabel()
    v%top = newlabel()
    do k = 1, nplan                        ! are the elements neighbours?
      if (plans(k)%loop /= c%no) cycle
      if (plans(k)%incslot /= 0) then
        call const_op_word(OP_CMP, frame(plans(k)%incslot), kd)
      else if (plans(k)%incdim > 0) then
        call const_op_word(OP_CMP, dim_op(plans(k)%f%s, plans(k)%incdim, 2), kd)
      else
        cycle
      end if
      call jcc(CC_NE, v%scalar)
    end do
    call check_guarded(c, v%scalar)
    call vector_count(c%cnt, v)
    do k = 1, nvalue
      if (values(k)%loop /= c%no) cycle
      if (values(k)%reduce /= 0) then
        values(k)%slot = temp(v%copies * vector_bytes)
        call start_reduction(kd, values(k)%reduce, values(k)%slot, v%copies, variable_node(values(k)%s))
        cycle
      end if
      values(k)%slot = temp(vector_bytes)
      if (values(k)%assigned) cycle
      if (values(k)%plan > 0) then
        o = through(frame(plans(values(k)%plan)%slot), values(k)%distance)
      else
        o = base_op(values(k)%s)
      end if
      call copy_scalar(kd, o, values(k)%slot)
    end do
    call setlabel(v%top)
    vec_kind = kd
    vec_loop = c%no
  end subroutine pack_start

  ! do all elements exist that are only used under a condition? their subscripts are linear functions
  subroutine check_guarded(c, scalar)
    type(count_t), intent(in) :: c
    integer, intent(in) :: scalar
    integer :: k, d, i, last, way, old, save_nodes, first_sub, last_sub
    type(form_t) :: f
    way = 0
    old = planning
    save_nodes = nnode
    do k = 1, nvuse
      if (vuses(k)%loop /= c%no .or. .not. vuses(k)%check) cycle
      planning = PLAN_OFF
      if (way == 0) then                   ! way of the loop variable to the last iteration
        way = temp(WORD)
        call load_word(EAX, frame(c%cnt))
        call op_const_word(OP_SUB, 1)
        call store_word(EAX, frame(way))
        call gen_long(mk_long(int(c%step, kind=i8)))
        call load_mul_word(EAX, frame(way))
        call store_word(EAX, frame(way))
      end if
      f = vuses(k)%f
      if (sy(f%s)%alloc .or. sy(f%s)%pointer) then
        call const_op_word(OP_CMP, desc_op(f%s, 0), 0)
        call jcc(CC_E, scalar)
      end if
      first_sub = nd(element_node(f, 0, 0))%a
      last = leaf_node(N_TMP, TY_INT, sy(c%s)%kd, 0, way)
      last_sub = nd(element_node(f, c%s, last))%a
      do d = 1, sy(f%s)%rank
        call check_subscript(first_sub, f%s, d)
        do i = 1, f%n
          if (f%d(i) == d .and. (f%s1(i) == c%s .or. f%s2(i) == c%s)) exit
        end do
        if (i <= f%n) call check_subscript(last_sub, f%s, d)
        first_sub = nd(first_sub)%next
        last_sub = nd(last_sub)%next
      end do
    end do
    planning = old
    nnode = save_nodes

  contains

    subroutine check_subscript(n, s, d)    ! 0 <= n - lower bound < extent?
      integer, intent(in) :: n, s, d
      call gen_long(convert(n, TY_INT, 8))
      if (sy(s)%constshape .and. .not. has_desc(s)) then
        call op_const_word(OP_SUB, sy(s)%lb(d))
        call op_const_word(OP_CMP, sy(s)%ext(d))
      else
        call load_op_word(OP_SUB, EAX, dim_op(s, d, 0))
        call load_op_word(OP_CMP, EAX, dim_op(s, d, 1))
      end if
      call jcc(CC_AE, scalar)              ! as numbers without sign
    end subroutine check_subscript
  end subroutine check_guarded

  subroutine vector_count(cnt, v)          ! cnt = number of iterations for the usual loop afterwards
    integer, intent(in) :: cnt
    type(vector_t), intent(inout) :: v
    integer :: k
    v%cnt = temp(WORD)
    call load_word(EAX, frame(cnt))
    k = 1                                  ! width = 2**k
    do while (ishft(1, k) < v%width)
      k = k + 1
    end do
    call shift_const_long(-k)
    call test_reg(EAX)
    call jcc(CC_E, v%scalar)
    call store_word(EAX, frame(v%cnt))
    call const_op_word(OP_AND, frame(cnt), v%width - 1)
  end subroutine vector_count

  integer function variable_node(s) result(n)
    integer, intent(in) :: s
    n = mk(N_VAR, sy(s)%ty, sy(s)%kd)
    nd(n)%sym = s
  end function variable_node

  ! the reduction red of the scalar n: every element of the vectors at slot starts with the neutral value,
  ! or with n if red is a maximum or minimum
  subroutine start_reduction(kd, red, slot, copies, n)
    integer, intent(in) :: kd, red, slot, copies, n
    integer :: k, x
    type(opnd) :: o
    do k = 0, copies - 1
      if (red == R_MAX .or. red == R_MIN) then
        call gen_addr(n, o)
      else
        x = mk_real(merge(0.0_dp, 1.0_dp, red == R_SUM), kd)
        o = real_const(x)
      end if
      call copy_scalar(kd, o, slot + k * vector_bytes)
    end do
  end subroutine start_reduction

  subroutine join_reductions(kd, red, slot, copies)        ! all copies into the first one, with vectors
    integer, intent(in) :: kd, red, copies
    integer, intent(inout) :: slot
    integer :: k
    call vload(kd, frame(slot))
    do k = 1, copies - 1
      call vload(kd, frame(slot + k * vector_bytes))
      select case (red)
      case (R_SUM);     call vop(F_ADD)
      case (R_PRODUCT); call vop(F_MUL)
      case default;     call vchoose(red == R_MAX)
      end select
    end do
    slot = temp(vector_bytes)              ! the elements of the result
    call vstore(kd, frame(slot))
  end subroutine join_reductions

  subroutine end_reduction(kd, red, slot, n)               ! after leave_vectors
    integer, intent(in) :: kd, red, slot, n
    integer, parameter :: ID(4) = [I_SUM, I_PRODUCT, I_MAXVAL, I_MINVAL]
    integer :: k
    do k = 0, vector_bytes / kd - 1
      call red_update(ID(red), n, leaf_node(N_TMP, TY_REAL, kd, 0, slot + k * kd), 0)
    end do
  end subroutine end_reduction

  ! n red r for vectors; the caller has to put nd(r)%next back
  integer function reduced(red, n, r) result(x)
    integer, intent(in) :: red, n, r
    if (red == R_SUM) then
      x = raw(N_ADD, nd(n)%ty, nd(n)%kd, n, r)
    else if (red == R_PRODUCT) then
      x = raw(N_MUL, nd(n)%ty, nd(n)%kd, n, r)
    else
      x = raw(N_INTR, nd(n)%ty, nd(n)%kd, n, 0)
      nd(x)%ival = merge(I_MAX, I_MIN, red == R_MAX)
      nd(n)%next = r
      nd(r)%next = 0
    end if
  end function reduced

  subroutine copy_scalar(kd, o, slot)
    integer, intent(in) :: kd, slot
    type(opnd), intent(in) :: o
    call vspread(kd, o)
    call vstore(kd, frame(slot))
  end subroutine copy_scalar

  subroutine pack_end(c, v)              ! goes on behind it with the remaining iterations, at least one
    type(count_t), intent(in) :: c
    type(vector_t), intent(in) :: v
    integer :: k, kd
    kd = vec_kind
    vec_kind = 0
    vec_loop = 0
    do k = 1, nplan
      if (plans(k)%loop /= c%no) cycle
      if (.not. is_fixed(plans(k), c%s)) call const_op_word(OP_ADD, frame(plans(k)%slot), v%copies * vector_bytes)
    end do
    if (sy(c%s)%kd == 8) then
      call const_op_word(OP_ADD, base_op(c%s), c%step * v%width)
    else
      call const_op_int(OP_ADD, base_op(c%s), c%step * v%width)
    end if
    call dec_word(frame(v%cnt))
    call jcc(CC_NE, v%top)
    do k = 1, nvalue
      if (values(k)%loop /= c%no .or. .not. values(k)%assigned) cycle
      call vload(kd, frame(values(k)%slot))
      call vlast(kd, base_op(values(k)%s))
    end do
    do k = 1, nvalue
      if (values(k)%loop /= c%no .or. values(k)%reduce == 0) cycle
      call join_reductions(kd, values(k)%reduce, values(k)%slot, v%copies)
    end do
    call leave_vectors()
    do k = 1, nvalue
      if (values(k)%loop /= c%no .or. values(k)%reduce == 0) cycle
      call end_reduction(kd, values(k)%reduce, values(k)%slot, variable_node(values(k)%s))
    end do
    call setlabel(v%scalar)
    call const_op_word(OP_CMP, frame(c%cnt), 0)
    call jcc(CC_E, c%done)
  end subroutine pack_end

  ! the element f as a node, with s + step instead of the variable s
  integer function element_node(f, s, step) result(n)
    type(form_t), intent(in) :: f
    integer, intent(in) :: s, step
    integer :: d, k, x, last
    n = mk(N_ELEM, sy(f%s)%ty, sy(f%s)%kd)
    nd(n)%sym = f%s
    nd(n)%clen = sy(f%s)%clen
    last = 0
    do d = 1, sy(f%s)%rank
      x = 0
      do k = 1, f%n
        if (f%d(k) == d) call add_to(x, term_node(k))
      end do
      if (f%const(d) /= 0 .or. x == 0) call add_to(x, mk_integer(f%const(d), merge(8, 4, abs(f%const(d)) > huge(1))))
      if (last == 0) then
        nd(n)%a = x
      else
        nd(last)%next = x
      end if
      last = x
    end do

  contains

    subroutine add_to(x, t)
      integer, intent(inout) :: x
      integer, intent(in) :: t
      if (x == 0) then
        x = t
      else
        x = mk_bin(N_ADD, x, t)
      end if
    end subroutine add_to

    integer function term_node(k) result(t)
      integer, intent(in) :: k
      t = factor_node(f%s1(k))
      if (f%s2(k) /= 0) t = mk_bin(N_MUL, t, factor_node(f%s2(k)))
      if (f%coef(k) /= 1) t = mk_bin(N_MUL, t, mk_int(int(f%coef(k))))
    end function term_node

    integer function factor_node(v) result(t)
      integer, intent(in) :: v
      t = mk(N_VAR, TY_INT, sy(v)%kd)
      nd(t)%sym = v
      if (v == s) t = mk_bin(N_ADD, t, step)
    end function factor_node
  end function element_node

  ! increase of the stream p for one iteration of c: a constant, the stride of a dimension of an
  ! array with a descriptor, or something that has to be computed (incslot = 1)
  subroutine find_increase(p, c)
    type(plan_t), intent(inout) :: p
    type(count_t), intent(in) :: c
    integer(i8) :: total, st
    integer :: k, count
    total = 0
    count = 0
    p%inc = 0
    p%incdim = 0
    p%incslot = 0
    do k = 1, p%f%n
      if (p%f%s1(k) /= c%s .and. p%f%s2(k) /= c%s) cycle
      count = count + 1
      st = fixed_stride(p%f%s, p%f%d(k))
      if (.not. c%conststep .or. p%f%s2(k) /= 0) then
        p%incslot = 1
      else if (st /= 0) then
        total = total + st * p%f%coef(k) * c%step
      else if (p%incdim == 0 .and. p%f%coef(k) * c%step == 1 .and. has_desc(p%f%s)) then
        p%incdim = p%f%d(k)
      else
        p%incslot = 1
      end if
    end do
    if (p%incdim > 0 .and. count > 1) p%incslot = 1
    if (abs(total) > 1000000000) p%incslot = 1
    p%inc = 0
    if (p%incslot == 0) p%inc = int(total)
  end subroutine find_increase

  logical function same_increase(f, g, v)  ! are the parts of f and g that depend on v equal?
    type(form_t), intent(in) :: f, g
    integer, intent(in) :: v
    integer :: i, k
    same_increase = .false.
    if (f%s /= g%s) return
    i = 0
    do k = 1, f%n
      if (f%s1(k) /= v .and. f%s2(k) /= v) cycle
      call next_term(i)
      if (i > g%n) return
      if (f%coef(k) /= g%coef(i) .or. f%d(k) /= g%d(i) .or. f%s1(k) /= g%s1(i) .or. f%s2(k) /= g%s2(i)) return
    end do
    call next_term(i)
    same_increase = i > g%n

  contains

    subroutine next_term(i)
      integer, intent(inout) :: i
      do
        i = i + 1
        if (i > g%n) exit
        if (g%s1(i) == v .or. g%s2(i) == v) exit
      end do
    end subroutine next_term
  end function same_increase

  subroutine advance_streams(c)            ! at the end of an iteration
    type(count_t), intent(in) :: c
    integer :: k
    if (planning /= PLAN_USE) return
    do k = 1, nplan
      if (plans(k)%loop /= c%no) cycle
      if (plans(k)%incslot /= 0) then
        call load_word(EAX, frame(plans(k)%incslot))
      else if (plans(k)%incdim > 0) then
        call load_word(EAX, dim_op(plans(k)%f%s, plans(k)%incdim, 2))
      else
        if (plans(k)%inc /= 0) call const_op_word(OP_ADD, frame(plans(k)%slot), plans(k)%inc)
        cycle
      end if
      call store_op_word(OP_ADD, EAX, frame(plans(k)%slot))
    end do
  end subroutine advance_streams

  subroutine end_loop(c)
    type(count_t), intent(in) :: c
    if (planning == PLAN_COLLECT) counted(c%no)%last = ncode
    cur_loop = c%outer
    guarded = c%guarded
    dead = c%dead
  end subroutine end_loop

  ! ================================================================ array expressions
  recursive subroutine store_value(l, r)  ! scalar assignment; r has the type of l
    integer, intent(in) :: l, r
    integer :: t, save_top, mode, slot, d, flags, restored
    logical :: simple
    type(opnd) :: o, h
    save_top = ftop
    mode = fresh                          ! evaluating r may store other things
    slot = fresh_slot
    fresh = 0
    restored = mode
    if (nd(l)%op == N_CUR .and. nd(l)%c /= 0) then         ! r has the same dynamic type
      call object_address(r)
      call push(EAX)
      call gen_addr(l, o)
      call lea(EAX, o)
      call pop(EBX)
      call load_word(EDX, frame(nd(l)%c))
      flags = 1 + FL_ARRAY
      if (mode == 1 .or. mode == 3) flags = flags + FL_NOFINAL
      call load_imm(ECX, flags)
      call callrt(RT_TASSIGN)
      ftop = save_top
      fresh = mode
      fresh_slot = slot
      return
    end if
    if (nd(l)%op == N_VAR) then
      if (sy(nd(l)%sym)%alloc .and. sy(nd(l)%sym)%poly) then
        call class_assign(l, r)
        ftop = save_top
        fresh = mode
        fresh_slot = slot
        return
      end if
      if (grows(nd(l)%sym)) then
        if (nd(l)%ty == TY_CHR .and. sy(nd(l)%sym)%deflen) then    ! takes the length of r
          t = temp(PAIR)
          call gen_chr(r)
          call store_word(EAX, frame(t))
          call store_word(EDX, frame(t + WORD))
          call bind_node(l)
          call lea(EAX, desc_op(nd(l)%sym, 0))
          call load_word(ESI, frame(t))
          call load_word(ECX, frame(t + WORD))
          call callrt(RT_SASSIGN)
          ftop = save_top
          fresh = mode
          fresh_slot = slot
          return
        end if
        if (mode == 0 .and. nd(l)%ty == TY_DER) then
          mode = 2
          slot = temp(WORD)
          call store_const_word(frame(slot), 1)
          restored = 0
          call ensure_allocated(l, slot)
        else
          restored = mode
          call ensure_allocated(l, 0)
        end if
      end if
    end if
    select case (nd(l)%ty)
    case (TY_DER)
      if (mode /= 2) then
        if (direct_result(l, r)) then
          destination = l
          destination_mode = mode
          call gen_call(nd(r)%sym, nd(r)%a, 0)
          ftop = save_top
          fresh = restored
          fresh_slot = slot
          return
        end if
      end if
      if (inlining .and. .not. is_class(l) .and. .not. is_class(r) .and. .not. owned_result(r)) then
        if (nd(l)%kd == nd(r)%kd .and. only_scalars(nd(l)%kd) .and. .not. td(nd(l)%kd)%has_final) then
          fresh = 1
          d = object_node(r)
          call copy_components(object_node(l), d)
          ftop = save_top
          fresh = restored
          fresh_slot = slot
          return
        end if
      end if
      if (owned_result(r)) then
        d = object_desc(r)
        call load_word(EAX, frame(d))
      else
        call gen_addr(r, o)
        if (nd(r)%op == N_CALL) d = o%disp
        call lea(EAX, o)
      end if
      call push(EAX)
      call gen_addr(l, o)
      if (td(nd(l)%kd)%has_alloc .or. owned_result(r)) then
        call lea(EAX, o)
        call pop(EBX)
        call load_type_info(EDX, nd(l)%kd)
        flags = 1
        if (nd(l)%rank > 0 .or. nd(l)%op == N_CUR) flags = 1 + FL_ARRAY
        if (mode == 1 .or. mode == 3) flags = flags + FL_NOFINAL
        if (mode == 2) then
          call load_word(ECX, frame(slot))
        else
          call load_imm(ECX, flags)
        end if
        if (nd(r)%op == N_STRUCT .or. (nd(r)%op == N_CALL .and. (mode == 3 .or. .not. td(nd(r)%kd)%has_final))) then
          call callrt(RT_TMOVE)
        else if (owned_result(r) .and. .not. (is_class(r) .or. td(nd(r)%kd)%has_final)) then
          call callrt(RT_TMOVE)
          call lea(EAX, frame(d))          ! its components have moved
          call callrt(RT_DEALLOC)
        else
          call callrt(RT_TASSIGN)
          if (nd(r)%op == N_CALL) call free_object(d, nd(r)%kd, .true.)
          if (owned_result(r)) call free_result(d)
        end if
      else
        call lea(EDI, o)
        call pop(ESI)
        call copy_size(td(nd(l)%kd)%size)
      end if
    case (TY_CPX)
      call gen_addr(r, o)
      if (x64 .and. steady(o)) then
        call gen_addr(l, h)
        call copy_cpx(o, h, nd(l)%kd)
      else
        call lea(EAX, o)
        call push(EAX)
        call gen_addr(l, o)
        call lea(EDI, o)
        call pop(ESI)
        call copy_size(2 * nd(l)%kd)
      end if
    case (TY_REAL)
      call gen_real(r, .false.)
      if (nd(l)%call) then
        t = temp(8)
        call fstore(nd(l)%kd, frame(t))
        call gen_addr(l, o)
        call fload(nd(l)%kd, frame(t))
      else
        call gen_addr(l, o)
      end if
      call fstore(nd(l)%kd, o)
    case (TY_CHR)
      if (nd(l)%clen == 1 .and. nd(r)%clen >= 1) then      ! one byte
        call gen_byte(r)
        call push(EAX)
        call gen_chr(l)
        call pop(ECX)
        call store_byte(ECX, indirect(EAX, 0))
        return
      end if
      call gen_chr(r)
      call push(EDX)
      call push(EAX)
      call gen_chr(l)
      call mov(EDI, EAX)
      call pop(ESI)
      call pop(ECX)
      call callrt(RT_CMOVE)
    case default
      if (is_long(l)) then
        if (nd(r)%op == N_ICON) then
          call gen_addr(l, o)
          call store_long_const(o, low_word(nd(r)%lval), high_word(nd(r)%lval))
        else
          call gen_long(r)
          if (nd(l)%op == N_TMP) then
            call save_long(frame(nd(l)%cur))
          else if (x64 .and. is_leaf(l)) then
            call save_long(leaf_op(l))           ! does not change RAX
          else
            call push_long()
            call gen_addr(l, o)
            call pop_long_to(o)
          end if
        end if
        ftop = save_top
        fresh = restored
        fresh_slot = slot
        return
      end if
      simple = (nd(l)%op == N_VAR .and. nd(l)%bind == 0) .or. nd(l)%op == N_TMP .or. (nd(l)%op == N_CUR .and. nd(l)%a == 0)
      if (x64 .and. vectorize .and. nd(l)%op == N_VAR) then
        if (in_register(l) .and. added_to(l, r)) then      ! l = l + b
          t = nd(r)%b
          if (nd(t)%op /= N_ICON) call gen_int(t)
          call gen_addr(l, o)
          d = merge(OP_ADD, OP_SUB, nd(r)%op == N_ADD)
          if (nd(t)%op == N_ICON) call const_op_int(d, o, nd(t)%ival)
          if (nd(t)%op /= N_ICON) call store_op_int(d, EAX, o)
          ftop = save_top
          fresh = restored
          fresh_slot = slot
          return
        end if
      end if
      if (nd(l)%op == N_VAR) simple = simple .and. .not. noted(l)
      if (simple) then
        call gen_int(r)
        call gen_addr(l, o)
        call store_int(EAX, o)
      else
        if (nd(r)%op == N_ICON .or. nd(r)%op == N_LCON) then
          call gen_addr(l, o)
          call load_imm(EDX, nd(r)%ival)
        else
          call gen_int(r)
          call push(EAX)
          call gen_addr(l, o)
          call pop(EDX)
        end if
        call store_int(EDX, o)
      end if
    end select
    ftop = save_top
    fresh = restored
    fresh_slot = slot
  end subroutine store_value

  logical function in_register(n)          ! during the last translation: has the variable n a register?
    integer, intent(in) :: n
    integer :: s
    s = nd(n)%sym
    in_register = .false.
    if (nd(n)%bind /= 0 .or. has_desc(s) .or. sy(s)%store /= S_FRAME .and. sy(s)%store /= S_BSS) return
    if (owner(sy(s)%scope) /= owner(curscope)) return
    in_register = home_of(base_op(s)) >= 0
  end function in_register

  logical function added_to(l, r)          ! is r = l + b or l - b with integers, and b without functions?
    integer, intent(in) :: l, r
    added_to = .false.
    if (nd(r)%op /= N_ADD .and. nd(r)%op /= N_SUB) return
    if (nd(r)%ty /= TY_INT .or. nd(r)%kd /= 4 .or. nd(r)%call) return
    if (nd(nd(r)%a)%op /= N_VAR .or. nd(nd(r)%a)%bind /= 0) return
    added_to = nd(nd(r)%a)%sym == nd(l)%sym
  end function added_to

  ! an allocatable scalar is allocated by the first assignment
  subroutine ensure_allocated(l, slot)
    integer, intent(in) :: l, slot        ! slot: frame word for the flags or 0
    integer :: lab, s
    s = nd(l)%sym
    call bind_node(l)
    lab = newlabel()
    call const_op_word(OP_CMP, desc_op(s, 0), 0)
    call jcc(CC_NE, lab)
    call allocate_scalar(s)
    call check_status(check_line)
    if (needs_init(sy(s)%ty, sy(s)%kd)) call init_scalar_object(s)
    if (slot /= 0) call store_const_word(frame(slot), 1 + FL_NOFINAL)
    call setlabel(lab)
  end subroutine ensure_allocated

  subroutine allocate_scalar(s)            ! status in eax
    integer, intent(in) :: s
    call lea(EAX, desc_op(s, 0))
    call load_imm(EBX, 0)
    call load_imm(ECX, 0)
    call load_imm(EDX, esize(s))
    call call_allocate(s)
  end subroutine allocate_scalar

  subroutine call_allocate(s)
    integer, intent(in) :: s
    if (sy(s)%pointer) then
      call callrt(RT_PALLOCATE)
    else
      call callrt(RT_ALLOCATE)
    end if
  end subroutine call_allocate

  subroutine init_scalar_object(s)
    integer, intent(in) :: s
    call load_word(EAX, desc_op(s, 0))
    call load_imm(ECX, 1)
    call load_type_info(EDX, sy(s)%kd)
    call callrt(RT_TINIT)
  end subroutine init_scalar_object

  ! evaluates a scalar operand once, before the loop
  recursive subroutine hoist(n)
    integer, intent(in) :: n
    integer :: t
    type(opnd) :: o
    if (is_const(n) .or. nd(n)%op == N_ABSENT .or. nd(n)%op == N_TMP .or. nd(n)%op == N_CUR .or. nd(n)%op == N_TSTR) return
    if (nd(n)%op == N_VAR .and. nd(n)%bind == 0) then   ! associate names may be part of the result
      if (sy(nd(n)%sym)%store /= S_BASED .and. .not. sy(nd(n)%sym)%assoc .and. .not. sy(nd(n)%sym)%pointer) return
    end if
    if (nd(n)%ty == TY_CHR) then          ! a copy on the string stack
      t = temp(PAIR)
      call gen_chr(n)
      call callrt(RT_SCOPY)
      nstr = nstr + 1
      call store_word(EAX, frame(t))
      call store_word(EDX, frame(t + WORD))
      nd(n)%op = N_TSTR
      nd(n)%cur = t
      nd(n)%a = 0
      nd(n)%bind = 0
      nd(n)%call = .false.
      return
    end if
    if (nd(n)%ty == TY_DER .and. is_class(n)) then
      if (nd(n)%op == N_VAR .and. nd(n)%bind == 0) return
      t = object_desc(n)                   ! its address and type
      nd(n)%op = N_CUR
      nd(n)%cur = t
      nd(n)%c = t + WORD
      nd(n)%a = 0
      nd(n)%bind = 0
      nd(n)%call = .false.
      return
    end if
    if (nd(n)%ty == TY_DER) then          ! bitwise copy
      t = temp(max(4, td(nd(n)%kd)%size))
      call gen_addr(n, o)
      call lea(ESI, o)
      call lea(EDI, frame(t))
      call copy_size(td(nd(n)%kd)%size)
      nd(n)%op = N_TMP
      nd(n)%cur = t
      nd(n)%a = 0
      nd(n)%bind = 0
      nd(n)%call = .false.
      return
    end if
    t = temp(16)
    if (nd(n)%ty == TY_CPX) then
      call gen_cpx(n, t)
    else if (nd(n)%ty == TY_REAL) then
      call gen_real(n, .false.)
      call fstore(nd(n)%kd, frame(t))
    else if (is_long(n)) then
      call gen_long(n)
      call save_long(frame(t))
    else
      call gen_int(n)
      call store_int(EAX, frame(t))
    end if
    nd(n)%op = N_TMP
    nd(n)%cur = t
    nd(n)%a = 0
    nd(n)%bind = 0
    nd(n)%call = .false.
  end subroutine hoist

  integer function leaf_node(op, ty, kd, clen, slot)
    integer, intent(in) :: op, ty, kd, clen, slot
    integer :: n
    n = mk(op, ty, kd)
    nd(n)%clen = clen
    nd(n)%cur = slot
    leaf_node = n
  end function leaf_node

  ! registers the array with descriptor d (frame offset); returns its element pointer
  integer function add_leaf(c, d, cs, broadcast)
    type(nest_t), intent(inout) :: c
    integer, intent(in) :: d, cs
    logical, intent(in) :: broadcast
    if (c%n == MAXLEAF) call fail('array expression is too complex')
    c%n = c%n + 1
    c%d(c%n) = d
    c%cs(c%n) = cs
    c%broadcast(c%n) = broadcast
    c%cur(c%n) = temp(WORD)
    if (c%rank > 1) c%adj(c%n) = temp(WORD * (c%rank - 1))
    call load_word(EAX, frame(d))
    call store_word(EAX, frame(c%cur(c%n)))
    add_leaf = c%cur(c%n)
  end function add_leaf

  subroutine add_heap(c, d, n, final)      ! n: the expression whose value is in d
    type(nest_t), intent(inout) :: c
    integer, intent(in) :: d, n
    logical, intent(in) :: final          ! the result of a function
    if (c%nheap == MAXLEAF) call fail('array expression is too complex')
    c%nheap = c%nheap + 1
    c%heap(c%nheap) = d
    c%hrank(c%nheap) = nd(n)%rank
    c%final(c%nheap) = final
    if (has_alloc_comp(nd(n)%ty, nd(n)%kd)) c%htype(c%nheap) = nd(n)%kd
  end subroutine add_heap

  subroutine nest_free(c)
    type(nest_t), intent(inout) :: c
    integer :: i
    do i = 1, c%nheap
      if (c%hrank(i) == 0) then            ! an object in the frame
        call free_object(c%heap(i), c%htype(i), c%final(i))
        cycle
      end if
      call lea(EAX, frame(c%heap(i)))
      if (c%htype(i) /= 0) then
        call load_imm(ECX, c%hrank(i) + merge(0, FL_NOFINAL, c%final(i)))
        call load_type_info(EDX, c%htype(i))
        call callrt(RT_TDEALLOC)
      else
        call callrt(RT_DEALLOC)
      end if
    end do
    c%nheap = 0
  end subroutine nest_free

  ! turns the operands of the elementwise expression n into element pointers
  recursive subroutine prepare(n, c)
    integer, intent(in) :: n
    type(nest_t), intent(inout) :: c
    integer :: d, cs, k, i, slot
    logical :: owned, final
    if (nd(n)%rank == 0) then
      owned = (nd(n)%op == N_CALL .or. nd(n)%op == N_STRUCT) .and. has_alloc_comp(nd(n)%ty, nd(n)%kd)
      final = nd(n)%op == N_CALL
      call hoist(n)
      if (owned) call add_heap(c, nd(n)%cur, n, final)         ! a temporary object
      return
    end if
    slot = 0
    if (nd(n)%op /= N_CUR .and. is_class(n)) then       ! all elements have the same dynamic type
      slot = temp(WORD)
      call type_word(n)
      call store_word(EAX, frame(slot))
    end if
    select case (nd(n)%op)
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_CMP, N_AND, N_OR, N_EQV, N_NEQV, N_CPX)
      call prepare(nd(n)%a, c)
      call prepare(nd(n)%b, c)
      return
    case (N_NEG, N_NOT, N_CVT, N_PAREN)
      call prepare(nd(n)%a, c)
      return
    case (N_CAT)
      call prepare(nd(n)%a, c)
      call prepare(nd(n)%b, c)
      return
    case (N_SUBSTR)
      call prepare(nd(n)%a, c)
      call hoist(nd(n)%b)
      if (nd(n)%c /= 0) call hoist(nd(n)%c)
      return
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0)
        call prepare(i, c)
        i = nd(i)%next
      end do
      return
    case (N_CALL)
      if (pr(sy(nd(n)%sym)%proc)%elemental) then
        i = nd(n)%a
        do while (i /= 0)
          call prepare(i, c)
          i = nd(i)%next
        end do
        return
      end if
    case (N_SECT)
      if (has_vector(n)) then
        call vector_section(n, c)
        nd(n)%c = slot
        return
      end if
    end select
    cs = 0
    if (nd(n)%op == N_VAR) then
      if (.not. strided(nd(n)%sym)) cs = esize(nd(n)%sym)
      if (cs < 0) cs = 0
    end if
    d = arr_desc(n, c, .false.)
    do k = 1, nd(n)%rank
      call store_const_word(frame(d + lb_at(k)), 1)   ! an expression has lower bounds 1
    end do
    nd(n)%cur = add_leaf(c, d, cs, .false.)
    nd(n)%op = N_CUR
    nd(n)%c = slot
    nd(n)%a = 0
    nd(n)%bind = 0
    nd(n)%call = .false.
  end subroutine prepare

  logical function has_vector(n)
    integer, intent(in) :: n
    integer :: i
    has_vector = .false.
    i = nd(n)%a
    do while (i /= 0)
      if (nd(i)%rank > 0) has_vector = .true.
      i = nd(i)%next
    end do
  end function has_vector

  ! descriptor (frame offset) of any array expression. Variables and sections are described in
  ! place, everything else is evaluated into a temporary array that c will free
  recursive integer function arr_desc(n, c, contig) result(d)
    integer, intent(in) :: n
    type(nest_t), intent(inout) :: c
    logical, intent(in) :: contig
    integer :: x
    x = nd(n)%op
    d = place_array(n, c, contig)
    if (nd(n)%ty /= TY_CHR .or. nd(n)%clen >= 0 .or. x == N_DESC .or. x == N_CUR) return
    if (nd(n)%op == N_ARRC) return         ! keep the length of strings
    if (nd(n)%op == N_XFORM) then
      x = nd(n)%a
      nd(n)%ls = nd(x)%ls
      if (nd(x)%clen >= 0) nd(n)%ls = 0
      if (nd(n)%ls /= 0) return
      nd(n)%ls = temp(WORD)
      call gen_len(x)
    else if (nd(n)%op == N_CALL) then
      nd(n)%ls = d + stride_at(1)
      return
    else if (nd(n)%op == N_VAR .or. nd(n)%op == N_SECT .or. nd(n)%op == N_COMP) then
      nd(n)%ls = 0
      call gen_len(n)
      nd(n)%ls = temp(WORD)
    else                                   ! from eval_temp
      return
    end if
    call store_word(EDX, frame(nd(n)%ls))
  end function arr_desc

  recursive integer function place_array(n, c, contig) result(d)
    integer, intent(in) :: n
    type(nest_t), intent(inout) :: c
    logical, intent(in) :: contig
    integer :: s, k, q, p, first, bytes
    d = 0
    first = part_first
    bytes = part_bytes
    if (nd(n)%op /= N_COMP) part_bytes = 0
    select case (nd(n)%op)
    case (N_COMP)                         ! component of all elements
      if (.not. contig) then
        call note_component(n)
        d = arr_desc(nd(n)%a, c, .false.)
        if (nd(n)%ival /= 0) then
          if (any(c%heap(1:c%nheap) == d)) then            ! its address is needed to free the temporary array
            q = d
            d = temp(desc_size(nd(n)%rank))
            do k = 0, 1 + 3 * nd(n)%rank
              call copy_word(q + WORD * k, d + WORD * k)
            end do
          end if
          call const_op_word(OP_ADD, frame(d), nd(n)%ival)
        end if
        return
      end if
    case (N_VAR)
      s = nd(n)%sym
      call bind_node(n)
      if (sy(s)%assumed_size) call fail_at(nd(n)%line, 'a whole assumed-size array cannot be used here')
      if (.not. (contig .and. strided(s))) then
        call need_allocated(s)
        if (has_desc(s)) then
          d = temp(desc_size(sy(s)%rank))
          call lea(ESI, desc_op(s, 0))
          call lea(EDI, frame(d))
          call load_imm(ECX, 2 + 3 * sy(s)%rank)
          call copy_words()
          call note_array(n, d, first, bytes)
        else
          d = build_desc(s)
        end if
        return
      end if
    case (N_DESC)
      d = nd(n)%cur
      return
    case (N_SECT)
      if (.not. contig .and. .not. has_vector(n)) then
        d = section_desc(n, nd(n)%rank)
        call note_array(n, d, first, bytes)
        return
      end if
    case (N_ARRC)
      d = temp(desc_size(1))
      call eval_constructor(n, d)
      call add_heap(c, d, n, .false.)
      return
    case (N_CALL)
      if (.not. pr(sy(nd(n)%sym)%proc)%elemental) then
        s = pr(sy(nd(n)%sym)%proc)%result
        if (sy(s)%inplace) then
          p = array_place(s)
          call gen_call(nd(n)%sym, nd(n)%a, p)
          d = place_desc(s, p)
          return
        else if (.not. pointer_result(n)) then
          d = temp(desc_size(nd(n)%rank))
          call store_const_word(frame(d), 0)
          call gen_call(nd(n)%sym, nd(n)%a, d)
          call add_heap(c, d, n, .true.)
          return
        else if (.not. contig) then
          d = ptr_desc(n)
          call need_target(d)
          return
        end if
      end if
    case (N_XFORM)
      select case (nd(n)%ival)
      case (I_TRANSPOSE, I_SPREAD)
        if (.not. contig) then
          q = arr_desc(nd(n)%a, c, .false.)
          d = temp(desc_size(nd(n)%rank))
          call copy_word(q, d)
          if (nd(n)%ival == I_TRANSPOSE) then
            do k = 0, 2
              call copy_word(q + lb_at(1) + WORD * k, d + lb_at(2) + WORD * k)
              call copy_word(q + lb_at(2) + WORD * k, d + lb_at(1) + WORD * k)
            end do
          else
            s = 0
            do k = 1, nd(n)%rank
              if (k == abs(nd(n)%c)) then      ! the new dimension has stride 0
                call gen_int(nd(n)%b)
                call clamp_eax()
                call store_word(EAX, frame(d + ext_at(k)))
                call store_const_word(frame(d + stride_at(k)), 0)
                call store_const_word(frame(d + lb_at(k)), 1)
              else
                s = s + 1
                call copy_word(q + lb_at(s), d + lb_at(k))
                call copy_word(q + ext_at(s), d + ext_at(k))
                call copy_word(q + stride_at(s), d + stride_at(k))
              end if
            end do
          end if
          return
        end if
      case (I_RESHAPE)
        q = arr_desc(nd(n)%a, c, .true.)
        s = arr_desc(nd(n)%b, c, .false.)
        d = temp(desc_size(nd(n)%rank))
        call copy_word(q, d)
        if (nd(n)%ty == TY_CHR) then
          call gen_len(n)
          call mov(EAX, EDX)
        else
          call load_elem_size(n)
          call mov(EAX, EDX)
        end if
        p = temp(WORD)                     ! the address in s is needed to free it
        call copy_word(s, p)
        do k = 1, nd(n)%rank
          call store_word(EAX, frame(d + stride_at(k)))
          call load_word(ECX, frame(p))
          call load_int(EDX, indirect(ECX, 0))
          call store_word(EDX, frame(d + ext_at(k)))
          call store_const_word(frame(d + lb_at(k)), 1)
          call mul_word(EAX, EDX)
          call load_word(EDX, frame(s + stride_at(1)))
          call store_op_word(OP_ADD, EDX, frame(p))
        end do
        if (opt_check) call check_reshape(n, q, d)
        return
      case default
        d = temp(desc_size(nd(n)%rank))
        call eval_transform(n, d)
        call add_heap(c, d, n, .false.)
        return
      end select
    end select
    call eval_temp(n, d)
    call add_heap(c, d, n, .false.)
  end function place_array

  subroutine check_reshape(n, q, d)       ! the source must have enough elements
    integer, intent(in) :: n, q, d
    integer :: k, l
    call load_word(EAX, frame(q + ext_at(1)))
    do k = 2, nd(nd(n)%a)%rank
      call load_mul_word(EAX, frame(q + ext_at(k)))
    end do
    call load_word(EDX, frame(d + ext_at(1)))
    do k = 2, nd(n)%rank
      call load_mul_word(EDX, frame(d + ext_at(k)))
    end do
    l = newlabel()
    call op_word(OP_CMP, EAX, EDX)
    call jcc(CC_GE, l)
    call load_imm(EAX, 4)
    call check_status(check_line)
    call setlabel(l)
  end subroutine check_reshape

  subroutine copy_word(from, to)          ! frame word
    integer, intent(in) :: from, to
    call load_word(EDX, frame(from))
    call store_word(EDX, frame(to))
  end subroutine copy_word

  ! descriptor for a section; vector subscripts become dimensions with stride 0
  recursive integer function section_desc(n, r) result(d)
    integer, intent(in) :: n, r
    integer :: s, p, i, k, q, off, lo, st, step, l
    s = nd(n)%sym
    call bind_node(n)
    call need_allocated(s)
    p = temp(WORD)                           ! address of the parent's descriptor
    call gen_desc(s)
    call store_word(EAX, frame(p))
    d = temp(desc_size(r))
    call load_word(EAX, indirect(EAX, WORD))
    call store_word(EAX, frame(d))
    q = 0
    i = nd(n)%a
    do k = 1, sy(s)%rank
      off = lb_at(k)              ! dimension in the parent's descriptor
      if (nd(i)%op /= N_TRIP .and. nd(i)%rank == 0) then
        call gen_index(i)
        call check_dim(s, k, p, off)
        call add_offset(p, off, d)
      else if (nd(i)%op /= N_TRIP) then
        q = q + 1
        call store_const_word(frame(d + lb_at(q)), 1)
        call store_const_word(frame(d + stride_at(q)), 0)
      else
        q = q + 1
        lo = temp(WORD)
        if (nd(i)%a /= 0) then
          call gen_index(nd(i)%a)
        else
          call load_word(ECX, frame(p))
          call load_word(EAX, indirect(ECX, off))
        end if
        call store_word(EAX, frame(lo))
        step = 1
        st = 0
        if (nd(i)%c /= 0) then
          if (easy_index(nd(i)%c) .and. nd(nd(i)%c)%op == N_ICON) then
            step = nd(nd(i)%c)%ival
          else
            st = temp(WORD)
            call gen_index(nd(i)%c)
            call store_word(EAX, frame(st))
          end if
        end if
        if (nd(i)%b /= 0) then
          call gen_index(nd(i)%b)
        else
          call load_word(ECX, frame(p))
          call load_word(EAX, indirect(ECX, off))
          call load_op_word(OP_ADD, EAX, indirect(ECX, off + WORD))
          call op_const_word(OP_SUB, 1)
        end if
        call load_op_word(OP_SUB, EAX, frame(lo))      ! extent = max((hi-lo+step)/step, 0)
        if (st /= 0) then
          call load_op_word(OP_ADD, EAX, frame(st))
          call divide_at(frame(st))
        else
          call op_const_word(OP_ADD, step)
          if (step /= 1) then
            call load_imm(ECX, step)
            call divide_word(ECX)
          end if
        end if
        call clamp_eax()
        call store_word(EAX, frame(d + ext_at(q)))
        call store_const_word(frame(d + lb_at(q)), 1)
        if (opt_check) then                          ! first and last element
          l = newlabel()
          call test_reg(EAX)
          call jcc(CC_E, l)
          call op_const_word(OP_SUB, 1)
          if (st /= 0) then
            call load_mul_word(EAX, frame(st))
          else
            call mul_const_word(step)
          end if
          call load_op_word(OP_ADD, EAX, frame(lo))
          call check_dim(s, k, p, off)
          call load_word(EAX, frame(lo))
          call check_dim(s, k, p, off)
          call setlabel(l)
        end if
        call load_word(EAX, frame(lo))
        call add_offset(p, off, d)
        call load_word(ECX, frame(p))
        call load_word(EAX, indirect(ECX, off + 2 * WORD))
        if (st /= 0) then
          call load_mul_word(EAX, frame(st))
        else
          call mul_const_word(step)
        end if
        call store_word(EAX, frame(d + stride_at(q)))
      end if
      i = nd(i)%next
    end do
    nd(n)%cur = p                         ! for vector_section
  end function section_desc

  subroutine add_offset(p, off, d)        ! [d] += eax * stride
    integer, intent(in) :: p, off, d
    call load_word(ECX, frame(p))
    call load_mul_word(EAX, indirect(ECX, off + 2 * WORD))
    call store_op_word(OP_ADD, EAX, frame(d))
  end subroutine add_offset

  subroutine check_dim(s, k, p, off)      ! subscript in eax against a descriptor
    integer, intent(in) :: s, k, p, off
    integer :: bad, ok
    if (.not. opt_check) return
    if (sy(s)%assumed_size .and. k == sy(s)%rank) return
    bad = newlabel()
    ok = newlabel()
    call load_word(ECX, frame(p))
    call load_op_word(OP_CMP, EAX, indirect(ECX, off))
    call jcc(CC_L, bad)
    call mov(EDX, EAX)
    call load_op_word(OP_SUB, EDX, indirect(ECX, off))
    call load_op_word(OP_CMP, EDX, indirect(ECX, off + WORD))
    call jcc(CC_L, ok)
    call setlabel(bad)
    call load_imm(ECX, shown(check_line))
    call callrt(RT_BOUNDS)
    call setlabel(ok)
  end subroutine check_dim

  ! a(v, :) with a vector subscript v as operand of a loop nest
  recursive subroutine vector_section(n, c)
    integer, intent(in) :: n
    type(nest_t), intent(inout) :: c
    integer :: i, k, q, m, d, p, v, vd, r, j, vn, head
    integer :: vec(MAXRANK), vdim(MAXRANK), vpar(MAXRANK), vkind(MAXRANK)
    r = nd(n)%rank
    m = 0
    q = 0
    i = nd(n)%a
    do k = 1, sy(nd(n)%sym)%rank          ! evaluate the vectors first
      if (nd(i)%op == N_TRIP .or. nd(i)%rank > 0) q = q + 1
      if (nd(i)%rank > 0) then
        m = m + 1
        vdim(m) = q
        vpar(m) = k
        vkind(m) = nd(i)%kd
        if (nd(i)%op == N_VAR .and. nd(i)%sym /= nd(n)%sym) then
          vec(m) = arr_desc(i, c, .false.)
        else
          call eval_temp(i, vec(m))
          call add_heap(c, vec(m), i, .false.)
        end if
      end if
      i = nd(i)%next
    end do
    d = section_desc(n, r)
    p = nd(n)%cur
    do j = 1, m
      call copy_word(vec(j) + ext_at(1), d + ext_at(vdim(j)))
    end do
    nd(n)%cur = add_leaf(c, d, 0, .false.)
    head = 0
    do j = 1, m
      v = vec(j)
      if (opt_check) call check_vector(nd(n)%sym, vpar(j), p, v, vkind(j))
      vd = temp(desc_size(r))               ! the vector as array of the section's shape
      call copy_word(v, vd)
      do k = 1, r
        call copy_word(d + ext_at(k), vd + ext_at(k))
        if (k == vdim(j)) then
          call copy_word(v + stride_at(1), vd + stride_at(k))
        else
          call store_const_word(frame(vd + stride_at(k)), 0)
        end if
      end do
      vn = mk(N_VEC, TY_INT, vkind(j))
      nd(vn)%cur = add_leaf(c, vd, 0, .true.)
      nd(vn)%ival = temp(WORD)
      call load_word(ECX, frame(p))
      call load_word(EAX, indirect(ECX, stride_at(vpar(j))))
      call store_word(EAX, frame(nd(vn)%ival))
      nd(vn)%next = head
      head = vn
    end do
    nd(n)%op = N_CUR
    nd(n)%a = head
    nd(n)%bind = 0
    nd(n)%call = .false.
  end subroutine vector_section

  subroutine check_vector(s, k, p, v, kd) ! all elements of a vector subscript
    integer, intent(in) :: s, k, p, v, kd
    integer :: cnt, cur, l1, l2
    cnt = temp(WORD)
    cur = temp(WORD)
    l1 = newlabel()
    l2 = newlabel()
    call copy_word(v, cur)
    call copy_word(v + ext_at(1), cnt)
    call test_reg(EDX)
    call jcc(CC_LE, l2)
    call setlabel(l1)
    call load_word(EAX, frame(cur))
    if (x64 .and. kd == 8) then
      call load_word(EAX, indirect(EAX, 0))
    else
      call load_int(EAX, indirect(EAX, 0))
    end if
    call check_dim(s, k, p, lb_at(k))
    call load_word(EAX, frame(v + stride_at(1)))
    call store_op_word(OP_ADD, EAX, frame(cur))
    call dec_word(frame(cnt))
    call jcc(CC_NE, l1)
    call setlabel(l2)
  end subroutine check_vector

  ! the symbols after old and the scopes after the first ones, whose last symbols were these
  subroutine forget_symbols(old, last)
    integer, intent(in) :: old, last(:)
    integer :: i
    sc(1:size(last))%lastsym = last        ! new entries must have their default values again
    do i = size(last) + 1, nscope
      sc(i) = scope_t()
    end do
    nscope = size(last)
    if (nsym > old) then
      do i = 1, old
        do while (sy(i)%firstclone > old)
          sy(i)%firstclone = sy(sy(i)%firstclone)%nextclone
        end do
      end do
    end if
    do i = old + 1, nsym
      sy(i) = symbol()
    end do
    nsym = old
  end subroutine forget_symbols

  ! ---------------------------------------------------------------- loop nests
  ! l = r: an assignment that may be done with several elements at once; red: or the reduction l = l red r
  subroutine nest_start(c, l, r, red)
    type(nest_t), intent(inout) :: c
    integer, intent(in), optional :: l, r, red
    integer :: kind_red, acc, tree, next, copies, u
    integer :: i, k, flag, old, kd, numbers(3)
    integer, allocatable :: symbols(:)
    logical :: vec
    type(vector_t) :: v
    if (opt_check) then
      do i = 2, c%n
        if (c%broadcast(i)) cycle
        call lea(EAX, frame(c%d(1)))
        call lea(EBX, frame(c%d(i)))
        call load_imm(ECX, c%rank)
        call callrt(RT_CONFORM)
        call check_status(check_line)
      end do
    end if
    do i = 1, c%n                         ! adj(k) = stride(k+1) - extent(k)*stride(k)
      do k = 1, c%rank - 1
        call load_word(EDX, frame(c%d(i) + ext_at(k)))
        call load_mul_word(EDX, frame(c%d(i) + stride_at(k)))
        call load_word(EAX, frame(c%d(i) + stride_at(k + 1)))
        call op_word(OP_SUB, EAX, EDX)
        call store_word(EAX, frame(c%adj(i) + WORD * (k - 1)))
      end do
    end do
    c%done = newlabel()
    c%cnt = temp(WORD * c%rank)
    vec = .false.
    old = nvalue
    kind_red = 0
    copies = 1
    if (present(red)) kind_red = red
    if (present(l) .and. present(r)) then
      kd = nd(l)%kd
      if (x64 .and. vectorize .and. .not. opt_check) then
        if (calls_function(r) .and. inlining) call note_nest(c, l, r)
        vec = vector_nest(c, l, r, kind_red)
      end if
    end if
    if (vec) then
      call prepare_vectors(c, r, kd, flag)
      do i = 1, c%nsame
        call add_value(value_t(0, 0, c%same_node(i)))
        values(nvalue)%slot = temp(vector_bytes)
      end do
      if (kind_red > 0) then
        copies = turn_copies(kd)
        acc = leaf_node(N_TMP, nd(l)%ty, kd, 0, 0)
        call add_value(value_t(0, 0, acc))
        values(nvalue)%slot = temp(copies * vector_bytes)
        values(nvalue)%reduce = kind_red
      end if
    end if
    do k = 1, c%rank
      call const_op_word(OP_CMP, frame(c%d(1) + ext_at(k)), 0)
      call jcc(CC_LE, c%done)
    end do
    do k = c%rank, 1, -1
      c%top(k) = newlabel()
      call copy_word(c%d(1) + ext_at(k), c%cnt + WORD * (k - 1))
      if (k == 1 .and. vec) then
        v%width = copies * vector_bytes / kd
        v%scalar = newlabel()
        v%top = newlabel()
        c%inner = newlabel()
        if (flag /= 0) then
          call const_op_word(OP_CMP, frame(flag), 0)
          call jcc(CC_E, v%scalar)
        end if
        call vector_count(c%cnt, v)
        if (avx2) then                     ! leave_vectors has destroyed the copies
          call nest_values(c, kd, old)
        else if (c%nsame > 0) then
          call nest_values(c, kd, old, .true.)
        end if
        if (kind_red > 0) call start_reduction(kd, kind_red, values(nvalue)%slot, copies, l)
        call setlabel(v%top)
        vec_kind = kd
        vec_loop = c%no
        allocate(symbols(nscope))
        symbols = sc(1:nscope)%lastsym
        i = nsym
        numbers = [ncounted, spent, spent_total]
        do u = 0, copies - 1
          copy_no = u
          if (kind_red > 0) then
            next = nd(r)%next
            tree = reduced(kind_red, acc, r)
            call vector_store(acc, tree)
            nd(r)%next = next
          else
            call vector_store(l, r)
          end if
          call forget_symbols(i, symbols)
          ncounted = numbers(1)
          spent = numbers(2)               ! by calls in dead branches
          spent_total = numbers(3)
        end do
        copy_no = 0
        vec_kind = 0
        vec_loop = 0
        do i = 1, c%n
          if (.not. c%same(i)) call const_op_word(OP_ADD, frame(c%cur(i)), copies * vector_bytes)
        end do
        call dec_word(frame(v%cnt))
        call jcc(CC_NE, v%top)
        if (kind_red > 0) call join_reductions(kd, kind_red, values(nvalue)%slot, copies)
        call leave_vectors()
        if (kind_red > 0) call end_reduction(kd, kind_red, values(nvalue)%slot, l)
        nvalue = old
        call setlabel(v%scalar)
        call const_op_word(OP_CMP, frame(c%cnt), 0)
        call jcc(CC_E, c%inner)
      end if
      call setlabel(c%top(k))
    end do
  end subroutine nest_start

  recursive logical function calls_function(n) result(r)   ! has the elementwise expression n user-defined functions?
    integer, intent(in) :: n
    integer :: i
    r = .false.
    select case (nd(n)%op)
    case (N_CALL)
      r = .true.
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_CMP, N_AND, N_OR)
      r = calls_function(nd(n)%a)
      if (.not. r) r = calls_function(nd(n)%b)
    case (N_POW, N_NEG, N_PAREN, N_NOT)
      r = calls_function(nd(n)%a)
      if (nd(n)%op == N_POW .and. .not. r) r = calls_function(nd(n)%b)
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0 .and. .not. r)
        r = calls_function(i)
        i = nd(i)%next
      end do
    end select
  end function calls_function

  ! l = r with functions: the first translation looks at their statements like at those of a loop
  subroutine note_nest(c, l, r)
    type(nest_t), intent(inout) :: c
    integer, intent(in) :: l, r
    logical :: ok
    if (nd(l)%ty /= TY_REAL) return
    c%outer = cur_loop
    c%in_loop = in_loop
    c%guarded = guarded
    c%dead = dead
    guarded = .false.
    dead = .false.
    c%no = next_loop(0, 1)
    cur_loop = c%no
    in_loop = .true.
    if (planning /= PLAN_COLLECT) return
    counted(c%no)%nest = .true.
    counted(c%no)%kd = nd(l)%kd
    counted(c%no)%nstmt = 1
    ok = simple_tree(r, nd(l)%kd, .true.)
    if (ok) call note_uses(r, ok)
    if (ok) counted(c%no)%nvec = 1
  end subroutine note_nest

  subroutine nest_values(c, kd, old, only) ! copies of the scalars
    type(nest_t), intent(in) :: c
    integer, intent(in) :: kd, old
    logical, intent(in), optional :: only  ! those that change with the outer loops
    integer :: i
    type(opnd) :: o
    do i = 1, nvalue
      if (present(only)) then
        if (i <= old .or. .not. any(c%same_node(1:c%nsame) == values(i)%node)) cycle
      end if
      if (i > old) then
        if (values(i)%reduce /= 0) cycle
        if (any(c%same_node(1:c%nsame) == values(i)%node)) then
          call gen_addr(values(i)%node, o)
        else
          o = leaf_op(values(i)%node)
        end if
        call copy_scalar(kd, o, values(i)%slot)
      else if (values(i)%loop == c%no .and. c%no > 0) then
        call copy_scalar(kd, base_op(values(i)%s), values(i)%slot)
      end if
    end do
  end subroutine nest_values

  logical function vector_nest(c, l, r, red)
    type(nest_t), intent(in) :: c
    integer, intent(in) :: l, r, red
    integer :: i
    vector_nest = .false.
    if (nd(l)%ty /= TY_REAL) return
    if (c%no > 0) then                     ! all statements of the functions are possible, too
      if (planning /= PLAN_USE) return
      if (.not. counted(c%no)%vec) return
    end if
    if (.not. simple_tree(r, nd(l)%kd, .true.)) return
    if (red > 0) then
      if (.not. fast .or. need(r) > 6) return
    else
      if (.not. simple_tree(l, nd(l)%kd, .true.)) return
      if (nd(l)%op /= N_CUR .or. need(r) > 7) return
    end if
    do i = 1, c%n
      if (c%same(i)) cycle
      if (c%broadcast(i) .or. (c%cs(i) /= 0 .and. c%cs(i) /= nd(l)%kd)) return
    end do
    vector_nest = .true.
  end function vector_nest

  ! copies the scalar operands; flag: frame word that is not 0 if the elements are neighbours, or 0
  subroutine prepare_vectors(c, r, kd, flag)
    type(nest_t), intent(in) :: c
    integer, intent(in) :: r, kd
    integer, intent(out) :: flag
    integer :: i, k, old
    flag = 0
    if (any(c%cs(1:c%n) == 0)) then
      flag = temp(WORD)
      k = newlabel()
      call store_const_word(frame(flag), 0)
      do i = 1, c%n
        if (c%cs(i) /= 0 .or. c%same(i)) cycle
        call const_op_word(OP_CMP, frame(c%d(i) + stride_at(1)), kd)
        call jcc(CC_NE, k)
      end do
      call store_const_word(frame(flag), 1)
      call setlabel(k)
    end if
    old = nvalue
    call start_values(r)
    do i = 1, nvalue
      if (i > old .or. (values(i)%loop == c%no .and. c%no > 0)) values(i)%slot = temp(vector_bytes)
    end do
    if (.not. avx2) call nest_values(c, kd, old)
  end subroutine prepare_vectors

  subroutine nest_end(c)
    type(nest_t), intent(in) :: c
    integer :: i, k
    if (c%no > 0) then
      if (planning == PLAN_COLLECT) counted(c%no)%last = ncode
      cur_loop = c%outer
      in_loop = c%in_loop
      guarded = c%guarded
      dead = c%dead
    end if
    do k = 1, c%rank
      do i = 1, c%n
        if (k == 1 .and. c%cs(i) /= 0) then
          call const_op_word(OP_ADD, frame(c%cur(i)), c%cs(i))
        else
          if (k == 1) then
            call load_word(EAX, frame(c%d(i) + stride_at(1)))
          else
            call load_word(EAX, frame(c%adj(i) + WORD * (k - 2)))
          end if
          call store_op_word(OP_ADD, EAX, frame(c%cur(i)))
        end if
      end do
      call dec_word(frame(c%cnt + WORD * (k - 1)))
      call jcc(CC_NE, c%top(k))
      if (k == 1 .and. c%inner /= 0) call setlabel(c%inner)
    end do
    call setlabel(c%done)
  end subroutine nest_end

  subroutine allocate_like(d, src, rank, n)     ! new array d with the shape of src
    integer, intent(in) :: d, src, rank, n
    call store_const_word(frame(d), 0)
    call load_elem_size(n)
    call lea(EAX, frame(d))
    call lea(EBX, frame(src))
    call load_imm(ECX, rank)
    call callrt(RT_REALLOC)
    call check_status(check_line)
    if (has_alloc_comp(nd(n)%ty, nd(n)%kd)) call init_elements(d, rank, nd(n)%kd)
  end subroutine allocate_like

  ! evaluates an elementwise expression into a new temporary array
  recursive subroutine eval_temp(n, d)
    integer, intent(in) :: n
    integer, intent(out) :: d
    type(nest_t) :: c
    integer :: t, mode, slot
    c%rank = nd(n)%rank
    d = temp(desc_size(c%rank))
    call prepare(n, c)
    call allocate_like(d, c%d(1), c%rank, n)
    t = leaf_node(N_CUR, nd(n)%ty, nd(n)%kd, nd(n)%clen, add_leaf(c, d, 0, .false.))
    nd(t)%sym = nd(n)%sym
    if (nd(n)%ty == TY_CHR .and. nd(n)%clen < 0) nd(t)%ls = d + stride_at(1)
    mode = fresh
    slot = fresh_slot
    fresh = 1
    call nest_start(c, t, n)
    call store_value(t, n)
    call nest_end(c)
    call nest_free(c)
    fresh = mode
    fresh_slot = slot
    nd(n)%rank = c%rank
    nd(n)%ls = nd(t)%ls
  end subroutine eval_temp

  ! ---------------------------------------------------------------- constructors, pack
  subroutine vector_begin(n, d, cnt, cap, initial)   ! growing rank-1 array
    integer, intent(in) :: n, d, initial
    integer, intent(out) :: cnt, cap
    integer :: b
    cnt = temp(WORD)
    cap = temp(WORD)
    b = temp(PAIR)
    call store_const_word(frame(cnt), 0)
    call store_const_word(frame(cap), initial)
    call store_const_word(frame(b), 1)
    call store_const_word(frame(b + WORD), initial)
    call store_const_word(frame(d), 0)
    call load_elem_size(n)
    call lea(EAX, frame(d))
    call lea(EBX, frame(b))
    call load_imm(ECX, 1)
    call callrt(RT_ALLOCATE)
    call check_status(check_line)
  end subroutine vector_begin

  recursive subroutine vector_append(n, d, cnt, cap, item, fixed)
    integer, intent(in) :: n, d, cnt, cap, item
    logical, intent(in) :: fixed          ! the capacity is known to suffice
    integer :: q, l, t, mode, slot
    if (.not. fixed) then
      l = newlabel()
      call load_word(EAX, frame(cnt))
      call load_op_word(OP_CMP, EAX, frame(cap))
      call jcc(CC_L, l)
      call load_elem_size(n)
      call load_word(ECX, frame(cnt))
      call mul_word(ECX, EDX)
      call lea(EAX, frame(d))
      call callrt(RT_GROW)
      call check_status(check_line)
      call load_word(EAX, frame(cap))
      call store_op_word(OP_ADD, EAX, frame(cap))
      call setlabel(l)
    end if
    q = temp(WORD)
    call load_elem_size(n)
    call load_mul_word(EDX, frame(cnt))
    call load_op_word(OP_ADD, EDX, frame(d))
    call store_word(EDX, frame(q))
    t = leaf_node(N_CUR, nd(n)%ty, nd(n)%kd, nd(n)%clen, q)
    nd(t)%sym = nd(n)%sym
    nd(t)%ls = nd(n)%ls
    if (has_alloc_comp(nd(n)%ty, nd(n)%kd)) then
      call load_word(EAX, frame(q))
      call load_imm(ECX, 1)
      call load_type_info(EDX, nd(n)%kd)
      call callrt(RT_TINIT)
    end if
    mode = fresh
    slot = fresh_slot
    fresh = 1
    call store_value(t, item)
    fresh = mode
    fresh_slot = slot
    call inc_word(frame(cnt))
  end subroutine vector_append

  subroutine vector_end(d, cnt)
    integer, intent(in) :: d, cnt
    call copy_word(cnt, d + ext_at(1))
  end subroutine vector_end

  recursive subroutine eval_constructor(n, d)
    integer, intent(in) :: n, d
    integer :: cnt, cap, initial
    initial = nd(n)%ival
    if (initial < 1) initial = 16
    if (nd(n)%b /= 0) then                 ! [character(len=n) :: ...]
      call gen_int(nd(n)%b)
      call clamp_eax()
      nd(n)%ls = temp(WORD)
      call store_word(EAX, frame(nd(n)%ls))
    end if
    call vector_begin(n, d, cnt, cap, initial)
    call cons_list(n, nd(n)%a, d, cnt, cap, nd(n)%ival >= 0)
    call vector_end(d, cnt)
  end subroutine eval_constructor

  recursive subroutine cons_list(n, first, d, cnt, cap, fixed)
    integer, intent(in) :: n, first, d, cnt, cap
    logical, intent(in) :: fixed
    integer :: i, save_top, save_nodes, s, next
    type(nest_t) :: c
    type(count_t) :: lc
    i = first
    do while (i /= 0)
      next = nd(i)%next
      save_top = ftop
      save_nodes = nnode
      if (nd(i)%op == N_IDO) then
        s = nd(i)%sym
        sy(s)%store = S_FRAME
        sy(s)%addr = temp(8)
        lc = count_t()
        lc%s = s
        lc%step = 1
        call do_head_nodes(lc, nd(i)%b)
        call cons_list(n, nd(i)%a, d, cnt, cap, .false.)
        call do_finish(lc)
      else if (nd(i)%rank > 0) then
        c = nest_t()
        c%rank = nd(i)%rank
        call prepare(i, c)
        call nest_start(c)
        call vector_append(n, d, cnt, cap, i, .false.)
        call nest_end(c)
        call nest_free(c)
      else
        call vector_append(n, d, cnt, cap, i, fixed)
      end if
      ftop = save_top
      nnode = save_nodes
      i = next
    end do
  end subroutine cons_list

  recursive subroutine do_head_nodes(c, first)       ! bounds as a linked list
    type(count_t), intent(inout) :: c
    integer, intent(in) :: first
    integer :: b, st
    b = nd(first)%next
    st = nd(b)%next
    if (st /= 0) then
      st = narrow(st)
      if (nd(st)%op == N_ICON) then
        c%step = nd(st)%ival
        if (c%step == 0) call fail_at(nd(st)%line, 'do step is zero')
        st = 0
      end if
    end if
    call do_head(c, first, b, st)
  end subroutine do_head_nodes

  ! ---------------------------------------------------------------- reductions
  integer function raw(op, ty, kd, a, b)
    integer, intent(in) :: op, ty, kd, a, b
    integer :: n
    n = mk(op, ty, kd)
    nd(n)%a = a
    nd(n)%b = b
    raw = n
  end function raw

  integer function copy_leaf(n)
    integer, intent(in) :: n
    copy_leaf = leaf_node(nd(n)%op, nd(n)%ty, nd(n)%kd, nd(n)%clen, nd(n)%cur)
    if (nd(n)%op == N_VAR) nd(copy_leaf)%sym = nd(n)%sym
    nd(copy_leaf)%ls = nd(n)%ls
  end function copy_leaf

  subroutine red_init(id, acc)            ! neutral element
    integer, intent(in) :: id, acc
    integer :: v
    select case (id)
    case (I_SUM, I_PRODUCT, I_COUNT)
      v = mk_int(0)
      if (id == I_PRODUCT) v = mk_int(1)
      v = convert(v, nd(acc)%ty, nd(acc)%kd)
    case (I_ANY)
      v = mk_log(.false.)
    case (I_ALL)
      v = mk_log(.true.)
    case default                          ! maxval, minval
      if (nd(acc)%ty == TY_INT) then
        v = mk_int(huge(1))
        if (id == I_MAXVAL) v = mk_int(-huge(1) - 1)
        if (is_long(acc)) then
          v = mk_long(huge(1_i8))
          if (id == I_MAXVAL) v = mk_long(-huge(1_i8) - 1)
        end if
      else
        v = mk_real(huge(1.0_dp), 8)
        if (nd(acc)%kd == 4) v = mk_real(real(huge(1.0), kind=dp), 4)
        if (id == I_MAXVAL) v = mk_neg(v)
      end if
    end select
    call store_value(acc, v)
  end subroutine red_init

  integer function reduction_of(id)
    integer, intent(in) :: id
    select case (id)
    case (I_SUM);     reduction_of = R_SUM
    case (I_PRODUCT); reduction_of = R_PRODUCT
    case (I_MAXVAL);  reduction_of = R_MAX
    case (I_MINVAL);  reduction_of = R_MIN
    case default;     reduction_of = 0
    end select
  end function reduction_of

  recursive subroutine red_update(id, acc, x, done)  ! done: label to leave any/all early, or 0
    integer, intent(in) :: id, acc, x, done
    integer :: l, a2, f
    select case (id)
    case (I_SUM)
      call store_value(acc, raw(N_ADD, nd(acc)%ty, nd(acc)%kd, copy_leaf(acc), x))
    case (I_PRODUCT)
      call store_value(acc, raw(N_MUL, nd(acc)%ty, nd(acc)%kd, copy_leaf(acc), x))
    case (I_COUNT)
      l = newlabel()
      call gen_cond(x, l, .false.)
      call store_value(acc, raw(N_ADD, TY_INT, nd(acc)%kd, copy_leaf(acc), mk_integer(1_i8, nd(acc)%kd)))
      call setlabel(l)
    case (I_ANY, I_ALL)
      l = newlabel()
      call gen_cond(x, l, id == I_ALL)
      call store_value(acc, mk_log(id == I_ANY))
      if (done /= 0) call jmp(done)
      call setlabel(l)
    case default
      a2 = copy_leaf(acc)
      f = raw(N_INTR, nd(acc)%ty, nd(acc)%kd, a2, 0)
      nd(f)%ival = I_MAX
      if (id == I_MINVAL) nd(f)%ival = I_MIN
      nd(a2)%next = x
      l = nd(x)%next
      nd(x)%next = 0
      call store_value(acc, f)
      nd(x)%next = l
    end select
  end subroutine red_update

  recursive subroutine gen_red(n)         ! scalar result in eax or st0
    integer, intent(in) :: n
    integer :: acc, id, skip, save_top, x, best, pos, idx, a, k
    type(nest_t) :: c
    save_top = ftop
    id = nd(n)%ival
    a = nd(n)%a
    c%rank = nd(a)%rank
    call prepare(a, c)
    if (nd(n)%b /= 0) call prepare(nd(n)%b, c)
    acc = leaf_node(N_TMP, nd(n)%ty, nd(n)%kd, 0, temp(16))
    skip = newlabel()
    if (id == I_FINDLOC) then             ! a: array == value
      pos = leaf_node(N_TMP, TY_INT, nd(n)%kd, 0, temp(8))
      call store_value(acc, mk_integer(0_i8, nd(n)%kd))
      call store_value(pos, mk_integer(0_i8, nd(n)%kd))
      call nest_start(c)
      call store_value(copy_leaf(pos), raw(N_ADD, TY_INT, nd(n)%kd, copy_leaf(pos), mk_integer(1_i8, nd(n)%kd)))
      if (nd(n)%b /= 0) call gen_cond(nd(n)%b, skip, .false.)
      call gen_cond(a, skip, .false.)
      call store_value(acc, pos)
      if (nd(n)%c == 0) call jmp(c%done)
      call setlabel(skip)
      call nest_end(c)
    else if (id == I_MAXLOC .or. id == I_MINLOC) then
      idx = acc
      pos = leaf_node(N_TMP, TY_INT, nd(n)%kd, 0, temp(8))
      best = leaf_node(N_TMP, nd(a)%ty, nd(a)%kd, 0, temp(8))
      x = leaf_node(N_TMP, nd(a)%ty, nd(a)%kd, 0, temp(8))
      call store_value(idx, mk_integer(0_i8, nd(n)%kd))
      call store_value(pos, mk_integer(0_i8, nd(n)%kd))
      call nest_start(c)
      call store_value(copy_leaf(pos), raw(N_ADD, TY_INT, nd(n)%kd, copy_leaf(pos), mk_integer(1_i8, nd(n)%kd)))
      if (nd(n)%b /= 0) call gen_cond(nd(n)%b, skip, .false.)
      call store_value(x, a)
      a = raw(N_CMP, TY_LOG, 4, copy_leaf(x), copy_leaf(best))
      nd(a)%ival = K_GT
      if (id == I_MINLOC) nd(a)%ival = K_LT
      best = copy_leaf(best)
      acc = raw(N_CMP, TY_LOG, 4, copy_leaf(idx), mk_integer(0_i8, nd(n)%kd))
      nd(acc)%ival = K_EQ
      call gen_cond(raw(N_OR, TY_LOG, 4, acc, a), skip, .false.)
      call store_value(best, x)
      call store_value(idx, pos)
      call setlabel(skip)
      call nest_end(c)
      acc = idx
    else
      call red_init(id, acc)
      k = 0
      if (fast .and. nd(a)%ty == TY_REAL .and. nd(n)%b == 0) k = reduction_of(id)
      if (k > 0) then
        call nest_start(c, acc, a, k)
      else
        call nest_start(c)
      end if
      if (nd(n)%b /= 0) call gen_cond(nd(n)%b, skip, .false.)
      call red_update(id, acc, a, c%done)
      call setlabel(skip)
      call nest_end(c)
    end if
    call nest_free(c)
    if (nd(n)%ty == TY_REAL) then
      call gen_real(acc, .true.)
    else if (is_long(acc)) then
      call gen_long(acc)
    else if (nd(acc)%ty == TY_CPX) then
      call lea(ESI, frame(nd(acc)%cur))
    else
      call gen_int(acc)
    end if
    ftop = save_top
  end subroutine gen_red

  recursive subroutine gen_size(n)        ! size of an array expression
    integer, intent(in) :: n
    integer :: d, k, t, save_top
    type(nest_t) :: c
    save_top = ftop
    d = arr_desc(nd(n)%a, c, .false.)
    if (nd(n)%ival > 0) then
      call load_word(EAX, frame(d + ext_at(nd(n)%ival)))
    else
      call load_word(EAX, frame(d + ext_at(1)))
      do k = 2, nd(nd(n)%a)%rank
        call load_mul_word(EAX, frame(d + ext_at(k)))
      end do
    end if
    if (c%nheap > 0) then
      t = temp(WORD)
      call store_word(EAX, frame(t))
      call nest_free(c)
      call load_word(EAX, frame(t))
    end if
    ftop = save_top
  end subroutine gen_size

  ! ---------------------------------------------------------------- transformations with a new array
  recursive subroutine eval_transform(n, d)
    integer, intent(in) :: n, d
    integer :: id, a, b, k, r, e, acc, skip, cnt, cap, q
    type(nest_t) :: c, h
    id = nd(n)%ival
    a = nd(n)%a
    b = nd(n)%b
    r = nd(n)%rank
    skip = newlabel()
    select case (id)
    case (I_PACK)
      call vector_begin(n, d, cnt, cap, 16)
      c%rank = nd(a)%rank
      call prepare(a, c)
      call prepare(b, c)
      call nest_start(c)
      call gen_cond(b, skip, .false.)
      call vector_append(n, d, cnt, cap, a, .false.)
      call setlabel(skip)
      call nest_end(c)
      call nest_free(c)
      call vector_end(d, cnt)
    case (I_MATMUL)
      call eval_matmul(n, d, 0)
    case (I_TRANSFER)
      call eval_transfer(n, d)
    case default                          ! reduction along dimension nd(n)%c
      c%rank = nd(a)%rank
      call prepare(a, c)
      if (b /= 0) call prepare(b, c)
      e = temp(desc_size(r))                ! shape of the result
      q = 0
      do k = 1, c%rank
        if (k == nd(n)%c) cycle
        q = q + 1
        call store_const_word(frame(e + lb_at(q)), 1)
        call copy_word(c%d(1) + ext_at(k), e + ext_at(q))
      end do
      call allocate_like(d, e, r, n)
      h%rank = r
      acc = leaf_node(N_CUR, nd(n)%ty, nd(n)%kd, 0, add_leaf(h, d, 0, .false.))
      call nest_start(h)
      call red_init(id, acc)
      call nest_end(h)
      e = temp(desc_size(c%rank))           ! the result with stride 0 along the reduced dimension
      call copy_word(d, e)
      q = 0
      do k = 1, c%rank
        call copy_word(c%d(1) + ext_at(k), e + ext_at(k))
        if (k == nd(n)%c) then
          call store_const_word(frame(e + stride_at(k)), 0)
        else
          q = q + 1
          call copy_word(d + stride_at(q), e + stride_at(k))
        end if
      end do
      acc = leaf_node(N_CUR, nd(n)%ty, nd(n)%kd, 0, add_leaf(c, e, 0, .false.))
      call nest_start(c)
      if (b /= 0) call gen_cond(b, skip, .false.)
      call red_update(id, acc, a, 0)
      call setlabel(skip)
      call nest_end(c)
      call nest_free(c)
    end select
  end subroutine eval_transform

  ! address and size in bytes of a value of any type and shape into frame words p, p+4
  recursive subroutine source_bytes(a, c, p)
    integer, intent(in) :: a, p
    type(nest_t), intent(inout) :: c
    integer :: d, k, t
    type(opnd) :: o
    if (nd(a)%rank > 0) then
      d = arr_desc(a, c, .true.)
      call load_elem_size(a)
      do k = 1, nd(a)%rank
        call load_mul_word(EDX, frame(d + ext_at(k)))
      end do
      call load_word(EAX, frame(d))
    else if (nd(a)%ty == TY_CHR) then
      call gen_chr(a)
    else if (nd(a)%ty == TY_DER) then
      call gen_addr(a, o)
      call lea(EAX, o)
      call load_imm(EDX, td(nd(a)%kd)%size)
    else if (nd(a)%ty == TY_CPX) then
      call gen_addr(a, o)
      call lea(EAX, o)
      call load_imm(EDX, 2 * nd(a)%kd)
    else
      t = temp(8)
      if (nd(a)%ty == TY_REAL) then
        call gen_real(a, .true.)
        call fstore(nd(a)%kd, frame(t))
      else if (is_long(a)) then
        call gen_long(a)
        call save_long(frame(t))
      else
        call gen_int(a)
        call store_int(EAX, frame(t))
      end if
      call lea(EAX, frame(t))
      call load_imm(EDX, nd(a)%kd)
    end if
    call store_word(EAX, frame(p))
    call store_word(EDX, frame(p + WORD))
  end subroutine source_bytes

  recursive subroutine gen_transfer(n)     ! scalar result
    integer, intent(in) :: n
    integer :: p, t, l, a
    type(nest_t) :: c
    a = nd(n)%a
    if (x64 .and. nd(a)%rank == 0 .and. (nd(a)%ty == TY_REAL .or. nd(a)%ty == TY_INT) .and. &
        (nd(n)%ty == TY_REAL .or. nd(n)%ty == TY_INT) .and. nd(a)%kd == nd(n)%kd) then
      t = temp(8)
      if (nd(a)%ty == TY_REAL) then
        call gen_real(a, .true.)
        call fstore(nd(a)%kd, frame(t))
      else if (is_long(a)) then
        call gen_long(a)
        call save_long(frame(t))
      else
        call gen_int(a)
        call store_int(EAX, frame(t))
      end if
      if (nd(n)%ty == TY_REAL) then
        call fload(nd(n)%kd, frame(t))
      else if (is_long(n)) then
        call load_long(frame(t))
      else
        call load_int(EAX, frame(t))
      end if
      return
    end if
    p = temp(PAIR)
    t = temp(16)
    call source_bytes(a, c, p)
    if (nd(n)%ty == TY_CHR) then
      call gen_len(nd(n)%b)
      call store_word(EDX, frame(t + WORD))
      call mov(EAX, EDX)
      call callrt(RT_SALLOC)
      nstr = nstr + 1
      call store_word(EAX, frame(t))
      call mov(EDI, EAX)
      call load_word(EDX, frame(t + WORD))
      call load_word(ESI, frame(p))
      call load_word(ECX, frame(p + WORD))
      call callrt(RT_CMOVE)
      call nest_free(c)
      call load_word(EAX, frame(t))
      call load_word(EDX, frame(t + WORD))
      return
    end if
    do l = 0, 12, 4
      call store_const_int(frame(t + l), 0)
    end do
    call lea(EDI, frame(t))
    call copy_bytes(p, type_size(nd(n)%ty, nd(n)%kd, 0))
    call nest_free(c)
    if (nd(n)%ty == TY_CPX) then
      call lea(ESI, frame(t))
    else if (nd(n)%ty == TY_REAL) then
      call fload(nd(n)%kd, frame(t))
    else if (is_long(n)) then
      call load_long(frame(t))
    else
      call load_int(EAX, frame(t))
    end if
  end subroutine gen_transfer

  subroutine copy_bytes(p, limit)          ! to EDI; at most limit bytes, or EDX bytes if limit < 0
    integer, intent(in) :: p, limit
    integer :: l
    if (limit >= 0) call load_imm(EDX, limit)
    call load_word(ESI, frame(p))
    call load_word(ECX, frame(p + WORD))
    call op_word(OP_CMP, ECX, EDX)
    l = newlabel()
    call jcc(CC_BE, l)
    call mov(ECX, EDX)
    call setlabel(l)
    call copy_bytes_up()
  end subroutine copy_bytes

  recursive subroutine eval_transfer(n, d)
    integer, intent(in) :: n, d
    integer :: p, b
    type(nest_t) :: c
    p = temp(PAIR)
    b = temp(PAIR)
    call source_bytes(nd(n)%a, c, p)
    call store_const_word(frame(b), 1)
    if (nd(n)%c /= 0) then
      call gen_int(nd(n)%c)
      call clamp_eax()
    else
      call load_elem_size(nd(n)%b)         ! number of elements: rounded up
      call mov(ECX, EDX)
      call load_word(EAX, frame(p + WORD))
      call op_word(OP_ADD, EAX, ECX)
      call dec_reg(EAX)
      call divide_unsigned(ECX)
    end if
    call store_word(EAX, frame(b + WORD))
    call store_const_word(frame(d), 0)
    call load_elem_size(nd(n)%b)
    call lea(EAX, frame(d))
    call lea(EBX, frame(b))
    call load_imm(ECX, 1)
    call callrt(RT_ALLOCATE)
    call check_status(check_line)
    call load_elem_size(nd(n)%b)
    call load_mul_word(EDX, frame(b + WORD))
    call load_word(EDI, frame(d))
    call copy_bytes(p, -1)
    call nest_free(c)
  end subroutine eval_transfer

  ! r(i,j) = r(i,j) + a(i,k)*b(k,j) as one loop nest; missing subscripts have stride 0
  ! into: symbol of the array that gets the result, 0: a new array. d becomes its descriptor
  recursive subroutine eval_matmul(n, d, into)
    integer, intent(in) :: n, d, into
    integer :: a, b, da, db, ra, rb, e, k, l, na, nb, acc, q
    integer :: v(3), whole, one(3)
    type(nest_t) :: c, h, m
    a = nd(n)%a
    b = nd(n)%b
    ra = nd(a)%rank
    rb = nd(b)%rank
    da = arr_desc(a, m, .false.)
    db = arr_desc(b, m, .false.)
    if (opt_check) then
      l = newlabel()
      call load_word(EAX, frame(da + ext_at(ra)))
      call load_op_word(OP_CMP, EAX, frame(db + ext_at(1)))
      call jcc(CC_E, l)
      call load_imm(EAX, 4)
      call check_status(check_line)
      call setlabel(l)
    end if
    e = temp(desc_size(nd(n)%rank))
    q = 0
    if (ra == 2) then
      q = q + 1
      call copy_word(da + ext_at(1), e + ext_at(q))
      call store_const_word(frame(e + lb_at(q)), 1)
    end if
    if (rb == 2) then
      q = q + 1
      call copy_word(db + ext_at(2), e + ext_at(q))
      call store_const_word(frame(e + lb_at(q)), 1)
    end if
    if (into == 0) then
      call allocate_like(d, e, nd(n)%rank, n)
    else
      if (grows(into)) then
        call lea(EAX, desc_op(into, 0))
        call lea(EBX, frame(e))
        call load_imm(ECX, nd(n)%rank)
        call load_imm(EDX, esize(into))
        call callrt(RT_REALLOC)
        call check_status(check_line)
      end if
      if (has_desc(into)) then
        call fetch_desc(into, d)
      else
        q = build_desc(into)
        do k = 0, 1 + 3 * nd(n)%rank
          call copy_word(q + WORD * k, d + WORD * k)
        end do
      end if
    end if
    h%rank = nd(n)%rank
    acc = leaf_node(N_CUR, nd(n)%ty, nd(n)%kd, 0, add_leaf(h, d, 0, .false.))
    call nest_start(h)
    call store_value(acc, convert(mk_int(0), nd(n)%ty, nd(n)%kd))
    call nest_end(h)
    ! loop dimensions: i (if ra = 2), k, j (if rb = 2)
    c%rank = ra + rb - 1
    do k = 1, 3
      v(k) = temp(desc_size(c%rank))
    end do
    call copy_word(d, v(1))
    call copy_word(da, v(2))
    call copy_word(db, v(3))
    q = 0
    if (ra == 2) then
      q = q + 1
      call set_dim(v, q, da + ext_at(1), d + stride_at(1), da + stride_at(1), 0)
    end if
    q = q + 1
    call set_dim(v, q, db + ext_at(1), 0, da + stride_at(ra), db + stride_at(1))
    if (rb == 2) then
      q = q + 1
      call set_dim(v, q, db + ext_at(2), d + stride_at(nd(n)%rank), 0, db + stride_at(2))
    end if
    if (ra == 2) then
      if (x64 .and. vectorize .and. nd(n)%ty == TY_REAL) then
        l = newlabel()
        if (rb == 2 .and. nd(a)%ty == TY_REAL .and. nd(b)%ty == TY_REAL .and. nd(a)%kd == nd(n)%kd .and. &
            nd(b)%kd == nd(n)%kd) call large(l)
        call columns(4)
        call columns(1)
        call setlabel(l)
      else
        call columns(0)
      end if
      call nest_free(m)
      return
    end if
    acc = leaf_node(N_CUR, nd(n)%ty, nd(n)%kd, 0, add_leaf(c, v(1), 0, .false.))
    na = leaf_node(N_CUR, nd(a)%ty, nd(a)%kd, 0, add_leaf(c, v(2), 0, .false.))
    nb = leaf_node(N_CUR, nd(b)%ty, nd(b)%kd, 0, add_leaf(c, v(3), 0, .false.))
    l = mk_bin(N_MUL, na, nb)
    if (fast) then
      c%same(1) = .true.
      call nest_start(c, acc, l, R_SUM)
    else
      call nest_start(c)
    end if
    call red_update(I_SUM, acc, l, 0)
    call nest_end(c)
    call nest_free(m)

  contains

    subroutine large(done)                 ! with many operations: rt/mat.asm, and jump to done
      integer, intent(in) :: done
      integer, parameter :: ENOUGH = 7000, BUFFER = 150000
      integer :: small, p, x, t
      small = newlabel()
      call load_word(EAX, frame(da + ext_at(1)))
      call load_mul_word(EAX, frame(da + ext_at(2)))
      call load_mul_word(EAX, frame(db + ext_at(2)))
      call op_const_word(OP_CMP, ENOUGH)
      call jcc(CC_L, small)
      x = temp(desc_size(1))               ! the buffer
      t = temp(PAIR)
      call store_const_word(frame(x), 0)
      call store_const_word(frame(t), 1)
      call load_word(EAX, frame(da + ext_at(1)))
      call op_const_word(OP_ADD, 24)
      call load_mul_word(EAX, frame(da + ext_at(2)))
      call shift_const_long(3)
      call op_const_word(OP_ADD, 64)
      call store_const_word(frame(t + WORD), BUFFER)
      p = newlabel()
      call op_const_word(OP_CMP, BUFFER)
      call jcc(CC_G, p)
      call store_word(EAX, frame(t + WORD))
      call setlabel(p)
      call lea(EAX, frame(x))
      call lea(EBX, frame(t))
      call load_imm(ECX, 1)
      call load_imm(EDX, 1)
      call callrt(RT_ALLOCATE)
      call check_status(check_line)
      p = temp(12 * WORD)                  ! see rt/mat.asm
      call copy_word(d, p)
      call copy_word(d + stride_at(2), p + WORD)
      call copy_word(da, p + 2 * WORD)
      call copy_word(da + stride_at(1), p + 3 * WORD)
      call copy_word(da + stride_at(2), p + 4 * WORD)
      call copy_word(db, p + 5 * WORD)
      call copy_word(db + stride_at(1), p + 6 * WORD)
      call copy_word(db + stride_at(2), p + 7 * WORD)
      call copy_word(da + ext_at(1), p + 8 * WORD)
      call copy_word(db + ext_at(2), p + 9 * WORD)
      call copy_word(da + ext_at(2), p + 10 * WORD)
      call copy_word(x, p + 11 * WORD)
      call lea(EAX, frame(p))
      call matrix_product(nd(n)%kd)
      call lea(EAX, frame(x))
      call callrt(RT_DEALLOC)
      call jmp(done)
      call setlabel(small)
    end subroutine large

    ! the nest for a matrix a: many = 4: four columns of a in every turn, as often as possible; the additions
    ! keep their order. many = 1: the columns that are left, many = 0: all columns
    recursive subroutine columns(many)
      integer, intent(in) :: many
      integer :: t, i, sum, rows, x
      type(nest_t) :: g
      g%rank = c%rank
      rows = v(1) + ext_at(2)              ! frame word with the number of columns
      if (many == 4) then
        whole = temp(WORD)
        call copy_word(rows, whole)
        call load_word(EAX, frame(rows))
        call shift_const_long(-2)
        do i = 1, 3
          call store_word(EAX, frame(v(i) + ext_at(2)))
        end do
        do i = 2, 3                        ! strides for four columns
          x = temp(WORD)
          one(i) = x
          call copy_word(v(i) + stride_at(2), x)
          call load_word(EAX, frame(x))
          call shift_const_long(2)
          call store_word(EAX, frame(v(i) + stride_at(2)))
        end do
      else if (many == 1) then
        do i = 2, 3                        ! behind the columns that are done
          call load_word(EAX, frame(rows))
          call load_mul_word(EAX, frame(v(i) + stride_at(2)))
          call store_op_word(OP_ADD, EAX, frame(v(i)))
          call copy_word(one(i), v(i) + stride_at(2))
        end do
        call load_word(EAX, frame(whole))
        call op_const_word(OP_AND, 3)
        do i = 1, 3
          call store_word(EAX, frame(v(i) + ext_at(2)))
        end do
      end if
      acc = leaf_node(N_CUR, nd(n)%ty, nd(n)%kd, 0, add_leaf(g, v(1), 0, .false.))
      sum = copy_leaf(acc)
      do t = 1, max(1, many)
        na = leaf_node(N_CUR, nd(a)%ty, nd(a)%kd, 0, add_leaf(g, shifted(2, t), 0, .false.))
        nb = leaf_node(N_CUR, nd(b)%ty, nd(b)%kd, 0, add_leaf(g, shifted(3, t), 0, .false.))
        g%same(g%n) = .true.               ! the element of b is the same for all i
        g%nsame = t
        g%same_node(t) = nb
        sum = raw(N_ADD, nd(n)%ty, nd(n)%kd, sum, mk_bin(N_MUL, na, nb))
      end do
      call nest_start(g, acc, sum)
      call store_value(acc, sum)
      call nest_end(g)
    end subroutine columns

    integer function shifted(i, t) result(d)               ! descriptor v(i) for the column t of the turn
      integer, intent(in) :: i, t
      integer :: k
      d = v(i)
      if (t == 1) return
      d = temp(desc_size(c%rank))
      call copy_word(v(i), d)
      do k = 1, c%rank
        call copy_word(v(i) + ext_at(k), d + ext_at(k))
        call copy_word(v(i) + stride_at(k), d + stride_at(k))
      end do
      call load_imm(EAX, t - 1)
      call load_mul_word(EAX, frame(one(i)))
      call store_op_word(OP_ADD, EAX, frame(d))
    end function shifted
  end subroutine eval_matmul

  subroutine set_dim(v, q, ext, s1, s2, s3)        ! frame offsets of extent and strides, 0 = stride 0
    integer, intent(in) :: v(3), q, ext, s1, s2, s3
    integer :: k, s(3)
    s = [s1, s2, s3]
    do k = 1, 3
      call copy_word(ext, v(k) + ext_at(q))
      if (s(k) == 0) then
        call store_const_word(frame(v(k) + stride_at(q)), 0)
      else
        call copy_word(s(k), v(k) + stride_at(q))
      end if
    end do
  end subroutine set_dim

  ! ---------------------------------------------------------------- array assignment
  ! components of one object at different places
  logical function disjoint(a, b)
    integer, intent(in) :: a, b
    integer :: s, q
    disjoint = .false.
    if (nd(a)%bind /= 0 .or. nd(b)%bind /= 0) return
    s = nd(a)%sym
    q = nd(b)%sym
    if (.not. (sy(s)%isclone .and. sy(q)%isclone)) return
    if (sy(s)%store /= sy(q)%store .or. sy(s)%bslot /= sy(q)%bslot) return    ! reached in different ways
    disjoint = sy(s)%addr + storage(s) <= sy(q)%addr .or. sy(q)%addr + storage(q) <= sy(s)%addr
  end function disjoint

  integer function storage(s)             ! bytes occupied inside the object
    integer, intent(in) :: s
    integer :: d
    storage = desc_size(sy(s)%rank)
    if (has_desc(s)) return
    storage = esize(s)
    do d = 1, sy(s)%rank
      storage = storage * sy(s)%ext(d)
    end do
  end function storage

  recursive logical function mentions(n, s) result(r)       ! does the expression use variable s?
    integer, intent(in) :: n, s
    r = .false.
    if (n == 0) return
    r = root_of(nd(n)%sym) == s .and. (nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM .or. nd(n)%op == N_SECT)
    if (.not. r) r = mentions(nd(n)%a, s)
    if (.not. r) r = mentions(nd(n)%b, s)
    if (.not. r) r = mentions(nd(n)%c, s)
    if (.not. r) r = mentions(nd(n)%bind, s)
    if (.not. r) r = mentions(nd(n)%next, s)
  end function mentions

  ! may the variables n and l share storage?
  logical function same_storage(n, l) result(r)
    integer, intent(in) :: n, l
    r = root_of(nd(n)%sym) == root_of(nd(l)%sym)
    if (r) return
    if (.not. by_address(nd(n)%ty) .and. .not. by_address(nd(l)%ty)) then
      if (.not. same_type(nd(n)%ty, nd(n)%kd, nd(l)%ty, nd(l)%kd)) return
    end if
    if (behind_pointer(n)) then
      r = is_target(l)
    else if (behind_pointer(l)) then
      r = is_target(n)
    end if
  end function same_storage

  recursive logical function touches(n, l) result(r)       ! does expression n use storage of l?
    integer, intent(in) :: n, l
    r = .false.
    if (n == 0) return
    if (nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM .or. nd(n)%op == N_SECT) r = same_storage(n, l)
    if (.not. r) r = touches(nd(n)%a, l)
    if (.not. r) r = touches(nd(n)%b, l)
    if (.not. r) r = touches(nd(n)%c, l)
    if (.not. r) r = touches(nd(n)%bind, l)
    if (.not. r) r = touches(nd(n)%next, l)
  end function touches

  ! is s a variable that the procedure p cannot use, except as its argument?
  logical function hidden_from(s, p)
    integer, intent(in) :: s, p
    integer :: k, home
    k = root_of(s)
    hidden_from = .false.
    if (sy(s)%pointer .or. sy(s)%target .or. sy(k)%pointer .or. sy(k)%target .or. sy(k)%keep) return
    if (sy(k)%scope <= 0 .or. pr(p)%hostproc > 0) return
    home = sc(owner(sy(k)%scope))%kind
    if (home /= SC_MAIN .and. home /= SC_PROC) return
    home = sc(max(1, sc(pr(p)%scope)%parent))%kind
    hidden_from = home /= SC_MAIN .and. home /= SC_PROC
  end function hidden_from

  ! would storing into l element by element disturb the evaluation of n?
  recursive logical function conflict(n, l, direct) result(r)
    integer, intent(in) :: n, l
    logical, intent(in) :: direct         ! elements are used in the same order as in l
    integer :: i, k, ls
    logical :: d2
    r = .false.
    if (n == 0) return
    ls = root_of(nd(l)%sym)
    if (nd(n)%rank == 0) then
      if (has_alloc_comp(nd(n)%ty, nd(n)%kd)) &
        r = touches(nd(n)%a, l) .or. touches(nd(n)%bind, l) .or. &
            (root_of(nd(n)%sym) == ls .and. nd(n)%sym /= 0)
      return
    end if
    select case (nd(n)%op)
    case (N_COMP)                          ! a%x: elements are used in the order of a
      if (nd(l)%op == N_COMP .and. direct) then
        if (same_tree(nd(n)%a, nd(l)%a)) return
      end if
      r = touches(nd(n)%a, l)
    case (N_VAR, N_SECT)
      if (root_of(nd(n)%sym) == ls) then
        r = .true.
        if (direct .and. nd(n)%op == nd(l)%op) then
          if (same_object(n, l)) r = .not. same_tree(nd(n)%a, nd(l)%a)
        end if
        if (r .and. nd(l)%op /= N_COMP) r = .not. disjoint(n, l)
      else
        r = same_storage(n, l)
      end if
      if (.not. r) r = touches(nd(n)%a, l)
      if (.not. r .and. nd(n)%bind /= 0 .and. nd(l)%bind == 0) r = touches(nd(n)%bind, l)
    case (N_XFORM)
      k = nd(n)%ival
      if (k == I_TRANSPOSE .or. k == I_SPREAD .or. k == I_RESHAPE) r = conflict(nd(n)%a, l, .false.)
    case (N_ARRC, N_DESC, N_CUR)
      r = .false.
    case (N_CALL)
      r = pointer_result(n)
      if (r .or. .not. pr(sy(nd(n)%sym)%proc)%elemental) return
      r = by_address(nd(n)%ty) .or. nd(n)%ty == TY_CHR .or. .not. hidden_from(nd(l)%sym, sy(nd(n)%sym)%proc)
      i = nd(n)%a
      do while (i /= 0 .and. .not. r)
        if (nd(i)%rank > 0) then
          r = conflict(i, l, direct)
        else if (by_address(nd(i)%ty) .or. nd(i)%ty == TY_CHR) then        ! numbers are copied
          r = touches(i, l)
          if (.not. r .and. nd(i)%op == N_VAR) r = root_of(nd(i)%sym) == ls
        end if
        i = nd(i)%next
      end do
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0 .and. .not. r)
        r = conflict(i, l, direct)
        i = nd(i)%next
      end do
    case default
      d2 = direct
      r = conflict(nd(n)%a, l, d2)
      if (.not. r) r = conflict(nd(n)%b, l, d2)
    end select
  end function conflict

  ! ---------------------------------------------------------------- small arrays
  ! Arrays with a few elements, as in geometry, whose shape is known: the assignment is done element by element
  ! without loops, descriptors and storage from the heap. The order of the operations is that of the loops

  integer function array_place(s)          ! frame offset for an array of the shape of s
    integer, intent(in) :: s
    array_place = temp(max(8, product(sy(s)%ext(1:sy(s)%rank)) * esize(s)))
  end function array_place

  integer function place_desc(s, p) result(d)              ! descriptor of an array like s at frame offset p
    integer, intent(in) :: s, p
    integer :: k, stride, origin
    d = temp(desc_size(sy(s)%rank))
    call lea(EAX, frame(p))
    call store_word(EAX, frame(d))
    stride = esize(s)
    origin = 0
    do k = 1, sy(s)%rank
      call store_const_word(frame(d + lb_at(k)), sy(s)%lb(k))
      call store_const_word(frame(d + ext_at(k)), sy(s)%ext(k))
      call store_const_word(frame(d + stride_at(k)), stride)
      origin = origin + sy(s)%lb(k) * stride
      stride = stride * sy(s)%ext(k)
    end do
    call op_const_word(OP_SUB, origin)
    call store_word(EAX, frame(d + WORD))
  end function place_desc

  integer function hidden_array(n) result(s)               ! variable with type and shape of the expression n
    integer, intent(in) :: n
    integer :: k
    call more_symbols()
    nsym = nsym + 1
    s = nsym
    sy(s)%name = '(array)'
    sy(s)%scope = curscope
    sy(s)%cls = C_VAR
    sy(s)%ty = nd(n)%ty
    sy(s)%kd = nd(n)%kd
    sy(s)%rank = nd(n)%rank
    do k = 1, nd(n)%rank
      sy(s)%ext(k) = const_ext(n, k)
    end do
    sy(s)%store = S_FRAME
    sy(s)%addr = array_place(s)
    sy(s)%keep = .true.                    ! nothing to do at the start and end of the scope
  end function hidden_array

  integer function count_elements(n) result(r)             ! 0 if it is not known or too large
    integer, intent(in) :: n
    integer :: k, e
    r = 1
    do k = 1, nd(n)%rank
      e = const_ext(n, k)
      if (e < 1 .or. e > 16) e = 0
      r = r * e
      if (r > 16) r = 0
    end do
  end function count_elements

  logical function plain_type(n)
    integer, intent(in) :: n
    plain_type = numeric(nd(n)%ty) .or. nd(n)%ty == TY_LOG
  end function plain_type

  ! l = matmul(...) without a temporary array?
  logical function direct_product(l, r, realloc) result(ok)
    integer, intent(in) :: l, r
    logical, intent(in) :: realloc
    integer :: s, k
    ok = .false.
    if (nd(r)%op /= N_XFORM .or. nd(l)%op /= N_VAR .or. opt_check .or. .not. (x64 .and. vectorize)) return
    if (nd(r)%ival /= I_MATMUL .or. nd(l)%bind /= 0 .or. nd(l)%ty /= nd(r)%ty .or. nd(l)%kd /= nd(r)%kd) return
    s = nd(l)%sym
    if (strided(s) .or. sy(s)%assumed_size .or. nd(r)%call .and. .not. hidden_call(r)) return
    if (sy(s)%alloc .and. .not. realloc) return
    if (.not. sy(s)%alloc) then
      do k = 1, nd(l)%rank
        if (const_ext(l, k) < 0 .or. const_ext(l, k) /= const_ext(r, k)) return
      end do
    end if
    ok = .not. (touches(r, l) .or. mentions(r, root_of(s)))
  end function direct_product

  logical function hidden_call(n)          ! is matmul the only reason for nd%call?
    integer, intent(in) :: n
    hidden_call = .not. (nd(nd(n)%a)%call .or. nd(nd(n)%b)%call)
  end function hidden_call

  ! can the elements of n be written as expressions? cost: operations for one element
  recursive logical function divisible(n, cost) result(ok)
    integer, intent(in) :: n
    integer, intent(inout) :: cost
    integer :: i, s
    ok = .false.
    cost = cost + 1
    if (.not. plain_type(n)) return
    if (nd(n)%rank == 0) then
      ok = .true.
      return
    end if
    select case (nd(n)%op)
    case (N_VAR)
      ok = fixed_array(n)
    case (N_SECT)
      ok = fixed_array(n)
      s = nd(n)%sym
      i = nd(n)%a
      do while (i /= 0 .and. ok)
        if (nd(i)%op == N_TRIP) then
          if (nd(i)%a /= 0) ok = nd(nd(i)%a)%op == N_ICON
          if (ok .and. nd(i)%c /= 0) ok = nd(nd(i)%c)%op == N_ICON
        else
          ok = nd(i)%rank == 0
        end if
        i = nd(i)%next
      end do
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_CMP, N_AND, N_OR, N_EQV, N_NEQV, N_CPX)
      ok = divisible(nd(n)%a, cost)
      if (ok) ok = divisible(nd(n)%b, cost)
    case (N_NEG, N_NOT, N_CVT, N_PAREN)
      ok = divisible(nd(n)%a, cost)
    case (N_INTR)
      ok = .true.
      i = nd(n)%a
      do while (i /= 0 .and. ok)
        ok = divisible(i, cost)
        i = nd(i)%next
      end do
    case (N_ARRC)                          ! every item is used once
      ok = nd(n)%ival > 0
      i = nd(n)%a
      do while (i /= 0 .and. ok)
        ok = nd(i)%rank == 0 .and. nd(i)%op /= N_IDO .and. plain_type(i)
        i = nd(i)%next
      end do
    case (N_CALL)
      s = pr(sy(nd(n)%sym)%proc)%result
      if (pr(sy(nd(n)%sym)%proc)%elemental) return
      ok = sy(s)%inplace
    case (N_XFORM)
      select case (nd(n)%ival)
      case (I_TRANSPOSE)
        ok = divisible(nd(n)%a, cost)
      case (I_MATMUL)
        ok = count_elements(nd(n)%a) > 0 .and. count_elements(nd(n)%b) > 0
        i = 0
        if (ok) ok = divisible(nd(n)%a, i)
        if (ok) ok = divisible(nd(n)%b, i)
        cost = cost + 2 * max(1, const_ext(nd(n)%b, 1)) + i
      end select
    end select
  end function divisible

  logical function fixed_array(n)          ! a variable with constant shape
    integer, intent(in) :: n
    integer :: s
    s = nd(n)%sym
    fixed_array = nd(n)%bind == 0 .and. sy(s)%constshape .and. .not. sy(s)%assumed_size .and. .not. has_desc(s) .and. &
                  .not. sy(s)%packed
  end function fixed_array

  ! n belongs to an assignment that is done in this way: scalars that are used several times, functions and
  ! operands of matmul are evaluated
  recursive subroutine settle_operands(n)
    integer, intent(in) :: n
    integer :: i, s, p, a(2)
    if (nd(n)%rank == 0) then
      call hoist(n)
      return
    end if
    select case (nd(n)%op)
    case (N_SECT)
      i = nd(n)%a
      do while (i /= 0)
        if (nd(i)%op /= N_TRIP) call hoist(i)
        i = nd(i)%next
      end do
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_CMP, N_AND, N_OR, N_EQV, N_NEQV, N_CPX)
      call settle_operands(nd(n)%a)
      call settle_operands(nd(n)%b)
    case (N_NEG, N_NOT, N_CVT, N_PAREN)
      call settle_operands(nd(n)%a)
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0)
        call settle_operands(i)
        i = nd(i)%next
      end do
    case (N_CALL)
      s = pr(sy(nd(n)%sym)%proc)%result
      i = hidden_array(n)
      p = sy(i)%addr
      call gen_call(nd(n)%sym, nd(n)%a, p)
      call name_it(n, i)
    case (N_XFORM)
      if (nd(n)%ival == I_TRANSPOSE) then
        call settle_operands(nd(n)%a)
        return
      end if
      a = [nd(n)%a, nd(n)%b]
      do i = 1, 2
        call settle_operands(a(i))
        p = a(i)
        if (nd(p)%op == N_XFORM .and. nd(p)%ival == I_TRANSPOSE) p = nd(p)%a
        if (nd(p)%op == N_VAR .or. nd(p)%op == N_SECT) cycle
        s = hidden_array(a(i))
        call put_elements(whole_node(s), a(i))
        call name_it(a(i), s)
      end do
    end select
  end subroutine settle_operands

  subroutine name_it(n, s)                 ! the value of n is in the array s
    integer, intent(in) :: n, s
    nd(n)%op = N_VAR
    nd(n)%sym = s
    nd(n)%a = 0
    nd(n)%b = 0
    nd(n)%c = 0
    nd(n)%bind = 0
    nd(n)%call = .false.
  end subroutine name_it

  ! the element with the subscripts e, counted from 1, of n
  recursive integer function element_at(n, e) result(r)
    integer, intent(in) :: n, e(MAXRANK)
    integer :: i, k, last, x, s, q
    integer(i8) :: place
    if (nd(n)%rank == 0) then
      r = mk(nd(n)%op, nd(n)%ty, nd(n)%kd)
      nd(r) = nd(n)
      nd(r)%next = 0
      return
    end if
    select case (nd(n)%op)
    case (N_VAR, N_SECT)
      s = nd(n)%sym
      r = mk(N_ELEM, nd(n)%ty, nd(n)%kd)
      nd(r)%sym = s
      last = 0
      q = 0
      i = nd(n)%a
      do k = 1, sy(s)%rank
        if (nd(n)%op == N_VAR) then
          x = mk_int(sy(s)%lb(k) + e(k) - 1)
        else if (nd(i)%op == N_TRIP) then
          q = q + 1
          place = e(q) - 1
          if (nd(i)%c /= 0) place = place * nd(nd(i)%c)%lval
          if (nd(i)%a /= 0) then
            place = place + nd(nd(i)%a)%lval
          else                             ! the lower bound, even if the step is negative
            place = place + sy(s)%lb(k)
          end if
          x = mk_integer(place, merge(4, 8, below(place, 2147483647_i8)))
        else
          x = element_at(i, e)
        end if
        if (nd(n)%op == N_SECT) i = nd(i)%next
        if (last == 0) nd(r)%a = x
        if (last /= 0) nd(last)%next = x
        last = x
      end do
    case (N_ARRC)
      i = nd(n)%a
      do k = 2, e(1)
        i = nd(i)%next
      end do
      r = element_at(i, e)
    case (N_INTR)
      r = mk(N_INTR, nd(n)%ty, nd(n)%kd)
      nd(r)%ival = nd(n)%ival
      nd(r)%c = nd(n)%c
      last = 0
      i = nd(n)%a
      do while (i /= 0)
        x = element_at(i, e)
        if (last == 0) nd(r)%a = x
        if (last /= 0) nd(last)%next = x
        last = x
        i = nd(i)%next
      end do
    case (N_XFORM)
      if (nd(n)%ival == I_TRANSPOSE) then
        r = element_at(nd(n)%a, two_places(e(2), e(1)))
        return
      end if
      r = convert(mk_int(0), nd(n)%ty, nd(n)%kd)
      q = nd(nd(n)%a)%rank
      do k = 1, const_ext(nd(n)%b, 1)
        if (q == 2) i = element_at(nd(n)%a, two_places(e(1), k))
        if (q == 1) i = element_at(nd(n)%a, two_places(k, 0))
        x = element_at(nd(n)%b, two_places(k, e(q)))
        r = raw(N_ADD, nd(n)%ty, nd(n)%kd, r, mk_bin(N_MUL, i, x))
      end do
    case default
      r = mk(nd(n)%op, nd(n)%ty, nd(n)%kd)
      nd(r)%ival = nd(n)%ival
      nd(r)%c = nd(n)%c
      nd(r)%a = element_at(nd(n)%a, e)
      if (nd(n)%b /= 0) nd(r)%b = element_at(nd(n)%b, e)
    end select
  end function element_at

  recursive subroutine put_elements(l, r)
    integer, intent(in) :: l, r
    integer :: e(MAXRANK), ext(MAXRANK), k, i, nodes
    ext = 1
    do k = 1, nd(l)%rank
      ext(k) = const_ext(l, k)
    end do
    e = 1
    nodes = nnode
    do i = 1, product(ext)
      call store_value(element_at(l, e), element_at(r, e))
      nnode = nodes
      call next_index(e, ext)
    end do
  end subroutine put_elements

  subroutine next_index(e, ext)
    integer, intent(inout) :: e(MAXRANK)
    integer, intent(in) :: ext(MAXRANK)
    integer :: k
    do k = 1, MAXRANK
      e(k) = e(k) + 1
      if (e(k) <= ext(k)) exit
      e(k) = 1
    end do
  end subroutine next_index

  ! l = r in this way, if it is possible
  recursive logical function few_elements(l, r0) result(done)
    integer, intent(in) :: l, r0
    integer :: r, n, cost, t(16), i, k, e(MAXRANK), ext(MAXRANK)
    logical :: aside
    done = .false.
    if (.not. (x64 .and. vectorize) .or. opt_check .or. nd(l)%call) return
    if (nd(l)%op /= N_VAR .and. nd(l)%op /= N_SECT) return
    n = count_elements(l)
    if (n == 0) return
    if (nd(r0)%rank > 0) then
      if (count_elements(r0) /= n) return
    end if
    cost = 0
    if (.not. divisible(l, cost)) return
    cost = 0
    if (.not. divisible(r0, cost)) return
    if (n * cost > 200) return
    r = convert(r0, nd(l)%ty, nd(l)%kd)
    aside = conflict(r, l, .true.) .or. touches(r, l) .and. .not. elementwise(r)
    if (.not. aside .and. .not. elementwise(r)) aside = nd(r)%call
    call settle_operands(r)
    call settle_operands(l)
    if (.not. aside) then
      call put_elements(l, r)
    else                                   ! all values first
      do k = 1, MAXRANK
        ext(k) = 1
        if (k <= nd(l)%rank) ext(k) = const_ext(l, k)
      end do
      e = 1
      do i = 1, n
        t(i) = element_at(r, e)
        call hoist(t(i))
        call next_index(e, ext)
      end do
      do i = 1, n
        call store_value(element_at(l, e), t(i))
        call next_index(e, ext)
      end do
    end if
    done = .true.
  end function few_elements

  recursive logical function elementwise(n) result(r)      ! needs an element of r only the same elements of the operands?
    integer, intent(in) :: n
    integer :: i
    r = .true.
    if (n == 0) return
    if (nd(n)%rank == 0) return
    select case (nd(n)%op)
    case (N_VAR, N_SECT)
      return
    case (N_ARRC, N_XFORM)
      r = .false.
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0 .and. r)
        r = elementwise(i)
        i = nd(i)%next
      end do
    case (N_CALL)
      return                               ! has been evaluated before
    case default
      r = elementwise(nd(n)%a)
      if (r) r = elementwise(nd(n)%b)
    end select
  end function elementwise

  ! l = r for an array l; mask: logical array of the same shape or 0; realloc: l is allocatable
  ! and takes the shape of r
  recursive subroutine assign_array(l, r0, mask, realloc)
    integer, intent(in) :: l, r0, mask
    logical, intent(in) :: realloc
    integer :: r, d, s, skip, k, x, y, lsame, lnew, mode, slot
    logical :: twice
    type(nest_t) :: c
    r = r0
    s = nd(l)%sym
    if (nd(r)%rank /= 0 .and. nd(r)%rank /= nd(l)%rank) call fail('array shapes differ')
    if (nd(r)%rank > 0 .and. .not. realloc) then
      do k = 1, nd(l)%rank
        x = const_ext(l, k)
        y = const_ext(r, k)
        if (x >= 0 .and. y >= 0 .and. x /= y) call fail('array shapes differ')
      end do
    end if
    if (mask == 0 .and. .not. realloc .and. (numeric(nd(l)%ty) .and. numeric(nd(r)%ty) .or. &
        nd(l)%ty == TY_LOG .and. nd(r)%ty == TY_LOG)) then
      if (few_elements(l, r)) return
    end if
    if (mask == 0) then
      if (direct_product(l, r, realloc)) then
        d = temp(desc_size(nd(l)%rank))
        call eval_matmul(r, d, s)
        return
      end if
    end if
    if (nd(l)%ty == TY_CHR .or. nd(r)%ty == TY_CHR) then
      if (nd(l)%ty /= nd(r)%ty) call fail('type mismatch in assignment')
    else
      r = convert(r, nd(l)%ty, nd(l)%kd)
    end if
    c%rank = nd(l)%rank
    twice = conflict(r, l, .true.)
    if (realloc .and. own_length(s) .and. .not. twice) twice = mentions(r, root_of(s))       ! l moves
    if (twice) then                       ! evaluate the right side completely first
      if (nd(r)%rank == 0) then
        if (nd(r)%ty /= TY_CHR) call fail('assigning an element to its own array is not supported yet for this type')
        call hoist(r)
      else
        call eval_temp(r, d)
        call add_heap(c, d, r, .false.)
        k = nd(r)%ls
        r = leaf_node(N_DESC, nd(l)%ty, nd(l)%kd, nd(r)%clen, d)
        nd(r)%rank = nd(l)%rank
        nd(r)%ls = k
      end if
    end if
    call prepare(r, c)
    mode = fresh
    slot = fresh_slot
    if (realloc .and. nd(r)%rank == 0 .and. own_length(s)) then        ! the same shape, another length
      call bind_node(l)
      call error_if_zero(desc_op(s, 0), 3)
      d = temp(desc_size(sy(s)%rank))
      call fetch_desc(s, d)
      call gen_len(r)
      call lea(EAX, desc_op(s, 0))
      call lea(EBX, frame(d))
      call load_imm(ECX, sy(s)%rank)
      call callrt(RT_REALLOC)
      call check_status(check_line)
    end if
    if (realloc .and. nd(r)%rank > 0) then
      if (fresh == 0 .and. has_alloc_comp(nd(l)%ty, nd(l)%kd)) then
        fresh = 2
        fresh_slot = temp(WORD)
        call store_const_word(frame(fresh_slot), 1 + FL_ARRAY)
      end if
      call bind_node(l)
      lsame = newlabel()
      if (has_alloc_comp(nd(l)%ty, nd(l)%kd)) then     ! free the components of old elements
        lnew = newlabel()
        call const_op_word(OP_CMP, desc_op(s, 0), 0)
        call jcc(CC_E, lnew)
        call lea(EAX, desc_op(s, 0))
        call lea(EBX, frame(c%d(1)))
        call load_imm(ECX, c%rank)
        call callrt(RT_CONFORM)
        call test_reg(EAX)
        call jcc(CC_E, lsame)
        call gen_dealloc(s)
        call setlabel(lnew)
      end if
      d = 0
      if (own_length(s)) then
        call gen_len(r)
        d = temp(WORD)
        call store_word(EDX, frame(d))
      end if
      call lea(EAX, desc_op(s, 0))
      call lea(EBX, frame(c%d(1)))
      call load_imm(ECX, c%rank)
      if (d == 0) call load_imm(EDX, esize(s))
      if (d /= 0) call load_word(EDX, frame(d))
      call callrt(RT_REALLOC)
      call check_status(check_line)
      if (has_alloc_comp(nd(l)%ty, nd(l)%kd)) call init_array_elements(s)
      if (fresh == 2) call store_const_word(frame(fresh_slot), 1 + FL_ARRAY + FL_NOFINAL)
      call setlabel(lsame)
    end if
    if (mask /= 0) call prepare(mask, c)
    call prepare(l, c)
    skip = newlabel()
    if (mask == 0) then
      call nest_start(c, l, r)
    else
      call nest_start(c)
      call gen_cond(mask, skip, .false.)
    end if
    call store_value(l, r)
    call setlabel(skip)
    call nest_end(c)
    call nest_free(c)
    fresh = mode
    fresh_slot = slot
  end subroutine assign_array

  ! copies the array with descriptor d, or the scalar r if d = 0, into the class array with
  ! descriptor q; the elements of both have the type in frame word t. mode: see fresh
  recursive subroutine copy_class_array(q, t, rank, r, d, mode)
    integer, intent(in) :: q, t, rank, r, d, mode
    integer :: dst, src, old
    type(nest_t) :: c
    c%rank = rank
    dst = leaf_node(N_CUR, TY_DER, ANY_TYPE, 0, add_leaf(c, q, 0, .false.))
    nd(dst)%c = t
    src = r
    if (d /= 0) then
      src = leaf_node(N_CUR, nd(r)%ty, nd(r)%kd, nd(r)%clen, add_leaf(c, d, 0, .false.))
      if (is_class(r)) nd(src)%c = t
    end if
    old = fresh
    fresh = mode
    call nest_start(c)
    call store_value(dst, src)
    call nest_end(c)
    fresh = old
  end subroutine copy_class_array

  subroutine fetch_desc(s, d)              ! copy of the descriptor of s in the frame
    integer, intent(in) :: s, d
    call lea(ESI, desc_op(s, 0))
    call lea(EDI, frame(d))
    call load_imm(ECX, 2 + 3 * sy(s)%rank)
    call copy_words()
  end subroutine fetch_desc

  ! new elements of the type in frame word t get their default values
  subroutine init_class_array(q, t, rank)
    integer, intent(in) :: q, t, rank
    call frame_product(q, rank)
    call mov(ECX, EAX)
    call load_word(EAX, frame(q))
    call load_word(EDX, frame(t))
    call callrt(RT_TINIT)
  end subroutine init_class_array

  ! l = r for class(...), allocatable :: l(:). With the same type and shape the elements get new
  ! values, otherwise there is a new array
  recursive subroutine class_array_assign(l, r)
    integer, intent(in) :: l, r
    integer :: s, d, q, t, x, rank, lnew, ldone
    logical :: twice
    type(nest_t) :: c
    s = nd(l)%sym
    rank = nd(l)%rank
    t = temp(WORD)
    call type_word(r)
    call store_word(EAX, frame(t))
    if (nd(r)%rank == 0) then
      d = 0
      call hoist(r)
      x = r
    else
      twice = conflict(r, l, .true.)
      d = arr_desc(r, c, .false.)
      x = leaf_node(N_CUR, nd(r)%ty, nd(r)%kd, nd(r)%clen, 0)
      if (is_class(r)) nd(x)%c = t
      if (twice) then                      ! first into a temporary array
        q = temp(desc_size(rank))
        call new_class_array(q, t, rank, d)
        call copy_class_array(q, t, rank, x, d, 1)
        d = q
      end if
    end if
    call bind_node(l)
    q = temp(desc_size(rank))
    lnew = newlabel()
    ldone = newlabel()
    if (d == 0) then                       ! the shape stays
      if (opt_check) call error_if_zero(desc_op(s, 0), 3)
      call fetch_desc(s, q)
      d = q
      q = temp(desc_size(rank))
    end if
    call const_op_word(OP_CMP, desc_op(s, 0), 0)
    call jcc(CC_E, lnew)
    call load_word(EAX, desc_op(s, type_at(rank)))
    call load_op_word(OP_CMP, EAX, frame(t))
    call jcc(CC_NE, lnew)
    call lea(EAX, desc_op(s, 0))
    call lea(EBX, frame(d))
    call load_imm(ECX, rank)
    call callrt(RT_CONFORM)
    call test_reg(EAX)
    call jcc(CC_NE, lnew)
    call fetch_desc(s, q)
    call copy_class_array(q, t, rank, x, merge(0, d, nd(r)%rank == 0), 0)
    call jmp(ldone)
    call setlabel(lnew)
    call new_class_array(q, t, rank, d)
    call copy_class_array(q, t, rank, x, merge(0, d, nd(r)%rank == 0), 1)
    call gen_dealloc(s)
    call lea(ESI, frame(q))
    call lea(EDI, desc_op(s, 0))
    call load_imm(ECX, 2 + 3 * rank)
    call copy_words()
    call load_word(EAX, frame(t))
    call store_word(EAX, desc_op(s, type_at(rank)))
    call setlabel(ldone)
    if (nd(r)%rank > 0) then
      if (twice) then
        call lea(EAX, frame(d))
        call load_word(EDX, frame(t))
        call load_imm(ECX, rank + FL_NOFINAL)
        call callrt(RT_TDEALLOC)
      end if
    end if
    call nest_free(c)
  end subroutine class_array_assign

  ! allocates the array with descriptor q for elements of the type in frame word t, shape as in d
  subroutine new_class_array(q, t, rank, d)
    integer, intent(in) :: q, t, rank, d
    call store_const_word(frame(q), 0)
    call lea(EAX, frame(q))
    call lea(EBX, frame(d))
    call load_imm(ECX, rank)
    call load_word(EDX, frame(t))
    call load_int(EDX, indirect(EDX, 0))
    call callrt(RT_REALLOC)
    call check_status(check_line)
    call init_class_array(q, t, rank)
  end subroutine new_class_array

  subroutine gen_dealloc(s)               ! deallocate the allocatable or pointer s; status in eax
    integer, intent(in) :: s
    integer :: bad
    bad = newlabel()
    call lea(EAX, desc_op(s, 0))
    if (sy(s)%pointer) then
      call callrt(RT_PCHECK)
      call test_reg(EAX)
      call jcc(CC_NE, bad)
      call lea(EAX, desc_op(s, 0))
    end if
    if (has_alloc_comp(sy(s)%ty, sy(s)%kd) .or. sy(s)%poly) then
      call load_type(EDX, s)
      call lea(EAX, desc_op(s, 0))
      call load_imm(ECX, sy(s)%rank + merge(FL_NOFINAL, 0, sy(s)%nofinal))
      call callrt(RT_TDEALLOC)
    else
      call callrt(RT_DEALLOC)
    end if
    call setlabel(bad)
  end subroutine gen_dealloc

  ! length parameters whose values are needed several times or later
  integer function kept_lengths(lens) result(first)
    integer, intent(in) :: lens
    integer :: n, next, last, t, k
    first = 0
    last = 0
    n = lens
    do while (n /= 0)
      next = nd(n)%next
      k = n
      if (nd(n)%op /= N_ICON) then
        t = temp(8)
        if (is_long(n)) then
          call gen_long(n)
          call save_long(frame(t))
        else
          call gen_int(n)
          call store_int(EAX, frame(t))
        end if
        k = leaf_node(N_TMP, TY_INT, nd(n)%kd, 0, t)
      end if
      nd(k)%next = 0
      if (last == 0) first = k
      if (last /= 0) nd(last)%next = k
      last = k
      n = next
    end do
  end function kept_lengths

  ! ECX objects of type ty with the length parameters lens at the address EAX, which have their default values already:
  ! the creator allocates the components
  subroutine create_objects(ty, lens)
    integer, intent(in) :: ty, lens
    integer :: at, number, n, k, self, first, again, done, old, slot, save_top
    save_top = ftop
    at = temp(WORD)
    number = temp(WORD)
    call store_word(EAX, frame(at))
    call store_word(ECX, frame(number))
    old = fresh
    slot = fresh_slot
    fresh = 0
    k = 0
    n = lens
    if (n /= 0) then                       ! a copy, because the list may belong to a declaration
      k = kept_lengths(copied(n))
    end if
    self = leaf_node(N_CUR, TY_DER, ty, 0, at)
    nd(self)%next = 0
    first = self
    nd(self)%next = k
    again = newlabel()
    done = newlabel()
    call setlabel(again)
    call const_op_word(OP_CMP, frame(number), 0)
    call jcc(CC_LE, done)
    call gen_call(td(ty)%create, first, 0)
    call load_word(EAX, frame(at))
    call op_const_word(OP_ADD, td(ty)%size)
    call store_word(EAX, frame(at))
    call load_word(EAX, frame(number))
    call op_const_word(OP_SUB, 1)
    call store_word(EAX, frame(number))
    call jmp(again)
    call setlabel(done)
    fresh = old
    fresh_slot = slot
    ftop = save_top

  contains

    integer function copied(list) result(r)
      integer, intent(in) :: list
      integer :: i, j, last
      r = 0
      last = 0
      i = list
      do while (i /= 0)
        j = mk(nd(i)%op, nd(i)%ty, nd(i)%kd)
        nd(j) = nd(i)
        nd(j)%next = 0
        if (last == 0) r = j
        if (last /= 0) nd(last)%next = j
        last = j
        i = nd(i)%next
      end do
    end function copied
  end subroutine create_objects

  subroutine init_array_elements(s)       ! default values for the array with descriptor s
    integer, intent(in) :: s
    integer :: d
    type(opnd) :: o
    call load_word(EAX, dim_op(s, 1, 1))
    do d = 2, sy(s)%rank
      o = dim_op(s, d, 1)
      call load_mul_word(EAX, o)
    end do
    call push(EAX)
    call load_word(EAX, desc_op(s, 0))
    call pop(ECX)
    call load_type_info(EDX, sy(s)%kd)
    call callrt(RT_TINIT)
  end subroutine init_array_elements
end module m_gen
