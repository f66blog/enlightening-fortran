! m_par - do concurrent on several processors (option -parallel). The body is read once in advance to see whether that
! is possible; then the ordinary code of the loop gets an entry for parts of the iterations. A thread executes it with a
! copy of the frame of the procedure, see lib/f_par.f90 and rt/par64.asm. What the iterations change must be either
! elements of arrays that depend on the indices, which are changed where they are, or variables that every iteration
! has for itself: they are moved to the frame if they are not there
submodule (m_stmt) m_par
  use m_blob, only: par_hex, par_size, parl_hex, parl_size, para_hex, para_size, parv_hex, parv_size, &
    parb_hex, parb_size
  use m_emit, only: target_linux, target_arm, target_riscv, par_label
  implicit none
  logical :: good = .true.
  character(len=200) :: why = ' '
  integer :: why_line = 0
  integer :: before = 0                    ! symbols up to this number are declared outside
  type(header_t) :: hd
  integer :: hidden_in_if = 0
  logical :: left = .false.                ! there was cycle or exit: what follows is not always executed
  logical :: gone_on = .false.             ! the same for cycle of the construct
  integer :: depth_of_loops = 0
  integer :: in_loop_body = 0              ! nor the body of a loop
  integer, parameter :: MAXNAMES = 200
  integer :: nread = 0, values_used(MAXNAMES) = 0                ! scalars outside whose value is used
  integer :: nvary = 0, varying(MAXNAMES) = 0              ! variables that can be different for different iterations
  integer :: nplaced = 0, placed(MAXNAMES) = 0             ! those whose value is calculated from an index
  integer :: weight = 0                    ! guess of the work of an iteration
  integer :: start_token = 0
  integer :: nchanged = 0, changed(MAXNAMES) = 0           ! arrays in the frame that get values
  logical, allocatable :: visited(:)       ! procedures that are called, directly or not
  type(par_t) :: pa
  ! the area of rt/par64.asm in the frame and the description of the loop
  integer, parameter :: P_FIRST = 16, P_LAST = 24, P_VALUES = 32, P_COPY = 40, P_REGS = 48, P_SIZE = 192, L_SIZE = 104

contains

  subroutine never(text, line)             ! only one thread
    character(len=*), intent(in) :: text
    integer, intent(in) :: line
    if (.not. good) return
    good = .false.
    why = text
    why_line = line
  end subroutine never

  module subroutine scan_construct(h, line, ncopy, first, from, p)
    type(header_t), intent(in) :: h
    integer, intent(in) :: line, ncopy, first(:), from(:)
    type(par_t), intent(out) :: p
    integer :: begin, old, old_nodes, old_scope, k, s
    integer, allocatable :: symbols(:)
    logical :: old_recording
    integer :: code
    pa = par_t()
    p = pa
    if (.not. opt_parallel .or. .not. x64 .or. opt_check .or. par_start == 0) return
    if (par_active .or. inline_depth > 0) return
    if (sc(owner(curscope))%proc /= 0) then
      if (from_library(sc(owner(curscope))%proc)) return
    end if
    begin = ip
    start_token = ip
    old = nsym
    before = nsym
    old_nodes = nnode
    old_scope = curscope
    old_recording = recording
    recording = .false.
    allocate(symbols(nscope))
    symbols = sc(1:nscope)%lastsym
    good = .true.
    hidden_in_if = 0
    left = .false.
    in_loop_body = 0
    gone_on = .false.
    depth_of_loops = 0
    nplaced = 0
    nread = 0
    nvary = 0
    nchanged = 0
    weight = 0
    hd = h
    code = ncode
    if (allocated(visited)) deallocate(visited)
    allocate(visited(nproc))
    visited = .false.
    do k = 1, h%n
      call add_varying(h%idx(k))
    end do
    if (nreduce > MAXREDUCE) call never('there are so many variables in reduce', line)
    do k = 1, min(nreduce, MAXREDUCE)
      s = re_sym(k)
      if (sy(s)%rank > 0) then
        call reduce_array(s, line)
        cycle
      end if
      if (sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%assoc .or. sy(s)%optional) &
        call never("'" // trim(sy(s)%name) // "' in reduce is not a simple variable", line)
      if (good) call move_variable(s, .true.)
    end do
    do s = old, 1, -1                      ! local, local_init
      if (sy(s)%scope /= h%scope) cycle
      if (sy(s)%store == S_BSS) call never("the variable '" // trim(sy(s)%name) // "' is large", line)
    end do
    if (h%mask /= 0) hidden_in_if = 1
    if (good) call scan_block()
    if (good .and. block_end() /= 'enddo') call never('this statement cannot be divided', tk_line(ip))
    if (good) call check_visited(line)
    if (ncode /= code) call fail('internal error: code of a preview')
    if (good) then
      if (.not. quiet) call note_at(line, 'this construct can run on several processors')
    else if (.not. quiet) then
      call note_at(why_line, 'one processor executes this construct, because ' // trim(why))
    end if
    pa%on = good
    pa%weight = weight
    ip = begin
    curscope = old_scope
    call forget_symbols(old, symbols)
    nnode = old_nodes
    recording = old_recording
    p = pa
  end subroutine scan_construct

  ! array in reduce: every part of the iterations gets its own one, also elements that lie apart become contiguous
  subroutine reduce_array(s, line)
    integer, intent(in) :: s, line
    if (.not. any(sy(s)%ty == [TY_INT, TY_REAL, TY_LOG, TY_CPX]) .or. .not. any(sy(s)%kd == [4, 8]) .or. sy(s)%optional .or. &
        sy(s)%assoc .or. sy(s)%isclone .or. sy(s)%poly .or. (.not. has_desc(s) .and. .not. sy(s)%constshape .and. &
        owner(sy(s)%scope) /= owner(curscope))) &
      call never("the array '" // trim(sy(s)%name) // "' in reduce is not simple enough", line)
  end subroutine reduce_array

  logical function declared_outside(s)              ! declared outside of the construct?
    integer, intent(in) :: s
    integer :: k
    k = s
    do while (sy(k)%isclone .and. sy(k)%parent /= 0)       ! a component may have got its symbol just now
      k = sy(k)%parent
    end do
    declared_outside = k <= before .and. sy(k)%scope /= hd%scope
    do k = 1, hd%n
      if (hd%idx(k) == s) declared_outside = .false.
    end do
  end function declared_outside

  logical function in_reduce(s)
    integer, intent(in) :: s
    in_reduce = any(re_sym(1:min(nreduce, MAXREDUCE)) == s)
  end function in_reduce

  subroutine add_placed(s)
    integer, intent(in) :: s
    if (any(placed(1:nplaced) == s) .or. nplaced == MAXNAMES) return
    nplaced = nplaced + 1
    placed(nplaced) = s
  end subroutine add_placed

  recursive logical function comes_from_index(n) result(r)           ! n without what follows
    integer, intent(in) :: n
    integer :: k, next
    r = .false.
    if (n == 0) return
    next = nd(n)%next
    nd(n)%next = 0
    do k = 1, hd%n
      if (.not. r) r = mentions_index(n, hd%idx(k))
    end do
    do k = 1, nplaced
      if (.not. r) r = mentions_index(n, placed(k))
    end do
    nd(n)%next = next
  end function comes_from_index

  ! do the elements or sections l begin at different places? The upper bound of a section does not matter
  recursive logical function own_place(l) result(r)
    integer, intent(in) :: l
    integer :: i, b
    r = .false.
    b = l
    do while (nd(b)%op == N_COMP)
      b = nd(b)%a
    end do
    i = nd(b)%a
    do while (i /= 0 .and. .not. r)
      if (nd(i)%op /= N_TRIP) then
        r = comes_from_index(i)
      else if (nd(i)%c == 0) then
        r = comes_from_index(nd(i)%a)
      else                                 ! from above, perhaps
        r = comes_from_index(nd(i)%a) .and. comes_from_index(nd(i)%b)
      end if
      i = nd(i)%next
    end do
    if (.not. r .and. nd(b)%bind /= 0) r = own_place(nd(b)%bind)
  end function own_place

  subroutine add_varying(s)
    integer, intent(in) :: s
    if (any(varying(1:nvary) == s)) return
    if (nvary == MAXNAMES) then
      call never('it uses so many variables', tk_line(ip))
      return
    end if
    nvary = nvary + 1
    varying(nvary) = s
  end subroutine add_varying

  logical function in_own_frame(s)
    integer, intent(in) :: s
    in_own_frame = sy(s)%store == S_FRAME .and. owner(sy(s)%scope) == owner(curscope)
  end function in_own_frame

  ! every thread needs its own variable instead of s, or (arrays) the address of s
  subroutine move_variable(s, value)
    integer, intent(in) :: s
    logical, intent(in) :: value
    if (any(pa%sym(1:pa%n) == s)) return
    if (pa%n == size(pa%sym)) then
      call never('it uses so many variables', tk_line(ip))
      return
    end if
    pa%n = pa%n + 1
    pa%sym(pa%n) = s
    pa%value(pa%n) = value
  end subroutine move_variable

  ! ---------------------------------------------------------------- expressions
  recursive subroutine scan_expr(n)        ! n and what follows it in a list
    integer, intent(in) :: n
    integer :: s
    if (n == 0 .or. .not. good) return
    weight = weight + 1
    if (nd(n)%ty == TY_CHR) call never('it uses strings', nd(n)%line)
    select case (nd(n)%op)
    case (N_VAR, N_ELEM, N_SECT)
      s = nd(n)%sym
      if (nd(n)%bind == 0) then
        if (declared_outside(s)) call note_use(s, nd(n)%line)
      end if
    case (N_PROC)
      call check_called(nd(n)%sym, nd(n)%line)
    case (N_CALL)
      weight = weight + 20
      call check_called(nd(n)%sym, nd(n)%line)
    end select
    call scan_expr(nd(n)%a)
    call scan_expr(nd(n)%b)
    if (nd(n)%op /= N_XFORM) call scan_expr(nd(n)%c)
    call scan_expr(nd(n)%bind)
    call scan_expr(nd(n)%next)
  end subroutine scan_expr

  subroutine note_use(s, line)             ! the variable s of the program is used
    integer, intent(in) :: s, line
    if (s > before) return                 ! see define_it
    if (in_reduce(s)) return
    if (sy(s)%rank == 0) then
      if (sy(s)%ty == TY_DER) return
      if (any(pa%sym(1:pa%n) == s) .or. any(values_used(1:nread) == s)) return
      if (nread == MAXNAMES) then
        call never('it uses so many variables', line)
        return
      end if
      nread = nread + 1
      values_used(nread) = s
    else if (in_own_frame(s) .and. sy(s)%constshape .and. sy(s)%cls == C_VAR .and. .not. has_desc(s)) then
      call move_variable(s, .false.)
    end if
  end subroutine note_use

  recursive logical function varies(n) result(r)           ! can n differ between iterations? also what follows it
    integer, intent(in) :: n
    integer :: s
    r = .false.
    if (n == 0) return
    s = nd(n)%sym
    if (nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM .or. nd(n)%op == N_SECT) then
      if (nd(n)%bind == 0) r = any(varying(1:nvary) == s)
    end if
    if (.not. r) r = varies(nd(n)%a)
    if (.not. r) r = varies(nd(n)%b)
    if (.not. r .and. nd(n)%op /= N_XFORM) r = varies(nd(n)%c)
    if (.not. r) r = varies(nd(n)%bind)
    if (.not. r) r = varies(nd(n)%next)
  end function varies

  recursive logical function mentions_index(n, s) result(r)          ! the variable s itself, also in what follows
    integer, intent(in) :: n, s
    r = .false.
    if (n == 0) return
    r = nd(n)%op == N_VAR .and. nd(n)%sym == s .and. nd(n)%bind == 0
    if (.not. r) r = mentions_index(nd(n)%a, s)
    if (.not. r) r = mentions_index(nd(n)%b, s)
    if (.not. r .and. nd(n)%op /= N_XFORM) r = mentions_index(nd(n)%c, s)
    if (.not. r) r = mentions_index(nd(n)%bind, s)
    if (.not. r) r = mentions_index(nd(n)%next, s)
  end function mentions_index

  ! ---------------------------------------------------------------- variables that change
  ! moves: does the new value depend on the iteration?
  recursive subroutine define_it(l, moves, line)
    integer, intent(in) :: l, line
    logical, intent(in) :: moves
    integer :: b, s, k
    logical :: whole, places
    if (.not. good) return
    b = l
    whole = .true.
    places = .false.
    do                                     ! the variable that l belongs to; are there subscripts?
      do while (nd(b)%op == N_COMP)
        whole = .false.
        b = nd(b)%a
      end do
      if (nd(b)%op == N_ELEM .or. nd(b)%op == N_SECT) places = .true.
      if (nd(b)%bind == 0) exit
      whole = .false.
      b = nd(b)%bind
    end do
    s = nd(b)%sym
    if (s == 0) then
      call never('this variable cannot be divided', line)
      return
    end if
    if (.not. declared_outside(s)) then
      if (moves) call add_varying(s)
      return
    end if
    if (in_reduce(s)) return
    if (s > before .and. in_own_frame(s)) then
      call never("the component '" // trim(sy(s)%name) // "' changes", line)
      return
    end if
    if (sy(s)%rank > 0 .and. nchanged < MAXNAMES) then
      nchanged = nchanged + 1
      changed(nchanged) = s
    end if
    if (sy(s)%rank == 0 .and. whole) then
      call own_scalar(s, moves, line)
      return
    end if
    if (sy(s)%rank == 0 .and. .not. (sy(s)%alloc .or. sy(s)%pointer) .and. in_own_frame(s)) then
      call never("a component of '" // trim(sy(s)%name) // "' changes", line)
      return
    end if
    ! --- elements: every iteration must have its own ones
    if (places) then
      places = .true.
      do k = 1, hd%n
        if (.not. mentions_index(l, hd%idx(k))) places = .false.
      end do
      if (.not. places) places = other_varies(l)
      if (places) places = own_place(l)
    end if
    if (.not. places) call never("'" // trim(sy(s)%name) // &
      "' is changed at a place that is the same for several iterations; use local or block", line)
  end subroutine define_it

  recursive logical function other_varies(n) result(r)     ! does n contain a variable that varies and is no index?
    integer, intent(in) :: n
    integer :: i, k
    logical :: used(MAXRANK)
    r = varies(n)
    if (.not. r) return
    used = .false.
    do i = 1, nvary                        ! only indices?
      do k = 1, hd%n
        if (varying(i) == hd%idx(k)) used(k) = .true.
      end do
      if (any(hd%idx(1:hd%n) == varying(i))) cycle
      if (mentions_index(n, varying(i))) return
    end do
    r = hd%n == 1
  end function other_varies

  subroutine own_scalar(s, moves, line)    ! a variable outside that gets a value in every iteration
    integer, intent(in) :: s, line
    logical, intent(in) :: moves
    integer :: t, last, i, save_ip, first_body
    if (moves) call add_varying(s)
    if (any(pa%sym(1:pa%n) == s)) return
    do i = 1, before
      if (sy(i)%assoc .and. i /= s .and. sy(i)%rank == 0) then
        if (root_of(i) == s) call never("'" // trim(sy(s)%name) // "' changes and has another name; use local or block", line)
      end if
    end do
    if (.not. good) return
    if (sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%optional .or. sy(s)%target .or. sy(s)%assoc .or. sy(s)%ty == TY_DER .or. &
        sy(s)%ty == TY_CHR .or. sy(s)%isclone) then
      call never("'" // trim(sy(s)%name) // "' changes; use local or block", line)
      return
    end if
    if (any(values_used(1:nread) == s)) then
      call never("'" // trim(sy(s)%name) // "' is used before it gets a value; use local or reduce", line)
      return
    end if
    if (hidden_in_if > 0 .or. left .or. gone_on .or. in_loop_body > 0) then      ! perhaps one iteration, whose value is needed
      if (owner(sy(s)%scope) /= owner(curscope)) then
        call never("'" // trim(sy(s)%name) // "' only gets a value under a condition; use local", line)
        return
      end if
      save_ip = ip
      ip = start_token
      call find_end(last)
      ip = save_ip
      first_body = body_start
      t = last
      i = first_body
      do while (tk_type(i) /= T_EOF)
        if (i == start_token) i = t
        if (tk_type(i) == T_NAME) then
          if (tk_text(i) == 'contains' .and. tk_type(i-1) == T_EOS) exit
          if (i > t .and. tk_type(i-1) == T_EOS .and. (tk_text(i) == 'endprogram' .or. tk_text(i) == 'endsubroutine' .or. &
              tk_text(i) == 'endfunction' .or. (tk_text(i) == 'end' .and. (tk_text(i+1) == 'program' .or. &
              tk_text(i+1) == 'subroutine' .or. tk_text(i+1) == 'function' .or. tk_text(i+1) == 'procedure')))) exit
          if (tk_text(i) == sy(s)%name .and. .not. mentioned_as_component(i)) then
            call never("'" // trim(sy(s)%name) // "' only gets a value under a condition; use local", line)
            return
          end if
        end if
        i = i + 1
      end do
    end if
    call move_variable(s, .true.)
  end subroutine own_scalar

  logical function mentioned_as_component(i)
    integer, intent(in) :: i
    mentioned_as_component = tk_type(i-1) == T_OP .and. tk_text(i-1) == '%'
  end function mentioned_as_component

  subroutine find_end(last)                ! ip: start of the body; last: the end statement of the construct
    integer, intent(out) :: last
    integer :: depth, t
    depth = 0
    t = ip
    do
      if (tk_type(t) == T_NAME .and. tk_type(t-1) /= T_OP .or. tk_type(t) == T_NAME .and. tk_text(t-1) == ':') then
        if (tk_text(t) == 'enddo' .or. (tk_text(t) == 'end' .and. tk_text(t+1) == 'do')) then
          if (depth == 0) exit
          depth = depth - 1
          t = t + 1
        else if ((tk_text(t) == 'do' .or. tk_text(t) == 'dowhile') .and. tk_text(t+1) /= '=') then
          depth = depth + 1
        end if
      end if
      if (tk_type(t) == T_EOF) exit
      t = t + 1
    end do
    last = t
  end subroutine find_end

  ! ---------------------------------------------------------------- statements
  recursive subroutine scan_block()
    do while (good)
      if (block_end() /= ' ') exit
      call scan_statement()
    end do
  end subroutine scan_block

  subroutine scan_eos()
    if (good) call expect_eos()
  end subroutine scan_eos

  recursive subroutine scan_statement()
    character(len=NAMELEN) :: name
    integer :: line
    call reserve()
    line = tk_line(ip)
    name = ' '
    if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == ':') then
      name = get_name()
      ip = ip + 1
    end if
    if (is_assignment()) then
      call scan_assignment()
      call scan_eos()
    else if (is_name('if') .and. tk_text(ip+1) == '(') then
      call scan_if(name, line)
    else if (is_name('do') .or. is_name('dowhile')) then
      call scan_do(name, line)
    else if (is_name('block') .and. tk_type(ip+1) == T_EOS) then
      call scan_block_construct(name, line)
    else if ((is_name('select') .and. tk_text(ip+1) == 'case') .or. is_name('selectcase')) then
      call scan_select(name, line)
    else if (is_name('where') .and. tk_text(ip+1) == '(') then
      call scan_where(name, line)
      if (good .and. tk_type(ip-1) /= T_EOS) call scan_eos()
    else
      call scan_action()
      call scan_eos()
    end if
  end subroutine scan_statement

  recursive subroutine scan_action()
    character(len=NAMELEN) :: nm
    integer :: line
    line = tk_line(ip)
    if (is_assignment()) then
      call scan_assignment()
      return
    end if
    nm = ' '
    if (tk_type(ip) == T_NAME) nm = tk_text(ip)
    if (nm == 'where' .and. tk_text(ip+1) == '(') then
      call scan_where(' ', line)
      return
    end if
    select case (nm)
    case ('exit', 'cycle', 'return', 'continue')
      if (nm == 'cycle' .or. nm == 'exit') then
        left = .true.
        if (depth_of_loops == 0 .or. tk_type(ip+1) == T_NAME) gone_on = .true.
      end if
      ip = ip + 1
      if (tk_type(ip) == T_NAME) ip = ip + 1
    case ('call')
      call scan_call()
    case ('allocate', 'deallocate')
      call scan_allocate()
    case default
      if (has_operator('=>')) nm = '=>'
      call never("of the statement '" // trim(nm) // "'", line)
    end select
  end subroutine scan_action

  subroutine scan_assignment()
    integer :: l, r, line
    logical :: moves
    line = tk_line(ip)
    l = assigned_variable()
    call expect('=')
    r = expr()
    if (nd(l)%ty == TY_DER) then
      if (has_alloc_comp(TY_DER, nd(l)%kd) .or. polymorphic_node(l) .or. polymorphic_node(r)) &
        call never('it assigns objects with allocatable components or class variables', line)
    end if
    if (defines_assignment(l, r)) call never('of a defined assignment', line)
    call scan_expr(r)
    moves = varies(r)
    if (.not. moves) moves = hidden_in_if > 0
    if (nd(l)%op == N_ELEM .or. nd(l)%op == N_SECT .or. nd(l)%op == N_COMP) then
      call scan_places(l)
      if (.not. moves) moves = varies(l)
    end if
    if (nd(l)%op == N_VAR .or. nd(l)%op == N_ELEM) then
      if (nd(l)%bind == 0 .and. comes_from_index(r)) call add_placed(nd(l)%sym)
    end if
    call define_it(l, moves, line)
  end subroutine scan_assignment

  logical function polymorphic_node(n)
    integer, intent(in) :: n
    integer :: m
    m = n
    do while (nd(m)%op == N_COMP .and. .false.)
      m = nd(m)%a
    end do
    polymorphic_node = .false.
    if (nd(m)%op == N_VAR .or. nd(m)%op == N_ELEM .or. nd(m)%op == N_SECT) polymorphic_node = sy(nd(m)%sym)%poly
  end function polymorphic_node

  logical function defines_assignment(l, r)                ! might there be a user's procedure for it?
    integer, intent(in) :: l, r
    defines_assignment = have_assign .and. (nd(l)%ty == TY_DER .or. nd(r)%ty == TY_DER .or. nd(l)%ty /= nd(r)%ty)
  end function defines_assignment

  recursive subroutine scan_places(l)      ! the subscripts of a variable, which is not used itself
    integer, intent(in) :: l
    integer :: s
    if (l == 0) return
    if (nd(l)%op == N_COMP) then
      call scan_places(nd(l)%a)
      return
    end if
    s = nd(l)%sym
    if (nd(l)%bind == 0) then
      if (declared_outside(s) .and. sy(s)%rank > 0) call note_use(s, nd(l)%line)
    end if
    call scan_expr(nd(l)%a)
    if (nd(l)%bind /= 0) call scan_places(nd(l)%bind)
  end subroutine scan_places

  recursive subroutine scan_if(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    character(len=NAMELEN) :: e
    integer :: n
    ip = ip + 1
    n = condition()
    call scan_expr(n)
    hidden_in_if = hidden_in_if + 1
    if (.not. accept_name('then')) then
      call scan_action()
      call scan_eos()
    else
      call expect_eos()
      do
        call scan_block()
        if (.not. good) return
        e = block_end()
        if (e == 'elseif') then
          if (tk_text(ip) == 'else') ip = ip + 1
          ip = ip + 1
          n = condition()
          call scan_expr(n)
          if (.not. accept_name('then')) call fail("'then' expected" // found())
        else if (e == 'else') then
          ip = ip + 1
        else
          exit
        end if
        if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
        call expect_eos()
      end do
      call end_construct('if', name, line)
    end if
    hidden_in_if = hidden_in_if - 1
  end subroutine scan_if

  recursive subroutine scan_select(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: n
    if (is_name('select')) ip = ip + 1
    ip = ip + 1
    call expect('(')
    n = expr()
    call expect(')')
    call expect_eos()
    call scan_expr(n)
    hidden_in_if = hidden_in_if + 1
    do while (good)
      if (block_end() /= 'case') exit
      do while (tk_type(ip) /= T_EOS)      ! constants
        ip = ip + 1
      end do
      call expect_eos()
      call scan_block()
    end do
    hidden_in_if = hidden_in_if - 1
    if (good) call end_construct('select', name, line)
  end subroutine scan_select

  recursive subroutine scan_do(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: s, a, b, st, n, old_weight, k
    logical :: while, moves, keep, gone, sure
    ip = ip + 1
    while = tk_text(ip-1) == 'dowhile'
    if (is_name('concurrent') .and. tk_text(ip+1) == '(') then
      ip = ip + 1
      call scan_nested(name, line)
      return
    end if
    if (is_name('while') .and. tk_text(ip+1) == '(') then
      ip = ip + 1
      while = .true.
    end if
    old_weight = weight
    sure = .not. while                     ! is there at least one iteration?
    if (while) then
      n = condition()
      call scan_expr(n)
    else if (tk_type(ip) /= T_EOS) then
      if (tk_type(ip) /= T_NAME) call fail('loop variable expected' // found())
      s = lookup(tk_text(ip))
      if (s == 0) call fail("'" // trim(tk_text(ip)) // "' is not declared")
      ip = ip + 1
      call expect('=')
      a = int_expr()
      call expect(',')
      b = int_expr()
      st = 0
      if (accept(',')) st = int_expr()
      sure = nd(a)%op == N_ICON .and. nd(b)%op == N_ICON
      if (sure) sure = nd(a)%lval == nd(b)%lval .or. (nd(a)%lval < nd(b)%lval .and. st == 0)
      call scan_expr(a)
      call scan_expr(b)
      call scan_expr(st)
      if (comes_from_index(a)) call add_placed(s)
      moves = varies(a)
      if (.not. moves) moves = varies(b)
      if (.not. moves) moves = varies(st)
      if (declared_outside(s)) then
        n = hidden_in_if
        k = in_loop_body
        keep = left
        gone = gone_on
        gone_on = .false.
        hidden_in_if = 0                   ! nobody expects something of a loop variable
        in_loop_body = 0
        left = .false.
        call own_scalar(s, moves, line)
        hidden_in_if = n
        in_loop_body = k
        left = keep
        gone_on = gone
      else if (moves) then
        call add_varying(s)
      end if
    end if
    call scan_eos()
    if (.not. sure) in_loop_body = in_loop_body + 1
    depth_of_loops = depth_of_loops + 1
    keep = left
    call scan_block()
    left = keep                            ! what follows the loop is executed after exit, too
    depth_of_loops = depth_of_loops - 1
    if (.not. sure) in_loop_body = in_loop_body - 1
    weight = min(old_weight + 10 * (weight - old_weight), 10000000)
    if (good) call end_construct('do', name, line)
  end subroutine scan_do

  recursive subroutine scan_nested(name, line)             ! another do concurrent; ip is in front of the header
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: home, close, s, n, ty, kd, clen, old_weight, old_hidden
    old_hidden = hidden_in_if
    close = match_paren(ip)
    ip = ip + 1
    home = curscope
    curscope = new_scope(name, SC_BLOCK, home)
    kd = 4
    if (is_type_name() .and. tk_text(ip+1) /= '=') then
      call type_spec(ty, kd, clen)
      call expect('::')
    end if
    do while (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=')
      s = new_symbol(get_name(), C_VAR)
      sy(s)%ty = TY_INT
      sy(s)%kd = kd
      sy(s)%store = S_FRAME
      sy(s)%addr = temp(8)
      call add_varying(s)
      ip = ip + 1
      n = int_expr()
      call scan_expr(n)
      call expect(':')
      n = int_expr()
      call scan_expr(n)
      if (accept(':')) then
        n = int_expr()
        call scan_expr(n)
      end if
      if (ip == close) exit
      call expect(',')
    end do
    if (ip < close) then
      n = expr()
      call scan_expr(n)
      hidden_in_if = hidden_in_if + 1
    end if
    call expect(')')
    if (tk_type(ip) /= T_EOS) then
      call never('it contains a do concurrent with local or reduce', line)
      return
    end if
    call expect_eos()
    old_weight = weight
    call scan_block()
    weight = min(old_weight + 10 * (weight - old_weight), 10000000)
    hidden_in_if = old_hidden
    if (good) call end_construct('do', name, line)
    curscope = home
  end subroutine scan_nested

  recursive subroutine scan_block_construct(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: home, s
    ip = ip + 1
    call expect_eos()
    home = curscope
    curscope = new_scope(name, SC_BLOCK, home)
    call spec_part()
    do s = sc(curscope)%firstsym, nsym
      if (sy(s)%scope /= curscope .or. sy(s)%cls /= C_VAR .or. sy(s)%isclone) cycle
      if (sy(s)%keep) call never("the variable '" // trim(sy(s)%name) // "' keeps its value", line)
      if (sy(s)%store == S_BSS) call never("the variable '" // trim(sy(s)%name) // "' is large", line)
      if (sy(s)%ty == TY_CHR .or. sy(s)%lenn /= 0) call never('it uses strings', line)
      if (sy(s)%ty == TY_DER) then
        if (has_alloc_comp(TY_DER, sy(s)%kd) .or. td(sy(s)%kd)%has_final .or. sy(s)%poly) &
          call never("of the type of '" // trim(sy(s)%name) // "'", line)
      end if
    end do
    if (good) call scan_block()
    if (good) call end_construct('block', name, line)
    curscope = home
  end subroutine scan_block_construct

  recursive subroutine scan_where(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    character(len=NAMELEN) :: e, inner
    integer :: n, start
    ip = ip + 1
    n = mask_expr()
    call scan_expr(n)
    hidden_in_if = hidden_in_if + 1
    if (tk_type(ip) /= T_EOS) then
      call scan_assignment()
      hidden_in_if = hidden_in_if - 1
      return
    end if
    call expect_eos()
    do while (good)
      do while (good)
        if (block_end() /= ' ') exit
        call reserve()
        if (is_assignment()) then
          call scan_assignment()
        else
          start = tk_line(ip)
          inner = ' '
          if (tk_type(ip) == T_NAME .and. tk_text(ip+1) == ':') then
            inner = get_name()
            ip = ip + 1
          end if
          if (.not. is_name('where')) call fail('only array assignments and where are allowed inside where')
          call scan_where(inner, start)
          if (.not. good) return
          if (tk_type(ip-1) == T_EOS) cycle
        end if
        call scan_eos()
      end do
      if (.not. good) return
      e = block_end()
      if (e /= 'elsewhere') exit
      if (tk_text(ip) == 'else') ip = ip + 1
      ip = ip + 1
      if (is_op('(')) then
        n = mask_expr()
        call scan_expr(n)
      end if
      if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
      call expect_eos()
    end do
    hidden_in_if = hidden_in_if - 1
    if (good) call end_construct('where', name, line)
  end subroutine scan_where

  subroutine scan_allocate()               ! only of arrays that belong to the iteration
    integer :: s, line
    line = tk_line(ip)
    if (tk_text(ip+1) /= '(' .or. tk_type(ip+2) /= T_NAME) then
      call never('of this statement', line)
      return
    end if
    s = lookup(tk_text(ip+2))
    if (s == 0) call fail("'" // trim(tk_text(ip+2)) // "' is not declared")
    if (declared_outside(s) .or. sy(s)%ty == TY_DER .or. sy(s)%ty == TY_CHR .or. tk_text(ip+3) == '%') &
      call never("it allocates or frees '" // trim(sy(s)%name) // "'", line)
    s = match_paren(ip + 1)
    ip = ip + 2
    do while (ip < s)                      ! one object, no options
      if (tk_type(ip) == T_OP .and. tk_text(ip) == '=') call never('of this statement', line)
      if (tk_type(ip) == T_OP .and. tk_text(ip) == ',' .and. tk_text(ip-1) == ')') call never('of this statement', line)
      ip = ip + 1
    end do
    ip = s + 1
    weight = weight + 100
  end subroutine scan_allocate

  subroutine scan_call()
    character(len=NAMELEN) :: nm
    integer :: s, a, i, k, p, line
    line = tk_line(ip)
    nm = tk_text(ip+1)
    s = 0
    if (tk_type(ip+1) == T_NAME) s = lookup(nm)
    if (s /= 0) then
      if (sy(s)%cls /= C_VAR .and. sy(s)%cls /= C_PROC .and. generic_of(s) == 0) s = 0
    end if
    if (s == 0) then
      call never("of the call of '" // trim(nm) // "'", line)
      return
    end if
    for_kernel = .true.
    called = 0
    call action()
    for_kernel = .false.
    s = called
    a = called_args
    if (s == 0) then
      call never("of the call of '" // trim(nm) // "'", line)
      return
    end if
    weight = weight + 20
    call check_called(s, line)
    if (.not. good) return
    p = sy(s)%proc
    if (pr(p)%impl > 0) p = pr(p)%impl
    do i = 1, pr(p)%nargs
      if (a == 0) exit
      k = pr(p)%arg(i)
      if (sy(k)%cls == C_VAR .and. sy(k)%intent /= 1) then
        if (nd(a)%op == N_ELEM .or. nd(a)%op == N_SECT .or. nd(a)%op == N_COMP) call scan_places(a)
        if (sy(k)%intent /= 2) then
          s = nd(a)%next
          nd(a)%next = 0
          call scan_expr(a)
          nd(a)%next = s
        end if
        if (nd(a)%op == N_VAR .and. nd(a)%bind == 0) call add_placed(nd(a)%sym)
        call define_it(a, .true., line)
      else
        s = nd(a)%next
        nd(a)%next = 0
        call scan_expr(a)
        nd(a)%next = s
      end if
      a = nd(a)%next
    end do
  end subroutine scan_call

  ! ---------------------------------------------------------------- procedures
  subroutine check_called(s, line)
    integer, intent(in) :: s, line
    integer :: p
    p = sy(s)%proc
    if (p <= 0 .or. sy(s)%vslot >= 0) then
      call never("the procedure '" // trim(sy(s)%name) // "' is only known at run time", line)
      return
    end if
    if (is_indirect(s)) then
      call never("the procedure '" // trim(sy(s)%name) // "' is only known at run time", line)
      return
    end if
    if (.not. safe(p, visited)) call never("the procedure '" // trim(pr(p)%name) // "' uses strings, files or something else " // &
      'that several processors cannot do at the same time', line)
  end subroutine check_called

  recursive logical function safe(p0, seen) result(r)      ! by means of its text
    integer, intent(in) :: p0
    logical, intent(inout) :: seen(:)
    integer :: p, t, k
    p = p0
    r = .true.
    if (pr(p)%impl > 0) p = pr(p)%impl
    if (p > size(seen)) return
    if (seen(p)) return
    seen(p) = .true.
    if (from_library(p)) then
      r = .true.
      return
    end if
    if (pr(p)%external .or. pr(p)%body <= 0) then
      r = .false.
      return
    end if
    t = pr(p)%prefix                       ! with the declarations
    do while (t < pr(p)%body)
      if (tk_type(t) == T_NAME .and. tk_text(t) == 'character' .and. tk_text(t-1) /= '%') r = .false.
      t = t + 1
    end do
    if (any(td(1:ntype)%has_final)) r = .false.            ! counts in the runtime library
    do k = 1, nge                          ! defined operators have no names in the text
      if (index(sy(ge(k)%gen)%name, '(') > 0 .and. r) r = safe_named(ge(k)%name, seen)
    end do
    do k = 1, nbound
      if (index(gb_name(k), '(') > 0 .and. r) r = safe_named(tk_text(gb_tok(k)), seen)
    end do
    do while (tk_type(t) /= T_EOF)
      if (tk_type(t) == T_STR) r = .false.
      if (tk_type(t) == T_OP .and. tk_text(t) == '//') r = .false.
      if (tk_type(t) == T_NAME) then
        select case (tk_text(t))
        case ('print', 'write', 'read', 'open', 'close', 'inquire', 'rewind', 'character', 'trim', 'adjustl', &
              'adjustr', 'repeat', 'stop', 'errorstop', 'achar', 'char', 'new_line', 'transfer')
          if (tk_text(t-1) /= '%') r = .false.
        case ('concurrent')                ! the GPU is not for several threads
          if (opt_gpu) r = .false.
        case ('contains')
          if (tk_type(t-1) == T_EOS) exit
        case ('end')
          if (tk_text(t+1) == 'function' .or. tk_text(t+1) == 'subroutine' .or. tk_text(t+1) == 'procedure' .or. &
              tk_type(t+1) == T_EOS) exit
        case ('endfunction', 'endsubroutine', 'endprocedure')
          exit
        case default
          if (r) r = safe_named(tk_text(t), seen)
        end select
      end if
      if (.not. r) return
      t = t + 1
    end do
  end function safe

  recursive logical function safe_named(name, seen) result(r)        ! everything that the name can stand for
    character(len=*), intent(in) :: name
    logical, intent(inout) :: seen(:)
    integer :: q, k, last
    r = .true.
    last = nsym
    do k = 1, last
      if (sy(k)%name /= name) cycle
      if (sy(k)%cls /= C_PROC .and. sy(k)%cls /= C_BIND .and. .not. (sy(k)%pointer .and. sy(k)%proc > 0)) cycle
      if (sy(k)%pointer) r = .false.
      if (r .and. sy(k)%proc > 0 .and. .not. sy(k)%isdummy .and. sy(k)%proc <= size(seen)) r = safe(sy(k)%proc, seen)
      if (.not. r) return
    end do
    do q = 1, min(nproc, size(seen))
      if (pr(q)%name == name .and. r) r = safe(q, seen)
    end do
    do k = 1, nge
      if (sy(ge(k)%gen)%name == name .and. ge(k)%name /= name .and. r) r = safe_named(ge(k)%name, seen)
    end do
    do k = 1, nbound
      if (gb_name(k) == name .and. tk_text(gb_tok(k)) /= name .and. r) r = safe_named(tk_text(gb_tok(k)), seen)
    end do
  end function safe_named

  ! procedures that are called use the variables outside at their old places, or in the copy of the frame
  subroutine check_visited(line)
    integer, intent(in) :: line
    integer :: p, t, k, s
    logical :: hit
    do p = 1, size(visited)
      if (.not. visited(p) .or. pr(p)%body <= 0) cycle
      if (from_library(p)) cycle
      t = pr(p)%body
      do while (tk_type(t) /= T_EOF)
        if (tk_type(t) == T_NAME) then
          if (tk_type(t-1) == T_EOS) then
            if (tk_text(t) == 'contains' .or. tk_text(t) == 'endfunction' .or. tk_text(t) == 'endsubroutine' .or. &
                tk_text(t) == 'endprocedure') exit
            if (tk_text(t) == 'end' .and. (tk_type(t+1) == T_EOS .or. tk_text(t+1) == 'function' .or. &
                tk_text(t+1) == 'subroutine' .or. tk_text(t+1) == 'procedure')) exit
          end if
          hit = .false.
          do k = 1, pa%n
            if (pa%value(k)) hit = hit .or. sy(pa%sym(k))%name == tk_text(t)
          end do
          do k = 1, nchanged
            if (in_own_frame(changed(k))) hit = hit .or. sy(changed(k))%name == tk_text(t)
          end do
          if (.not. hit) then              ! or under another name
            s = search(tk_text(t), pr(p)%scope, .false.)
            if (s > 0) then
              if (in_own_frame(s)) then
                do k = 1, nchanged
                  if (root_of(changed(k)) == root_of(s) .or. (sy(s)%target .and. &
                      (sy(changed(k))%pointer .or. sy(changed(k))%assoc))) then
                    call never("the procedure '" // trim(pr(p)%name) // "' uses '" // trim(tk_text(t)) // "', which changes", line)
                    return
                  end if
                end do
              end if
            end if
          end if
          if (hit) then
            s = search(tk_text(t), pr(p)%scope, .false.)
            if (any(pa%sym(1:pa%n) == s .and. pa%value(1:pa%n)) .or. any(changed(1:nchanged) == s)) then
              call never("the procedure '" // trim(pr(p)%name) // "' uses '" // trim(tk_text(t)) // "', which changes", line)
              return
            end if
          end if
        end if
        t = t + 1
      end do
    end do
  end subroutine check_visited

  ! ---------------------------------------------------------------- code
  ! in front of the loops: divide the iterations of the last index and call run_parallel. The code after the label entry
  ! is executed for a part of the iterations by each thread, or for all of them if they are only a few
  module subroutine par_begin(p, h)
    type(par_t), intent(inout) :: p
    type(header_t), intent(inout) :: h
    integer :: k, n, t, entry, alone, how, least, lo, hi, skip, i, s
    type(opnd) :: o
    p%area = temp(P_SIZE)
    p%loop = temp(L_SIZE)
    if (nreduce > 0) p%values = temp(16 * nreduce)            ! room for complex(8)
    entry = newlabel()
    alone = newlabel()
    p%behind = newlabel()
    call lea(EAX, frame(p%area))           ! so that these places are never kept in registers
    call lea(EAX, frame(p%loop))
    ! --- the variables
    do k = 1, p%n
      p%old(k) = sy(p%sym(k))
      p%new(k) = p%old(k)
      p%new(k)%isdummy = .false.
      p%new(k)%value = 0
      if (p%value(k)) then
        if (in_own_frame(p%sym(k))) cycle  ! the copy of the frame is enough
        p%new(k)%store = S_FRAME
        p%new(k)%addr = temp(16)
        p%new(k)%scope = curscope
      else
        p%new(k)%store = S_BASED
        p%new(k)%bslot = temp(WORD)
        p%new(k)%addr = 0
        call lea(EAX, frame(p%old(k)%addr))
        call store_word(EAX, frame(p%new(k)%bslot))
      end if
    end do
    p%narray = 0
    do k = 1, nreduce
      s = re_sym(k)
      if (sy(s)%rank == 0) cycle
      if (p%narray == 0) p%arrays = temp(3 * WORD * MAXREDUCE)           ! descriptor, model for the copies, place
      p%narray = p%narray + 1
      p%model(k) = temp(desc_size(sy(s)%rank))
      p%slot(k) = temp(desc_size(sy(s)%rank))
      p%n = p%n + 1
      p%sym(p%n) = s
      p%value(p%n) = .false.
      p%old(p%n) = sy(s)
      p%new(p%n) = sy(s)
      associate (q => p%new(p%n))
        q%scope = curscope
        if (sy(s)%ashape) then
          q%dslot = p%slot(k)
        else if (has_desc(s)) then
          q%store = S_FRAME
          q%addr = p%slot(k)
          q%isdummy = .false.
        else
          q%store = S_BASED
          q%bslot = p%slot(k)
          q%addr = 0
          q%isdummy = .false.
        end if
      end associate
    end do
    ! --- number of iterations
    n = h%n
    t = raw(N_DIV, TY_INT, 8, raw(N_ADD, TY_INT, 8, raw(N_SUB, TY_INT, 8, long(h%b(n)), long(h%a(n))), long(h%st(n))), &
            long(h%st(n)))
    call gen_long(t)
    call clamp_eax()
    call store_word(EAX, frame(p%loop + 16))
    call store_word(EAX, frame(p%area + P_LAST))
    call store_const_word(frame(p%area + P_FIRST), 0)
    call store_const_word(frame(p%area + P_COPY), 0)
    least = p%weight
    if (h%n > 1) least = 10 * least
    least = max(2, min(5000 / max(1, least), 1000))
    call load_word(EAX, frame(p%loop + 16))
    call op_const_word(OP_CMP, least)
    call jcc(CC_L, alone)
    ! --- the description
    do k = 10, 15
      call move_high(k, p%area + P_REGS + 8 * (k - 10), .true.)
      call move_xmm(k, p%area + P_REGS + 48 + 16 * (k - 10), .true.)
    end do
    call mov(EAX, ESP)
    call store_word(EAX, frame(p%loop + 24))
    call mov(EAX, EBP)
    call store_word(EAX, frame(p%loop + 32))
    k = 16
    if (sc(owner(curscope))%proc > 0) k = 32 + 16 * pr(sc(owner(curscope))%proc)%nargs
    call lea(EAX, frame(k))
    call store_word(EAX, frame(p%loop + 40))
    call code_address(entry)
    call store_word(EAX, frame(p%loop + 48))
    call store_const_word(frame(p%loop + 72), p%area)
    call code_address(par_code)
    call store_word(EAX, frame(p%loop + 80))
    call data_align(8)
    how = ndata
    call data_int(nreduce)
    do k = 1, nreduce
      call data_int(re_op(k))
      call data_int(type_code(re_sym(k)) + 16 * sy(re_sym(k))%rank)
    end do
    i = 0
    do k = 1, nreduce
      if (sy(re_sym(k))%rank == 0) cycle
      call gen_desc(re_sym(k))
      call store_word(EAX, frame(p%arrays + i))
      call lea(EAX, frame(p%model(k)))
      call store_word(EAX, frame(p%arrays + i + WORD))
      i = i + 3 * WORD
    end do
    call store_const_word(frame(p%loop + 96), p%weight * merge(10, 1, h%n > 1))
    if (i > 0) then
      call lea(EAX, frame(p%arrays))
      call store_word(EAX, frame(p%loop + 88))
    end if
    do k = 1, nreduce
      if (sy(re_sym(k))%rank > 0) cycle
      call store_const_word(frame(p%values + 16 * (k - 1)), 0)
      call store_value(value_node(p, k), whole_node(re_sym(k)))
    end do
    call push_op(frame(merge(p%values, p%loop, nreduce > 0)))
    o%seg = SEG_DATA
    o%disp = how + 4
    if (nreduce == 0) o%disp = how
    call push_op(o)
    o%disp = how
    call push_op(o)
    call push_op(frame(p%loop + 80))
    call push_op(frame(p%loop))
    call calllab(par_start)
    call drop_arguments(5 * WORD)
    call load_word(EAX, frame(p%loop))     ! < 0: there is no room for copies of the frame
    call test_reg(EAX)
    call jcc(CC_L, alone)
    do k = 1, nreduce
      if (sy(re_sym(k))%rank == 0) call store_value(whole_node(re_sym(k)), value_node(p, k))
    end do
    call jmp(p%behind)
    ! --- the threads begin here
    par_active = .true.
    call setlabel(alone)
    call setlabel(entry)
    if (target_arm .or. target_bare) call e4(ior(ishft(-6, 24), int(z'1E0FF3')))              ! endbr64: a mark for m_code
    i = 0
    do k = 1, nreduce
      if (sy(re_sym(k))%rank == 0) cycle
      call place_copy(p, k, i)
      i = i + 3 * WORD
    end do
    do k = 1, p%n
      if (p%value(k)) then
        if (p%new(k)%store == p%old(k)%store .and. p%new(k)%addr == p%old(k)%addr) cycle
        t = temp(16)                       ! usually not needed: the variable may never get a value
        call store_value(leaf_node(N_TMP, p%old(k)%ty, p%old(k)%kd, 0, t), whole_node(p%sym(k)))
        sy(p%sym(k)) = p%new(k)
        call store_value(whole_node(p%sym(k)), leaf_node(N_TMP, p%old(k)%ty, p%old(k)%kd, 0, t))
      else
        sy(p%sym(k)) = p%new(k)
      end if
    end do
    if (nreduce > 0) then                  ! neutral values
      skip = newlabel()
      call load_word(EAX, frame(p%area + P_COPY))
      call test_reg(EAX)
      call jcc(CC_E, skip)
      do k = 1, nreduce
        if (sy(re_sym(k))%rank == 0) call store_value(whole_node(re_sym(k)), neutral_node(k))
      end do
      call setlabel(skip)
    end if
    lo = temp(WORD)
    hi = temp(WORD)
    call gen_long(raw(N_ADD, TY_INT, 8, long(h%a(n)), raw(N_MUL, TY_INT, 8, &
      leaf_node(N_TMP, TY_INT, 8, 0, p%area + P_FIRST), long(h%st(n)))))
    call store_word(EAX, frame(lo))
    call gen_long(raw(N_ADD, TY_INT, 8, long(h%a(n)), raw(N_MUL, TY_INT, 8, raw(N_SUB, TY_INT, 8, &
      leaf_node(N_TMP, TY_INT, 8, 0, p%area + P_LAST), mk_long(1_i8)), long(h%st(n)))))
    call store_word(EAX, frame(hi))
    h%a(n) = leaf_node(N_TMP, TY_INT, sy(h%idx(n))%kd, 0, lo)
    h%b(n) = leaf_node(N_TMP, TY_INT, sy(h%idx(n))%kd, 0, hi)
    if (h%mask /= 0) h%offset = p%area + P_FIRST
  end subroutine par_begin

  ! the array number k in reduce: the array itself, or the one of this part. at: offset in the list of the arrays
  subroutine place_copy(p, k, at)
    type(par_t), intent(in) :: p
    integer, intent(in) :: k, at
    integer :: s, i, l1, l2
    s = re_sym(k)
    l1 = newlabel()
    l2 = newlabel()
    call load_word(EAX, frame(p%area + P_COPY))
    call test_reg(EAX)
    call jcc(CC_NE, l1)
    if (has_desc(s)) then
      do i = 0, desc_size(sy(s)%rank) - WORD, WORD
        call load_word(EDX, desc_op(s, i))
        call store_word(EDX, frame(p%slot(k) + i))
      end do
    else
      call lea(EAX, base_op(s))
      call store_word(EAX, frame(p%slot(k)))
    end if
    call jmp(l2)
    call setlabel(l1)
    call load_word(EAX, frame(p%arrays + at + 2 * WORD))
    call load_op_word(OP_ADD, EAX, frame(p%area + P_VALUES))
    if (has_desc(s)) then
      do i = 0, desc_size(sy(s)%rank) - WORD, WORD
        call load_word(EDX, frame(p%model(k) + i))
        if (i <= WORD) call op_word(OP_ADD, EDX, EAX)
        call store_word(EDX, frame(p%slot(k) + i))
      end do
    else
      call store_word(EAX, frame(p%slot(k)))
    end if
    call setlabel(l2)
  end subroutine place_copy

  module subroutine par_end(p)             ! behind the loops
    type(par_t), intent(inout) :: p
    integer :: k, alone, i, t(100)
    par_active = .false.
    alone = newlabel()
    call load_word(EAX, frame(p%area + P_COPY))
    call test_reg(EAX)
    call jcc(CC_E, alone)
    do k = 1, nreduce                      ! the results of the part
      if (sy(re_sym(k))%rank > 0) cycle
      call store_const_word(frame(p%values + 16 * (k - 1)), 0)
      call store_value(value_node(p, k), whole_node(re_sym(k)))
      do i = 16 * (k - 1), 16 * (k - 1) + merge(8, 0, type_code(re_sym(k)) == 6), 8
        call load_word(EAX, frame(p%values + i))
        call load_word(ECX, frame(p%area + P_VALUES))
        call store_word(EAX, indirect(ECX, i))
      end do
    end do
    call lea(EAX, frame(p%area))
    call load_word(ECX, indirect(EAX, 0))
    call e2(int(z'FF'), int(z'E1'))        ! jmp rcx
    call setlabel(alone)
    do k = 1, p%n
      if (.not. p%value(k)) cycle
      if (p%new(k)%store == p%old(k)%store .and. p%new(k)%addr == p%old(k)%addr) cycle
      t(k) = temp(16)
      call store_value(leaf_node(N_TMP, p%old(k)%ty, p%old(k)%kd, 0, t(k)), whole_node(p%sym(k)))
    end do
    do k = 1, p%n
      sy(p%sym(k))%store = p%old(k)%store
      sy(p%sym(k))%addr = p%old(k)%addr
      sy(p%sym(k))%bslot = p%old(k)%bslot
      sy(p%sym(k))%dslot = p%old(k)%dslot
      sy(p%sym(k))%scope = p%old(k)%scope
      sy(p%sym(k))%isdummy = p%old(k)%isdummy
      sy(p%sym(k))%value = p%old(k)%value
      if (.not. p%value(k)) cycle
      if (p%new(k)%store == p%old(k)%store .and. p%new(k)%addr == p%old(k)%addr) cycle
      call store_value(whole_node(p%sym(k)), leaf_node(N_TMP, p%old(k)%ty, p%old(k)%kd, 0, t(k)))
    end do
    call setlabel(p%behind)
  end subroutine par_end

  integer function long(n)
    integer, intent(in) :: n
    long = convert(copy_node(n), TY_INT, 8)
  end function long

  integer function value_node(p, k) result(n)              ! place for the variable number k in reduce
    type(par_t), intent(in) :: p
    integer, intent(in) :: k
    n = leaf_node(N_TMP, sy(re_sym(k))%ty, sy(re_sym(k))%kd, 0, p%values + 16 * (k - 1))
  end function value_node

  integer function type_code(s)            ! see run_parallel
    integer, intent(in) :: s
    type_code = 1
    if (sy(s)%ty == TY_REAL) type_code = merge(4, 2, sy(s)%kd == 8)
    if (sy(s)%ty == TY_INT .and. sy(s)%kd == 8) type_code = 3
    if (sy(s)%ty == TY_CPX) type_code = merge(6, 5, sy(s)%kd == 8)
  end function type_code

  integer function neutral_node(k) result(n)
    integer, intent(in) :: k
    integer :: ty, kd
    integer(i8) :: v
    real(dp) :: x
    ty = sy(re_sym(k))%ty
    kd = sy(re_sym(k))%kd
    if (ty == TY_LOG) then
      n = mk(N_LCON, TY_LOG, 4)
      nd(n)%ival = merge(1, 0, re_op(k) == RE_AND .or. re_op(k) == RE_EQV)
    else if (ty == TY_CPX) then
      n = mk_cpx(mk_real(merge(1.0_dp, -0.0_dp, re_op(k) == RE_MUL), kd), &
                 mk_real(merge(0.0_dp, -0.0_dp, re_op(k) == RE_MUL), kd))
    else if (ty == TY_REAL) then
      x = -0.0_dp
      if (re_op(k) == RE_MUL) x = 1
      if (re_op(k) == RE_MAX) x = transfer(-4503599627370496_i8, x)          ! - infinity
      if (re_op(k) == RE_MIN) x = transfer(9218868437227405312_i8, x)
      n = mk(N_RCON, TY_REAL, kd)
      nd(n)%rval = x
    else
      v = 0
      if (re_op(k) == RE_MUL) v = 1
      if (re_op(k) == RE_IAND) v = -1
      if (re_op(k) == RE_MAX) v = merge(-huge(1_i8) - 1, -int(huge(1), kind=i8) - 1, kd == 8)
      if (re_op(k) == RE_MIN) v = merge(huge(1_i8), int(huge(1), kind=i8), kd == 8)
      n = mk_integer(v, kd)
    end if
  end function neutral_node

  subroutine code_address(l)               ! of a label in EAX
    integer, intent(in) :: l
    call e1(int(z'B8'))
    call addfix(ncode, FIX_CODE, l)
    call e4(0)
  end subroutine code_address

  module subroutine par_emit()             ! the code of rt/par64.asm, at the end of the program
    if (par_code == 0) return
    if (.not. label_wanted(par_code)) return
    call new_block()
    call setlabel(par_code)
    par_label = par_code
    if (target_bare) then
      call bytes(parb_hex, parb_size)
    else if (target_arm) then
      if (target_riscv) call bytes(parv_hex, parv_size)
      if (.not. target_riscv) call bytes(para_hex, para_size)
    else if (target_linux) then
      call bytes(parl_hex, parl_size)
    else
      call bytes(par_hex, par_size)
    end if
  contains
    subroutine bytes(hex, n)
      character(len=100), intent(in) :: hex(:)
      integer, intent(in) :: n
      integer :: i, k, a, b
      do i = 0, n - 1
        k = 2 * mod(i, 50) + 1
        a = index('0123456789ABCDEF', hex(i/50+1)(k:k)) - 1
        b = index('0123456789ABCDEF', hex(i/50+1)(k+1:k+1)) - 1
        call e1(16 * a + b)
      end do
    end subroutine bytes
  end subroutine par_emit
end submodule m_par
