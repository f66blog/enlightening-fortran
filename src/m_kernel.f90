! m_kernel - do concurrent for the GPU: the statements of the body, and the code of the CPU that starts the program.
! The tokens of the body are read twice: here for the GPU, afterwards as usual for the CPU. The decision is made at
! run time, see run_on_gpu in lib/f_gpu.f90
submodule (m_stmt) m_kernel
  use m_gpu
  use m_x86, only: fast
  use m_wgsl, only: to_wgsl
  use m_msl, only: to_msl
  use m_emit, only: target_mac
  implicit none
  integer, parameter :: MAXSUM = 8, PARTIAL_SUM = 256       ! sums of a loop, numbers of a partial sum
  type :: frame_t                          ! a loop inside of the body
    character(len=NAMELEN) :: name = ' '
    integer :: merge_at = 0, next = 0      ! labels for exit and cycle
  end type frame_t
  type(frame_t) :: around(50)
  integer :: naround = 0
  logical :: open = .true.                 ! can the next instruction be reached?
  integer :: in_if = 0                     ! depth of conditions
  integer :: around_us = 0                   ! and of loops that may have no iteration
  ! there was cycle or exit for a loop of the body, or cycle for the construct: what follows is not always executed
  logical :: left = .false., gone_on = .false.
  character(len=NAMELEN) :: construct = ' '
  integer :: construct_start = 0, construct_end = 0
  logical :: other_names = .false.         ! the variable that where changes can be reached under other names
  integer :: result_id = 0, result_type = 0                ! variable with the result of the present function

contains

  module subroutine gpu_construct(h, name, line, ncopy, first, from, done)
    type(header_t), intent(in) :: h
    character(len=*), intent(in) :: name
    integer, intent(in) :: line, ncopy, first(:), from(:)
    integer, intent(out) :: done
    integer :: begin, k, main, body, old, old_nodes, groups(3), inputs(3), slots, n
    logical :: private(MAXREDUCE), again
    integer, allocatable :: symbols(:), words(:)
    logical :: old_recording
    type(word_list) :: head
    character(len=80) :: message
    done = 0
    if (.not. opt_gpu .or. .not. x64 .or. opt_check .or. gpu_start == 0 .or. par_active) return
    if (sc(owner(curscope))%proc /= 0) then
      if (from_library(sc(owner(curscope))%proc)) return
    end if
    begin = ip
    old = nsym
    old_nodes = nnode
    old_recording = recording
    recording = .false.
    allocate(symbols(nscope))
    symbols = sc(1:nscope)%lastsym
    again = .false.
    do
      call translate()
      if (possible .or. .not. atomic_failed .or. again) exit
      again = .true.                       ! small arrays can be used in any way if every iteration has its own copy
      do k = 1, nreduce
        if (sy(re_sym(k))%rank > 0 .and. .not. may_be_private(re_sym(k))) again = .false.
      end do
      if (.not. again) exit
      ip = begin
      curscope = h%scope
      call forget_symbols(old, symbols)
      nnode = old_nodes
    end do
    if (possible) then
      done = newlabel()
      curscope = h%scope
      recording = old_recording
      call start_program(h, words, done)
    else if (.not. quiet) then
      if (reason_line == 0 .or. srcname_of(reason_line) == '(library)') reason_line = line
      if (index(reason, "' is ") > 0) then
        call note_at(reason_line, 'the CPU executes this construct, because ' // trim(reason))
      else
        call note_at(reason_line, 'the CPU executes this construct, because the GPU version does not support ' // trim(reason))
      end if
    end if
    ip = begin
    curscope = h%scope
    call forget_symbols(old, symbols)
    nnode = old_nodes
    recording = old_recording

  contains

  logical function may_be_private(s) result(r)
    integer, intent(in) :: s
    r = sy(s)%constshape .and. .not. (sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%assoc .or. sy(s)%optional)
    if (r) r = elements_of(s) >= 1 .and. elements_of(s) <= MAXFEW
  end function may_be_private

  subroutine translate()
    call start_kernel()
    head%n = 0
    if (nreduce > MAXREDUCE) call no('so many variables in reduce', line)
    slots = count(sy(re_sym(1:min(nreduce, MAXREDUCE)))%rank == 0)
    private = .true.
    do k = 1, min(nreduce, MAXREDUCE)
      associate (v => sy(re_sym(k)))
        if (v%rank == 0 .and. (v%alloc .or. v%pointer .or. v%assoc) .or. v%optional) &
          call no("'" // trim(v%name) // "' in reduce, which is " // trim(what_is(re_sym(k))), line)
        if (.not. possible_type(v%ty, v%kd)) &
          call no("the variable '" // trim(v%name) // "' in reduce of type " // trim(tyname(v%ty, v%kd)), line)
        if (v%rank == 0 .or. .not. possible) cycle
        ! many invocations that change a few places atomically wait for each other, above all if they are real
        private(k) = may_be_private(re_sym(k))
        if (private(k)) then
          n = elements_of(re_sym(k))
          if (n > 8 .and. v%ty /= TY_REAL .and. v%kd == 4 .and. .not. again) private(k) = .false.
          if (slots + n > MAXSLOT) private(k) = .false.
          if (private(k)) slots = slots + n
        end if
        if (.not. private(k) .and. v%kd == 8) call no("the array '" // trim(v%name) // &
          "' of type integer(8) in reduce, except for a small one of constant shape", line)
        if (.not. private(k)) then
          natomic = natomic + 1
          at_sym(natomic) = root_of(re_sym(k))
          at_op(natomic) = re_op(k)
        end if
      end associate
    end do
    if (h%n > 3) call no('more than three indices', line)
    do k = 1, h%n
      if (sy(h%idx(k))%kd /= 4 .or. nd(h%a(k))%kd /= 4 .or. nd(h%b(k))%kd /= 4) call no('an index of type integer(8)', line)
    end do
    if (inline_depth > 0) call no('internal error: translated in place', line)
    if (possible) then
      construct = name
      construct_start = begin
      naround = 0
      in_if = 0
      around_us = 0
      left = .false.
      gone_on = .false.
      open = .true.
      main = new_id()
      body = main
      if (slots > 0) body = new_id()
      nindex = h%n
      indices(1:nindex) = h%idx(1:nindex)
      if (slots > 0) call start_chunks()
      call put_indices(h)
      if (h%mask /= 0) call gpu_mask(h, ncopy, first)
      do k = 1, nreduce
        if (private(k)) call start_gpu_reduction(re_sym(k), re_op(k))
      end do
      do k = 1, ncopy                      ! local and local_init
        call start_local(first(k), from(k))
      end do
      if (h%mask /= 0) in_if = 1
      if (possible) call gpu_block()
      if (possible .and. block_end() /= 'enddo') call no('this statement', tk_line(ip))
      if (open) call put(CODE, 253, [integer ::])
      call put_head(head, 54, [yt_void, body, 0, yt_main])
      call finish_function(head)
    end if
    k = 0
    do while (possible .and. k < nfun)
      k = k + 1
      call gpu_function(k)
    end do
    if (possible) then
      if (recursive_calls()) call no('recursive functions', line)
    end if
    if (possible) call check_outer(line)
    if (possible) call check_whole(line)
    if (possible) call check_calls_in_loops()
    if (possible .and. h%mask /= 0) call check_mask(line)
    if (possible) then
      groups = [64, 1, 1]
      if (h%n == 2) groups = [8, 8, 1]
      if (h%n == 3) groups = [4, 4, 4]
      if (nred > 0) then
        call reduce_group(main, body, groups(1), head, inputs)
        call finish_function(head)
      end if
      call finish_kernel(main, groups, inputs(1:merge(3, 0, nred > 0)), words)
      if (target_wasm) then
        call to_wgsl(words, message)
        if (message /= ' ') call no('internal error: ' // trim(message), line)
      end if
      if (target_mac) then
        call to_msl(words, message, fast)
        if (message /= ' ') call no('internal error: ' // trim(message), line)
      end if
      if (possible .and. .not. quiet) call note_at(line, 'this construct can run on the GPU')
    end if
  end subroutine translate
  end subroutine gpu_construct

  subroutine put_head(head, op, list)
    type(word_list), intent(inout) :: head
    integer, intent(in) :: op, list(:)
    integer, allocatable :: t(:)
    integer :: n
    n = head%n
    allocate(t(n + size(list) + 1))
    if (n > 0) t(1:n) = head%w(1:n)
    t(n+1) = ior(ishft(size(list) + 1, 16), op)
    t(n+2:) = list
    head%n = size(t)
    call move_alloc(t, head%w)
  end subroutine put_head

  ! ---------------------------------------------------------------- start of an iteration
  subroutine put_indices(h)
    type(header_t), intent(in) :: h
    integer :: v, i, d, c, yes, out, k, p
    v = new_id()
    call put(CODE, 61, [yt_uint3, v, v_input])
    do d = 1, h%n
      i = new_id()
      call put(CODE, 81, [yt_uint, i, v, d - 1])
      i = op1(124, yt_int, i)
      if (d == h%n) then                   ! long programs are divided
        p = op2(65, p_push_int, v_push, int_const(0))
        i = op2(128, yt_int, i, op1(61, yt_int, p))
      end if
      if (d == 1 .and. v_chunk /= 0) then
        p = load(TY_INT, v_chunk)
        i = op2(128, yt_int, i, p)
      end if
      c = op2(175, yt_bool, i, parameter_value(d - 1))
      yes = new_id()
      out = new_id()
      call selection(out)                  ! beyond the last one
      call branch_if(c, yes, out)
      call label(yes)
      call put(CODE, 253, [integer ::])
      call label(out)
      if (nd(h%st(d))%op == N_ICON) then
        if (nd(h%st(d))%ival /= 1) i = op2(132, yt_int, i, int_const(nd(h%st(d))%ival))
      else
        i = op2(132, yt_int, i, value(h%st(d)))
      end if
      p = i
      i = op2(128, yt_int, i, value(h%a(d)))
      k = add_name(h%idx(d), i, .true.)
      if (nd(h%a(d))%op /= N_ICON .or. nd(h%st(d))%op /= N_ICON) cycle
      if (nd(h%st(d))%ival /= 1 .or. abs(nd(h%a(d))%ival) > 100000) cycle
      nam(k)%zero = p
      nam(k)%first = nd(h%a(d))%ival
    end do
  end subroutine put_indices

  subroutine gpu_mask(h, ncopy, first)
    type(header_t), intent(in) :: h
    integer, intent(in) :: ncopy, first(:)
    integer :: i, n, c, yes, out, save_ip, none
    save_ip = ip
    none = none_scope
    none_scope = 0
    do i = 1, ncopy                        ! the mask means the variables outside
      sy(first(i))%name(1:1) = achar(ieor(iachar(sy(first(i))%name(1:1)), 64))
    end do
    n = mask_expression(h)
    do i = 1, ncopy
      sy(first(i))%name(1:1) = achar(ieor(iachar(sy(first(i))%name(1:1)), 64))
    end do
    none_scope = none
    ip = save_ip
    in_mask = .true.
    c = value(n)
    in_mask = .false.
    if (.not. possible) return
    yes = new_id()
    out = new_id()
    call selection(out)
    call branch_if(c, out, yes)
    call label(yes)
    call put(CODE, 253, [integer ::])
    call label(out)
  end subroutine gpu_mask

  subroutine start_local(s, from)
    integer, intent(in) :: s, from
    integer :: k, n, v(MAXWORDS), old(MAXWORDS)
    if (from == 0) then
      k = declare_local(s)
      return
    end if
    n = whole_node(from)
    if (sy(from)%ty == TY_DER) then
      if (sy(from)%rank > 0 .or. sy(from)%poly) call no("the variable '" // trim(sy(from)%name) // "' in local_init", tk_line(ip))
      if (possible) call object_words(n, td(sy(from)%kd)%size / 4, v)
      k = declare_local(s)
      old = 0
      if (possible) call store_words(whole_node(s), td(sy(from)%kd)%size / 4, v, old)
    else if (sy(from)%rank == 0) then
      if (.not. same_for_all(n)) call no("the variable '" // trim(sy(from)%name) // "' in local_init", tk_line(ip))
      if (possible) n = value(n)
      k = declare_local(s)
      if (possible) call put_store(nam(k)%id, n)
    else
      k = declare_local(s)
      if (possible) call array_assignment(whole_node(s), n)
    end if
  end subroutine start_local

  ! ---------------------------------------------------------------- statements
  recursive subroutine gpu_block()
    do while (possible .and. block_end() == ' ')
      call gpu_statement()
    end do
  end subroutine gpu_block

  recursive subroutine gpu_statement()
    character(len=NAMELEN) :: name
    integer :: line
    call reserve()
    line = tk_line(ip)
    if (.not. open) then                   ! behind exit, cycle, return
      call label(new_id())
      open = .true.
    end if
    name = ' '
    if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == ':') then
      name = get_name()
      ip = ip + 1
    end if
    if (is_assignment()) then
      call gpu_assignment()
      call gpu_eos()
    else if (is_name('if') .and. tk_text(ip+1) == '(') then
      call gpu_if(name, line)
    else if (is_name('do') .or. is_name('dowhile')) then
      call gpu_do(name, line)
    else if (is_name('block') .and. tk_type(ip+1) == T_EOS) then
      call gpu_block_construct(name, line)
    else if ((is_name('select') .and. tk_text(ip+1) == 'case') .or. is_name('selectcase')) then
      call gpu_select(name, line)
    else if (is_name('where') .and. tk_text(ip+1) == '(') then
      call gpu_where(name, line)
      if (tk_type(ip-1) /= T_EOS) call gpu_eos()           ! the one-line form
    else
      call gpu_action()
      call gpu_eos()
    end if
  end subroutine gpu_statement

  subroutine gpu_eos()
    if (possible) call expect_eos()
  end subroutine gpu_eos

  recursive subroutine gpu_action()        ! statements that may follow a one-line if
    character(len=NAMELEN) :: nm
    integer :: k, line
    line = tk_line(ip)
    if (is_assignment()) then
      call gpu_assignment()
      return
    end if
    nm = ' '
    if (tk_type(ip) == T_NAME) nm = tk_text(ip)
    if (nm == 'where' .and. tk_text(ip+1) == '(') then
      call gpu_where(' ', line)
      return
    end if
    select case (nm)
    case ('exit', 'cycle')
      ip = ip + 1
      k = naround
      if (tk_type(ip) == T_NAME) then
        do k = naround, 1, -1
          if (around(k)%name == tk_text(ip)) exit
        end do
        if (k == 0 .and. .not. (tk_text(ip) == construct .and. this_fun == 0)) then
          call no("'" // trim(nm) // "' for this construct", line)
          return
        end if
        ip = ip + 1
      end if
      if (k == 0) then                     ! the next iteration of do concurrent itself
        if (nm == 'exit' .or. this_fun /= 0) call no("this '" // trim(nm) // "'", line)
        gone_on = .true.
        call put(CODE, 253, [integer ::])
      else if (k < naround) then
        call no("'" // trim(nm) // "' for an outer loop", line)
      else
        left = .true.
        call branch(merge(around(k)%merge_at, around(k)%next, nm == 'exit'))
      end if
      open = .false.
    case ('return')
      ip = ip + 1
      if (this_fun == 0) call no("'return'", line)
      call leave_function()
      open = .false.
    case ('continue')
      ip = ip + 1
    case ('error', 'stop', 'errorstop')
      call no("'stop' or 'error stop'", line)
    case ('call')
      call gpu_call()
    case ('print', 'write', 'read')
      call no('input and output', line)
    case default
      if (has_operator('=>')) nm = '=>'
      call no("the statement '" // trim(nm) // "'", line)
    end select
  end subroutine gpu_action

  subroutine leave_function()
    integer :: v
    if (result_id == 0) then
      call put(CODE, 253, [integer ::])
      return
    end if
    v = op1(61, result_type, result_id)
    call put(CODE, 254, [v])
  end subroutine leave_function

  recursive subroutine gpu_assignment()
    integer :: l, r, v
    logical :: seen(3), moves
    l = assigned_variable()
    call expect('=')
    r = expr()
    if (nd(l)%rank == 0 .and. nd(r)%rank > 0) return       ! an error, reported later
    if (nd(l)%ty == TY_DER .or. nd(r)%ty == TY_DER) then
      call gpu_object_assignment(l, r)
      return
    end if
    call check_type(l, 'a variable')
    if (.not. possible) return
    if (nd(l)%ty == TY_LOG .neqv. nd(r)%ty == TY_LOG) call no('this assignment', nd(l)%line)
    if (nd(l)%ty /= TY_LOG .and. .not. numeric(nd(r)%ty)) call no('this assignment', nd(l)%line)
    if (.not. possible) return
    if (nd(l)%ty /= TY_LOG) r = convert(r, nd(l)%ty, nd(l)%kd)
    v = atomic_number(l)
    if (v > 0) then
      call atomic_update(l, r, v)
      return
    end if
    if (nd(l)%rank > 0) then
      call array_assignment(l, r)
      return
    end if
    v = value(r)
    if (.not. possible) return
    seen = .false.
    moves = .false.
    call look_for_indices(r, .false., seen, moves)
    if (naround > 0 .and. .not. target_wasm) then
      if (adds_up(l, r)) v = op2(198, yt_int, v, op2c(194, yt_int, parameter_value(0), 31))
    end if
    call assign_scalar(l, v, moves .or. any(seen))
  end subroutine gpu_assignment

  ! Is this v = v + something in a loop, with integers? NVIDIA's compiler for GPUs (GB10, Linux, Vulkan 1.4.312) looks for a
  ! formula that replaces such a loop, and stops the program (SIGTRAP) if something is a variable whose step it does not
  ! know. v is combined with the sign of the number of iterations, which is always 0; but the driver cannot know that
  logical function adds_up(l, r)
    integer, intent(in) :: l, r
    adds_up = .false.
    if (nd(l)%op /= N_VAR .or. nd(l)%bind /= 0 .or. nd(l)%ty /= TY_INT .or. nd(l)%kd /= 4) return
    if (nd(r)%op /= N_ADD .and. nd(r)%op /= N_SUB) return
    if (nd(nd(r)%a)%op == N_ICON .or. nd(nd(r)%b)%op == N_ICON) then    ! i = i + 1
      if (is_it(nd(r)%a) .or. is_it(nd(r)%b)) return
    end if
    adds_up = has_it(r)
  contains
    logical function is_it(n)
      integer, intent(in) :: n
      is_it = nd(n)%op == N_VAR .and. nd(n)%bind == 0 .and. nd(n)%sym == nd(l)%sym
    end function is_it

    recursive logical function has_it(n) result(h)
      integer, intent(in) :: n
      select case (nd(n)%op)
      case (N_ADD, N_SUB, N_MUL)
        h = has_it(nd(n)%a)
        if (.not. h) h = has_it(nd(n)%b)
      case (N_NEG)
        h = has_it(nd(n)%a)
      case default
        h = is_it(n)
      end select
    end function has_it
  end function adds_up

  ! ---------------------------------------------------------------- where
  ! The construct is read into a list first. If its masks and assignments use only the same elements of the variables that
  ! it changes, one loop is enough for everything: "if" and "else" for every element. Otherwise the masks are kept in
  ! arrays, which need a constant size
  subroutine gpu_where(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer, parameter :: MANY = 60, W_WHERE = 1, W_ELSE = 2, W_END = 3, W_ASSIGN = 4
    integer :: n, what(MANY), l(MANY), r(MANY), ext(MAXRANK), e(MAXRANK), marks(MAXRANK), i, k, total, links, at, rank
    logical :: few, together
    type(loops_t) :: loops
    n = 0
    call read_where(name, line)
    if (.not. possible) return
    in_if = in_if + 1
    ! --- the shape
    rank = nd(r(1))%rank
    few = .true.
    total = 1
    do k = 1, rank
      ext(k) = 0
      do i = 1, n
        at = r(i)
        if (what(i) == W_ASSIGN) at = l(i)
        if (at == 0 .or. ext(k) /= 0) cycle
        if (const_ext(at, k) >= 0) ext(k) = mk_int(const_ext(at, k))
      end do
      do i = 1, n
        at = r(i)
        if (what(i) == W_ASSIGN) at = l(i)
        if (at == 0 .or. ext(k) /= 0) cycle
        ext(k) = variable_extent(at, k)
      end do
      if (ext(k) == 0) then
        call no('a where construct with an unknown shape', line)
        return
      end if
      if (nd(ext(k))%op /= N_ICON) few = .false.
      if (few) total = min(total * min(nd(ext(k))%ival, 2000), 2000)
    end do
    ext(rank+1:) = 0
    do i = 1, n
      if (what(i) == W_ASSIGN) call check_place(l(i))
    end do
    if (.not. possible) return
    ! --- one loop or several?
    marks = 0
    do k = 1, rank
      marks(k) = mk(G_VALUE, TY_INT, 4)
      nd(marks(k))%ival = -k
    end do
    together = .true.
    nmemo = 0
    do i = 1, n
      if (what(i) /= W_ASSIGN) cycle
      do k = 1, n
        if (together .and. r(k) /= 0) together = same_elements_only(l(i), r(k), .false.)
        if (together .and. what(k) == W_ASSIGN) together = same_elements_only(l(i), l(k), k == i)
      end do
      if (.not. possible) return
      if (.not. together) then
        if (.not. few .or. total > MAXTEMP) then
          call no("a large where construct that uses other elements of '" // trim(sy(nd(outermost(l(i)))%sym)%name) // &
                  "', which it changes", nd(l(i))%line)
          return
        end if
        exit
      end if
    end do
    if (.not. together) then
      call masks_in_arrays()
    else
      links = nlink
      memo = .true.
      do i = 1, n                          ! everything that is the same for all elements
        if (r(i) /= 0) r(i) = settle(r(i))
        if (what(i) == W_ASSIGN) l(i) = settle(l(i))
      end do
      memo = .false.
      if (.not. possible) return
      if (few .and. total * n <= 24) then
        e = 0
        do k = 1, rank
          e(k) = mk_int(0)
        end do
        do i = 1, total
          at = 1
          if (possible) call one_element(at)
          call next_element(e, ext)
        end do
      else
        call open_loops(rank, ext, e, loops)
        at = 1
        if (possible) call one_element(at)
        call close_loops(loops)
      end if
      do i = 1, n
        if (what(i) == W_ASSIGN .and. possible .and. nlink > links) call assigned_with_calls(l(i))
      end do
    end if
    in_if = in_if - 1

  contains

    subroutine add(kind, a, b)
      integer, intent(in) :: kind, a, b
      if (n == MANY) then
        call no('such a long where construct', line)
        return
      end if
      n = n + 1
      what(n) = kind
      l(n) = a
      r(n) = b
    end subroutine add

    recursive subroutine read_where(name, line)
      character(len=*), intent(in) :: name
      integer, intent(in) :: line
      character(len=NAMELEN) :: e, inner
      integer :: start
      ip = ip + 1
      call add(W_WHERE, 0, mask_expr())
      if (.not. possible) return
      if (tk_type(ip) /= T_EOS) then
        call read_assignment()
        call add(W_END, 0, 0)
        return
      end if
      call expect_eos()
      do
        do while (block_end() == ' ')
          call reserve()
          if (is_assignment()) then
            call read_assignment()
          else
            start = tk_line(ip)
            inner = ' '
            if (tk_type(ip) == T_NAME .and. tk_text(ip+1) == ':') then
              inner = get_name()
              ip = ip + 1
            end if
            if (.not. is_name('where')) call fail('only array assignments and where are allowed inside where')
            call read_where(inner, start)
            if (.not. possible) return
            if (tk_type(ip-1) == T_EOS) cycle              ! behind end where
          end if
          if (.not. possible) return
          call expect_eos()
        end do
        e = block_end()
        if (e /= 'elsewhere') exit
        if (tk_text(ip) == 'else') ip = ip + 1
        ip = ip + 1
        if (is_op('(')) then
          call add(W_ELSE, 0, mask_expr())
        else
          call add(W_ELSE, 0, 0)
        end if
        if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
        call expect_eos()
      end do
      call end_construct('where', name, line)
      call add(W_END, 0, 0)
    end subroutine read_where

    subroutine read_assignment()
      integer :: a, b
      a = assigned_variable()
      call expect('=')
      b = expr()
      if (nd(a)%ty == TY_DER .or. nd(b)%ty == TY_DER) call no('an assignment of objects in where', nd(a)%line)
      if (.not. possible) return
      call check_type(a, 'a variable')
      if (.not. possible) return
      if (nd(a)%ty == TY_LOG .neqv. nd(b)%ty == TY_LOG) call no('this assignment', nd(a)%line)
      if (nd(a)%ty /= TY_LOG .and. .not. numeric(nd(b)%ty)) call no('this assignment', nd(a)%line)
      if (nd(a)%rank /= nd(r(1))%rank) call no('this assignment', nd(a)%line)
      if (.not. possible) return
      if (nd(a)%ty /= TY_LOG) b = convert(b, nd(a)%ty, nd(a)%kd)
      call add(W_ASSIGN, a, b)
    end subroutine read_assignment

    ! may the expression x be calculated element by element between assignments to other elements of l?
    logical function same_elements_only(l, x, only_place) result(good)
      integer, intent(in) :: l, x
      logical, intent(in) :: only_place    ! only the subscripts of x
      integer :: a, b
      other_names = may_overlap(nd(outermost(l))%sym)
      good = .not. calculated_before(x, root_of(nd(outermost(l))%sym), only_place)
      if (.not. good) return
      a = element_of(l, marks)
      b = element_of(x, marks)
      if (.not. possible) return
      nshift = 0
      overlaps = 0
      if (only_place) then
        do
          b = base_element(b)
          call find_shifts(a, nd(b)%a)
          if (nd(b)%bind == 0) exit
          b = nd(b)%bind
        end do
      else
        call find_shifts(a, b)
      end if
      good = overlaps == 0 .and. nshift == 0
    end function same_elements_only

    subroutine if_mask(c, yes, otherwise, out)
      integer, intent(in) :: c
      integer, intent(out) :: yes, otherwise, out
      yes = new_id()
      otherwise = new_id()
      out = new_id()
      call selection(out)
      call branch_if(c, yes, otherwise)
      call label(yes)
    end subroutine if_mask

    recursive subroutine one_element(at)   ! where at the place at for the element e; at is behind its end afterwards
      integer, intent(inout) :: at
      integer :: v, yes, otherwise, out
      v = value(element_of(r(at), e))
      if (.not. possible) return
      call if_mask(v, yes, otherwise, out)
      at = at + 1
      call statements(at)
      if (.not. possible) return
      call branch(out)
      call label(otherwise)
      if (what(at) == W_ELSE) then
        if (r(at) /= 0) then
          call one_element(at)             ! like another where up to the same end
        else
          at = at + 1
          call statements(at)
          at = at + 1
        end if
      else
        at = at + 1
      end if
      if (.not. possible) return
      call branch(out)
      call label(out)
    end subroutine one_element

    recursive subroutine statements(at)
      integer, intent(inout) :: at
      integer :: v
      do while (possible)
        select case (what(at))
        case (W_WHERE)
          call one_element(at)
        case (W_ASSIGN)
          v = value(element_of(r(at), e))
          if (possible) call store_element(element_of(l(at), e), v)
          at = at + 1
        case default
          exit
        end select
      end do
    end subroutine statements

    subroutine masks_in_arrays()
      integer :: at
      at = 1
      call whole_where(at, 0)
    end subroutine masks_in_arrays

    integer function place(array) result(p)                ! of the element e of a mask
      integer, intent(in) :: array
      integer :: k
      p = nd(e(rank))%ival
      do k = rank - 1, 1, -1
        p = op2c(132, yt_int, p, nd(ext(k))%ival)
        p = op2(128, yt_int, p, nd(e(k))%ival)
      end do
      p = element_pointer(array, TY_LOG, p)
    end function place

    recursive subroutine whole_where(at, outer)            ! outer: the mask around it or 0
      integer, intent(inout) :: at
      integer, intent(in) :: outer
      integer :: mask, remains, c, d, p, q, x, y, yes, otherwise, out, links
      mask = local_array(TY_LOG, max(total, 1))
      remains = local_array(TY_LOG, max(total, 1))
      x = settle(r(at))
      if (.not. possible) return
      call open_loops(rank, ext, e, loops)
      c = value(element_of(x, e))
      if (.not. possible) return
      d = op1(168, yt_bool, c)
      if (outer /= 0) then
        p = place(outer)
        q = load(TY_LOG, p)
        c = op2(167, yt_bool, c, q)
        d = op2(167, yt_bool, d, q)
      end if
      p = place(mask)
      call put_store(p, c)
      p = place(remains)
      call put_store(p, d)
      call close_loops(loops)
      at = at + 1
      do while (possible)
        select case (what(at))
        case (W_WHERE)
          call whole_where(at, mask)
        case (W_ASSIGN)
          x = settle(r(at))
          y = settle(l(at))
          if (.not. possible) return
          links = nlink
          nshift = 0
          overlaps = 0
          call find_shifts(element_of(y, marks), element_of(x, marks))
          if (overlaps /= 0 .or. nshift > 0 .or. .not. same_elements_only(y, y, .true.)) then
            call no('this assignment in where', nd(y)%line)
            return
          end if
          call open_loops(rank, ext, e, loops)
          p = place(mask)
          c = load(TY_LOG, p)
          call if_mask(c, yes, otherwise, out)
          c = value(element_of(x, e))
          if (possible) call store_element(element_of(y, e), c)
          call branch(out)
          call label(otherwise)
          call branch(out)
          call label(out)
          call close_loops(loops)
          if (nlink > links .and. possible) call assigned_with_calls(y)
          at = at + 1
        case (W_ELSE)
          if (r(at) == 0) then
            mask = remains
          else
            x = settle(r(at))
            if (.not. possible) return
            call open_loops(rank, ext, e, loops)
            c = value(element_of(x, e))
            if (.not. possible) return
            p = place(remains)
            d = load(TY_LOG, p)
            q = op1(168, yt_bool, c)
            q = op2(167, yt_bool, q, d)
            c = op2(167, yt_bool, c, d)
            call put_store(p, q)
            p = place(mask)
            call put_store(p, c)
            call close_loops(loops)
          end if
          at = at + 1
        case default
          at = at + 1
          exit
        end select
      end do
    end subroutine whole_where
  end subroutine gpu_where

  ! does a part of n that settle calculates, before the loops, use the variable s?
  recursive logical function calculated_before(n, s, only_place) result(r)
    integer, intent(in) :: n, s
    logical, intent(in) :: only_place
    integer :: i, b, next
    logical :: whole
    r = .false.
    if (n == 0) return
    whole = nd(n)%rank == 0 .and. nd(n)%op /= N_TRIP
    if (nd(n)%op == N_CALL) whole = whole .or. .not. pr(sy(nd(n)%sym)%proc)%elemental
    if (whole .and. .not. only_place) then
      next = nd(n)%next
      nd(n)%next = 0
      r = mentions(n, s)
      if (.not. r) r = same_memory(n)
      nd(n)%next = next
      return
    end if
    b = n
    do                                     ! n and, if it is a component of an array section, the subscripts of this section
      i = nd(b)%a
      do while (i /= 0 .and. .not. r)
        if (nd(b)%op == N_COMP) then
          r = calculated_before(i, s, only_place)
        else
          r = calculated_before(i, s, .false.)
        end if
        i = nd(i)%next
      end do
      if (.not. r) r = calculated_before(nd(b)%b, s, .false.)
      if (nd(b)%op == N_TRIP .and. .not. r) r = calculated_before(nd(b)%c, s, .false.)
      if (r .or. nd(b)%bind == 0) exit
      b = base_element(nd(b)%bind)
    end do
  end function calculated_before

  ! does n use an array that may be the same memory as the changed one?
  recursive logical function same_memory(n) result(r)
    integer, intent(in) :: n
    integer :: i
    r = .false.
    if (n == 0) return
    if (nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM .or. nd(n)%op == N_SECT) r = other_names .and. may_overlap(nd(n)%sym)
    i = nd(n)%a
    do while (i /= 0 .and. .not. r)
      r = same_memory(i)
      i = nd(i)%next
    end do
    if (.not. r) r = same_memory(nd(n)%b)
    if (.not. r .and. nd(n)%op == N_TRIP) r = same_memory(nd(n)%c)
    if (.not. r) r = same_memory(nd(n)%bind)
  end function same_memory

  subroutine assign_scalar(l, v, varies)   ! varies: may the value be different for different iterations?
    integer, intent(in) :: l, v
    logical, intent(in) :: varies
    integer :: k
    if (nd(l)%op == N_VAR .and. nd(l)%bind == 0 .and. .not. in_local_object(l)) then
      k = find_name(nd(l)%sym)
      if (k == 0) k = outer_variable(nd(l)%sym, nd(l)%line)
      if (.not. possible) return
      if (nam(k)%value) then
        call no('this assignment', nd(l)%line)
        return
      end if
      call put_store(nam(k)%id, v)
      nam(k)%varies = nam(k)%varies .or. varies
    else
      call store_element(l, v)
    end if
    call cost(1)
  end subroutine assign_scalar

  subroutine gpu_object_assignment(l, r)   ! of a derived type
    integer, intent(in) :: l, r
    integer :: v(MAXWORDS), old(MAXWORDS), w
    if (nd(l)%ty /= nd(r)%ty .or. nd(l)%kd /= nd(r)%kd .or. have_assign .or. nd(l)%rank > 0) then
      call no('this assignment', nd(l)%line)
      return
    end if
    if (polymorphic(l) .or. polymorphic(r)) then
      call no('an assignment with class', nd(l)%line)
      return
    end if
    w = td(nd(l)%kd)%size / 4
    call object_words(r, w, v)
    if (.not. possible) return
    if (nd(l)%op == N_VAR .and. nd(l)%bind == 0 .and. .not. in_local_object(l)) then
      call no("the change of '" // trim(sy(nd(l)%sym)%name) // "', which is declared outside; use local or block", &
              nd(l)%line)
      return
    end if
    old = 0
    call store_words(l, w, v, old)
    call cost(w)
  end subroutine gpu_object_assignment

  logical function polymorphic(n)
    integer, intent(in) :: n
    polymorphic = .false.
    if (nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM) polymorphic = sy(nd(n)%sym)%poly
  end function polymorphic

  ! ---------------------------------------------------------------- subroutines
  ! Arguments that are changed are copied to a variable, whose address is given to the subroutine, and copied back
  recursive subroutine gpu_call()
    integer :: s, p, first, i, k, a, line, w, d, m, x, places(MAXWORDS), v(MAXWORDS), e(MAXRANK), ext(MAXRANK)
    integer :: args(MAXARG), var(MAXARG), actual(MAXARG), before(MAXARG), old(MAXWORDS)
    character(len=NAMELEN) :: nm
    line = tk_line(ip)
    nm = tk_text(ip+1)
    s = 0
    if (tk_type(ip+1) == T_NAME) s = lookup(nm)
    if (s /= 0) then
      if (sy(s)%cls /= C_VAR .and. sy(s)%cls /= C_PROC .and. generic_of(s) == 0) s = 0
    end if
    if (s == 0) then
      call no("the call of '" // trim(nm) // "'", line)
      return
    end if
    for_kernel = .true.
    called = 0
    call action()
    for_kernel = .false.
    s = called
    first = called_args
    if (s == 0) call no("the call of '" // trim(nm) // "'", line)
    if (.not. possible) return
    p = sy(s)%proc
    if (is_indirect(s) .or. sy(s)%vslot >= 0) then
      call no("the procedure '" // trim(sy(s)%name) // "' is only known at run time", line)
      return
    end if
    if (pr(p)%impl > 0) p = pr(p)%impl
    if (pr(p)%external .or. pr(p)%hostproc > 0 .or. from_library(p) .or. elemental_arrays(s, first)) then
      call no("the call of '" // trim(pr(p)%name) // "'", line)
      return
    end if
    a = first
    do i = 1, pr(p)%nargs
      k = pr(p)%arg(i)
      if (.not. passable(k)) then
        call no("the argument '" // trim(sy(k)%name) // "' of '" // trim(pr(p)%name) // &
                "' is neither a scalar of kind 4 nor a small array or object of constant size", line)
        return
      end if
      actual(i) = a
      var(i) = 0
      if (sy(k)%intent == 1) then
        args(i) = argument_value(a, k)
      else
        if (sy(k)%ty == TY_DER .and. nd(a)%kd /= sy(k)%kd .and. sy(k)%intent == 2) &
          call no('an intent(out) argument of an extended type', line)
        x = 0
        if (sy(k)%intent /= 2 .and. possible) x = argument_value(a, k)
        if (.not. possible) return
        var(i) = new_id()
        call put(VARS, 59, [symbol_pointer(k), var(i), SC_FUNCTION])
        if (x /= 0) call put_store(var(i), x)
        before(i) = x
        args(i) = var(i)
        if (sy(k)%rank == 0) then          ! the place is found before the call
          if (nd(base_element(a))%op == N_ELEM) call check_place(a)
          x = settle_place(a)
          nd(x)%next = 0
          actual(i) = x
        else
          if (nd(a)%rank /= sy(k)%rank) call no("an argument of another rank for '" // trim(sy(k)%name) // "'", line)
          do d = 1, nd(a)%rank
            m = const_ext(a, d)
            if ((m >= 0 .or. d < nd(a)%rank) .and. m /= sy(k)%ext(d)) &
              call no("an argument of another shape for '" // trim(sy(k)%name) // "'", line)
          end do
          if (nd(a)%op /= N_VAR .and. nd(a)%op /= N_SECT .and. nd(a)%op /= N_COMP) call no('this argument', line)
          if (possible) call check_place(a)
          if (.not. possible) return
          x = settle(a)
          actual(i) = x
        end if
      end if
      if (.not. possible) return
      a = nd(a)%next
    end do
    k = function_number(p)
    if (.not. possible) return
    call put(CODE, 57, [yt_void, new_id(), fu_id(k), args(1:pr(p)%nargs)])
    call cost(40)
    do i = 1, pr(p)%nargs                  ! back
      if (var(i) == 0 .or. .not. possible) cycle
      k = pr(p)%arg(i)
      a = actual(i)
      if (sy(k)%ty == TY_DER) then
        w = td(sy(k)%kd)%size / 4
        x = op1(61, symbol_type(k), var(i))
        do d = 1, w
          v(d) = new_id()
          call put(CODE, 81, [yt_int, v(d), x, d - 1])
          old(d) = 0
          if (before(i) == 0) cycle
          old(d) = new_id()
          call put(CODE, 81, [yt_int, old(d), before(i), d - 1])
        end do
        if (nd(a)%op == N_VAR .and. nd(a)%bind == 0 .and. .not. in_local_object(a)) then
          call no("the change of '" // trim(sy(nd(a)%sym)%name) // "', which is declared outside; use local or block", line)
        else
          call store_words(a, w, v, old)
        end if
      else if (sy(k)%rank == 0) then
        call assign_scalar(a, load(symbol_kind(k), var(i)), .true.)
      else
        x = op1(61, symbol_type(k), var(i))
        e = 0
        ext = 0
        do d = 1, sy(k)%rank
          ext(d) = mk_int(sy(k)%ext(d))
          e(d) = mk_int(0)
        end do
        w = elements_of(k)
        do d = 1, w
          places(d) = element_of(a, e)
          call next_element(e, ext)
        end do
        do d = 1, w
          m = new_id()
          call put(CODE, 81, [type_of(symbol_kind(k)), m, x, d - 1])
          if (.not. possible) return
          if (before(i) == 0 .or. find_name(nd(places(d))%sym) /= 0) then
            call store_element(places(d), m)
          else if (sy(k)%kd == 8) then
            call split(m, v(1), v(2))
            m = new_id()
            call put(CODE, 81, [yt_long, m, before(i), d - 1])
            call split(m, old(1), old(2))
            call store_words(places(d), 2, v, old)
          else
            v(1) = as_word(m, sy(k)%ty)
            m = new_id()
            call put(CODE, 81, [type_of(sy(k)%ty), m, before(i), d - 1])
            old(1) = as_word(m, sy(k)%ty)
            call store_words(places(d), 1, v, old)
          end if
        end do
      end if
    end do
  end subroutine gpu_call

  ! A variable of the program gets a value: every iteration has its own copy, which is lost at the end. This is what
  ! the standard says if several iterations change it. If it is only one, its value would have to be kept
  integer function outer_variable(s, line) result(k)
    integer, intent(in) :: s, line
    integer :: i, t, save_ip
    k = 0
    if (sy(s)%isclone .or. sy(s)%ty == TY_DER) then
      call no("the change of the component '" // trim(sy(s)%name) // "'", line)
      return
    end if
    if (sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%optional .or. sy(s)%rank > 0) then
      call no("the change of '" // trim(sy(s)%name) // "', which is " // trim(what_is(s)), line)
      return
    end if
    do i = 1, nscalar
      if (nd(sc_node(i))%op == N_VAR) then
        if (nd(sc_node(i))%sym == s) then
          call no("'" // trim(sy(s)%name) // "', which is used before it gets a value; use local or reduce", line)
          return
        end if
      end if
    end do
    if (in_if > 0 .or. around_us > 0 .or. left .or. gone_on) then         ! is it mentioned elsewhere?
      if (owner(sy(s)%scope) /= owner(curscope)) then
        call no("'" // trim(sy(s)%name) // "', which only gets a value under a condition; use local", line)
        return
      end if
      save_ip = ip
      ip = construct_start
      call skip_exec()
      construct_end = ip
      ip = save_ip
      i = 0
      do t = construct_start, construct_end                ! end of the construct
        if (tk_type(t) == T_NAME) then
          if (tk_text(t) == 'do' .and. tk_text(max(t-1, 1)) /= 'end') i = i + 1
          if (tk_text(t) == 'enddo' .or. (tk_text(t) == 'do' .and. tk_text(max(t-1, 1)) == 'end')) i = i - 1
          if (i < 0) exit
        end if
      end do
      do i = body_start, construct_end
        if (i >= construct_start .and. i <= t) cycle
        if (tk_type(i) /= T_NAME) cycle
        if (tk_text(i) /= sy(s)%name) cycle
        call no("'" // trim(sy(s)%name) // "', which only gets a value under a condition; use local", line)
        return
      end do
    end if
    k = declare_local(s)
    if (k == 0) return
    nam(k)%outer = .true.
    if (nouter < size(outers)) nouter = nouter + 1
    outers(nouter) = s
  end function outer_variable

  subroutine check_outer(line)             ! functions must not use variables that every iteration has for itself
    integer, intent(in) :: line
    integer :: i
    do i = 1, nscalar
      if (nd(sc_node(i))%op /= N_VAR) cycle
      if (any(outers(1:nouter) == nd(sc_node(i))%sym)) &
        call no("'" // trim(sy(nd(sc_node(i))%sym)%name) // "', which is changed here and used in a function", line)
    end do
  end subroutine check_outer

  ! ---------------------------------------------------------------- if
  recursive subroutine gpu_if(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: n, c, yes, out
    ip = ip + 1
    n = condition()
    in_if = in_if + 1
    if (.not. accept_name('then')) then
      c = value(n)
      yes = new_id()
      out = new_id()
      call selection(out)
      call branch_if(c, yes, out)
      call label(yes)
      call gpu_action()
      if (possible) call expect_eos()
      if (open) call branch(out)
      call label(out)
      open = .true.
    else
      call expect_eos()
      call gpu_branches(n, name)
      if (possible) call end_construct('if', name, line)
    end if
    in_if = in_if - 1
  end subroutine gpu_if

  recursive subroutine gpu_branches(n, name)               ! ip is behind then
    integer, intent(in) :: n
    character(len=*), intent(in) :: name
    integer :: c, yes, otherwise, out, m
    character(len=NAMELEN) :: e
    c = value(n)
    if (.not. possible) return
    yes = new_id()
    otherwise = new_id()
    out = new_id()
    call selection(out)
    call branch_if(c, yes, otherwise)
    call label(yes)
    call gpu_block()
    if (.not. possible) return
    if (open) call branch(out)
    call label(otherwise)
    open = .true.
    e = block_end()
    if (e == 'elseif') then
      if (tk_text(ip) == 'else') ip = ip + 1
      ip = ip + 1
      m = condition()
      if (.not. accept_name('then')) call fail("'then' expected" // found())
      if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
      call expect_eos()
      call gpu_branches(m, name)
    else if (e == 'else') then
      ip = ip + 1
      if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
      call expect_eos()
      call gpu_block()
    end if
    if (open) call branch(out)
    call label(out)
    open = .true.
  end subroutine gpu_branches

  recursive subroutine gpu_select(name, line)              ! like a chain of if and else if
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: n, v
    if (is_name('select')) ip = ip + 1
    ip = ip + 1
    call expect('(')
    n = expr()
    call expect(')')
    call expect_eos()
    if (nd(n)%ty /= TY_INT .or. nd(n)%kd /= 4 .or. nd(n)%rank > 0) then
      call no("'select case' without a default integer", line)
      return
    end if
    v = value(n)
    if (.not. possible) return
    in_if = in_if + 1
    if (block_end() == 'case') call gpu_cases(v, name)
    in_if = in_if - 1
    if (possible) call end_construct('select', name, line)
  end subroutine gpu_select

  recursive subroutine gpu_cases(v, name)
    integer, intent(in) :: v
    character(len=*), intent(in) :: name
    integer :: c, t, lo, hi, yes, otherwise, out, line
    line = tk_line(ip)
    ip = ip + 1
    if (accept_name('default')) then
      if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
      call expect_eos()
      call gpu_block()
      if (possible .and. block_end() == 'case') call no("'case default' before other cases", line)
      return
    end if
    call expect('(')
    c = 0
    do
      lo = 0
      hi = 0
      if (.not. is_op(':')) lo = int_expr()
      if (accept(':')) then
        if (.not. (is_op(',') .or. is_op(')'))) hi = int_expr()
        t = c_true
        if (lo /= 0) t = op2(175, yt_bool, v, value(lo))
        if (hi /= 0) t = op2(167, yt_bool, t, op2(179, yt_bool, v, value(hi)))
      else
        t = op2(170, yt_bool, v, value(lo))
      end if
      if (c == 0) c = t
      if (c /= t) c = op2(166, yt_bool, c, t)
      if (accept(')')) exit
      call expect(',')
    end do
    if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
    call expect_eos()
    yes = new_id()
    otherwise = new_id()
    out = new_id()
    call selection(out)
    call branch_if(c, yes, otherwise)
    call label(yes)
    call gpu_block()
    if (.not. possible) return
    if (open) call branch(out)
    call label(otherwise)
    open = .true.
    if (block_end() == 'case') call gpu_cases(v, name)
    if (open) call branch(out)
    call label(out)
    open = .true.
  end subroutine gpu_cases

  ! ---------------------------------------------------------------- loops
  recursive subroutine gpu_do(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    logical :: while
    integer :: s, a, b, st, k, n, i, head, test, body, next, out, old_cost, step, old_if, counter, first, rounds, round
    logical :: seen(3), moves, simple, exact               ! exact: a constant number of whole partial sums
    logical :: sure, old_left, old_gone
    integer :: old_loop
    ! with -fast: sums of the loop, their variables and partial sums; the loop around the one that makes a partial sum
    integer :: nsum, sums(MAXSUM), whole(MAXSUM), partial(MAXSUM), again, go_on, start, ready, last, turn
    ip = ip + 1
    while = tk_text(ip-1) == 'dowhile'
    if (is_name('concurrent') .and. tk_text(ip+1) == '(') then
      call no("'do concurrent' inside of another one; use do", line)
      return
    end if
    if (naround == size(around) .or. ncost == MAXCOST) then
      call no('too many loops', line)
      return
    end if
    if (is_name('while') .and. tk_text(ip+1) == '(') then
      ip = ip + 1
      while = .true.
    end if
    head = new_id()
    body = new_id()
    next = new_id()
    out = new_id()
    old_cost = cost_now
    old_if = in_if
    sure = .not. while
    ncost = ncost + 1
    cost_up(ncost) = old_cost
    cost_weight(ncost) = 2
    cost_lo(ncost) = 0
    cost_hi(ncost) = 0
    cost_guess(ncost) = 16
    if (while .or. tk_type(ip) == T_EOS) then
      cost_now = ncost
      call branch(head)
      call label(head)
      if (while) then
        test = new_id()
        call put(CODE, 246, [out, next, 0])
        call branch(test)
        call label(test)
        n = condition()
        i = value(n)
        if (.not. possible) return
        call branch_if(i, body, out)
      else
        call put(CODE, 246, [out, next, 0])
        call branch(body)
      end if
      call expect_eos()
      call label(body)
      call loop_body(name, out, next, sure)
      if (.not. possible) return
      if (open) call branch(next)
      call label(next)
      call branch(head)
    else
      if (tk_type(ip) /= T_NAME) call fail('loop variable expected' // found())
      s = lookup(tk_text(ip))
      if (s == 0) call fail("'" // trim(tk_text(ip)) // "' is not declared")
      ip = ip + 1
      call expect('=')
      a = int_expr()
      call expect(',')
      b = int_expr()
      st = mk_int(1)
      if (accept(',')) st = narrow(int_expr())
      call expect_eos()
      if (sy(s)%ty /= TY_INT .or. sy(s)%kd /= 4 .or. nd(a)%kd /= 4 .or. nd(b)%kd /= 4) then
        call no('a loop variable of type integer(8)', line)
        return
      end if
      k = find_name(s)
      if (k == 0) then
        old_loop = around_us
        old_left = left
        old_gone = gone_on
        in_if = 0                          ! nobody expects something of a loop variable
        around_us = 0
        left = .false.
        gone_on = .false.
        k = outer_variable(s, line)
        in_if = old_if
        around_us = old_loop
        left = old_left
        gone_on = old_gone
      end if
      if (.not. possible) return
      sure = nd(a)%op == N_ICON .and. nd(b)%op == N_ICON .and. nd(st)%op == N_ICON
      if (sure) sure = nd(b)%ival == nd(a)%ival .or. (nd(b)%ival > nd(a)%ival .eqv. nd(st)%ival > 0)
      seen = .false.
      moves = .false.
      call look_for_indices(a, .false., seen, moves)
      simple = nd(a)%op == N_ICON .and. nd(st)%op == N_ICON
      if (simple) simple = nd(st)%ival == 1 .and. abs(nd(a)%ival) <= 100000
      first = 0
      if (simple) first = nd(a)%ival
      exact = simple .and. nd(b)%op == N_ICON
      if (exact) exact = mod(int(nd(b)%ival, kind=8) - nd(a)%ival + 1, int(PARTIAL_SUM, kind=8)) == 0
      nsum = 0
      if (fast) call find_sums(nsum, sums)
      if (nd(a)%op == N_ICON .and. nd(b)%op == N_ICON) then
        if (abs(real(nd(b)%ival) - real(nd(a)%ival)) < PARTIAL_SUM) nsum = 0               ! a short loop
      end if
      a = copied(a, cost_lo(ncost))
      b = copied(b, cost_hi(ncost))
      if (.not. possible) return
      if (nd(st)%op == N_ICON) then
        step = int_const(nd(st)%ival)
        if (abs(nd(st)%ival) /= 1) cost_hi(ncost) = 0
      else
        step = value(st)
        cost_hi(ncost) = 0
      end if
      if (.not. possible) return
      counter = 0
      if (simple) then                     ! count from 0: this makes subscripts easier, see distance
        if (first >= 1) then
          n = int_const(first - 1)
          n = ext_fun(42, yt_int, b, n)
        else
          n = int_const(huge(1) - 1 + first)
          n = ext_fun(39, yt_int, b, n)
        end if
        n = op2c(130, yt_int, n, first - 1)
        counter = local_variable(TY_INT)
        call put_store(counter, int_const(0))
      else
        n = behind(a, b, st, step, rounds)
        round = 0
        if (nd(st)%op == N_ICON) then
          if (abs(nd(st)%ival) == 1) rounds = 0
        end if
        if (rounds /= 0) then              ! k may go beyond huge(k), counting is safer
          round = local_variable(TY_INT)
          call put_store(round, int_const(0))
        end if
      end if
      call put_store(nam(k)%id, a)
      nam(k)%varies = nam(k)%varies .or. moves .or. any(seen)
      cost_now = ncost
      last = out
      turn = 0
      if (nsum > 0) then                   ! do until all iterations are done; partial = 0; do 256 times; whole + partial
        again = new_id()
        go_on = new_id()
        start = new_id()
        ready = new_id()
        test = new_id()
        call branch(again)
        call label(again)
        call put(CODE, 246, [out, go_on, 0])
        call branch(test)
        call label(test)
        i = go_on_with()
        call branch_if(i, start, out)
        call label(start)
        do i = 1, nsum
          whole(i) = nam(sums(i))%id
          partial(i) = local_variable(TY_REAL)
          call put_store(partial(i), real_constant(0.0))
          nam(sums(i))%id = partial(i)
        end do
        if (simple .and. .not. exact) then
          i = load(TY_INT, counter)        ! n = counter + min(n - counter, 256)
          n = op2(130, yt_int, n, i)
          n = ext_fun(39, yt_int, n, int_const(PARTIAL_SUM))
          n = op2(128, yt_int, i, n)
        else
          turn = local_variable(TY_INT)
          call put_store(turn, int_const(0))
        end if
        last = ready
      end if
      call branch(head)
      call label(head)
      call put(CODE, 246, [last, next, 0])
      if (nsum == 0) then
        test = new_id()
        call branch(test)
        call label(test)
        i = go_on_with()
        call branch_if(i, body, last)
      else
        call branch(body)
      end if
      if (simple) then
        nam(k)%zero = counter
        nam(k)%first = first
        nam(k)%counted = .true.
      end if
      call label(body)
      call loop_body(name, last, next, sure)
      if (.not. possible) return
      nam(k)%zero = 0
      nam(k)%counted = .false.
      if (open) call branch(next)
      call label(next)
      if (simple) call put_store(counter, op2c(128, yt_int, load(TY_INT, counter), 1))
      if (turn /= 0) call put_store(turn, op2c(128, yt_int, load(TY_INT, turn), 1))
      if (.not. simple) then
        if (round /= 0) call put_store(round, op2c(128, yt_int, load(TY_INT, round), 1))
      end if
      call put_store(nam(k)%id, op2(128, yt_int, load(TY_INT, nam(k)%id), step))
      if (nsum == 0) then
        call branch(head)
      else                                 ! there is always a first iteration: with the test at the end, drivers can move
        i = go_on_with()                   ! what is the same for all iterations out of the loop
        call branch_if(i, head, ready)
        call label(ready)
        do i = 1, nsum
          nam(sums(i))%id = whole(i)
          a = load(TY_REAL, whole(i))
          b = load(TY_REAL, partial(i))
          call put_store(whole(i), op2(129, yt_real, a, b))
        end do
        call branch(go_on)
        call label(go_on)
        call branch(again)
      end if
    end if
    call label(out)
    open = .true.
    cost_now = old_cost
    call end_construct('do', name, line)

  contains

    integer function go_on_with() result(r)                ! is there another iteration (of the partial sum)?
      integer :: i
      if (simple .and. turn /= 0) then     ! exact: always so many, which drivers can use
        i = load(TY_INT, turn)
        r = op2(177, yt_bool, i, int_const(PARTIAL_SUM))
        return
      end if
      if (simple) then
        r = op2(177, yt_bool, load(TY_INT, counter), n)
        return
      end if
      if (round /= 0) then
        r = op2(171, yt_bool, load(TY_INT, round), rounds)
      else
        r = op2(171, yt_bool, load(TY_INT, nam(k)%id), n)
      end if
      if (turn == 0) return
      i = load(TY_INT, turn)
      i = op2(177, yt_bool, i, int_const(PARTIAL_SUM))
      r = op2(167, yt_bool, r, i)
    end function go_on_with
  end subroutine gpu_do

  ! The variables that the loop, whose body begins at ip, uses only in s = s + ... or s = s - ..., for -fast. Adding many
  ! small numbers to a large sum loses digits, partial sums lose less. (The CPU version does this with its vectors)
  subroutine find_sums(n, sums)
    integer, intent(out) :: n, sums(MAXSUM)                ! numbers in nam
    integer :: t, depth, finish, s, k, i, mentioned
    character(len=NAMELEN) :: name
    n = 0
    depth = 0
    finish = ip
    do t = ip, ntok
      if (tk_type(t) == T_EOF) return
      finish = t                           ! at last the end of the loop
      if (tk_type(t) /= T_NAME) cycle
      name = tk_text(t)
      select case (name)
      case ('enddo')
        depth = depth - 1
      case ('do', 'dowhile')
        depth = depth + merge(-1, 1, tk_text(t-1) == 'end')
      case ('exit', 'return', 'go', 'goto')                ! the partial sums would be lost
        return
      case ('cycle')
        if (tk_type(t+1) /= T_EOS) return
      end select
      if (depth < 0) exit
    end do
    do t = ip, finish
      if (n == MAXSUM) return
      if (.not. update(t)) cycle
      name = tk_text(t)
      s = lookup(trim(name))
      if (s == 0) cycle
      if (sy(s)%ty /= TY_REAL .or. sy(s)%kd /= 4 .or. sy(s)%rank /= 0) cycle
      k = find_name(s)
      if (k == 0) cycle
      if (nam(k)%value .or. nam(k)%words .or. nam(k)%private) cycle
      if (any(sums(1:n) == k)) cycle
      mentioned = 0
      do i = ip, finish
        if (tk_type(i) /= T_NAME) cycle
        if (tk_text(i) /= name) cycle
        mentioned = mentioned + 1
        if (update(i)) mentioned = mentioned - 2
      end do
      if (mentioned /= 0) cycle
      n = n + 1
      sums(n) = k
    end do
  end subroutine find_sums

  logical function update(t)               ! is there s = s + ... or s = s - ... at t, perhaps behind if (...)?
    integer, intent(in) :: t
    integer :: i
    character(len=NAMELEN) :: word
    update = .false.
    if (tk_type(t) /= T_NAME .or. tk_type(t+2) /= T_NAME) return
    if (tk_text(t+1) /= '=' .or. tk_text(t+2) /= tk_text(t)) return
    if (tk_text(t+3) /= '+' .and. tk_text(t+3) /= '-') return
    if (tk_type(t-1) /= T_EOS .and. tk_text(t-1) /= ')') return
    do i = t + 4, ntok
      if (tk_type(i) == T_EOS .or. tk_type(i) == T_EOF) exit
      word = tk_text(i)
      if (tk_type(i) == T_OP .and. word(1:1) == '.') return                ! (s + a) .op. b
    end do
    update = .true.
  end function update

  ! the value of a loop variable behind the last iteration of do k = a, b, step; right even if it is beyond the largest
  ! integer or the difference of the bounds is. st: node of the step; rounds: number of iterations
  integer function behind(a, b, st, step, rounds) result(r)
    integer, intent(in) :: a, b, st, step
    integer, intent(out) :: rounds
    integer :: n, m, up, down
    if (nd(st)%op == N_ICON) then
      m = step
      if (nd(st)%ival < 0) m = op1(126, yt_int, step)
      if (nd(st)%ival > 0) then
        rounds = distance_in_steps(a, b, m, nd(st)%ival /= 1)
      else
        rounds = distance_in_steps(b, a, m, nd(st)%ival /= -1)
      end if
    else
      ! both directions, the choice comes last. To choose the bounds and abs(step) before one division is shorter, but then
      ! Intel's driver (32.0.101.7095) finds only one iteration for a negative step
      up = distance_in_steps(a, b, step, .true.)
      m = op1(126, yt_int, step)
      down = distance_in_steps(b, a, m, .true.)
      n = op2c(173, yt_bool, step, 0)
      rounds = op3(169, yt_int, n, up, down)
    end if
    n = rounds
    if (nd(st)%op /= N_ICON .or. nd(st)%ival /= 1) n = op2(132, yt_int, n, step)
    r = op2(128, yt_int, a, n)
  end function behind

  ! number of the values lo, lo + m, lo + 2 * m ... up to hi for m > 0; long: is m not 1?
  integer function distance_in_steps(lo, hi, m, long) result(r)
    integer, intent(in) :: lo, hi, m
    logical, intent(in) :: long
    integer :: some, n, d, one
    some = op2(175, yt_bool, hi, lo)
    n = op2(130, yt_int, hi, lo)
    if (long) then                         ! a division without sign
      n = op1(124, yt_uint, n)
      d = op1(124, yt_uint, m)
      one = int_const(1)
      one = op1(124, yt_uint, one)
      d = ext_fun(41, yt_uint, d, one)     ! m is 0 or negative if this is the wrong direction
      n = op2(134, yt_uint, n, d)
      n = op1(124, yt_int, n)
    end if
    n = op2c(128, yt_int, n, 1)
    d = int_const(0)
    r = op3(169, yt_int, some, n, d)
  end function distance_in_steps

  recursive subroutine loop_body(name, out, next, sure)    ! sure: there is at least one iteration
    character(len=*), intent(in) :: name
    integer, intent(in) :: out, next
    logical, intent(in) :: sure
    logical :: old
    old = left
    if (.not. sure) around_us = around_us + 1
    naround = naround + 1
    around(naround) = frame_t(name, out, next)
    call gpu_block()
    naround = naround - 1
    if (.not. sure) around_us = around_us - 1
    left = old                             ! what follows the loop is executed after exit, too
  end subroutine loop_body

  ! value of a bound; known: the node, if the CPU can calculate it for an estimate of the work, or 0
  integer function copied(n, known) result(v)
    integer, intent(in) :: n
    integer, intent(out) :: known
    v = value(n)
    known = 0
    if (.not. possible) return
    if (this_fun == 0 .and. known_outside(n)) known = n
  end function copied

  ! ---------------------------------------------------------------- block
  recursive subroutine gpu_block_construct(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: home, s, k, old
    ip = ip + 1
    call expect_eos()
    home = curscope
    curscope = new_scope(name, SC_BLOCK, home)
    old = nname
    call spec_part()
    do s = sc(curscope)%firstsym, nsym
      if (sy(s)%scope /= curscope .or. sy(s)%cls /= C_VAR .or. sy(s)%isclone) cycle
      if (sy(s)%keep) call no("the variable '" // trim(sy(s)%name) // "' with an initial value", line)
      if (possible) k = declare_local(s)
    end do
    call gpu_block()
    if (possible) call end_construct('block', name, line)
    nname = old
    curscope = home
  end subroutine gpu_block_construct

  ! ---------------------------------------------------------------- functions
  subroutine gpu_function(k)
    integer, intent(in) :: k
    integer :: p, i, s, v, home, id(MAXARG), list(MAXARG + 3)
    type(word_list) :: head
    character(len=NAMELEN) :: e
    p = fu_proc(k)
    this_fun = k
    ncost = min(ncost + 1, MAXCOST)
    cost_now = ncost
    cost_up(ncost) = 0
    cost_weight(ncost) = 0
    cost_lo(ncost) = 0
    cost_hi(ncost) = 0
    cost_guess(ncost) = 1
    nname = 0
    naround = 0
    in_if = 0
    around_us = 0
    left = .false.
    gone_on = .false.
    open = .true.
    home = curscope
    curscope = pr(p)%scope
    ip = pr(p)%body
    list(1) = yt_void
    if (pr(p)%result /= 0) list(1) = symbol_type(pr(p)%result)
    result_id = 0
    do i = 1, pr(p)%nargs
      list(i+1) = symbol_type(pr(p)%arg(i))
      if (sy(pr(p)%arg(i))%intent /= 1) list(i+1) = symbol_pointer(pr(p)%arg(i))
    end do
    v = function_type(list(1:pr(p)%nargs+1))
    call put_head(head, 54, [list(1), fu_id(k), 0, v])
    do i = 1, pr(p)%nargs
      id(i) = new_id()
      call put_head(head, 55, [list(i+1), id(i)])
    end do
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      if (sy(s)%intent /= 1) then          ! a pointer to a variable of the caller
        v = add_name(s, id(i), .false.)
        nam(v)%words = sy(s)%ty == TY_DER
        nam(v)%varies = .true.
        if (sy(s)%ty == TY_DER .and. sy(s)%intent == 2) call default_values(whole_node(s))
      else if (sy(s)%rank == 0 .and. sy(s)%ty /= TY_DER) then
        v = add_name(s, id(i), .true.)
      else
        v = declare_local(s)
        if (possible) call put_store(nam(v)%id, id(i))
      end if
    end do
    do s = sc(curscope)%firstsym, nsym
      if (.not. possible) exit
      if (sy(s)%scope /= curscope .or. sy(s)%cls /= C_VAR .or. sy(s)%isclone .or. sy(s)%isdummy) cycle
      if (sy(s)%keep) call no("the saved variable '" // trim(sy(s)%name) // "'", pr(p)%line)
      if (sy(s)%value < 0) cycle
      if (possible) v = declare_local(s)
      if (.not. possible) exit
      if (sy(s)%value > 0) then            ! gets the value of its argument
        do i = 1, pr(p)%nargs
          if (pr(p)%arg(i) == sy(s)%value) call put_store(nam(v)%id, id(i))
        end do
      end if
      if (s == pr(p)%result) then
        result_id = nam(v)%id
        result_type = list(1)
      end if
    end do
    if (possible) call gpu_block()
    if (possible) then
      e = block_end()
      if (e(1:3) /= 'end' .and. e /= 'contains') call no('this statement', tk_line(ip))
      if (open) call leave_function()
    end if
    call finish_function(head)
    curscope = home
  end subroutine gpu_function

  integer function function_type(list) result(r)           ! every type may be defined only once
    integer, intent(in) :: list(:)
    integer :: i, n
    i = 1
    do while (i <= section(TYPES)%n)
      n = ishft(section(TYPES)%w(i), -16)
      if (iand(section(TYPES)%w(i), 65535) == 33 .and. n == size(list) + 2) then
        if (all(section(TYPES)%w(i+2:i+n-1) == list)) then
          r = section(TYPES)%w(i+1)
          return
        end if
      end if
      i = i + n
    end do
    r = define_type(33, list)
  end function function_type

  ! ---------------------------------------------------------------- the CPU
  subroutine start_program(h, words, done)
    type(header_t), intent(in) :: h
    integer, intent(in) :: words(:), done
    integer :: i, k, at, b, w, n, d, t, offset, size_of
    type(nest_t) :: c
    type(opnd) :: o
    ! --- the description
    call data_align(8)
    at = ndata
    offset = 10 + 3 * ncost + nscalar + 4 * narray + 2 * nred + sum(ar(1:narray)%rank)
    call data_int(0)
    call data_int(size(words))
    call data_int(offset + 1)
    call data_int(h%n)
    call data_int(ncost)
    call data_int(nscalar)
    call data_int(narray)
    call data_int(npar + merge(WIDE, 0, yt_long /= 0))     ! does it need integer(8)?
    call data_int(merge(0, 4000, gpu_always))
    call data_int(nred)
    do i = 1, ncost
      call data_int(cost_up(i))
      call data_int(cost_weight(i))
      call data_int(cost_guess(i))
    end do
    do i = 1, nscalar
      call data_int(sc_pos(i) + merge(WIDE, 0, node_type(sc_node(i)) == TY_LONG))
    end do
    do i = 1, narray
      call data_int(ar(i)%pos)
      call data_int(ar(i)%rank)
      call data_int(merge(1, 0, ar(i)%written) + merge(2, 0, ar(i)%view /= 0))
      size_of = 4
      if (sy(ar(i)%sym)%kd == 8) size_of = 8
      if (sy(ar(i)%sym)%ty == TY_DER) size_of = td(sy(ar(i)%sym)%kd)%size
      call data_int(size_of)
    end do
    do i = 1, nred
      call data_int(red_op(i))
      call data_int(merge(3, merge(2, 1, red_ty(i) == TY_REAL), red_ty(i) == TY_LONG))
    end do
    do i = 1, narray                       ! the lower bounds for which the kernel can count from 0
      do k = 1, ar(i)%rank
        call data_int(assumed_bound(ar(i)%sym, k))
      end do
    end do
    do i = 1, size(words)
      call data_int(words(i))
    end do
    ! --- what is only known at run time
    b = temp(WORD * (3 + ncost + nscalar + narray + nred))
    do k = 1, 3
      if (k <= h%n) then
        t = raw(N_DIV, TY_INT, 4, raw(N_ADD, TY_INT, 4, raw(N_SUB, TY_INT, 4, copy_node(h%b(k)), &
                copy_node(h%a(k))), copy_node(h%st(k))), copy_node(h%st(k)))
        call gen_int(t)
        call store_word(EAX, frame(b + WORD * (k - 1)))
      else
        call store_const_word(frame(b + WORD * (k - 1)), 1)
      end if
    end do
    w = b + WORD * 3
    do i = 1, ncost
      if (cost_lo(i) /= 0 .and. cost_hi(i) /= 0) then
        n = raw(N_ADD, TY_INT, 4, raw(N_SUB, TY_INT, 4, cost_hi(i), cost_lo(i)), mk_int(1))
        call gen_int(n)
        call clamp_eax()
        call store_word(EAX, frame(w))
      else
        call store_const_word(frame(w), -1)
      end if
      w = w + WORD
    end do
    do i = 1, nscalar
      n = sc_node(i)
      if (nd(n)%ty == TY_REAL) then
        call gen_real(n, .false.)
        call fstore(4, frame(w))
      else if (nd(n)%kd == 8) then
        call store_value(leaf_node(N_TMP, TY_INT, 8, 0, w), n)
      else
        call gen_int(n)
        call store_word(EAX, frame(w))
      end if
      w = w + WORD
    end do
    do i = 1, narray
      d = arr_desc(ar(i)%node, c, .false.)
      call lea(EAX, frame(d))
      call store_word(EAX, frame(w))
      w = w + WORD
    end do
    do i = 1, nred                         ! the values before the loop
      call store_const_word(frame(w), 0)
      call store_value(reduce_slot(i, w), reduction_node(i))
      w = w + WORD
    end do
    ! --- run_on_gpu(description, values)
    call push_op(frame(b))
    o%seg = SEG_DATA
    o%disp = at
    call push_op(o)
    call calllab(gpu_start)
    call drop_arguments(PAIR)
    call test_reg(EAX)
    if (nred == 0) then
      call jcc(CC_NE, done)
      return
    end if
    k = newlabel()
    call jcc(CC_E, k)
    do i = 1, nred
      call store_value(reduction_node(i), reduce_slot(i, w + WORD * (i - 1 - nred)))
    end do
    call jmp(done)
    call setlabel(k)
  end subroutine start_program

  integer function reduction_node(i) result(r)             ! the variable or the element of an array
    integer, intent(in) :: i
    integer :: e(MAXRANK), k, at
    r = whole_node(red_sym(i))
    if (red_at(i) < 0) return
    e = 0
    at = red_at(i)
    do k = 1, sy(red_sym(i))%rank
      e(k) = mk_int(mod(at, sy(red_sym(i))%ext(k)))
      at = at / sy(red_sym(i))%ext(k)
    end do
    r = element_of(r, e)
  end function reduction_node

  integer function reduce_slot(i, at)          ! the word at in the frame as a variable
    integer, intent(in) :: i, at
    if (red_ty(i) == TY_LONG) then
      reduce_slot = leaf_node(N_TMP, TY_INT, 8, 0, at)
    else
      reduce_slot = leaf_node(N_TMP, red_ty(i), 4, 0, at)
    end if
  end function reduce_slot
end submodule m_kernel
