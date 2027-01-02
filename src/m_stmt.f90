! m_stmt - declarations, executable statements, program structure
module m_stmt
  use m_lex
  use m_x86
  use m_rt
  use m_expr
  use m_const, only: compare_strings
  use m_loop
  use m_vec
  use m_gen
  use m_io
  use m_opt
  use m_gpu, only: opt_gpu
  implicit none
  public                                   ! gfortran 13 hides private procedures from the submodule m_kernel

  type :: loop_t
    character(len=NAMELEN) :: name = ' '
    integer :: kind = 0                    ! C_LOOP, C_BLOCK or C_OTHER
    integer :: cycle = 0, exit = 0
    integer :: scope = 0                   ! of a block construct
  end type loop_t
  integer, parameter :: C_LOOP = 1, C_BLOCK = 2, C_OTHER = 3, C_CONC = 4   ! do concurrent
  integer, parameter :: MAXLOOP = 100
  ! procedure pointers whose interface was not known yet
  integer, parameter :: MAXFACE = 500
  integer :: nface = 0, fa_sym(MAXFACE), fa_scope(MAXFACE), fa_line(MAXFACE)
  character(len=NAMELEN) :: fa_name(MAXFACE)
  integer :: forall_var = 0                ! variable assigned by a forall statement
  type :: header_t                         ! (index = first : last : step, ..., mask)
    integer :: n = 0, scope = 0, home = 0
    integer :: idx(MAXRANK) = 0            ! symbols of the indices
    integer :: a(MAXRANK) = 0, b(MAXRANK) = 0, st(MAXRANK) = 0
    integer :: mask = 0, pos = 0           ! array with the values of the mask, frame word for its index
    integer :: mask_at = 0, mask_end = 0   ! its tokens
    integer :: offset = 0                  ! frame word with the first iteration of a part, see m_par
    logical :: plain = .false.             ! do concurrent without mask and local variables
    type(count_t) :: c(MAXRANK)
  end type header_t
  type(loop_t) :: loops(MAXLOOP)
  integer :: nloop = 0
  integer :: retlabel = 0
  ! return in a procedure that is translated in place for several iterations: places for the iterations that
  ! are done with it (if gone), and for the mask of the others
  logical :: gone = .false.
  integer :: gone_slot = 0, rest_slot = 0
  integer :: first_loop = 1                ! constructs before belong to the caller, see inline_body
  ! public and private statements of the module being read
  integer, parameter :: MAXACC = 1000
  integer :: naccess = 0, acc_value(MAXACC) = 0, acc_line(MAXACC) = 0
  character(len=NAMELEN) :: acc_name(MAXACC) = ' '

  logical :: opt_registers = .true.        ! see m_opt
  logical :: in_interface = .false.        ! is the heading part of an interface block?
  logical :: has_submodules = .false.      ! code of a module may come after other modules
  integer, parameter :: STAT_BASE = 5100   ! stat= never has the same value as iostat= for another error

  integer :: body_start = 0                ! first token of the executable part of the present procedure
  integer :: gpu_start = 0                 ! label of run_on_gpu in lib/f_gpu.f90
  ! reduce in the locality of the present do concurrent: variables and operators
  integer, parameter :: RE_ADD = 1, RE_MUL = 2, RE_MAX = 3, RE_MIN = 4, RE_IAND = 5, RE_IOR = 6, RE_IEOR = 7, &
    RE_AND = 8, RE_OR = 9, RE_EQV = 10, RE_NEQV = 11, MAXREDUCE = 8
  integer :: nreduce = 0, re_sym(MAXREDUCE) = 0, re_op(MAXREDUCE) = 0
  logical :: for_kernel = .false.          ! a call statement is only read: procedure and arguments
  integer :: called = 0, called_args = 0

  logical, public :: opt_parallel = .false.                ! option -parallel
  logical :: types_closed = .false.        ! no new types with parameters, see find_types
  integer :: nesting = 0                   ! of their definitions
  integer, public :: opt_images = 4        ! option -images
  logical :: open_dimension = .false.      ! the last image dimension was [:]
  type(cobound_t) :: given_cob             ! what it was, see image_dimension
  logical :: co_heap = .false.             ! there are allocatable coarrays
  integer :: co_first = 0, co_last = 0     ! list of the coarrays, see declare_coarray
  integer(i8) :: co_bytes = 0              ! of one image
  integer :: critical_line = 0             ! of the critical construct around this statement
  integer :: par_start = 0                 ! label of run_parallel in lib/f_par.f90
  integer :: par_code = 0                  ! label of the code of rt/par64.asm
  type :: par_t                            ! do concurrent on several processors, see m_par
    logical :: on = .false.
    integer :: n = 0, sym(100) = 0         ! variables that are moved during the construct
    logical :: value(100) = .false.        ! every thread has its own one; otherwise an array that is reached by its address
    type(symbol) :: old(100), new(100)
    integer :: weight = 0
    integer :: area = 0, loop = 0, values = 0, behind = 0            ! places in the frame; label behind the construct
    integer :: arrays = 0, narray = 0, model(MAXREDUCE) = 0, slot(MAXREDUCE) = 0     ! arrays in reduce, see par_begin
  end type par_t
  logical :: par_active = .false.          ! the code of a construct for several processors is being written
  integer, parameter :: LARGE = 32768      ! bytes; larger variables of the main program are not in the frame
  logical :: by_default = .false.          ! a type with parameters that nobody has used yet
  integer :: alloc_lens = 0                ! length parameters given in allocate
  integer, allocatable :: note_type(:), note_tok(:)         ! see note_token
  integer :: nnote = 0
  integer :: main_locals = 0               ! > 0: inside of such a construct; variables are in the frame

  interface
    module subroutine scan_construct(h, line, ncopy, first, from, p)
      type(header_t), intent(in) :: h
      integer, intent(in) :: line, ncopy, first(:), from(:)
      type(par_t), intent(out) :: p
    end subroutine scan_construct
    module subroutine par_begin(p, h)
      type(par_t), intent(inout) :: p
      type(header_t), intent(inout) :: h
    end subroutine par_begin
    module subroutine par_end(p)
      type(par_t), intent(inout) :: p
    end subroutine par_end
    module subroutine par_emit()
    end subroutine par_emit
    ! m_kernel: a do concurrent construct for the GPU. done: label behind the version for the CPU, 0: there is only that
    module subroutine gpu_construct(h, name, line, ncopy, first, from, done)
      type(header_t), intent(in) :: h
      character(len=*), intent(in) :: name
      integer, intent(in) :: line, ncopy, first(:), from(:)
      integer, intent(out) :: done
    end subroutine gpu_construct
  end interface

  interface                                ! m_generic
    module subroutine first_choice()
    end subroutine first_choice
    module subroutine start_choices()
    end subroutine start_choices
    module logical function next_choice()
    end function next_choice
    module logical function in_generic()
    end function in_generic
    module subroutine generic_type(ty, kd, clen, generic, done)
      integer, intent(out) :: ty, kd, clen
      logical, intent(out) :: generic, done
    end subroutine generic_type
    module subroutine rank_clause(t, generic)
      type(symbol), intent(out) :: t
      logical, intent(out) :: generic
    end subroutine rank_clause
    module subroutine say_version(p)
      integer, intent(in) :: p
    end subroutine say_version
    module subroutine copy_specific(p)
      integer, intent(in) :: p
    end subroutine copy_specific
  end interface

  type :: range_t                          ! of a case; for strings lo and hi are their places
    logical :: text = .false., haslo = .false., hashi = .false.
    integer(i8) :: lo = 0, hi = 0
    integer :: lolen = 0, hilen = 0
  end type range_t

contains

  ! ================================================================ program structure
  ! First all specification parts and procedure headings of all units are read, so that
  ! every reference can be checked; then the executable parts are translated.
  subroutine compile(mainlab)
    integer, intent(out) :: mainlab
    integer :: p, mainscope, mainbody, mainframe, nlibproc
    logical :: more, wanted
    call expr_init()
    in_library = .true.
    do p = 1, nlib                         ! intrinsic procedures written in Fortran
      ip = lib_token(p)
      if (tk_type(ip) == T_EOS) ip = ip + 1
      if (accept_name('module')) call module_unit()
      call add_library(curscope)
    end do
    nlibproc = nproc
    in_library = .false.
    p = find_module('enfor_webgpu')
    if (p /= 0) gpu_start = pr(sy(find_in('run_on_webgpu', p))%proc)%label
    p = find_module('enfor_metal')
    if (p /= 0) then
      gpu_start = pr(sy(find_in('run_on_metal', p))%proc)%label
      big_labels = [pr(sy(find_in('gpu_big_alloc', p))%proc)%label, pr(sy(find_in('gpu_big_free', p))%proc)%label, &
        pr(sy(find_in('gpu_finish', p))%proc)%label]
    end if
    p = find_module('enfor_gpu')
    if (p /= 0) then
      gpu_start = pr(sy(find_in('run_on_gpu', p))%proc)%label
      big_labels = [pr(sy(find_in('gpu_big_alloc', p))%proc)%label, pr(sy(find_in('gpu_big_free', p))%proc)%label, &
        pr(sy(find_in('gpu_finish', p))%proc)%label]
    end if
    p = find_module('enfor_parallel')
    if (p /= 0) then
      par_start = pr(sy(find_in('run_parallel', p))%proc)%label
      par_code = newlabel()
    end if
    co_scope = find_module('enfor_coarray')
    if (co_scope /= 0) co_image = find_in('co_image', co_scope)
    p = find_module('iso_c_binding')
    if (p /= 0) then
      c_ptr_type = sy(find_in('c_ptr', p))%kd
      c_funptr_type = sy(find_in('c_funptr', p))%kd
    end if
    call kind_arrays()
    make_type => instance_of
    types_closed = .false.
    nesting = 0
    ip = 1
    mainscope = 0
    mainbody = 0
    mainframe = 0
    if (tk_type(ip) == T_EOS) ip = ip + 1
    do while (tk_type(ip) /= T_EOF)
      if (accept_name('module')) then
        call module_unit()
      else if (accept_name('program')) then
        if (mainscope /= 0) call fail('there is more than one main program')
        curscope = 0
        mainscope = new_scope(get_name(), SC_MAIN, 0)
        call expect_eos()
        curscope = mainscope
        ftop = 0
        call spec_part()
        mainframe = ftop
        mainbody = ip
        call skip_exec()
        call contained(0)
        call find_interfaces(mainscope)
        call check_generics(mainscope)
        call end_stmt('program', sc(mainscope)%name)
      else if (accept_name('submodule')) then
        call submodule_unit()
      else
        call fail("'program', 'module' or 'submodule' expected" // trim(found()) // &
                  ' (procedures belong into a module or behind contains)')
      end if
    end do
    if (mainscope == 0 .and. .not. library) call fail('there is no main program')
    do p = 1, nproc
      if (pr(p)%separate .and. pr(p)%impl == 0) &
        call fail_at(pr(p)%line, "the module procedure '" // trim(pr(p)%name) // "' has no body in the module or a submodule")
    end do
    call find_types(mainbody, mainscope)
    do p = nlibproc + 1, nproc
      if (.not. (pr(p)%abstract .or. pr(p)%separate .or. pr(p)%external)) call find_types(pr(p)%body, pr(p)%scope)
    end do
    call make_creators()
    types_closed = .true.
    ! --- code
    inlining = x64 .and. opt_registers .and. .not. opt_check .and. .not. library
    inline_call => inline_body
    call_check => check_call
    call_vector => vector_call
    mainlab = newlabel()
    own_code = .true.
    if (.not. library) then
      call new_block()
      call setlabel(mainlab)
      if (flush) call flush_to_zero()
      curscope = mainscope
      ip = mainbody
      call gen_body(mainframe, 0)
      if (.not. is_name('contains')) call end_stmt('program', sc(mainscope)%name)
    end if
    do p = nlibproc + 1, nproc
      if (.not. (pr(p)%abstract .or. pr(p)%separate .or. pr(p)%external .or. on_demand(p))) call code_of(p)
    end do
    more = nlibproc > 0 .or. any(pr(1:nproc)%generic) .or. any(pr(1:nproc)%creator)
    do while (more)                        ! those that are called by the code so far
      more = .false.
      do p = 1, nproc
        if (p > nlibproc .and. .not. on_demand(p)) cycle
        if (pr(p)%abstract .or. pr(p)%done) cycle
        wanted = label_wanted(pr(p)%label) .or. any(pr(p)%label == big_labels)
        if (.not. wanted .and. pr(p)%bindc) wanted = label_wanted(pr(p)%centry)
        if (.not. wanted) cycle
        pr(p)%done = .true.
        more = .true.
        own_code = p > nlibproc
        call code_of(p)
      end do
    end do
    own_code = .false.
    call check_unused(nlibproc)
    call unset_warnings(nlibproc)
    if (library) then
      do p = 1, nproc
        if (.not. pr(p)%separate) call make_entry(pr(p)%name, pr(p)%label)
      end do
      p = find_module('r_io')
      if (p /= 0) busy_at = sy(find_in('st', p))%addr
    end if
  end subroutine compile

  ! integer_kinds etc. of iso_fortran_env, if the program uses them
  subroutine kind_arrays()
    character(len=15), parameter :: names(4) = [character(len=15) :: 'integer_kinds', 'real_kinds', 'logical_kinds', &
      'character_kinds']
    integer :: k, s
    curscope = 1
    do k = 1, 4
      if (.not. program_uses(trim(names(k)))) cycle
      s = new_symbol(trim(names(k)), C_PARAM)
      call data_align(8)
      sy(s)%ty = TY_INT
      sy(s)%rank = 1
      sy(s)%ext(1) = merge(2, 1, k <= 2)
      sy(s)%store = S_DATA
      sy(s)%addr = ndata
      call data_int(merge(1, 4, k == 4))
      if (k <= 2) call data_int(8)
    end do
    curscope = 0
  end subroutine kind_arrays

  ! versions of generic procedures and what they contain are only translated if there is a call
  logical function on_demand(p)
    integer, intent(in) :: p
    on_demand = pr(p)%generic .or. pr(p)%creator
    if (pr(p)%hostproc > 0) on_demand = pr(pr(p)%hostproc)%generic
  end function on_demand

  ! the other versions must be correct, too: they are translated, but the code is thrown away
  subroutine check_unused(nlibproc)
    integer, intent(in) :: nlibproc
    type(code_state) :: start
    integer :: p, made
    logical :: gpu, parallel
    gpu = opt_gpu
    parallel = opt_parallel
    opt_gpu = .false.
    opt_parallel = .false.
    do p = nlibproc + 1, nproc
      if (.not. on_demand(p) .or. pr(p)%abstract .or. pr(p)%done) cycle
      call save_state(start)
      made = infos_made
      call code_of(p)
      call restore_state(start, infos_made /= made)
    end do
    opt_gpu = gpu
    opt_parallel = parallel
  end subroutine check_unused

  subroutine code_of(p)
    integer, intent(in) :: p
    context = ' '
    if (pr(p)%creator) then
      context = pr(p)%name
    else if (pr(p)%generic) then
      call say_version(p)
    else if (on_demand(p)) then
      call say_version(pr(p)%hostproc)
    end if
    curscope = pr(p)%scope
    call new_block()
    call setlabel(pr(p)%label)
    ip = pr(p)%body
    call gen_body(pr(p)%frame, p)
    if (.not. is_name('contains')) then
      call end_proc(p)
    else if (tk_type(ip+1) /= T_EOS) then
      ip = ip + 1
      call expect_eos()
    end if
    if (pr(p)%bindc) call entry_for_c(p)
    context = ' '
  end subroutine code_of

  ! intent(out) arguments and function results that no statement gives a value
  subroutine unset_warnings(nlibproc)
    integer, intent(in) :: nlibproc
    integer :: p, i, s
    do p = 1, nproc
      if (pr(p)%abstract .or. pr(p)%separate .or. pr(p)%external .or. (p <= nlibproc .and. .not. pr(p)%done)) cycle
      do i = 1, pr(p)%nargs
        s = pr(p)%arg(i)
        if (sy(s)%intent /= 2 .or. sy(s)%defined .or. sy(s)%alloc .or. has_default(s)) cycle
        call warn_at(pr(p)%line, "intent(out) argument '" // trim(sy(s)%name) // "' of '" // &
                     trim(pr(p)%name) // "' is never given a value")
      end do
      s = pr(p)%result
      if (s == 0) cycle
      if (.not. sy(s)%defined .and. .not. has_default(s)) &
        call warn_at(pr(p)%line, "the result of function '" // trim(pr(p)%name) // "' is never given a value")
    end do
  end subroutine unset_warnings

  logical function has_default(s)
    integer, intent(in) :: s
    has_default = .false.
    if (sy(s)%pointer) return
    if (sy(s)%ty == TY_DER) has_default = td(sy(s)%kd)%has_init .or. td(sy(s)%kd)%has_alloc
  end function has_default

  subroutine module_unit()                 ! ip is behind 'module'
    integer :: m, i
    character(len=NAMELEN) :: nm
    nm = get_name()
    if (find_module(nm) /= 0) call fail("module '" // trim(nm) // "' already exists")
    call expect_eos()
    curscope = 0
    m = new_scope(nm, SC_MODULE, 0)
    curscope = m
    ftop = 0
    naccess = 0
    call spec_part()
    if (.not. (is_name('contains') .or. is_name('end') .or. is_name('endmodule'))) &
      call fail('a module cannot contain executable statements; contains or end module expected' // found())
    call contained(0)
    curscope = m
    call find_interfaces(m)
    call check_generics(m)
    do i = 1, naccess                      ! public :: / private :: lists
      call apply_access(m, acc_name(i), acc_value(i), acc_line(i))
    end do
    call end_stmt('module', nm)
    sc(m)%complete = .true.
  end subroutine module_unit

  ! submodule (module[:submodule]) name; its host is the module or the other submodule
  subroutine submodule_unit()              ! ip is behind 'submodule'
    integer :: m, k, s
    character(len=NAMELEN) :: nm
    call expect('(')
    nm = get_name()
    m = find_module(nm)
    if (m == 0) call fail("module '" // trim(nm) // "' is not known here; the submodule must follow it")
    if (accept(':')) then
      nm = get_name()
      k = find_submodule(nm, m)
      if (k == 0) call fail("module '" // trim(sc(m)%name) // "' has no submodule '" // trim(nm) // "' before this one")
      m = k
    end if
    call expect(')')
    nm = get_name()
    s = m
    do while (sc(s)%parent /= 0)
      s = sc(s)%parent
    end do
    if (find_submodule(nm, s) /= 0) call fail("submodule '" // trim(nm) // "' already exists")
    call expect_eos()
    s = new_scope(nm, SC_MODULE, m)
    has_submodules = .true.
    curscope = s
    ftop = 0
    call spec_part()
    if (.not. (is_name('contains') .or. is_name('end') .or. is_name('endsubmodule'))) &
      call fail('a submodule cannot contain executable statements; contains or end submodule expected' // found())
    call contained(0)
    curscope = s
    call find_interfaces(s)
    call check_generics(s)
    call end_stmt('submodule', nm)
    sc(s)%complete = .true.
  end subroutine submodule_unit

  integer function find_submodule(name, m) result(s)     ! of module m
    character(len=*), intent(in) :: name
    integer, intent(in) :: m
    integer :: k
    do s = nscope, 1, -1
      if (sc(s)%kind /= SC_MODULE .or. sc(s)%parent == 0 .or. sc(s)%name /= name) cycle
      k = s
      do while (sc(k)%parent /= 0)
        k = sc(k)%parent
      end do
      if (k == m) return
    end do
    s = 0
  end function find_submodule

  subroutine apply_access(m, name, value, line)
    integer, intent(in) :: m, value, line
    character(len=*), intent(in) :: name
    integer :: s, i
    logical :: done
    s = find_in(name, m)
    done = s /= 0
    if (done) sy(s)%access = value
    if (done .and. sy(max(s, 1))%gen /= 0) sy(sy(s)%gen)%access = value
    do i = 1, nuse
      if (us(i)%scope == m .and. us(i)%name == name) then
        us(i)%access = value
        done = .true.
      end if
    end do
    if (.not. done) call fail_at(line, "'" // trim(name) // "' is not declared in this module")
  end subroutine apply_access

  integer function find_module(name)
    character(len=*), intent(in) :: name
    do find_module = nscope, 1, -1
      if (sc(find_module)%kind == SC_MODULE .and. sc(find_module)%parent == 0 .and. sc(find_module)%name == name) return
    end do
    find_module = 0
  end function find_module

  ! contains part of the current scope: headings first, then specification parts;
  ! host is the enclosing procedure or 0. Leaves ip at the end statement of the unit.
  recursive subroutine contained(host)
    integer, intent(in) :: host
    integer :: k, p, first, last, after, home
    if (.not. is_name('contains')) return
    home = curscope
    ip = ip + 1
    call expect_eos()
    first = nproc + 1
    call scan_headers(host)
    last = nproc
    after = ip
    do k = first, last
      p = k
      if (pr(p)%generic) call first_choice()
      do                                   ! once for every version of a generic procedure
        call one_procedure()
        if (.not. pr(p)%generic) exit
        context = ' '
        if (.not. next_choice()) exit
        curscope = home
        ip = pr(k)%prefix
        call heading(host, p)
      end do
    end do
    curscope = home
    ip = after

  contains

    recursive subroutine one_procedure()
      curscope = pr(p)%scope
      ftop = 0
      if (pr(p)%generic) then
        context = "in a version of '" // trim(pr(p)%name) // "'"
        call start_choices()
      end if
      if (pr(p)%spec /= 0) then            ! module procedure name: the declarations of the interface
        ip = pr(p)%spec
        sc(curscope)%parent = sc(pr(pr(p)%face)%scope)%parent
        call spec_part()
        sc(curscope)%parent = home
      end if
      ip = pr(p)%body
      call spec_part()
      call check_heading(p)
      if (pr(p)%generic) then
        call say_version(p)
        call copy_specific(p)
      end if
      pr(p)%body = ip
      call finish_arguments(p)
      if (pr(p)%face /= 0) call match_separate(pr(p)%face, p)
      pr(p)%frame = ftop
      call skip_exec()
      if (is_name('contains')) then
        if (host /= 0 .or. sc(home)%kind == SC_MAIN) call fail('an internal procedure cannot contain procedures')
        call contained(p)
      end if
      curscope = pr(p)%scope
      call find_interfaces(curscope)
      call check_generics(curscope)
    end subroutine one_procedure
  end subroutine contained

  ! the type in front of 'function' belongs to the function and is subject to its import statement
  subroutine check_heading(p)
    integer, intent(in) :: p
    integer :: q, s
    if (sc(pr(p)%scope)%import == IMP_DEFAULT .or. pr(p)%result == 0) return
    q = pr(p)%prefix
    do while (tk_type(q) /= T_EOS)
      if (tk_type(q) == T_NAME) then
        if (tk_text(q) == 'function') exit
        s = lookup(tk_text(q))
      end if
      q = q + 1
    end do
  end subroutine check_heading

  subroutine end_stmt(what, name)
    character(len=*), intent(in) :: what, name
    if (accept_name('end' // what)) then
      continue
    else
      if (.not. accept_name('end')) call fail("'end " // what // "' expected" // found())
      if (tk_type(ip) == T_EOS) then
        ip = ip + 1
        return
      end if
      if (.not. accept_name(what)) call fail("'end " // what // "' expected" // found())
    end if
    if (tk_type(ip) == T_NAME) then
      if (tk_text(ip) /= name) call fail("name does not match '" // trim(name) // "'")
      ip = ip + 1
    end if
    call expect_eos()
  end subroutine end_stmt

  subroutine skip_stmt()
    do while (tk_type(ip) /= T_EOS)
      ip = ip + 1
    end do
    ip = ip + 1
  end subroutine skip_stmt

  ! skips executable statements up to contains or the end of the unit
  subroutine skip_exec()
    do while (.not. at_unit_end())
      if (is_name('contains') .and. tk_type(ip+1) == T_EOS) return
      if (at_interface()) then             ! contains end statements of procedures
        do while (.not. (is_name('endinterface') .or. (is_name('end') .and. tk_text(ip+1) == 'interface')))
          if (tk_type(ip) == T_EOF) call fail("'end interface' is missing")
          call skip_stmt()
        end do
      end if
      call skip_stmt()
    end do
  end subroutine skip_exec

  logical function at_interface()          ! [abstract] interface ...
    at_interface = .false.
    if (tk_type(ip) /= T_NAME .or. tk_text(ip+1) == '=' .or. tk_text(ip+1) == '%') return
    if (is_name('abstract')) at_interface = tk_text(ip+1) == 'interface' .and. tk_type(ip+2) == T_EOS
    if (is_name('interface')) at_interface = tk_type(ip+1) == T_EOS .or. tk_type(ip+1) == T_NAME
  end function at_interface

  logical function at_unit_end()
    at_unit_end = .true.
    if (tk_type(ip) == T_EOF) call fail('the end statement of a program unit is missing')
    if (is_name('endprogram') .or. is_name('endmodule') .or. is_name('endsubroutine') .or. &
        is_name('endfunction') .or. is_name('endsubmodule') .or. is_name('endprocedure')) return
    if (is_name('end')) then
      if (tk_type(ip+1) == T_EOS) return
      if (tk_type(ip+1) == T_NAME) then
        select case (tk_text(ip+1))
        case ('program', 'module', 'subroutine', 'function', 'submodule', 'procedure')
          return
        end select
      end if
    end if
    at_unit_end = .false.
  end function at_unit_end

  subroutine end_proc(p)
    integer, intent(in) :: p
    if (pr(p)%spec /= 0) then
      call end_stmt('procedure', pr(p)%name)
    else if (pr(p)%result == 0) then
      call end_stmt('subroutine', pr(p)%name)
    else
      call end_stmt('function', pr(p)%name)
    end if
  end subroutine end_proc

  ! from the start of a procedure body to behind its end statement
  recursive subroutine skip_proc()
    call skip_exec()
    if (is_name('contains')) then
      call skip_stmt()
      do while (.not. at_unit_end())
        call skip_stmt()                   ! heading of an internal procedure
        call skip_proc()
      end do
    end if
    call skip_stmt()
  end subroutine skip_proc

  ! reads all procedure headers between contains and end program
  subroutine scan_headers(host)
    integer, intent(in) :: host
    integer :: p, q, home
    home = curscope
    do while (.not. at_unit_end())
      call heading(host, p)
      call skip_proc()
      q = ip                               ! check the name on the end statement
      ip = q - 1
      do while (tk_type(ip-1) /= T_EOS)
        ip = ip - 1
      end do
      call end_proc(p)
      ip = q
      curscope = home
    end do
  end subroutine scan_headers

  ! the interface of a separate module procedure that gets its body here
  integer function separate_interface(name) result(p)
    character(len=*), intent(in) :: name
    integer :: s, scope
    p = 0
    scope = curscope
    do while (scope /= 0 .and. p == 0)
      s = find_in(name, scope)
      if (s /= 0) then
        if (sy(s)%cls == C_PROC) p = sy(s)%proc
        if (p > 0) then
          if (.not. pr(p)%separate) p = 0
        end if
      end if
      scope = sc(scope)%parent
    end do
    if (p <= 0) call fail("there is no interface with 'module' for '" // trim(name) // "'")
    if (pr(p)%impl /= 0) call fail("'" // trim(name) // "' has a body already")
  end function separate_interface

  ! the heading with the body must repeat the interface
  subroutine match_separate(q, p)
    integer, intent(in) :: q, p
    integer :: k, x, y
    character(len=NAMELEN + 40) :: what
    what = "'" // trim(pr(p)%name) // "' differs from its interface: "
    if ((pr(q)%result == 0) .neqv. (pr(p)%result == 0)) call fail_at(pr(p)%line, trim(what) // ' subroutine or function')
    if ((pr(q)%pure .neqv. pr(p)%pure) .or. (pr(q)%elemental .neqv. pr(p)%elemental) .or. &
        (pr(q)%simple .neqv. pr(p)%simple)) call fail_at(pr(p)%line, trim(what) // ' pure, simple or elemental')
    if (pr(q)%bindc .neqv. pr(p)%bindc) call fail_at(pr(p)%line, trim(what) // ' bind(c)')
    if (pr(q)%nargs /= pr(p)%nargs) call fail_at(pr(p)%line, trim(what) // ' number of arguments')
    do k = 1, pr(q)%nargs
      x = pr(q)%arg(k)
      y = pr(p)%arg(k)
      if (sy(x)%name /= sy(y)%name) call fail_at(pr(p)%line, trim(what) // " argument '" // trim(sy(x)%name) // &
        "' is called '" // trim(sy(y)%name) // "'")
      if (.not. same_shape(x, y) .or. sy(x)%intent /= sy(y)%intent .or. (sy(x)%optional .neqv. sy(y)%optional)) &
        call fail_at(pr(p)%line, trim(what) // " argument '" // trim(sy(y)%name) // "'")
    end do
    if (pr(q)%result == 0) return
    if (.not. same_shape(pr(q)%result, pr(p)%result)) call fail_at(pr(p)%line, trim(what) // ' type of the result')
  end subroutine match_separate

  ! function or subroutine statement of the new procedure p, whose scope becomes the current one
  subroutine heading(host, p)
    integer, intent(in) :: host
    integer, intent(out) :: p
    integer :: s, g, ty, kd, a, i, home, clen, face, after
    character(len=200) :: given
    logical :: isfun, elem, pure, impure, simple, separate, generic, once
    character(len=NAMELEN) :: nm, w
    home = curscope
    call reserve()
    call more_procs()
    nproc = nproc + 1
    p = nproc
    pr(p)%line = tk_line(ip)
    pr(p)%prefix = ip
    pr(p)%hostproc = host
    separate = .false.
    face = 0
    after = 0
    if (is_name('module') .and. tk_text(ip+1) == 'procedure') then        ! everything is in the interface
      ip = ip + 2
      nm = get_name()
      call expect_eos()
      after = ip
      face = separate_interface(nm)
      ip = pr(face)%prefix
    end if
    ty = TY_NONE
    kd = 4
    elem = .false.
    pure = .false.
    impure = .false.
    simple = .false.
    generic = .false.
    once = .false.
    given = ' '
    do                                     ! prefixes
      nm = ' '
      if (tk_type(ip) == T_NAME) nm = tk_text(ip)
      if (any(nm == [character(len=13) :: 'module', 'elemental', 'pure', 'simple', 'impure', 'recursive', 'non_recursive', &
        'generic'])) call only_once(given, nm)
      if (accept_name('generic')) then
        generic = .true.
        cycle
      end if
      if (accept_name('module')) then
        separate = .true.
        cycle
      end if
      if (accept_name('elemental')) then
        elem = .true.
        cycle
      end if
      if (accept_name('pure')) then
        pure = .true.
        cycle
      end if
      if (accept_name('simple')) then
        simple = .true.
        cycle
      end if
      if (accept_name('impure')) then
        impure = .true.
        cycle
      end if
      if (is_name('recursive') .and. once .or. is_name('non_recursive') .and. index(given, ' recursive ') > 0) &
        call fail("'recursive' and 'non_recursive' exclude each other")
      if (accept_name('recursive')) cycle
      if (accept_name('non_recursive')) then
        once = .true.
        cycle
      end if
      if (is_name('function') .or. is_name('subroutine')) exit
      if (ty /= TY_NONE .or. .not. is_type_name()) call fail('procedure heading expected' // found())
      call type_spec(ty, kd, i)
      clen = i
      if (i < 0) call fail('declare the length of the result inside the function')
    end do
    isfun = is_name('function')
    if (generic) then
      if (in_interface) call fail("'generic' is not possible in an interface block")
      if (separate) call fail("'module' and 'generic' together are not supported yet")
      if (host > 0) then
        if (pr(host)%generic) call fail('a generic procedure cannot contain another one')
      end if
    end if
    ip = ip + 1
    nm = get_name()
    if (separate .and. (host /= 0 .or. sc(home)%kind /= SC_MODULE)) &
      call fail("'module' is only possible for procedures of modules and submodules")
    if (separate .and. .not. in_interface) then
      if (face == 0) face = separate_interface(nm)
      pr(face)%impl = p                    ! its name is known already
      pr(p)%face = face
    else if (generic) then                 ! nm is a generic name, the procedure itself has no name
      s = find_in(nm, home)
      if (s /= 0) then
        if (sy(s)%cls == C_PROC .and. sy(s)%gen == 0) call fail("'" // trim(nm) // "' is already declared")
      end if
      g = generic_symbol(nm)
      write (w, '(a,i0,a)') '(version ', p, ')'
      s = new_symbol(w, C_PROC)
      sy(s)%proc = p
      call more_generics()
      nge = nge + 1
      ge(nge)%gen = g
      ge(nge)%sym = s
      ge(nge)%name = w
      ge(nge)%scope = curscope
      ge(nge)%line = pr(p)%line
      pr(p)%generic = .true.
    else
      s = new_symbol(nm, C_PROC)
      sy(s)%proc = p
      pr(p)%separate = separate
    end if
    pr(p)%name = nm
    pr(p)%elemental = elem
    pr(p)%once = once
    pr(p)%simple = simple
    pr(p)%pure = pure .or. simple .or. (elem .and. .not. impure)
    if (simple .and. (pure .or. impure)) call fail("'simple' cannot be combined with 'pure' or 'impure'")
    if (pure .and. impure) call fail("'pure' and 'impure' exclude each other")
    if (host > 0) then
      if (pr(host)%pure .and. .not. pr(p)%pure) &
        call fail("internal procedures of a pure procedure must be pure: '" // trim(nm) // "'")
      if (pr(host)%simple .and. .not. pr(p)%simple) &
        call fail("internal procedures of a simple procedure must be simple: '" // trim(nm) // "'")
    end if
    pr(p)%label = 0
    if (face /= 0) pr(p)%label = pr(face)%label
    if (face == 0) pr(p)%label = newlabel()
    curscope = new_scope(nm, SC_PROC, home)
    pr(p)%scope = curscope
    sc(curscope)%proc = p
    if (accept('(')) then
      if (.not. accept(')')) then
        do
          if (pr(p)%nargs == MAXARG) call fail('too many arguments')
          w = get_name()
          if (w == nm) call fail("argument '" // trim(nm) // "' has the name of the procedure")
          a = new_symbol(w, C_VAR)
          sy(a)%isdummy = .true.
          sy(a)%store = S_DUMMY
          pr(p)%nargs = pr(p)%nargs + 1
          pr(p)%arg(pr(p)%nargs) = a
          if (accept(')')) exit
          call expect(',')
        end do
      end if
    else if (isfun) then
      call expect('(')
    end if
    if (is_name('bind')) call bind_clause(p)
    if (isfun) then
      w = nm
      if (accept_name('result')) then
        call expect('(')
        w = get_name()
        if (w == nm) call fail("result(" // trim(nm) // ') must not have the name of the function')
        call expect(')')
      end if
      if (is_name('bind') .and. .not. pr(p)%bindc) call bind_clause(p)
      a = new_symbol(w, C_VAR)
      sy(a)%isresult = .true.
      if (ty == TY_CHR) sy(a)%clen = clen
      sy(a)%ty = ty
      sy(a)%kd = kd
      pr(p)%result = a
    end if
    call expect_eos()
    pr(p)%body = ip
    if (after /= 0) then
      pr(p)%spec = ip
      pr(p)%body = after
      ip = after
    end if
  end subroutine heading

  subroutine bind_clause(p)                ! bind(c [, name = '...'])
    integer, intent(in) :: p
    ip = ip + 1
    call expect('(')
    if (.not. accept_name('c')) call fail("'c' expected" // found())
    if (accept(',')) then
      if (.not. accept_name('name')) call fail("'name=' expected" // found())
      call expect('=')
      if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_STR) ip = ip + 1          ! c_char_'...'
      if (tk_type(ip) /= T_STR) call fail('the name must be a character constant' // found())
      pr(p)%cname_at = tk_pos(ip)
      pr(p)%cname_len = tk_len(ip)
      do while (pr(p)%cname_len > 0)       ! blanks around it do not count
        if (pool(pr(p)%cname_at + 1) == ' ') then
          pr(p)%cname_at = pr(p)%cname_at + 1
        else if (pool(pr(p)%cname_at + pr(p)%cname_len) /= ' ') then
          exit
        end if
        pr(p)%cname_len = pr(p)%cname_len - 1
      end do
      if (pr(p)%cname_len > 120) call fail('this name is too long')
      ip = ip + 1
    end if
    call expect(')')
    if (.not. x64) call fail('procedures with bind(c) are only possible in 64-bit programs')
    if (pr(p)%hostproc > 0) call fail('an internal procedure of a procedure cannot have bind(c)')
    if (pr(p)%elemental) call fail('an elemental procedure cannot have bind(c)')
    if (pr(p)%generic) call fail('a generic procedure cannot have bind(c)')
    pr(p)%bindc = .true.
    pr(p)%centry = newlabel()
    if (pr(p)%face /= 0) pr(p)%centry = pr(pr(p)%face)%centry
  end subroutine bind_clause

  subroutine check_c_procedure(p)          ! are the arguments and the result possible in C?
    integer, intent(in) :: p
    integer :: i, s
    character(len=2 * NAMELEN + 40) :: what
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      what = "argument '" // trim(sy(s)%name) // "' of '" // trim(pr(p)%name) // "', which has bind(c),"
      if (sy(s)%cls == C_PROC) then
        if (.not. pr(sy(s)%proc)%bindc) call fail_at(pr(p)%line, trim(what) // ' needs an interface with bind(c)')
        cycle
      end if
      if (sy(s)%ashape) call fail_at(pr(p)%line, trim(what) // ' cannot be an assumed-shape array; use (*) or (n)')
      if (sy(s)%alloc .or. sy(s)%pointer) &
        call fail_at(pr(p)%line, trim(what) // ' cannot be a pointer or allocatable; use type(c_ptr)')
      if (sy(s)%value /= 0 .and. sy(s)%rank > 0) call fail_at(pr(p)%line, trim(what) // ' cannot be an array with value')
      call check_c_type(sy(s)%ty, sy(s)%kd, sy(s)%clen, trim(what), pr(p)%line)
    end do
    s = pr(p)%result
    if (s == 0) return
    what = "the result of '" // trim(pr(p)%name) // "', which has bind(c),"
    if (sy(s)%rank > 0 .or. sy(s)%alloc .or. sy(s)%pointer) &
      call fail_at(pr(p)%line, trim(what) // ' cannot be an array, a pointer or allocatable; use type(c_ptr)')
    if (sy(s)%ty == TY_CHR) call fail_at(pr(p)%line, trim(what) // ' cannot be a character yet')
    call check_c_type(sy(s)%ty, sy(s)%kd, sy(s)%clen, trim(what), pr(p)%line)
  end subroutine check_c_procedure

  subroutine finish_arguments(p)
    integer, intent(in) :: p
    integer :: i, s, off, d
    off = ARG1
    if (pr(p)%hostproc > 0) off = ARG1 + WORD
    s = pr(p)%result
    if (s /= 0) then
      if (sy(s)%rank > 0 .or. by_address(sy(s)%ty) .or. sy(s)%ty == TY_CHR .or. sy(s)%pointer) &
        off = off + WORD                      ! place for the result, provided by the caller
    end if
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      if (sy(s)%cls == C_PROC) then        ! dummy procedure: address and static link
        if (pr(p)%pure .and. .not. pr(sy(s)%proc)%pure) &
          call fail_at(pr(p)%line, "the dummy procedure '" // trim(sy(s)%name) // "' of a pure procedure must be pure")
        if (pr(p)%simple .and. .not. pr(sy(s)%proc)%simple) &
          call fail_at(pr(p)%line, "the dummy procedure '" // trim(sy(s)%name) // &
                       "' of a simple procedure must be simple")
        if (pr(p)%elemental) call fail_at(pr(p)%line, 'an elemental procedure cannot have dummy procedures')
        sy(s)%addr = off
        off = off + PAIR
        cycle
      end if
      if (sy(s)%ty == TY_NONE) call fail_at(pr(p)%line, "argument '" // trim(sy(s)%name) // "' is not declared")
      if (pr(p)%pure .and. pr(p)%result /= 0 .and. sy(s)%intent /= 1) &
        call fail_at(pr(p)%line, "argument '" // trim(sy(s)%name) // "' of a pure function must be intent(in)")
      sy(s)%addr = off
      off = off + WORD
      if (two_words(s)) off = off + WORD
      if (sy(s)%ashape) then
        sy(s)%dslot = temp(desc_size(sy(s)%rank))
      else if (.not. sy(s)%constshape .and. .not. has_desc(s)) then
        do d = 1, sy(s)%rank
          sy(s)%slot(d) = temp(PAIR)
        end do
      end if
    end do
    s = pr(p)%result
    if (s /= 0) then
      if (sy(s)%poly .and. sy(s)%rank > 0) call fail_at(pr(p)%line, 'a polymorphic array as function result is not supported yet')
      if (sy(s)%ty == TY_NONE) call fail_at(pr(p)%line, "function result '" // trim(sy(s)%name) // "' is not declared")
      if (sy(s)%rank == 0 .and. sy(s)%alloc .and. .not. sy(s)%deflen .and. sy(s)%ty /= TY_DER) call fail_at(pr(p)%line, &
        'allocatable scalars as function results are only supported for derived types yet')
      if (sy(s)%pointer .or. (sy(s)%rank == 0 .and. sy(s)%alloc .and. sy(s)%ty == TY_DER)) then ! descriptor of the caller
        if (pr(p)%elemental) call fail_at(pr(p)%line, 'the result of an elemental function cannot be a pointer or allocatable')
        sy(s)%store = S_DUMMY
        sy(s)%addr = ARG1
        if (pr(p)%hostproc > 0) sy(s)%addr = ARG1 + WORD
        if (sy(s)%rank > 0) sy(s)%constshape = .false.
      else if (sy(s)%rank > 0) then
        if (pr(p)%elemental) call fail_at(pr(p)%line, 'the result of an elemental function must be a scalar')
        sy(s)%store = S_DUMMY
        sy(s)%addr = ARG1
        if (pr(p)%hostproc > 0) sy(s)%addr = ARG1 + WORD
        if (sy(s)%constshape .and. .not. sy(s)%alloc .and. (numeric(sy(s)%ty) .or. sy(s)%ty == TY_LOG)) &
          sy(s)%inplace = real(product(real(sy(s)%ext(1:sy(s)%rank))) * esize(s)) <= 2048
        if (sy(s)%inplace) then            ! an array at this address
          sy(s)%store = S_BASED
          sy(s)%bslot = sy(s)%addr
          sy(s)%addr = 0
        else
          if (.not. sy(s)%alloc) sy(s)%automatic = .true.
          sy(s)%constshape = .false.
        end if
      else if (sy(s)%ty == TY_CHR) then    ! (address, length) in the frame
        sy(s)%store = S_DUMMY
        if (sy(s)%deflen) sy(s)%store = S_FRAME
        sy(s)%addr = temp(PAIR)
      else if (by_address(sy(s)%ty)) then
        sy(s)%store = S_BASED
        sy(s)%bslot = ARG1
        if (pr(p)%hostproc > 0) sy(s)%bslot = ARG1 + WORD
        sy(s)%addr = 0
      else
        sy(s)%store = S_FRAME
        sy(s)%addr = temp(sy(s)%kd)
      end if
    end if
    do s = sc(pr(p)%scope)%firstsym, nsym  ! components in specification expressions like real :: work(self%n)
      if (sy(s)%scope == pr(p)%scope .and. sy(s)%isclone .and. sy(s)%parent /= 0) call place_clone(s)
    end do
    if (pr(p)%bindc) call check_c_procedure(p)
    if (pr(p)%elemental) then
      if (pr(p)%result /= 0) then
        if (by_value(sy(pr(p)%result)%lenn)) call fail_at(pr(p)%line, &
          'the length of the result of an elemental function cannot depend on the value of an argument')
      end if
      do i = 1, pr(p)%nargs
        if (sy(pr(p)%arg(i))%rank > 0) &
          call fail_at(pr(p)%line, 'arguments of an elemental procedure must be scalars')
        if (sy(pr(p)%arg(i))%pointer) &
          call fail_at(pr(p)%line, 'arguments of an elemental procedure cannot be pointers')
        if (sy(pr(p)%arg(i))%alloc) &
          call fail_at(pr(p)%line, 'arguments of an elemental procedure cannot be allocatable')
      end do
    end if
  end subroutine finish_arguments

  recursive logical function by_value(n) result(r)         ! does the tree n use the value of an argument?
    integer, intent(in) :: n
    integer :: k
    r = .false.
    if (n == 0) return
    if (nd(n)%op == N_INTR .and. nd(n)%ival == I_LEN .or. nd(n)%op == N_SIZE) return
    if (nd(n)%op == N_VAR) then
      r = sy(nd(n)%sym)%isdummy
      return
    end if
    k = nd(n)%a
    do while (k /= 0 .and. .not. r)
      r = by_value(k)
      k = nd(k)%next
    end do
    if (.not. r) r = by_value(nd(n)%b)
    if (.not. r) r = by_value(nd(n)%c)
  end function by_value

  ! several times, if streams (m_loop) and variables in registers (m_opt) are used
  subroutine gen_body(framesize, p)
    integer, intent(in) :: framesize, p
    type(code_state) :: start
    integer, allocatable :: adapters(:), symbols(:)
    integer :: old(15), begin, contained_at, first_place, line
    if (.not. (x64 .and. opt_registers)) then
      call translate_body(framesize, p)
      return
    end if
    call reserve()
    call save_state(start)
    allocate(adapters(nproc), symbols(nscope))
    symbols = sc(1:nscope)%lastsym
    adapters = pr(1:nproc)%adapter
    old = [nsym, nnode, nscope, nuse, nge, nimport, nproc, ntype, nbound, nface, nalias, nstr, fresh, curscope, infos_made]
    begin = ip
    line = check_line
    first_place = nplace
    if (.not. opt_check) call start_plans()
    call start_vectors()
    call start_recording()
    call translate_body(framesize, p)
    recording = .false.
    if (nproc == old(7) .and. ntype == old(8)) then
      contained_at = 0
      if (is_name('contains')) contained_at = ip
      call finish_plans(contained_at > 0)
      call finish_vectors()
      if (planning == PLAN_USE) then
        call list_clones()
        call renumber_vectors()
      end if
      if (planning == PLAN_USE) then
        call again()
        call start_recording()
        call translate_body(framesize, p)
        recording = .false.
      end if
      call choose_homes(start, old(14), fmax, contained_at, first_place)
      if (nhome > 0) then
        call again()
        call translate_body(framesize, p)
      end if
    end if
    quiet = .false.
    planning = PLAN_OFF
    call no_homes()
    nplace = first_place
    if (nproc == old(7) .and. ntype == old(8)) call forget()

  contains

    subroutine again()                     ! back to the start
      call restore_state(start, infos_made /= old(15))
      if (infos_made /= old(15)) then      ! what was made stays; the next translation needs the same places
        call save_state(start)
        old(15) = infos_made
      end if
      pr(1:nproc)%adapter = adapters
      call forget()
      fresh = old(13)
      curscope = old(14)
      ip = begin
      check_line = line
      nplace = first_place
      quiet = .true.
      call make_clones()
    end subroutine again

    subroutine forget()                    ! the symbols of the procedure's statements
      integer :: i
      call forget_symbols(old(1), symbols)
      do i = old(4) + 1, nuse
        us(i) = use_t()
      end do
      do i = old(5) + 1, nge
        ge(i) = generic_t()
      end do
      nnode = old(2)
      nuse = old(4)
      nge = old(5)
      nimport = old(6)
      nbound = old(9)
      nface = old(10)
      nalias = old(11)
      nstr = old(12)
    end subroutine forget
  end subroutine gen_body

  subroutine translate_body(framesize, p)
    integer, intent(in) :: framesize, p
    integer :: patch, s, i, d, nstr0, hidden
    ftop = framesize
    fmax = framesize
    strmark = temp(WORD)
    exitmark = temp(WORD)
    nstr0 = nstr
    hidden = 0
    fdepth = 0
    nloop = 0
    first_loop = 1
    spent_total = 0
    guarded = .false.
    guarded_here = .false.
    dead = .false.
    returned = .false.
    gone_always = .false.
    mask_slot = 0
    ncounted = 0
    cur_loop = 0
    call reserve()
    retlabel = newlabel()
    if (x64) call start_places(curscope)
    if (p > 0) then
      call note_event(EV_PROC, name_number(pr(p)%name, pr(p)%line), mod(pr(p)%line, LINEBASE))
    else
      call note_event(EV_PROC, name_number(sc(curscope)%name, tk_line(ip)), mod(tk_line(ip), LINEBASE))
    end if
    patch = enter_procedure()
    if (p > 0) then
      check_line = pr(p)%line
      call array_arguments(p)
      call copy_values(pr(p)%scope, pr(p)%arg, pr(p)%arg, pr(p)%nargs)
      do i = 1, pr(p)%nargs                ! bounds of adjustable dummy arrays
        s = pr(p)%arg(i)
        if (sy(s)%constshape .or. has_desc(s)) cycle
        do d = 1, sy(s)%rank
          if (sy(s)%lbn(d) == 0) then
            call load_imm(EAX, sy(s)%lb(d))
          else
            call gen_index(sy(s)%lbn(d))
          end if
          call store_word(EAX, frame(sy(s)%slot(d)))
          if (sy(s)%ubn(d) == 0) then
            call load_imm(EAX, 0)          ! assumed size
          else
            call gen_index(sy(s)%ubn(d))
            call load_op_word(OP_SUB, EAX, frame(sy(s)%slot(d)))
            call inc_reg(EAX)              ! negative extents become 0
            call clamp_eax()
          end if
          call store_word(EAX, frame(sy(s)%slot(d) + WORD))
        end do
      end do
      hidden = ARG1
      if (pr(p)%hostproc > 0) hidden = ARG1 + WORD
      call string_setup(p, hidden, nstr0)
      if (co_scope /= 0) call coarray_arguments(p)
      if (opt_check .and. .not. pr(p)%creator) call check_dummies(p)
      call reset_arguments(p)
      call enter_scope(pr(p)%scope, pr(p)%line)
    else
      call save_mark(strmark)
      if (co_scope /= 0) call start_images()
      call create_static()
    end if
    body_start = ip
    call block()
    call setlabel(retlabel)
    if (p > 0) then
      call leave_scope(pr(p)%scope)
      if (nstr > nstr0) call release_strings(exitmark)
      call deferred_result(p, hidden)
      s = pr(p)%result
      if (s /= 0) then
        if (sy(s)%rank > 0 .or. by_address(sy(s)%ty) .or. sy(s)%ty == TY_CHR .or. sy(s)%pointer) then
          continue
        else if (sy(s)%ty == TY_REAL) then
          call fload(sy(s)%kd, frame(sy(s)%addr))
        else if (sy(s)%kd == 8) then
          call load_long(frame(sy(s)%addr))
        else
          call load_int(EAX, frame(sy(s)%addr))
        end if
      end if
    end if
    call leave_procedure(patch, fmax)
    if (p > 0) then
      if (pr(p)%result > 0) call end_of_reals()
    end if
  end subroutine translate_body

  ! arguments with the attribute value: the local variables of scope get the values of the hidden arguments,
  ! which are now known as now(1:n)
  recursive subroutine copy_values(scope, args, now, n)
    integer, intent(in) :: scope, args(:), now(:), n
    integer :: s, i, k, r, old
    logical :: old_plain
    do s = sc(scope)%firstsym, nsym
      if (sy(s)%scope /= scope .or. sy(s)%value <= 0) cycle
      do i = 1, n
        if (args(i) == sy(s)%value) exit
      end do
      k = now(i)
      if (sy(k)%alias /= 0) k = sy(k)%alias
      if (sy(k)%cls == C_PARAM .and. sy(k)%ty == TY_LOG .and. sy(k)%rank == 0) then
        r = mk_log(sy(k)%ival /= 0)
      else
        r = whole_node(k)
      end if
      old = fresh
      old_plain = plain_assignment
      call note_statement()                ! like an assignment at the start of the body
      plain_assignment = .true.
      if (has_alloc_comp(sy(s)%ty, sy(s)%kd)) call init_object(whole_node(s), total_size(s))
      fresh = 1                            ! there is no old value
      call assign(whole_node(s), r)
      fresh = old
      plain_assignment = old_plain
    end do
  end subroutine copy_values

  ! is the scalar value argument s of the procedure p never changed? In a pure function only some statements could
  logical function unchanged(p, s)
    integer, intent(in) :: p, s
    integer :: t
    unchanged = .false.
    if (.not. pr(p)%pure .or. pr(p)%result == 0 .or. sy(s)%rank > 0 .or. sy(s)%target) return
    if (.not. any(sy(s)%ty == [TY_INT, TY_REAL, TY_LOG, TY_CPX])) return
    do t = pr(p)%body, pr(p)%body + pr(p)%length - 1
      if (tk_type(t) /= T_NAME) cycle
      select case (tk_text(t))
      case ('call', 'allocate', 'deallocate', 'concurrent', 'associate', 'block', 'forall')
        return
      end select
      if (tk_text(t) /= sy(s)%name) cycle
      if (tk_type(t+1) == T_OP .and. any(tk_text(t+1) == [character(len=2) :: '=', '%', '=>'])) return
    end do
    unchanged = .true.
  end function unchanged

  ! on entry: copy the descriptors of assumed-shape arguments (with this procedure's lower
  ! bounds) and deallocate allocatable intent(out) arguments
  subroutine array_arguments(p)
    integer, intent(in) :: p
    integer :: i, s, d
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      if (sy(s)%ashape) then
        do d = 1, sy(s)%rank
          if (sy(s)%lbn(d) == 0) then
            call store_const_word(dim_op(s, d, 0), sy(s)%lb(d))
          else
            call gen_index(sy(s)%lbn(d))
            call store_word(EAX, dim_op(s, d, 0))
          end if
        end do
        call load_word(EAX, frame(sy(s)%addr))
        if (x64) then
          call take_shape(sy(s)%dslot, sy(s)%rank)
        else
          call lea(EBX, frame(sy(s)%dslot))
          call load_imm(ECX, sy(s)%rank)
          call callrt(RT_ASHAPE)
        end if
      else if (sy(s)%alloc .and. sy(s)%intent == 2) then
        d = newlabel()
        call const_op_word(OP_CMP, frame(sy(s)%addr), 0)
        call jcc(CC_E, d)
        call gen_dealloc(s)
        call setlabel(d)
      else if (sy(s)%pointer .and. sy(s)%intent == 2) then
        d = newlabel()
        call const_op_word(OP_CMP, frame(sy(s)%addr), 0)
        call jcc(CC_E, d)
        call store_const_word(desc_op(s, 0), 0)
        call setlabel(d)
      end if
    end do
  end subroutine array_arguments

  ! lengths of string arguments, storage for a string result and for strings of variable length
  subroutine string_setup(p, hidden, nstr0)
    integer, intent(in) :: p, hidden
    integer, intent(inout) :: nstr0
    integer :: i, s
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      if (sy(s)%lenn == 0) cycle
      call gen_int(sy(s)%lenn)
      call store_word(EAX, frame(sy(s)%addr + WORD))
    end do
    s = pr(p)%result
    if (s /= 0) then
      if (sy(s)%ty == TY_CHR .and. sy(s)%rank == 0 .and. .not. sy(s)%deflen .and. .not. sy(s)%pointer) then
        call string_storage(s)
        call load_word(ECX, frame(hidden))
        call load_word(EAX, frame(sy(s)%addr))
        call load_word(EDX, frame(sy(s)%addr + WORD))
        call store_word(EAX, indirect(ECX, 0))
        call store_word(EDX, indirect(ECX, WORD))
      end if
    end if
    nstr0 = nstr
    call save_mark(exitmark)
    do s = 1, nsym
      if (sy(s)%scope /= pr(p)%scope .or. sy(s)%isclone .or. sy(s)%isdummy .or. sy(s)%isresult) cycle
      if (sy(s)%lenn == 0 .or. sy(s)%rank > 0) cycle
      call string_storage(s)
      nstr = nstr + 1
    end do
    call save_mark(strmark)
  end subroutine string_setup

  subroutine string_storage(s)             ! for the pair (address, length) of s
    integer, intent(in) :: s
    if (sy(s)%lenn /= 0) then
      call gen_int(sy(s)%lenn)
      call clamp_eax()
    else
      call load_imm(EAX, sy(s)%clen)
    end if
    call store_word(EAX, frame(sy(s)%addr + WORD))
    call callrt(RT_SALLOC)
    call store_word(EAX, frame(sy(s)%addr))
  end subroutine string_storage

  subroutine deferred_result(p, hidden)    ! character(len=:), allocatable: hand over a copy
    integer, intent(in) :: p, hidden
    integer :: s, l
    s = pr(p)%result
    if (s == 0) return
    if (.not. sy(s)%deflen .or. sy(s)%pointer .or. sy(s)%rank > 0) return
    l = newlabel()
    call load_word(EAX, frame(sy(s)%addr))
    call load_word(EDX, frame(sy(s)%addr + WORD))
    call test_reg(EAX)
    call jcc(CC_NE, l)
    call load_imm(EDX, 0)
    call setlabel(l)
    call callrt(RT_SCOPY)
    call load_word(ECX, frame(hidden))
    call store_word(EAX, indirect(ECX, 0))
    call store_word(EDX, indirect(ECX, WORD))
    call lea(EAX, frame(sy(s)%addr))
    call callrt(RT_DEALLOC)
  end subroutine deferred_result

  ! the body of procedure p in place of a call, in a scope of its own that knows the arguments, local
  ! variables and the result by new symbols. The names that are not variables are found in the scope of
  ! the procedure itself. result_at: frame place for the result; target: or variable for it
  recursive subroutine inline_body(p, how, what, result_at, target)
    integer, intent(in) :: p, how(:), what(:), result_at, target
    integer :: scope, s, q, i, d, home, old_ip, old_line, old_label, old_first, old_nodes, old_none, old_conc, old_fresh, old_slot
    integer :: old_places(5)
    logical :: old_flags(7)
    logical :: old_quiet, old_plain, is_argument
    integer :: copies(MAXARG)
    old_ip = ip
    old_line = check_line
    old_label = retlabel
    old_first = first_loop
    old_nodes = nnode
    old_none = none_scope
    old_conc = conc_depth
    old_fresh = fresh
    old_slot = fresh_slot
    old_quiet = quiet
    old_plain = plain_assignment
    old_places = [mask_slot, gone_slot, rest_slot, vec_kind, vec_loop]
    old_flags = [gone, guarded, dead, returned, gone_always, guarded_here, in_loop]
    mask_slot = 0                          ! the variables that it changes are its own
    gone = .false.
    guarded_here = .false.
    returned = .false.
    gone_always = .false.
    if (vec_kind > 0) then
      gone_slot = temp(vector_bytes)
      rest_slot = temp(vector_bytes)
    end if
    home = curscope
    inline_depth = inline_depth + 1
    active(inline_depth) = p
    call note_event(EV_INLINE, name_number(pr(p)%name, pr(p)%line), mod(pr(p)%line, LINEBASE))
    quiet = .true.
    fresh = 0
    none_scope = 0
    conc_depth = 0
    first_loop = nloop + 1
    retlabel = newlabel()
    scope = new_scope(' ', SC_BLOCK, pr(p)%scope)
    sc(scope)%inline_in = home
    ! --- symbols
    s = sc(pr(p)%scope)%lastsym
    do while (s /= 0)
      if (sy(s)%cls /= C_VAR .or. sy(s)%keep) then
        s = sy(s)%prevsym
        cycle
      end if
      is_argument = .false.
      do i = 1, pr(p)%nargs
        if (pr(p)%arg(i) == s) then
          is_argument = .true.
          exit
        end if
      end do
      call more_symbols()
      nsym = nsym + 1
      q = nsym
      sy(q) = sy(s)
      sy(q)%scope = scope
      sy(q)%prevsym = sc(scope)%lastsym
      sc(scope)%lastsym = q
      sy(q)%firstclone = 0
      sy(q)%nextclone = 0
      sy(q)%loopvar = .false.
      sy(q)%given = 0
      if (sy(q)%value > 0) then            ! or the name of the argument, if there is no need for a copy
        if (unchanged(p, s)) then
          sc(scope)%lastsym = sy(q)%prevsym
          sy(q) = symbol()
          nsym = nsym - 1
          s = sy(s)%prevsym
          cycle
        end if
      else if (sy(q)%value < 0) then       ! the name belongs to the local variable, if there is one
        if (.not. unchanged(p, s)) sy(q)%name = '(value)'
      end if
      if (is_argument) then
        copies(i) = q
        sy(q)%given = merge(2, 1, how(i) == AS_ABSENCE)
        sy(q)%optional = .false.
        select case (how(i))
        case (AS_NAME)
          sy(q)%alias = what(i)
          sy(q)%scope = 0                  ! only a name
        case (AS_CONSTANT)
          sy(q)%cls = C_PARAM
          sy(q)%ival = what(i)
        case (AS_PLACE)
          sy(q)%store = S_FRAME
          sy(q)%addr = what(i)
          sy(q)%poly = .false.
          sy(q)%keep = .true.              ! it belongs to the caller: nothing is initialized or freed
          sy(q)%packed = vec_kind > 0
        case (AS_ADDRESS)
          sy(q)%addr = what(i)
          sy(q)%poly = .false.
        case (AS_REFERENCE)
          sy(q)%addr = what(i)
          if (sy(q)%ashape) sy(q)%dslot = temp(desc_size(sy(q)%rank))
        case default
          sy(q)%addr = temp(PAIR)
          call store_const_word(frame(sy(q)%addr), 0)
          if (sy(q)%ashape) sy(q)%dslot = temp(desc_size(sy(q)%rank))
        end select
      else if (s == pr(p)%result) then
        if (target /= 0) then
          sy(q)%alias = nd(target)%sym
          sy(q)%scope = 0
        else
          sy(q)%store = S_FRAME
          sy(q)%addr = result_at
          sy(q)%packed = vec_kind > 0
        end if
      else if (sy(q)%store == S_FRAME) then
        if (vec_kind > 0 .and. sy(q)%ty == TY_REAL .and. sy(q)%rank == 0) then
          sy(q)%packed = .true.
          sy(q)%addr = temp(vector_bytes)
        else
          sy(q)%addr = temp(storage(q))
        end if
      end if
      s = sy(s)%prevsym
    end do
    curscope = scope
    do i = 1, pr(p)%nargs
      q = copies(i)
      if (how(i) /= AS_REFERENCE .or. .not. sy(q)%ashape) cycle
      do d = 1, sy(q)%rank
        call store_const_word(dim_op(q, d, 0), sy(q)%lb(d))
      end do
      call load_word(EAX, frame(sy(q)%addr))
      call take_shape(sy(q)%dslot, sy(q)%rank)
    end do
    do i = 1, pr(p)%nargs                  ! default values for intent(out)
      q = copies(i)
      if (sy(q)%intent /= 2 .or. how(i) == AS_ABSENCE .or. how(i) == AS_NAME .or. sy(q)%rank > 0) cycle
      if (needs_init(sy(q)%ty, sy(q)%kd) .or. sy(q)%poly) call reset_object(whole_node(q))
    end do
    if (target /= 0) then
      if (needs_init(nd(target)%ty, nd(target)%kd)) call init_object(target, 1)
    end if
    call copy_values(scope, pr(p)%arg, copies, pr(p)%nargs)
    call enter_scope(scope, pr(p)%line)
    ! --- statements
    ip = pr(p)%body
    call block()
    call setlabel(retlabel)
    call leave_scope(scope)
    call note_event(EV_BACK, 0, 0)
    curscope = home
    ip = old_ip
    check_line = old_line
    retlabel = old_label
    first_loop = old_first
    nnode = old_nodes
    none_scope = old_none
    conc_depth = old_conc
    fresh = old_fresh
    fresh_slot = old_slot
    quiet = old_quiet
    plain_assignment = old_plain
    mask_slot = old_places(1)
    gone_slot = old_places(2)
    rest_slot = old_places(3)
    vec_kind = old_places(4)
    vec_loop = old_places(5)
    gone = old_flags(1)
    guarded = old_flags(2)
    dead = old_flags(3)
    returned = old_flags(4)
    gone_always = old_flags(5)
    guarded_here = old_flags(6)
    in_loop = old_flags(7)
    active(inline_depth) = 0
    inline_depth = inline_depth - 1
  end subroutine inline_body

  subroutine reset_arguments(p)            ! default values for intent(out) objects
    integer, intent(in) :: p
    integer :: i, s, n, save_top, lab
    type(nest_t) :: c
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      if (sy(s)%intent /= 2 .or. sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%assumed_size) cycle
      if (.not. needs_init(sy(s)%ty, sy(s)%kd) .and. .not. sy(s)%poly) cycle
      save_top = ftop
      lab = newlabel()
      if (sy(s)%optional) then
        call const_op_word(OP_CMP, frame(sy(s)%addr), 0)
        call jcc(CC_E, lab)
      end if
      n = whole_node(s)
      if (sy(s)%rank > 0) then
        c = nest_t()
        c%rank = sy(s)%rank
        call prepare(n, c)
        call nest_start(c)
        call reset_object(n)
        call nest_end(c)
        call nest_free(c)
      else
        call reset_object(n)
      end if
      call setlabel(lab)
      ftop = save_top
    end do
  end subroutine reset_arguments

  ! at the start of the program: variables that are not created again and again
  subroutine create_static()
    integer :: s, last
    last = nsym
    do s = 1, last
      if (sy(s)%cls /= C_VAR .or. sy(s)%ty /= TY_DER .or. sy(s)%isclone .or. sy(s)%isdummy .or. sy(s)%isresult) cycle
      if (sy(s)%store /= S_BSS .and. sy(s)%store /= S_DATA .and. sy(s)%scope /= curscope) cycle
      if (has_desc(s) .or. .not. td(sy(s)%kd)%creates) cycle
      if (sc(sy(s)%scope)%kind == SC_BLOCK .and. .not. sy(s)%keep) cycle
      call create_object(whole_node(s), total_size(s), sy(s)%lens)
    end do
  end subroutine create_static

  subroutine reset_object(n)
    integer, intent(in) :: n
    type(opnd) :: o
    integer :: d, lens
    lens = 0
    if (td(nd(n)%kd)%creates .and. .not. is_class(n)) lens = kept_lengths(lens_of(n))    ! they stay
    if (is_class(n)) then
      d = ptr_desc(n)
      call load_word(EAX, frame(d))
      call load_imm(ECX, merge(1 + FL_ARRAY, 1, nd(n)%op == N_CUR))
      call load_word(EDX, frame(d + WORD))
      call callrt(RT_TFREE)
      call init_new_object(d, d + WORD)
      return
    end if
    if (has_alloc_comp(nd(n)%ty, nd(n)%kd)) then
      call gen_addr(n, o)
      call lea(EAX, o)
      call load_imm(ECX, merge(1 + FL_ARRAY, 1, nd(n)%rank > 0 .or. nd(n)%op == N_CUR))
      call load_type_info(EDX, nd(n)%kd)
      call callrt(RT_TFREE)
    end if
    call default_object(n, 1)
    if (td(nd(n)%kd)%creates) call create_object(n, 1, lens)
  end subroutine reset_object

  subroutine init_object(n, count)
    integer, intent(in) :: n, count
    call default_object(n, count)
    if (td(nd(n)%kd)%creates) call create_object(n, count, sy(nd(n)%sym)%lens)
  end subroutine init_object

  subroutine create_object(n, count, lens)
    integer, intent(in) :: n, count, lens
    type(opnd) :: o
    call gen_addr(n, o)
    call lea(EAX, o)
    call load_imm(ECX, count)
    call create_objects(nd(n)%kd, lens)
  end subroutine create_object

  subroutine default_object(n, count)
    integer, intent(in) :: n, count
    type(opnd) :: o
    integer :: old
    logical :: ok
    if (inlining .and. count == 1 .and. nd(n)%op == N_VAR .and. nd(n)%bind == 0 .and. .not. is_class(n)) then
      ok = only_scalars(nd(n)%kd) .and. .not. has_desc(nd(n)%sym)
      if (ok) ok = init_components(n, .false.)
      if (ok) then
        old = fresh
        fresh = 1
        ok = init_components(n, .true.)
        fresh = old
        return
      end if
    end if
    call gen_addr(n, o)
    call lea(EAX, o)
    call load_imm(ECX, count)
    call load_type_info(EDX, nd(n)%kd)
    call callrt(RT_TINIT)
  end subroutine default_object

  ! variables that live as long as the procedure or block construct runs: allocatables start
  ! unallocated, objects with default values are set, automatic arrays get their storage
  recursive subroutine enter_scope(scope, line)
    integer, intent(in) :: scope, line
    integer :: s, d, t, save_top
    do s = sc(scope)%firstsym, nsym
      if (sy(s)%scope /= scope .or. sy(s)%isclone .or. sy(s)%value > 0) cycle
      if (sy(s)%isresult .and. (sy(s)%pointer .or. (sy(s)%rank == 0 .and. sy(s)%alloc .and. sy(s)%ty == TY_DER))) then
        call store_const_word(desc_op(s, 0), 0)
        cycle
      end if
      if (sy(s)%isresult .and. sy(s)%rank == 0 .and. needs_init(sy(s)%ty, sy(s)%kd)) &
        call init_object(whole_node(s), 1)
      if (.not. (is_temporary(s) .or. (sy(s)%isresult .and. sy(s)%store == S_FRAME))) cycle
      if (sy(s)%alloc .or. sy(s)%automatic .or. sy(s)%pointer) then
        call store_const_word(desc_op(s, 0), 0)
      else if (needs_init(sy(s)%ty, sy(s)%kd)) then
        call init_object(whole_node(s), total_size(s))
      end if
    end do
    do s = sc(scope)%firstsym, nsym
      if (sy(s)%scope /= scope .or. .not. sy(s)%automatic .or. sy(s)%isclone) cycle
      save_top = ftop
      t = temp(PAIR * sy(s)%rank)
      do d = 1, sy(s)%rank
        if (sy(s)%lbn(d) == 0) then
          call store_const_word(frame(t + PAIR * (d - 1)), sy(s)%lb(d))
        else
          call gen_index(sy(s)%lbn(d))
          call store_word(EAX, frame(t + PAIR * (d - 1)))
        end if
        if (sy(s)%ubn(d) == 0) then
          call load_imm(EAX, sy(s)%lb(d) + sy(s)%ext(d) - 1)
        else
          call gen_index(sy(s)%ubn(d))
        end if
        call store_word(EAX, frame(t + PAIR * (d - 1) + WORD))
      end do
      d = 0
      if (own_length(s)) then              ! character(len=n) :: s(m)
        call gen_int(sy(s)%lenn)
        call clamp_eax()
        d = temp(WORD)
        call store_word(EAX, frame(d))
      end if
      call allocate_call(s, t, d)
      call check_status(line)
      if (needs_init(sy(s)%ty, sy(s)%kd)) call init_array_elements(s)
      alloc_lens = 0
      call create_allocated(s, 0)
      ftop = save_top
    end do
  end subroutine enter_scope

  logical function is_temporary(s)         ! storage reused with every entry of the scope
    integer, intent(in) :: s
    is_temporary = sy(s)%store == S_FRAME .or. (sy(s)%store == S_BSS .and. sc(sy(s)%scope)%kind == SC_BLOCK)
    if (sy(s)%keep .or. sy(s)%isclone .or. sy(s)%isresult) is_temporary = .false.
  end function is_temporary

  subroutine leave_scope(scope)            ! frees allocatable and automatic variables
    integer, intent(in) :: scope
    type(opnd) :: o
    integer :: s
    do s = sc(scope)%firstsym, nsym
      if (sy(s)%scope /= scope) cycle
      if (.not. is_temporary(s) .or. sy(s)%pointer) cycle
      if (sy(s)%alloc .or. sy(s)%automatic) then
        call gen_dealloc(s)
      else if (has_alloc_comp(sy(s)%ty, sy(s)%kd)) then
        o = base_op(s)
        call lea(EAX, o)
        call load_imm(ECX, total_size(s) + merge(FL_ARRAY, 0, sy(s)%rank > 0) + merge(FL_NOFINAL, 0, sy(s)%nofinal))
        call load_type_info(EDX, sy(s)%kd)
        call callrt(RT_TFREE)
      end if
    end do
  end subroutine leave_scope

  ! bounds are at frame offset t; status in eax. lenslot: frame word with the length of strings, or 0
  subroutine allocate_call(s, t, lenslot)
    integer, intent(in) :: s, t, lenslot
    call lea(EAX, desc_op(s, 0))
    call lea(EBX, frame(t))
    call load_imm(ECX, sy(s)%rank)
    if (own_length(s)) then
      call load_word(EDX, frame(lenslot))
    else
      call load_imm(EDX, esize(s))
    end if
    call call_allocate(s)
  end subroutine allocate_call

  ! ================================================================ declarations
  logical function is_assignment()
    is_assignment = has_operator('=')
  end function is_assignment

  logical function has_operator(text)      ! name[(...)][%name...] followed by text?
    character(len=*), intent(in) :: text
    integer :: q
    has_operator = .false.
    if (tk_type(ip) /= T_NAME) return
    q = ip + 1
    do while (tk_type(q) == T_OP)
      if (tk_text(q) == '(' .or. tk_text(q) == '[') then
        q = match_paren(q) + 1
      else if (tk_text(q) == '%') then
        q = q + 2
      else
        exit
      end if
    end do
    has_operator = tk_type(q) == T_OP .and. tk_text(q) == text
  end function has_operator

  recursive subroutine spec_part()
    logical :: impl, need, seen, imported, default
    integer :: i, acc
    character(len=16), parameter :: bad(9) = [character(len=16) :: 'common', 'equivalence', &
      'data', 'complex', 'external', 'dimension', 'parameter', 'namelist', 'enum']
    impl = .false.
    default = .false.
    need = (sc(curscope)%kind == SC_MODULE .and. sc(curscope)%parent == 0) .or. sc(curscope)%kind == SC_MAIN
    imported = .false.
    seen = .false.
    do
      call reserve()
      if (is_assignment() .or. has_operator('=>')) exit
      if (is_name('use')) then
        if (impl .or. seen .or. imported) &
          call fail("'use' must come before import, 'implicit none' and all declarations")
        call use_stmt()
      else if (is_name('import')) then
        if (impl .or. seen) call fail("'import' must come before 'implicit none' and all declarations")
        imported = .true.
        call import_stmt()
      else if (accept_name('implicit')) then
        if (sc(curscope)%kind == SC_BLOCK) call fail("'implicit' is not allowed in a block construct")
        if (.not. accept_name('none')) call fail("only 'implicit none' is allowed")
        if (impl) call fail("'implicit none' is given twice")
        if (accept('(')) ip = match_paren(ip - 1) + 1
        call expect_eos()
        impl = .true.
      else if (is_type_name() .or. is_typeof()) then
        if (need .and. .not. impl) call fail("'implicit none' is required")
        seen = .true.
        call declaration()
      else if (is_name('type')) then
        if (need .and. .not. impl) call fail("'implicit none' is required")
        seen = .true.
        call type_definition()
      else if (at_interface()) then
        if (need .and. .not. impl) call fail("'implicit none' is required")
        seen = .true.
        call interface_block()
      else if (is_name('generic') .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) /= '(') then
        if (need .and. .not. impl) call fail("'implicit none' is required")
        seen = .true.
        call generic_stmt()
      else if (is_name('procedure') .and. tk_text(ip+1) == '(') then
        seen = .true.
        call procedure_declaration()
      else if (is_name('intrinsic') .and. (tk_type(ip+1) == T_NAME .or. tk_text(ip+1) == '::')) then
        if (need .and. .not. impl) call fail("'implicit none' is required")
        seen = .true.
        ip = ip + 1
        if (accept('::')) continue
        do                                 ! only checked
          if (.not. is_intrinsic(tk_text(ip))) call fail("there is no intrinsic procedure '" // trim(tk_text(ip)) // "'")
          ip = ip + 1
          if (.not. accept(',')) exit
        end do
        call expect_eos()
      else if (sc(curscope)%kind == SC_MODULE .and. (is_name('public') .or. is_name('private'))) then
        if (sc(curscope)%parent /= 0) call fail('a submodule has no public or private names')
        if (.not. impl) call fail("'implicit none' is required")
        acc = 1
        if (is_name('private')) acc = 2
        ip = ip + 1
        if (tk_type(ip) == T_EOS) then
          if (default) call fail("'public' or 'private' for all names is given twice")
          default = .true.
          sc(curscope)%private = acc == 2
        else
          if (accept('::')) continue
          do
            if (naccess == MAXACC) call fail('too many names in access statements')
            naccess = naccess + 1
            acc_line(naccess) = tk_line(ip)
            acc_name(naccess) = generic_spec()
            acc_value(naccess) = acc
            if (.not. accept(',')) exit
          end do
        end if
        call expect_eos()
      else
        do i = 1, size(bad)
          if (is_name(trim(bad(i)))) call fail("'" // trim(bad(i)) // "' statement is not supported")
        end do
        exit
      end if
    end do
    if (need .and. .not. impl) call fail("'implicit none' is required")
    do i = 1, ntype
      if (td(i)%forward .and. td(i)%home == curscope) call fail("type '" // trim(td(i)%name) // "' is not defined")
    end do
  end subroutine spec_part

  ! name, operator(+), operator(.name.) or assignment(=)
  function generic_spec() result(name)
    character(len=NAMELEN) :: name, op
    name = get_name()
    if (.not. is_op('(')) return
    if (name == 'write' .or. name == 'read') call fail('user-defined input and output is not supported')
    if (name == 'assignment') then
      ip = ip + 1
      call expect('=')
      call expect(')')
      name = 'assignment(=)'
    else if (name == 'operator') then
      ip = ip + 1
      op = tk_text(ip)
      select case (op)
      case ('+', '-', '*', '/', '**', '//', '==', '/=', '<', '<=', '>', '>=', '.and.', '.or.', '.not.', '.eqv.', '.neqv.')
      case default
        if (tk_type(ip) /= T_OP .or. op(1:1) /= '.' .or. op == '.true.' .or. op == '.false.') &
          call fail('operator expected' // found())
      end select
      ip = ip + 1
      call expect(')')
      name = 'operator(' // trim(op) // ')'
    end if
  end function generic_spec

  subroutine add_specific(g, line)         ! procedure name at ip for the generic symbol g
    integer, intent(in) :: g, line
    integer :: k
    character(len=NAMELEN) :: nm
    nm = get_name()
    do k = 1, nge
      if (ge(k)%gen == g .and. ge(k)%name == nm) call fail("'" // trim(nm) // "' is already part of this interface")
    end do
    call more_generics()
    nge = nge + 1
    ge(nge)%gen = g
    ge(nge)%sym = 0
    ge(nge)%name = nm
    ge(nge)%scope = curscope
    ge(nge)%line = line
  end subroutine add_specific

  ! interface name | operator(..) | assignment(=): names of specific procedures;
  ! [abstract] interface: headings of procedures
  recursive subroutine interface_block()
    integer :: g, line, name_at, after
    logical :: isabstract, strict
    character(len=NAMELEN) :: name, nm
    isabstract = accept_name('abstract')
    ip = ip + 1
    line = tk_line(ip)
    g = 0
    name = ' '
    if (tk_type(ip) /= T_EOS) then
      name = generic_spec()
      g = generic_symbol(name)
    end if
    call expect_eos()
    do while (.not. (is_name('endinterface') .or. (is_name('end') .and. tk_text(ip+1) == 'interface')))
      call reserve()
      if (tk_type(ip) == T_EOF) call fail_at(line, "'end interface' is missing")
      if (is_name('procedure') .or. (is_name('module') .and. tk_text(ip+1) == 'procedure')) then
        if (g == 0) call fail('procedure names need a generic interface: interface name')
        strict = is_name('module')
        if (strict) ip = ip + 1
        ip = ip + 1
        if (accept('::')) continue
        do
          call add_specific(g, tk_line(ip))
          ge(nge)%only_proc = strict
          if (.not. accept(',')) exit
        end do
        call expect_eos()
      else
        name_at = ip
        if (separate_heading() .or. (external_heading() .and. .not. isabstract)) then
          do while (tk_text(name_at) /= 'function' .and. tk_text(name_at) /= 'subroutine')
            name_at = name_at + 1
          end do
          call interface_body(isabstract)
          if (g /= 0) then
            after = ip
            ip = name_at + 1
            call add_specific(g, tk_line(ip))
            ip = after
          end if
        else
          if (g /= 0) call fail('a generic interface can only name module procedures (procedure :: name) or describe ' // &
                                'procedures with bind(c)')
          call interface_body(isabstract)
        end if
      end if
    end do
    if (is_name('end')) ip = ip + 1
    ip = ip + 1
    if (tk_type(ip) /= T_EOS) then
      nm = generic_spec()
      if (nm /= name) call fail('the name differs from that of the interface statement')
    end if
    call expect_eos()
  end subroutine interface_block

  logical function separate_heading()      ! module subroutine ..., pure module function ...
    integer :: q
    q = ip
    separate_heading = .false.
    do while (tk_type(q) /= T_EOS .and. tk_type(q) /= T_EOF .and. tk_text(q) /= 'function' .and. tk_text(q) /= 'subroutine')
      if (tk_text(q) == 'module') separate_heading = .true.
      q = q + 1
    end do
    if (tk_type(q) == T_EOS .or. tk_type(q) == T_EOF) separate_heading = .false.               ! end module
  end function separate_heading

  logical function external_heading()      ! ... bind(c ...)
    integer :: q
    q = ip
    do while (tk_type(q) /= T_EOS .and. tk_type(q) /= T_EOF)
      if (tk_type(q) == T_OP .and. tk_text(q) == ')' .and. tk_text(q+1) == 'bind') exit
      q = q + 1
    end do
    external_heading = tk_type(q) == T_OP
  end function external_heading

  ! heading, declarations and end statement of a dummy procedure, an abstract interface or a function in a DLL
  recursive subroutine interface_body(isabstract)
    logical, intent(in) :: isabstract
    integer :: p, home, d, s, q, save_top
    logical :: separate, external
    character(len=NAMELEN) :: nm
    home = curscope
    save_top = ftop
    external = .false.
    q = ip                                 ! the name behind function or subroutine
    do while (tk_text(q) /= 'function' .and. tk_text(q) /= 'subroutine')
      if (tk_type(q) == T_EOS .or. tk_type(q) == T_EOF) call fail('procedure heading expected' // found())
      q = q + 1
    end do
    nm = tk_text(q+1)
    d = 0
    separate = separate_heading()
    if (separate .and. isabstract) call fail('an abstract interface cannot be a module procedure')
    if (.not. isabstract .and. .not. separate) then
      d = find_in(nm, curscope)
      if (d /= 0) then
        if (.not. sy(d)%isdummy .or. sy(d)%cls /= C_VAR .or. sy(d)%ty /= TY_NONE) d = 0
      end if
      if (d == 0) external = external_heading()
      if (d == 0 .and. .not. external .and. (library .or. in_library)) then
        separate = .true.                  ! a service of the machine
      else if (d == 0 .and. .not. external) then
        call fail("external procedures are not supported; '" // trim(nm) // &
          "' belongs into a module, or it needs bind(c) if it is a function in a DLL")
      end if
      if (d /= 0) sy(d)%name = '(dummy)'               ! make room for the symbol of the interface
    end if
    in_interface = .true.
    call heading(0, p)
    in_interface = .false.
    pr(p)%abstract = .not. separate
    if (separate .and. d == 0 .and. .not. external .and. (library .or. in_library)) then
      pr(p)%separate = .true.
      pr(p)%impl = p
      pr(p)%label = -service_number(nm)
      if (pr(p)%label == 0) call fail("there is no service '" // trim(nm) // "'")
    end if
    if (.not. separate) sc(curscope)%import = IMP_NONE   ! nothing of the host is known without import
    call spec_part()
    call check_heading(p)
    call finish_arguments(p)
    call end_proc(p)
    if (external) then
      pr(p)%abstract = .false.
      pr(p)%external = .true.
    end if
    if (d /= 0) then
      s = find_in(nm, home)
      sy(s)%name = '(interface)'
      sy(d)%name = nm
      call make_dummy_procedure(d, p)
    end if
    curscope = home
    ftop = save_top
  end subroutine interface_body

  subroutine make_dummy_procedure(d, p)
    integer, intent(in) :: d, p
    if (sy(d)%intent /= 0 .or. sy(d)%optional) call fail('a dummy procedure cannot have this attribute yet')
    sy(d)%cls = C_PROC
    sy(d)%proc = p
    sy(d)%store = S_DUMMY
  end subroutine make_dummy_procedure

  ! procedure(interface) [, pointer, ...] :: dummy procedures or pointers
  subroutine procedure_declaration()
    integer :: d, access
    logical :: isptr, saved
    character(len=NAMELEN) :: nm, face
    ip = ip + 2
    if (is_type_name()) call fail('the name of an interface is required here')
    face = get_name()
    call expect(')')
    isptr = .false.
    saved = .false.
    access = 0
    do while (accept(','))
      nm = get_name()
      select case (nm)
      case ('pointer'); isptr = .true.
      case ('save');    saved = .true.
      case ('public', 'private')
        if (sc(curscope)%kind /= SC_MODULE) call fail("'" // trim(nm) // "' is only allowed in a module")
        access = 1
        if (nm == 'private') access = 2
      case default
        call fail("attribute '" // trim(nm) // "' is not supported for procedures yet")
      end select
    end do
    call expect('::')
    do
      call reserve()
      nm = get_name()
      d = find_in(nm, curscope)
      if (isptr) then
        if (d /= 0) then
          if (sy(d)%isdummy .or. sy(d)%isresult) call fail('procedure pointers as arguments or results are not supported yet')
          call fail("'" // trim(nm) // "' is already declared")
        end if
        d = new_symbol(nm, C_PROC)
        sy(d)%ty = TY_NONE
        sy(d)%pointer = .true.
        sy(d)%access = access
        sy(d)%keep = saved .or. is_op('=>')
        if (sy(d)%keep .and. in_pure()) &
          call fail("a pure procedure cannot have the saved variable '" // trim(nm) // "'")
        if (accept('=>')) then
          if (.not. at_null()) call fail('only null() can be the initial value of a pointer yet')
          ip = ip + 3
        end if
        if (sc(owner(curscope))%kind /= SC_PROC .or. sy(d)%keep) then
          sy(d)%store = S_BSS
          sy(d)%addr = bss_alloc(PAIR)
        else
          sy(d)%store = S_FRAME
          sy(d)%addr = temp(PAIR)
        end if
        call note_interface(d, face)
      else
        if (d == 0) call fail("'" // trim(nm) // "' is not an argument and lacks the pointer attribute")
        if (.not. sy(d)%isdummy .or. sy(d)%cls /= C_VAR .or. sy(d)%ty /= TY_NONE) &
          call fail("'" // trim(nm) // "' is already declared")
        call make_dummy_procedure(d, interface_of(face, curscope, .true.))
      end if
      if (.not. accept(',')) exit
    end do
    call expect_eos()
  end subroutine procedure_declaration

  ! procedure(interface), pointer, nopass :: name => null(), ... as components of type t
  recursive subroutine procedure_component(t, last)
    integer, intent(in) :: t
    integer, intent(inout) :: last
    integer :: c, access, home, passtok
    logical :: isptr, nopass
    character(len=NAMELEN) :: nm, face
    ip = ip + 1
    call expect('(')
    face = get_name()
    call expect(')')
    isptr = .false.
    nopass = .false.
    passtok = 0
    access = 0
    do while (accept(','))
      nm = get_name()
      select case (nm)
      case ('pointer'); isptr = .true.
      case ('nopass');  nopass = .true.
      case ('pass')
        if (accept('(')) then
          passtok = ip
          nm = get_name()
          call expect(')')
        end if
      case ('public');  access = 1
      case ('private'); access = 2
      case default;     call fail("attribute '" // trim(nm) // "' is not supported for components yet")
      end select
    end do
    if (.not. isptr) call fail('a procedure component needs the pointer attribute')
    call expect('::')
    do
      call reserve()
      nm = get_name()
      home = curscope
      curscope = td(t)%scope
      c = new_symbol(nm, C_COMP)
      curscope = home
      sy(c)%ty = TY_NONE
      sy(c)%pointer = .true.
      sy(c)%access = access
      sy(c)%nopass = nopass
      sy(c)%passtok = passtok
      if (last == 0) then
        td(t)%first = c
      else
        sy(last)%nextcomp = c
      end if
      last = c
      if (.not. accept('=>')) call fail("pointer component '" // trim(nm) // "' needs the default value => null()")
      if (.not. at_null()) call fail('only null() can be the initial value of a pointer yet')
      ip = ip + 3
      call note_interface(c, face)
      if (.not. accept(',')) exit
    end do
    call expect_eos()
  end subroutine procedure_component

  ! interfaces of procedure pointers may be declared later in the same scope
  subroutine note_interface(s, face)
    integer, intent(in) :: s
    character(len=*), intent(in) :: face
    sy(s)%proc = interface_of(face, curscope, .false.)
    if (sy(s)%proc /= 0 .and. sy(s)%cls /= C_COMP) return
    if (nface == MAXFACE) call fail('too many procedure pointers')
    if (sy(s)%proc == 0) sy(s)%proc = -1
    nface = nface + 1
    fa_sym(nface) = s
    fa_scope(nface) = curscope
    fa_line(nface) = tk_line(ip)
    fa_name(nface) = face
  end subroutine note_interface

  integer function interface_of(name, scope, needed)      ! procedure number or 0
    character(len=*), intent(in) :: name
    integer, intent(in) :: scope
    logical, intent(in) :: needed
    integer :: s
    interface_of = 0
    s = search(name, scope, .false.)
    if (s == 0) then
      if (needed) call fail("interface '" // trim(name) // "' is not declared")
      return
    end if
    if (sy(s)%cls /= C_PROC) call fail("'" // trim(name) // "' is not a procedure or an abstract interface")
    interface_of = sy(s)%proc
    if (interface_of < 0) then
      interface_of = 0
      if (needed) call fail("the interface '" // trim(name) // "' must be declared before")
      return
    end if
    if (pr(interface_of)%elemental) call fail('an elemental procedure cannot be the interface of an argument or pointer')
  end function interface_of

  recursive subroutine find_interfaces(scope)        ! also for the bindings of types
    integer, intent(in) :: scope
    integer :: k
    do k = 1, nface
      if (fa_scope(k) /= scope) cycle
      if (sy(fa_sym(k))%proc > 0) cycle
      sy(fa_sym(k))%proc = interface_of(fa_name(k), scope, .false.)
      if (sy(fa_sym(k))%proc == 0) call fail_at(fa_line(k), "interface '" // trim(fa_name(k)) // "' is not declared")
    end do
    do k = 1, ntype
      if (td(k)%home == scope) call resolve_bindings(k)
    end do
    do k = 1, nface                        ! procedure components: which argument is the object?
      if (fa_scope(k) == scope .and. sy(fa_sym(k))%cls == C_COMP) call check_pass(fa_sym(k), 0, fa_line(k))
    end do
  end subroutine find_interfaces

  ! t: type of the object or 0 (then it is found by the scope of the component)
  subroutine check_pass(b, t0, line)
    integer, intent(in) :: b, t0, line
    integer :: p, k, a, t
    logical :: good
    if (sy(b)%nopass) return
    t = t0
    if (t == 0) then
      do t = 1, ntype
        if (td(t)%scope == sy(b)%scope) exit
      end do
    end if
    p = sy(b)%proc
    k = pass_index(b, p)
    if (k == 0) then
      if (sy(b)%passtok /= 0) call fail_at(line, "'" // trim(tk_text(sy(b)%passtok)) // "' is not an argument of '" // &
                                           trim(pr(p)%name) // "'")
      call fail_at(line, "'" // trim(pr(p)%name) // "' has no argument for the object; use nopass")
    end if
    a = pr(p)%arg(k)
    good = sy(a)%cls == C_VAR
    if (good) good = sy(a)%poly .and. sy(a)%rank == 0 .and. .not. (sy(a)%alloc .or. sy(a)%pointer) .and. sy(a)%kd == t
    if (good) then
      k = sy(a)%lens
      do while (k /= 0)
        if (nd(k)%op /= N_ABSENT) call fail_at(line, "the length parameters of the argument '" // trim(sy(a)%name) // &
          "' of '" // trim(pr(p)%name) // "' must be *")
        k = nd(k)%next
      end do
    end if
    if (.not. good) call fail_at(line, "argument '" // trim(sy(a)%name) // "' of '" // trim(pr(p)%name) // &
                                 "' must be a scalar of class(" // trim(td(t)%name) // ')')
  end subroutine check_pass

  ! finds the procedures bound to type t and numbers the bindings
  recursive subroutine resolve_bindings(t)
    integer, intent(in) :: t
    integer :: s, o, k, j, p, line, up, last
    character(len=NAMELEN) :: nm
    logical :: good
    if (td(t)%resolved .or. td(t)%scope == 0) return
    td(t)%resolved = .true.
    up = td(t)%parent
    if (up /= 0) then
      call resolve_bindings(up)
      td(t)%nslot = td(up)%nslot
    end if
    last = nsym
    do s = 1, last
      if (sy(s)%scope /= td(t)%scope .or. sy(s)%cls /= C_BIND) cycle
      line = tk_line(sy(s)%impltok)
      nm = tk_text(sy(s)%impltok)
      if (sc(td(t)%home)%kind /= SC_MODULE) call fail_at(line, 'types with bound procedures must be defined in a module')
      k = search(nm, td(t)%home, .false.)
      if (k /= 0) then
        if (sy(k)%cls /= C_PROC) k = 0
      end if
      if (k == 0) call fail_at(line, "procedure '" // trim(nm) // "' is not defined")
      p = sy(k)%proc
      if (pr(p)%external) call fail_at(line, "'" // trim(nm) // "' is a function in a DLL and cannot be bound to a type")
      if (pr(p)%abstract .and. .not. sy(s)%isdeferred) &
        call fail_at(line, "'" // trim(nm) // "' is only an interface; the binding must be deferred")
      sy(s)%proc = p
      if (td(t)%family /= 0 .and. .not. sy(s)%nopass) then
        k = pass_index(s, p)
        if (k > 0) then
          k = pr(p)%arg(k)
          if (sy(k)%cls == C_VAR .and. sy(k)%ty == TY_DER .and. sy(k)%kd /= t) then
            if (td(sy(k)%kd)%family == td(t)%family) then  ! for other parameters: not a part of this type
              nm = sy(s)%name
              sy(s)%name = '(' // nm
              sy(s)%cls = 0
              cycle
            end if
          end if
        end if
      end if
      call check_pass(s, t, line)
      o = 0
      if (up /= 0) o = member_of(up, sy(s)%name)
      if (o /= 0) then
        if (sy(o)%cls /= C_BIND) call fail_at(line, "'" // trim(sy(s)%name) // "' exists already in the parent type")
        call check_override(s, o, line)
        sy(s)%vslot = sy(o)%vslot
      else
        sy(s)%vslot = td(t)%nslot
        td(t)%nslot = td(t)%nslot + 1
      end if
    end do
    if (td(t)%finaltok /= 0) then
      j = td(t)%finaltok
      do                                   ! with parameters: there may be one for each kind
        line = tk_line(j)
        nm = tk_text(j)
        if (td(t)%family == 0) exit
        k = search(nm, td(t)%home, .false.)
        if (k == 0) exit
        if (sy(k)%cls /= C_PROC) exit
        p = sy(k)%proc
        if (pr(p)%nargs /= 1) exit
        k = pr(p)%arg(1)
        if (sy(k)%ty /= TY_DER .or. sy(k)%kd == t) exit
        if (td(sy(k)%kd)%family /= td(t)%family) exit
        if (.not. (tk_type(j+1) == T_OP .and. tk_text(j+1) == ',')) then
          j = 0
          exit
        end if
        j = j + 2
      end do
    end if
    if (td(t)%finaltok /= 0 .and. j == 0) td(t)%finaltok = 0       ! none for this kind
    if (td(t)%finaltok /= 0) then
      if (sc(td(t)%home)%kind /= SC_MODULE) call fail_at(line, 'types with final procedures must be defined in a module')
      k = search(nm, td(t)%home, .false.)
      if (k /= 0) then
        if (sy(k)%cls /= C_PROC) k = 0
      end if
      if (k == 0) call fail_at(line, "procedure '" // trim(nm) // "' is not defined")
      p = sy(k)%proc
      good = .not. pr(p)%abstract .and. pr(p)%result == 0 .and. pr(p)%nargs == 1
      if (good) then
        k = pr(p)%arg(1)
        good = sy(k)%cls == C_VAR .and. sy(k)%ty == TY_DER .and. sy(k)%kd == t .and. .not. (sy(k)%poly .or. &
               sy(k)%alloc .or. sy(k)%pointer .or. sy(k)%optional) .and. sy(k)%intent /= 2
        if (good .and. sy(k)%rank > 0) call fail_at(line, 'final procedures for arrays are not supported yet; ' // &
                                                    'an elemental one also serves arrays')
      end if
      if (.not. good) call fail_at(line, "the final procedure '" // trim(nm) // &
        "' must be a subroutine with one argument of type(" // trim(td(t)%name) // '), not intent(out)')
      td(t)%final = p
    end if
    do k = 1, nbound                       ! generic bindings
      if (gb_type(k) /= t) cycle
      line = tk_line(gb_tok(k))
      s = member_of(t, tk_text(gb_tok(k)))
      if (s /= 0) then
        if (sy(s)%cls /= C_BIND) s = 0
      end if
      if (s == 0 .and. td(t)%family /= 0) then
        if (member_of(t, '(' // tk_text(gb_tok(k))) /= 0) then
          gb_type(k) = 0                   ! it does not count for this type
          cycle
        end if
      end if
      if (s == 0) call fail_at(line, "'" // trim(tk_text(gb_tok(k))) // "' is not a type-bound procedure")
      call check_operator(gb_name(k), sy(s)%proc, line)
      do j = 1, k - 1
        if (gb_name(j) /= gb_name(k) .or. .not. extends(t, gb_type(j))) cycle
        o = member_of(t, tk_text(gb_tok(j)))
        if (o == s .or. o == 0) cycle
        if (alike(sy(o)%proc, sy(s)%proc)) call fail_at(line, "calls could not distinguish '" // &
          trim(sy(o)%name) // "' and '" // trim(sy(s)%name) // "'")
      end do
    end do
    if (td(t)%abstract) return
    k = up
    do while (k /= 0)
      do s = 1, last
        if (sy(s)%scope /= td(k)%scope .or. sy(s)%cls /= C_BIND) cycle
        if (.not. sy(s)%isdeferred) cycle
        o = member_of(t, sy(s)%name)
        if (sy(o)%isdeferred) call fail_at(td(t)%line, "type(" // trim(td(t)%name) // &
          ") must define the deferred binding '" // trim(sy(s)%name) // "' or be abstract")
      end do
      k = td(k)%parent
    end do
  end subroutine resolve_bindings

  ! can binding s replace the binding o of the parent type?
  subroutine check_override(s, o, line)
    integer, intent(in) :: s, o, line
    integer :: p, q, k, x, y, ps
    character(len=2*NAMELEN) :: what
    p = sy(s)%proc
    q = sy(o)%proc
    what = "'" // trim(sy(s)%name) // "' cannot override the binding of the parent type: "
    if (sy(o)%fixed) call fail_at(line, trim(what) // ' it is non_overridable')
    if (sy(s)%isdeferred .and. .not. sy(o)%isdeferred) call fail_at(line, trim(what) // ' it would become deferred')
    if (sy(s)%access == 2 .and. sy(o)%access /= 2) call fail_at(line, trim(what) // ' it would become private')
    ps = pass_index(s, p)
    if (ps /= pass_index(o, q)) call fail_at(line, trim(what) // ' the object is passed differently')
    if (pr(p)%nargs /= pr(q)%nargs) call fail_at(line, trim(what) // ' different number of arguments')
    if ((pr(p)%result == 0) .neqv. (pr(q)%result == 0)) &
      call fail_at(line, trim(what) // ' one is a function, the other a subroutine')
    if ((pr(q)%pure .and. .not. pr(p)%pure) .or. (pr(q)%simple .and. .not. pr(p)%simple) .or. &
        (pr(q)%elemental .neqv. pr(p)%elemental)) call fail_at(line, trim(what) // ' pure, simple or elemental differs')
    do k = 1, pr(p)%nargs
      x = pr(p)%arg(k)
      y = pr(q)%arg(k)
      if (sy(x)%name /= sy(y)%name) &
        call fail_at(line, trim(what) // " argument '" // trim(sy(y)%name) // "' has another name")
      if (sy(x)%intent == sy(y)%intent .and. (sy(x)%optional .eqv. sy(y)%optional)) then
        if (k == ps) cycle
        if (same_shape(x, y)) cycle
      end if
      call fail_at(line, trim(what) // " argument '" // trim(sy(y)%name) // "' differs")
    end do
    if (pr(p)%result == 0) return
    if (.not. same_shape(pr(p)%result, pr(q)%result)) call fail_at(line, trim(what) // ' the results differ')
  end subroutine check_override

  subroutine generic_stmt()                ! generic [, access] :: spec => procedures
    integer :: g, access
    character(len=NAMELEN) :: name
    ip = ip + 1
    access = 0
    if (accept(',')) then
      if (accept_name('public')) then
        access = 1
      else if (accept_name('private')) then
        access = 2
      else
        call fail('public or private expected' // found())
      end if
      if (sc(curscope)%kind /= SC_MODULE) call fail('access attributes are only allowed in a module')
    end if
    call expect('::')
    name = generic_spec()
    g = generic_symbol(name)
    if (access /= 0) sy(g)%access = access
    call expect('=>')
    do
      call add_specific(g, tk_line(ip))
      if (.not. accept(',')) exit
    end do
    call expect_eos()
  end subroutine generic_stmt

  ! the name of a generic procedure behind an operator or assignment means all of its versions
  subroutine expand_generics(scope)
    integer, intent(in) :: scope
    integer :: k, j, s, last
    logical :: first
    if (in_library) return
    last = nge
    do k = 1, last
      if (ge(k)%scope /= scope .or. ge(k)%sym /= 0) cycle
      s = search(ge(k)%name, scope, .false.)
      if (s == 0) cycle
      if (sy(s)%cls /= C_GENERIC) cycle
      if (ge(k)%only_proc) call fail_at(ge(k)%line, "'" // trim(ge(k)%name) // "' is a generic name, not a module procedure")
      if (index(sy(ge(k)%gen)%name, '(') == 0 .or. sy(ge(k)%gen)%name == '(generic)') call fail_at(ge(k)%line, &
        "the generic name '" // trim(ge(k)%name) // "' cannot be part of another generic name")
      first = .true.
      do j = 1, last
        if (ge(j)%gen /= s) cycle
        call find_specific(j)
        if (first) then
          ge(k)%sym = ge(j)%sym
          first = .false.
          cycle
        end if
        call more_generics()
        nge = nge + 1
        ge(nge) = ge(k)
        ge(nge)%sym = ge(j)%sym
      end do
    end do
  end subroutine expand_generics

  ! are the interfaces of this scope complete and unambiguous?
  subroutine check_operator(name, p, line)        ! procedure p for operator(...) or assignment(=)
    character(len=*), intent(in) :: name
    integer, intent(in) :: p, line
    integer :: j, r, a, b
    r = pr(p)%result
    if (name(1:9) == 'operator(') then
      if (r == 0) call fail_at(line, "'" // trim(pr(p)%name) // "' must be a function")
      if (pr(p)%nargs < 1 .or. pr(p)%nargs > 2) &
        call fail_at(line, "the function '" // trim(pr(p)%name) // "' for an operator needs one or two arguments")
      do j = 1, pr(p)%nargs
        a = pr(p)%arg(j)
        if (sy(a)%intent /= 1 .or. sy(a)%optional) &
          call fail_at(line, "the arguments of '" // trim(pr(p)%name) // "' must be intent(in)")
      end do
      a = pr(p)%arg(1)
      b = pr(p)%arg(pr(p)%nargs)
      if (is_intrinsic_for(name, pr(p)%nargs, a, b)) &
        call fail_at(line, "'" // trim(pr(p)%name) // "' redefines the intrinsic " // trim(name))
    else if (name == 'assignment(=)') then
      if (r /= 0 .or. pr(p)%nargs /= 2) &
        call fail_at(line, "'" // trim(pr(p)%name) // "' must be a subroutine with two arguments")
      a = pr(p)%arg(1)
      b = pr(p)%arg(2)
      if (sy(a)%intent < 2 .or. sy(b)%intent /= 1 .or. sy(a)%optional .or. sy(b)%optional) call fail_at(line, &
        "the arguments of '" // trim(pr(p)%name) // "' must be intent(out) or intent(inout), and intent(in)")
      if (assignable(a, b)) call fail_at(line, "'" // trim(pr(p)%name) // "' redefines the intrinsic assignment")
    end if
  end subroutine check_operator

  subroutine check_generics(scope)
    integer, intent(in) :: scope
    integer :: k, j, p, q, r, f
    character(len=NAMELEN) :: name
    call expand_generics(scope)
    if (.not. in_library) then             ! a procedure with the name of a generic procedure must belong to it
      do k = 1, nge
        if (ge(k)%scope /= scope .or. ge(k)%sym == 0) cycle
        if (.not. pr(sy(ge(k)%sym)%proc)%generic) cycle
        j = find_in(pr(sy(ge(k)%sym)%proc)%name, scope)
        if (j == 0) cycle
        if (sy(j)%cls /= C_PROC .or. sy(j)%gen /= ge(k)%gen) cycle
        if (any(ge(1:nge)%gen == ge(k)%gen .and. (ge(1:nge)%sym == j .or. ge(1:nge)%name == sy(j)%name))) cycle
        call fail_at(pr(sy(j)%proc)%line, "'" // trim(sy(j)%name) // "' is already the name of a generic procedure")
      end do
    end if
    do k = 1, nge
      if (ge(k)%scope /= scope) cycle
      call find_specific(k)
      p = sy(ge(k)%sym)%proc
      name = sy(ge(k)%gen)%name
      r = pr(p)%result
      call check_operator(name, p, ge(k)%line)
      if (in_library) cycle                ! not everything there can be told apart by the rules
      do j = 1, k - 1
        if (ge(j)%gen /= ge(k)%gen) cycle
        q = sy(ge(j)%sym)%proc
        if (p == q) cycle
        if ((pr(q)%result == 0) .neqv. (r == 0)) &
          call fail_at(ge(k)%line, 'an interface cannot contain functions and subroutines')
        f = ge(k)%line
        if (.not. alike(p, q)) cycle
        if (.not. (pr(p)%generic .or. pr(q)%generic)) call fail_at(f, "calls could not distinguish '" // &
          trim(pr(q)%name) // "' and '" // trim(pr(p)%name) // "'")
        if (pr(q)%line > pr(p)%line) call say_version(q)
        if (pr(q)%line <= pr(p)%line) call say_version(p)
        write (name, '(i0)') mod(min(pr(p)%line, pr(q)%line), LINEBASE)
        call fail_at(max(pr(p)%line, pr(q)%line), "calls could not distinguish it from the '" // trim(pr(q)%name) // &
                     "' of line " // name)
      end do
    end do
  end subroutine check_generics

  logical function is_intrinsic_for(name, nargs, a, b) result(r)
    character(len=*), intent(in) :: name
    integer, intent(in) :: nargs, a, b
    logical :: num, chr, log
    r = .false.
    if (sy(a)%rank > 0 .and. sy(b)%rank > 0 .and. sy(a)%rank /= sy(b)%rank) return
    num = numeric(sy(a)%ty) .and. numeric(sy(b)%ty)
    chr = sy(a)%ty == TY_CHR .and. sy(b)%ty == TY_CHR .and. nargs == 2
    log = sy(a)%ty == TY_LOG .and. sy(b)%ty == TY_LOG
    if ((sy(a)%ty == TY_CPX .or. sy(b)%ty == TY_CPX) .and. scan(name, '<>') > 0) num = .false.
    select case (name)
    case ('operator(+)', 'operator(-)'); r = num
    case ('operator(*)', 'operator(/)', 'operator(**)'); r = num .and. nargs == 2
    case ('operator(//)'); r = chr
    case ('operator(==)', 'operator(/=)', 'operator(<)', 'operator(<=)', 'operator(>)', 'operator(>=)')
      r = (num .and. nargs == 2) .or. chr
    case ('operator(.and.)', 'operator(.or.)', 'operator(.eqv.)', 'operator(.neqv.)'); r = log .and. nargs == 2
    case ('operator(.not.)'); r = log .and. nargs == 1
    end select
  end function is_intrinsic_for

  logical function assignable(a, b)        ! b to a by intrinsic assignment, derived types excepted
    integer, intent(in) :: a, b
    assignable = .false.
    if (sy(b)%rank /= 0 .and. sy(b)%rank /= sy(a)%rank) return
    assignable = (numeric(sy(a)%ty) .and. numeric(sy(b)%ty)) .or. &
      ((sy(a)%ty == TY_CHR .or. sy(a)%ty == TY_LOG) .and. sy(a)%ty == sy(b)%ty)
  end function assignable

  ! could the same argument list fit both procedures?
  logical function alike(p, q)
    integer, intent(in) :: p, q
    integer :: k, x, y, need, most
    alike = .false.
    if (pr(p)%elemental .neqv. pr(q)%elemental) return           ! elemental ones come second
    if (pr(p)%generic .or. pr(q)%generic) then
      alike = .not. (told_apart(p, q) .or. told_apart(q, p))
      return
    end if
    need = 0
    do k = 1, pr(p)%nargs
      if (.not. sy(pr(p)%arg(k))%optional) need = max(need, k)
    end do
    do k = 1, pr(q)%nargs
      if (.not. sy(pr(q)%arg(k))%optional) need = max(need, k)
    end do
    most = min(pr(p)%nargs, pr(q)%nargs)
    if (need > most) return
    do k = 1, need
      x = pr(p)%arg(k)
      y = pr(q)%arg(k)
      if (sy(x)%cls /= sy(y)%cls) return
      if (sy(x)%cls == C_PROC) cycle
      if (.not. (accepts(x, sy(y)%ty, sy(y)%kd) .or. accepts(y, sy(x)%ty, sy(x)%kd)) .or. sy(x)%rank /= sy(y)%rank) return
      if (sy(x)%alloc .neqv. sy(y)%alloc) return
    end do
    alike = .true.
  end function alike

  ! the rules of 15.4.3.4.5: enough arguments of one type, or one that differs by its position and the same
  ! or a later one that differs by its keyword
  logical function told_apart(p, q) result(r)
    integer, intent(in) :: p, q
    integer :: i, k, x, most, by_place, by_name
    logical :: other
    r = .true.
    by_place = 0
    by_name = 0
    do i = 1, pr(p)%nargs
      x = pr(p)%arg(i)
      if (sy(x)%optional) cycle
      if (sy(x)%cls /= C_PROC) then
        most = 0
        do k = 1, pr(p)%nargs
          if (.not. sy(pr(p)%arg(k))%optional .and. .not. differ(x, pr(p)%arg(k))) most = most + 1
        end do
        do k = 1, pr(q)%nargs
          if (.not. differ(x, pr(q)%arg(k))) most = most - 1
        end do
        if (most > 0) return
      end if
      other = i > pr(q)%nargs
      if (.not. other) other = differ(x, pr(q)%arg(i))
      if (other .and. by_place == 0) by_place = i
      other = .true.
      do k = 1, pr(q)%nargs
        if (sy(pr(q)%arg(k))%name == sy(x)%name) other = differ(x, pr(q)%arg(k))
      end do
      if (other) by_name = i
    end do
    r = by_place > 0 .and. by_place <= by_name
  end function told_apart

  logical function differ(x, y)            ! can no actual argument stand for both?
    integer, intent(in) :: x, y
    differ = sy(x)%cls /= sy(y)%cls
    if (differ .or. sy(x)%cls == C_PROC) return
    differ = .not. (accepts(x, sy(y)%ty, sy(y)%kd) .or. accepts(y, sy(x)%ty, sy(x)%kd)) .or. sy(x)%rank /= sy(y)%rank
    if (sy(x)%alloc .and. sy(y)%pointer .and. sy(y)%intent /= 1) differ = .true.
    if (sy(y)%alloc .and. sy(x)%pointer .and. sy(x)%intent /= 1) differ = .true.
  end function differ

  ! import [[::] names] | import, only: names | import, none | import, all
  subroutine import_stmt()
    integer :: mode, s, k
    character(len=NAMELEN) :: nm
    logical :: only
    ip = ip + 1
    k = sc(curscope)%kind
    if (k /= SC_PROC .and. k /= SC_BLOCK) &
      call fail("'import' is only allowed in contained procedures and block constructs")
    if (sc(curscope)%parent == 0) call fail("'import' needs a host")
    mode = IMP_ONLY
    only = .false.
    if (accept(',')) then
      nm = get_name()
      select case (nm)
      case ('only')
        call expect(':')
        only = .true.
      case ('none'); mode = IMP_NONE
      case ('all');  mode = IMP_ALL
      case default;  call fail('only, none or all expected')
      end select
    else if (accept('::')) then
      only = .true.
    end if
    if (mode == IMP_ONLY .and. .not. only .and. tk_type(ip) == T_EOS) mode = IMP_DEFAULT  ! plain import
    k = sc(curscope)%import
    if (pr(max(1, sc(curscope)%proc))%abstract .and. k == IMP_NONE) k = IMP_DEFAULT
    if (k /= IMP_DEFAULT .and. (mode /= IMP_ONLY .or. k /= IMP_ONLY)) &
      call fail('this import statement contradicts an earlier one')
    if (mode == IMP_ONLY) then
      do
        nm = generic_spec()
        s = search(nm, curscope, .true.)
        if (s == 0) then
          ip = ip - 1
          call fail("'" // trim(nm) // "' does not exist in the host")
        end if
        if (find_in(nm, curscope) /= 0 .or. find_use(nm, curscope) /= 0) &
          call fail("'" // trim(nm) // "' is already a local name")
        if (nimport == MAXIMPORT) call fail('too many names in import statements')
        nimport = nimport + 1
        im_scope(nimport) = curscope
        im_name(nimport) = nm
        if (.not. accept(',')) exit
      end do
    else if (mode == IMP_ALL) then         ! arguments must not hide names of the host
      s = sc(curscope)%lastsym
      do while (s /= 0)
        if (search(sy(s)%name, curscope, .true.) /= 0 .and. sy(s)%name /= sc(curscope)%name) &
          call fail("'" // trim(sy(s)%name) // "' hides a name of the host, but everything is imported")
        s = sy(s)%prevsym
      end do
    end if
    if (mode /= IMP_DEFAULT .or. pr(max(1, sc(curscope)%proc))%abstract) sc(curscope)%import = mode
    call expect_eos()
  end subroutine import_stmt

  subroutine use_stmt()                    ! use [, intrinsic ::] m [, renames | , only: list]
    character(len=NAMELEN) :: mname, loc, nm
    character(len=NAMELEN) :: renamed(200)
    integer :: m, i, n, last
    logical :: intr
    ip = ip + 1
    intr = .false.
    if (accept(',')) then
      if (accept_name('intrinsic')) then
        intr = .true.
      else if (.not. accept_name('non_intrinsic')) then
        call fail("'intrinsic' or 'non_intrinsic' expected")
      end if
      call expect('::')
    else if (accept('::')) then
      continue
    end if
    mname = get_name()
    m = find_module(mname)
    if (m == 0 .and. (library .or. in_library) .and. (mname == 'iso_c_binding' .or. mname == 'c_kinds')) m = 2
    if (m == 0) then
      ip = ip - 1
      if (mname(1:5) == 'ieee_') call fail("the intrinsic module '" // trim(mname) // "' is not supported")
      call fail("module '" // trim(mname) // "' is not known; it must be compiled before it is used")
    end if
    if (.not. sc(m)%complete) call fail('a module cannot use itself')
    if (inside(m)) call fail('a submodule has access to its module without use')
    if (intr .and. m > 2 .and. mname /= 'iso_c_binding' .and. .not. any(lib_scope(1:nlibrary) == m)) &
      call fail("'" // trim(mname) // "' is not an intrinsic module")
    n = 0
    if (accept(',')) then
      if (is_name('only') .and. tk_text(ip+1) == ':') then
        ip = ip + 2
        do while (tk_type(ip) /= T_EOS)
          loc = generic_spec()
          nm = loc
          if (accept('=>')) nm = generic_spec()
          if (.not. (m == 1 .and. loc == nm .and. any(nm == [character(len=16) :: 'compiler_version', 'compiler_options', &
                     'max_rank']))) &
            call use_name(loc, m, nm)          ! those are known like intrinsic functions
          if (.not. accept(',')) exit
        end do
        call expect_eos()
        return
      end if
      do                                   ! rename list
        loc = generic_spec()
        call expect('=>')
        nm = generic_spec()
        if (n == size(renamed)) call fail('too many renames')
        n = n + 1
        renamed(n) = nm
        call use_name(loc, m, nm)
        if (.not. accept(',')) exit
      end do
    end if
    do i = 1, nsym
      if (sy(i)%scope /= m .or. sy(i)%isclone .or. sy(i)%name(1:1) == '(') cycle
      if (.not. is_public(m, sy(i)%access)) cycle
      if (n > 0) then
        if (any(renamed(1:n) == sy(i)%name)) cycle
      end if
      call add_use(sy(i)%name, i)
    end do
    last = nuse
    do i = 1, last
      if (us(i)%scope /= m) cycle
      if (.not. is_public(m, us(i)%access)) cycle
      if (n > 0) then
        if (any(renamed(1:n) == us(i)%name)) cycle
      end if
      call add_use(us(i)%name, us(i)%sym)
    end do
    if (m == 1 .and. co_scope /= 0) then
      if (program_uses('event_type') .and. .not. any(renamed(1:n) == 'event_type')) &
        call add_use('event_type', find_in('event_type', co_scope))
    end if
    call expect_eos()
  end subroutine use_stmt

  logical function is_public(m, access)
    integer, intent(in) :: m, access
    is_public = access == 1 .or. (access == 0 .and. .not. sc(m)%private)
  end function is_public

  integer function public_name(m, name)    ! symbol for a name exported by module m
    integer, intent(in) :: m
    character(len=*), intent(in) :: name
    integer :: i
    logical :: hidden
    hidden = .false.
    public_name = find_in(name, m)
    if (public_name /= 0) then
      if (is_public(m, sy(public_name)%access)) return
      hidden = .true.
    end if
    do i = 1, nuse
      if (us(i)%scope /= m) cycle
      if (us(i)%name /= name) cycle
      public_name = us(i)%sym
      if (is_public(m, us(i)%access)) return
      hidden = .true.
    end do
    public_name = 0
    if (sc(m)%name == 'ieee_arithmetic' .and. any(lib_scope(1:nlibrary) == m)) &
      call fail("'" // trim(name) // "' of ieee_arithmetic is not supported, only ieee_is_nan and ieee_is_finite")
    if (hidden) call fail("'" // trim(name) // "' is private in module '" // trim(sc(m)%name) // "'")
    if (m <= 2) call fail("'" // trim(name) // "' of " // trim(sc(m)%name) // ' is not supported yet')
    call fail("'" // trim(name) // "' is not in module '" // trim(sc(m)%name) // "'")
  end function public_name

  subroutine use_name(loc, m, name)        ! name of the module m, called loc here
    character(len=*), intent(in) :: loc, name
    integer, intent(in) :: m
    integer :: i, s, t, last
    if (m == 1 .and. name == 'event_type' .and. co_scope /= 0) then
      call add_use(loc, find_in(name, co_scope))
      return
    end if
    s = public_name(m, name)
    call add_use(loc, s)
    if (generic_of(s) == 0) return
    last = nuse
    do i = 1, last                         ! the module may have added to a generic interface of others
      if (us(i)%scope /= m) cycle
      if (us(i)%name /= name) cycle
      t = us(i)%sym
      if (t == s .or. .not. is_public(m, us(i)%access)) cycle
      if (generic_of(t) /= 0) call add_use(loc, t)
    end do
  end subroutine use_name

  subroutine add_use(name, s)
    character(len=*), intent(in) :: name
    integer, intent(in) :: s
    integer :: i, t
    character(len=NAMELEN) :: nm
    nm = name                              ! the arguments may be parts of the table that moves here
    t = s
    if (find_in(name, curscope) /= 0) call fail("'" // trim(name) // "' is already declared")
    do i = 1, nuse                         ! the same entity twice is harmless
      if (us(i)%scope /= curscope .or. us(i)%sym /= s) cycle
      if (us(i)%name == name) return
    end do
    call more_uses()
    nuse = nuse + 1
    us(nuse)%scope = curscope
    if (sc(curscope)%lastuse == 0) sc(curscope)%firstuse = nuse
    sc(curscope)%lastuse = nuse
    us(nuse)%name = nm
    us(nuse)%sym = t
    us(nuse)%access = 0
  end subroutine add_use

  ! type [, public|private ::] name ... end type
  ! pattern, values, made: the definition of a type with parameters is read again for these values, see derived_t
  recursive subroutine type_definition(pattern, values, made)
    integer, intent(in), optional :: pattern, values(MAXPARAM)
    integer, intent(out), optional :: made
    integer :: s, t, access, home, c, last, k, es, total, align, line, up, biggest, first_own
    logical :: seen_comp, isabstract, bindc, again, given_all(MAXPARAM)
    integer :: base, start, np, i, v(MAXPARAM)
    character(len=200) :: given
    character(len=NAMELEN) :: nm, upname
    again = present(pattern)
    start = ip
    np = 0
    line = tk_line(ip)
    ip = ip + 1
    access = 0
    up = 0
    isabstract = .false.
    bindc = .false.
    given = ' '
    do while (accept(','))
      nm = get_name()
      call only_once(given, nm)
      select case (nm)
      case ('public');  access = 1
      case ('private'); access = 2
      case ('abstract')
        isabstract = .true.
        cycle
      case ('extends')
        call expect('(')
        up = lookup(tk_text(ip))
        if (up /= 0) then
          if (sy(up)%cls /= C_TYPE) up = 0
        end if
        if (up == 0) call fail("type '" // trim(tk_text(ip)) // "' is not defined")
        upname = get_name()
        up = sy(up)%kd
        if (td(up)%nparam > 0 .and. again) then
          v = values                       ! the parameters of the parent come first
          given_all = .true.
          up = instance(up, v, given_all)
        end if
        if (td(up)%nparam == 0 .and. .not. td(up)%complete) call fail("type '" // trim(upname) // "' is not completely defined yet")
        call expect(')')
        cycle
      case ('bind')
        call expect('(')
        if (.not. accept_name('c')) call fail("'c' expected" // found())
        call expect(')')
        bindc = .true.
        cycle
      case default;     call fail("type attribute '" // trim(nm) // "' is not supported yet")
      end select
      if (sc(curscope)%kind /= SC_MODULE) call fail("'" // trim(nm) // "' is only allowed in a module")
    end do
    if (.not. accept('::') .and. given /= ' ') call fail("'::' expected" // found())
    nm = get_name()
    if (any(nm == [character(len=15) :: 'integer', 'real', 'complex', 'logical', 'character', 'doubleprecision'])) &
      call fail("a type cannot have the name of the intrinsic type '" // trim(nm) // "'")
    s = 0
    if (.not. again) s = find_in(nm, curscope)
    t = 0
    if (s /= 0) then
      if (sy(s)%cls == C_TYPE) then
        if (td(sy(s)%kd)%forward) t = sy(s)%kd
      end if
    end if
    if (t == 0) then
      call more_types()
      ntype = ntype + 1
      t = ntype
      if (.not. again) then
        s = new_symbol(nm, C_TYPE)
        sy(s)%kd = t
      end if
    end if
    if (.not. again) sy(s)%access = access
    td(t)%name = nm
    td(t)%home = curscope
    home = curscope
    base = home                            ! where the names in the definition are looked up
    if (again) then
      made = t
      td(t)%family = pattern
      td(t)%pval = values
      call name_instance(t)
      context = 'in type(' // trim(td(t)%name) // ')' // trim(context)
      if (accept('(')) ip = match_paren(ip - 1) + 1
      call expect_eos()
      base = new_scope(nm, SC_TYPE, home)
      td(t)%pscope = base
      curscope = base
      do i = 1, td(pattern)%nparam
        c = new_symbol(td(pattern)%pname(i), merge(C_VAR, C_PARAM, td(pattern)%islen(i)))
        sy(c)%ty = TY_INT
        sy(c)%kd = td(pattern)%pkd(i)
        if (td(pattern)%islen(i)) then     ! only to read the bounds; their values belong to the objects
          sy(c)%isdummy = .true.
          sy(c)%intent = 1
          sy(c)%store = S_DUMMY
          td(t)%nlen = td(t)%nlen + 1
          cycle
        end if
        sy(c)%lval = values(i)
        sy(c)%ival = values(i)
        sy(c)%defined = .true.
      end do
      do while (parameter_statement())
        call skip_stmt()
      end do
    else
      if (up /= 0) np = td(up)%nparam
      if (is_op('(') .or. np > 0) then     ! only remember it, and look for its end
        if (td(t)%forward) call fail("the type '" // trim(nm) // "' with parameters must be defined before it is used")
        if (bindc) call fail('a type with bind(c) cannot have parameters')
        call read_pattern(t, up, start, nm)
        return
      end if
      call expect_eos()
    end if
    td(t)%forward = .false.
    td(t)%scope = new_scope(nm, SC_TYPE, 0)
    seen_comp = .false.
    last = 0
    biggest = 1
    td(t)%abstract = isabstract
    td(t)%line = line
    td(t)%bindc = bindc
    if (bindc .and. (isabstract .or. up /= 0)) call fail_at(line, "'bind(c)' excludes 'extends' and 'abstract'")
    if (up /= 0) then                      ! the parent is the first component
      curscope = td(t)%scope
      c = new_symbol(upname, C_COMP)
      curscope = base
      sy(c)%ty = TY_DER
      sy(c)%kd = up
      td(t)%parent = up
      td(t)%parentcomp = c
      td(t)%first = c
      last = c
      if (td(up)%creates) td(t)%creates = .true.
    end if
    if (again) then                        ! hidden components for the length parameters
      if (td(t)%nlen > 0) td(t)%creates = .true.
      first_own = 1
      if (up /= 0) then
        if (td(up)%family /= 0) first_own = td(td(up)%family)%nparam + 1
      end if
      do i = first_own, td(pattern)%nparam
        if (.not. td(pattern)%islen(i)) cycle
        curscope = td(t)%scope
        c = new_symbol(td(pattern)%pname(i), C_COMP)
        curscope = base
        sy(c)%ty = TY_INT
        sy(c)%kd = td(pattern)%pkd(i)
        sy(c)%lenpar = .true.
        if (last == 0) td(t)%first = c
        if (last /= 0) sy(last)%nextcomp = c
        last = c
      end do
    end if
    do
      if (tk_type(ip) == T_EOF) call fail_at(line, "'end type' is missing")
      if (is_name('end') .or. is_name('endtype')) exit
      if (is_name('private') .and. tk_type(ip+1) == T_EOS) then
        if (seen_comp) call fail("'private' must come before the components")
        if (sc(home)%kind /= SC_MODULE) call fail("'private' is only allowed in a module")
        if (td(t)%private) call fail("'private' is given twice")
        td(t)%private = .true.
        ip = ip + 2
        cycle
      end if
      if (is_name('sequence') .and. tk_type(ip+1) == T_EOS) then
        td(t)%sequence = .true.
        ip = ip + 2
        cycle
      end if
      if (is_name('contains') .and. tk_type(ip+1) == T_EOS) then
        if (bindc) call fail('a type with bind(c) cannot have bound procedures')
        ip = ip + 2
        call binding_part(t)
        exit
      end if
      if (is_name('procedure')) then
        if (bindc) call fail('a type with bind(c) cannot have procedure pointers; use type(c_funptr)')
        seen_comp = .true.
        call procedure_component(t, last)
        cycle
      end if
      if (.not. (is_type_name() .or. is_typeof())) call fail('component declaration expected' // found())
      seen_comp = .true.
      call component_declaration(t, last)
    end do
    if (bindc .and. .not. seen_comp) call fail_at(line, 'a type with bind(c) needs components')
    ! layout: strings are packed, descriptors start at a multiple of WORD, everything else at one of 4;
    ! with bind(c) like C: at a multiple of the size of the numbers
    c = td(t)%first
    k = 0
    do while (c /= 0)
      align = 4
      if (sy(c)%ty == TY_CHR) align = 1
      if (sy(c)%ty == TY_DER) then
        if (td(sy(c)%kd)%has_word) align = WORD
      end if
      if (has_desc(c)) align = WORD
      if (align == WORD) td(t)%has_word = .true.
      if (bindc) then
        if (sy(c)%ty /= TY_CHR) align = sy(c)%kd
        if (sy(c)%ty == TY_DER) align = td(sy(c)%kd)%align
        biggest = max(biggest, align)
      end if
      k = (k + align - 1) / align * align
      sy(c)%addr = k
      if (has_desc(c)) then
        k = k + desc_bytes(c)
      else
        es = type_size(sy(c)%ty, sy(c)%kd, sy(c)%clen)
        total = total_size(c)
        k = k + es * total
      end if
      if (needs_free(c)) td(t)%has_alloc = .true.
      if (sy(c)%ty == TY_DER .and. .not. sy(c)%pointer) then
        if (td(sy(c)%kd)%has_final .or. sy(c)%poly) td(t)%has_final = .true.
      end if
      if (sy(c)%initial /= 0 .or. sy(c)%pointer .or. sy(c)%lenpar) td(t)%has_init = .true.
      if (sy(c)%pointer) td(t)%has_ptr = .true.
      if (sy(c)%ty == TY_DER .and. .not. sy(c)%pointer) then
        if (td(sy(c)%kd)%has_ptr) td(t)%has_ptr = .true.
        if (td(sy(c)%kd)%has_init .and. .not. sy(c)%alloc) td(t)%has_init = .true.
      end if
      c = sy(c)%nextcomp
    end do
    align = merge(WORD, 4, td(t)%has_word)
    if (bindc) align = biggest
    td(t)%align = align
    td(t)%size = (k + align - 1) / align * align
    if (td(t)%has_init) call make_template(t)
    td(t)%complete = .true.
    curscope = home
    if (accept_name('endtype')) then
      continue
    else
      ip = ip + 1
      if (.not. accept_name('type')) call fail("'end type' expected" // found())
    end if
    if (tk_type(ip) == T_NAME) then
      if (tk_text(ip) /= nm) call fail("name does not match '" // trim(nm) // "'")
      ip = ip + 1
    end if
    call expect_eos()
  end subroutine type_definition

  ! is this the declaration of type parameters: integer, kind :: k   or   integer, len :: n
  logical function parameter_statement()
    integer :: k
    parameter_statement = .false.
    if (.not. is_name('integer')) return
    k = ip + 1
    if (tk_type(k) == T_OP .and. tk_text(k) == '(') k = match_paren(k) + 1
    do while (tk_type(k) == T_OP .and. tk_text(k) == ',')
      if (tk_type(k+1) /= T_NAME) return
      if (tk_text(k+1) == 'kind' .or. tk_text(k+1) == 'len') then
        parameter_statement = .true.
        return
      end if
      k = k + 2
    end do
  end function parameter_statement

  ! The definition of type t with parameters, which starts at the token start: only the parameters are read. ip is
  ! behind the name of the type; up: the pattern or type that it extends
  recursive subroutine read_pattern(t, up, start, nm)
    integer, intent(in) :: t, up, start
    character(len=*), intent(in) :: nm
    integer :: n, first, k, ty, kd, clen, line, values(MAXPARAM), new
    logical :: known(MAXPARAM), given(MAXPARAM), kind, len
    character(len=NAMELEN) :: names(MAXPARAM), word
    line = tk_line(start)
    n = 0
    td(t)%pgiven = .false.
    if (up /= 0) then                      ! inherited ones
      n = td(up)%nparam
      names(1:n) = td(up)%pname(1:n)
      td(t)%pval(1:n) = td(up)%pval(1:n)
      td(t)%pkd(1:n) = td(up)%pkd(1:n)
      td(t)%pgiven(1:n) = td(up)%pgiven(1:n)
      td(t)%islen(1:n) = td(up)%islen(1:n)
    end if
    first = n + 1
    if (accept('(')) then
      do
        if (n == MAXPARAM) call fail('too many parameters of a type')
        word = get_name()
        if (any(names(1:n) == word)) call fail("the parameter '" // trim(word) // "' occurs twice")
        n = n + 1
        names(n) = word
        if (.not. accept(',')) exit
      end do
      call expect(')')
    end if
    call expect_eos()
    known = .false.
    do while (parameter_statement())
      call type_spec(ty, kd, clen)
      kind = .false.
      len = .false.
      do while (accept(','))
        word = get_name()
        if (word == 'kind' .and. .not. (kind .or. len)) then
          kind = .true.
        else if (word == 'len' .and. .not. (kind .or. len)) then
          len = .true.
        else
          call fail("'kind' or 'len' expected as the only attribute of a type parameter")
        end if
      end do
      if (len .and. sc(curscope)%kind == SC_BLOCK) &
        call fail('a type with length parameters cannot be defined in a block construct')
      call expect('::')
      do
        word = get_name()
        do k = first, n
          if (names(k) == word) exit
        end do
        if (k > n) call fail("'" // trim(word) // "' is not in the list of the parameters of type '" // trim(nm) // "'")
        if (known(k)) call fail("the parameter '" // trim(word) // "' is declared twice")
        known(k) = .true.
        td(t)%pkd(k) = kd
        td(t)%islen(k) = len
        if (accept('=')) then
          td(t)%pval(k) = const_int('the default value of a type parameter')
          td(t)%pgiven(k) = .true.
        end if
        if (.not. accept(',')) exit
      end do
      call expect_eos()
    end do
    do k = first, n
      if (.not. known(k)) call fail_at(line, "the type parameter '" // trim(names(k)) // &
        "' is not declared at the start of the definition: integer, kind (or len) :: " // trim(names(k)))
    end do
    td(t)%pname(1:n) = names(1:n)
    td(t)%nparam = n
    td(t)%nlen = count(td(t)%islen(1:n))
    td(t)%deftok = start
    td(t)%line = line
    do while (.not. (is_name('endtype') .or. (is_name('end') .and. tk_text(ip+1) == 'type')))
      if (tk_type(ip) == T_EOF .or. (is_name('end') .and. tk_type(ip+1) == T_EOS)) call fail_at(line, "'end type' is missing")
      call skip_stmt()
    end do
    ip = ip + merge(1, 2, is_name('endtype'))
    if (tk_type(ip) == T_NAME) then
      if (tk_text(ip) /= nm) call fail("name does not match '" // trim(nm) // "'")
      ip = ip + 1
    end if
    call expect_eos()
    given = td(t)%pgiven .or. td(t)%islen
    if (.not. all(given(1:n))) return
    values = td(t)%pval                    ! every kind has a default: this type is needed most likely
    by_default = .true.
    new = instance(t, values, given)
    by_default = .false.
  end subroutine read_pattern

  subroutine name_instance(t)              ! like t(8) or t(k=8,n=3), for messages
    integer, intent(in) :: t
    integer :: k, f
    character(len=12) :: w
    character(len=200) :: s
    f = td(t)%family
    s = trim(td(f)%name) // '('
    do k = 1, td(f)%nparam
      write (w, '(i0)') td(t)%pval(k)
      if (td(f)%islen(k)) w = '*'
      if (k > 1) s = trim(s) // ','
      if (td(f)%nparam > 1) s = trim(s) // trim(td(f)%pname(k)) // '='
      s = trim(s) // w
    end do
    td(t)%name = trim(s) // ')'
  end subroutine name_instance

  ! the type that the pattern means for these values; it does not exist yet
  recursive subroutine instance_of(pattern, values, t)
    integer, intent(in) :: pattern, values(MAXPARAM)
    integer, intent(out) :: t
    integer :: old_ip, old_scope, new
    character(len=12) :: number
    logical :: old_forward, old_class
    character(len=len(context)) :: old_context
    if (types_closed .and. sc(td(pattern)%home)%kind /= SC_BLOCK) call fail("the parameters of type '" // &
      trim(td(pattern)%name) // "' must be known outside of the block construct; declare the constant in front of the statements")
    if (nesting == 50) call fail("type '" // trim(td(pattern)%name) // "' needs itself with more and more parameters")
    call reserve()
    nesting = nesting + 1
    old_ip = ip
    old_scope = curscope
    old_forward = forward_ok
    old_class = class_ok
    old_context = context
    forward_ok = .false.
    class_ok = .false.
    write (number, '(i0)') mod(tk_line(ip-1), LINEBASE)
    context = ', needed by line ' // number
    if (by_default) context = ' '
    by_default = .false.
    ip = td(pattern)%deftok
    curscope = td(pattern)%home
    call type_definition(pattern, values, new)
    if (sc(td(new)%home)%complete) call find_interfaces((td(new)%home))
    t = new
    ip = old_ip
    curscope = old_scope
    forward_ok = old_forward
    class_ok = old_class
    context = old_context
    nesting = nesting - 1
  end subroutine instance_of

  ! Before any code is made: the types with parameters that the statements of all procedures use. Later there would be
  ! no place for new types, because procedures are translated several times
  subroutine find_types(body, scope)
    integer, intent(in) :: body, scope
    integer :: s, t, start, close
    if (.not. any(td(1:ntype)%nparam > 0)) return
    curscope = scope
    ip = body
    do while (.not. at_unit_end())
      if (is_name('contains') .and. tk_type(ip+1) == T_EOS) exit
      do while (tk_type(ip) /= T_EOS)
        start = ip
        ip = ip + 1
        if (tk_type(start) /= T_NAME .or. .not. is_op('(')) cycle
        if (tk_type(start-1) == T_OP .and. tk_text(start-1) == '%') cycle
        s = search_quietly(tk_text(start))
        if (s == 0) cycle
        if (sy(s)%cls /= C_TYPE) cycle
        if (td(sy(s)%kd)%nparam == 0) cycle
        close = match_paren(ip)
        if (.not. (tk_type(close+1) == T_OP .and. (tk_text(close+1) == '(' .or. tk_text(close+1) == '::')) .and. &
            .not. (tk_text(start-1) == '(' .and. any(tk_text(start-2) == [character(len=5) :: 'type', 'class', 'is']))) cycle
        call kinds_only((sy(s)%kd), close)
        ip = start + 1
      end do
      ip = ip + 1
    end do
  end subroutine find_types

  ! the type of pattern t0 with the parameters up to the parenthesis close, but without the values of the length parameters
  subroutine kinds_only(t0, close)
    integer, intent(in) :: t0, close
    integer :: values(MAXPARAM), k, place, e, n, t
    logical :: given(MAXPARAM)
    values = td(t0)%pval
    given = td(t0)%pgiven .or. td(t0)%islen
    place = 0
    ip = ip + 1
    do while (ip < close)
      place = place + 1
      k = place
      e = ip                               ! the end of the value
      do while (e < close)
        if (tk_type(e) == T_OP) then
          if (tk_text(e) == ',') exit
          if (tk_text(e) == '(' .or. tk_text(e) == '[') e = match_paren(e)
        end if
        e = e + 1
      end do
      if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=') then
        do k = 1, td(t0)%nparam
          if (td(t0)%pname(k) == tk_text(ip)) exit
        end do
        ip = ip + 2
      end if
      if (k > td(t0)%nparam) return        ! the message comes later
      if (.not. td(t0)%islen(k)) then
        if (.not. all_known(ip, e - 1)) return
        n = narrow(folded(expr()))
        if (nd(n)%op /= N_ICON .or. nd(n)%ty /= TY_INT) return
        values(k) = nd(n)%ival
        given(k) = .true.
      end if
      ip = e + 1
    end do
    t = instance(t0, values, given)
  end subroutine kinds_only

  integer function search_quietly(name) result(s)
    character(len=*), intent(in) :: name
    integer :: scope
    s = 0
    scope = curscope
    do while (scope /= 0 .and. s == 0)
      s = find_in(name, scope)
      if (s == 0) s = find_use(name, scope)
      scope = sc(scope)%parent
    end do
  end function search_quietly

  logical function all_known(from, to)     ! are all names between these tokens known in this scope?
    integer, intent(in) :: from, to
    integer :: k
    all_known = .false.
    do k = from, to
      if (tk_type(k) /= T_NAME) cycle
      if (tk_text(k+1) == '=' .and. tk_type(k+1) == T_OP) cycle
      if (tk_text(k-1) == '%' .and. tk_type(k-1) == T_OP) cycle
      if (search_quietly(tk_text(k)) == 0 .and. .not. (tk_text(k+1) == '(' .and. is_intrinsic(tk_text(k)))) return
    end do
    all_known = .true.
  end function all_known

  ! behind contains: procedure, generic
  recursive subroutine binding_part(t)
    integer, intent(in) :: t
    integer :: b, home, access, default, passtok, face, g
    logical :: deferred, fixed, nopass, haspass, colons
    character(len=200) :: given
    character(len=NAMELEN) :: nm, attr
    home = curscope
    default = 0
    do
      call reserve()
      if (tk_type(ip) == T_EOF .or. is_name('end') .or. is_name('endtype')) exit
      if (accept_name('private')) then
        if (default == 2) call fail("'private' is given twice")
        if (sc(td(t)%home)%kind /= SC_MODULE) call fail("'private' is only allowed in a module")
        default = 2
        call expect_eos()
        cycle
      end if
      if (accept_name('final')) then
        if (accept('::')) continue
        if (td(t)%family == 0 .and. (td(t)%finaltok /= 0 .or. (tk_type(ip+1) == T_OP .and. tk_text(ip+1) == ','))) &
          call fail('only one final procedure for a type is supported yet')
        if (td(t)%finaltok /= 0) call fail('write all final procedures in one statement')
        td(t)%finaltok = ip
        nm = get_name()
        do while (accept(','))             ! one of them for each kind
          nm = get_name()
        end do
        td(t)%has_final = .true.
        td(t)%has_alloc = .true.           ! something to do at the end
        call expect_eos()
        cycle
      end if
      access = default
      if (accept_name('generic')) then
        if (accept(',')) access = binding_access()
        call expect('::')
        nm = generic_spec()
        if (nm(1:9) == 'operator(') have_ops = .true.
        if (nm == 'assignment(=)') have_assign = .true.
        curscope = td(t)%scope
        g = find_in(nm, curscope)
        if (g == 0) then
          g = new_symbol(nm, C_GENERIC)
          sy(g)%access = access
        else if (sy(g)%cls /= C_GENERIC) then
          call fail("'" // trim(nm) // "' is already declared")
        end if
        curscope = home
        call expect('=>')
        do
          if (nbound == MAXBOUND) call fail('too many generic bindings')
          if (tk_type(ip) /= T_NAME) call fail('name expected' // found())
          nbound = nbound + 1
          gb_type(nbound) = t
          gb_name(nbound) = nm
          gb_tok(nbound) = ip
          ip = ip + 1
          if (.not. accept(',')) exit
        end do
        call expect_eos()
        cycle
      end if
      if (.not. accept_name('procedure')) call fail('procedure or generic expected' // found())
      face = 0
      if (accept('(')) then
        face = ip
        nm = get_name()
        call expect(')')
      end if
      deferred = .false.
      fixed = .false.
      nopass = .false.
      haspass = .false.
      passtok = 0
      given = ' '
      do while (accept(','))
        attr = get_name()
        call only_once(given, attr)
        select case (attr)
        case ('deferred');        deferred = .true.
        case ('non_overridable'); fixed = .true.
        case ('nopass');          nopass = .true.
        case ('pass')
          haspass = .true.
          if (accept('(')) then
            passtok = ip
            nm = get_name()
            call expect(')')
          end if
        case ('public', 'private')
          ip = ip - 1
          access = binding_access()
        case default
          call fail("attribute '" // trim(attr) // "' is not known for type-bound procedures")
        end select
      end do
      if (haspass .and. nopass) call fail("'pass' and 'nopass' exclude each other")
      if (deferred .neqv. face /= 0) call fail('deferred bindings, and only they, need an interface: procedure(name), deferred')
      if (deferred .and. fixed) call fail("'deferred' and 'non_overridable' exclude each other")
      if (deferred .and. .not. td(t)%abstract) call fail('deferred bindings need an abstract type')
      colons = accept('::')
      if (.not. colons .and. given /= ' ') call fail("'::' expected" // found())
      do
        curscope = td(t)%scope
        b = new_symbol(get_name(), C_BIND)
        curscope = home
        sy(b)%impltok = ip - 1
        sy(b)%access = access
        sy(b)%isdeferred = deferred
        sy(b)%fixed = fixed
        sy(b)%nopass = nopass
        sy(b)%passtok = passtok
        if (deferred) then
          sy(b)%impltok = face
        else if (accept('=>')) then
          if (.not. colons) call fail("'::' expected in front of the name")
          sy(b)%impltok = ip
          nm = get_name()
        end if
        if (.not. accept(',')) exit
      end do
      call expect_eos()
    end do
  end subroutine binding_part

  integer function binding_access()
    binding_access = 1
    if (accept_name('public')) return
    if (.not. accept_name('private')) call fail('public or private expected' // found())
    binding_access = 2
  end function binding_access

  recursive subroutine component_declaration(t, last)
    integer, intent(in) :: t
    integer, intent(inout) :: last
    integer :: ty, kd, clen, access, c, home, n, lens, spec, spec_end, dims, attr_dims, value, k
    integer :: from(MAXPARAM), to(MAXPARAM)
    logical :: isalloc, isptr, poly, sized
    character(len=200) :: given
    type(symbol) :: dimattr, shape
    character(len=NAMELEN) :: nm
    n = ip
    do while (tk_type(n) /= T_EOS .and. tk_type(n) /= T_EOF)     ! pointers to types that follow later
      if (tk_type(n) == T_OP .and. tk_text(n) == '::') exit
      if (tk_type(n) == T_NAME .and. (tk_text(n) == 'pointer' .or. tk_text(n) == 'allocatable')) forward_ok = .true.
      n = n + 1
    end do
    home = curscope
    if (td(t)%pscope == 0) curscope = td(t)%home
    class_ok = .true.
    spec = ip
    call type_spec(ty, kd, clen)
    spec_end = ip - 1
    class_ok = .false.
    poly = ts_class
    lens = ts_lens
    from = pv_from
    to = pv_to
    curscope = home
    forward_ok = .false.
    isptr = .false.
    attr_dims = 0
    if (clen == -1 .or. (clen == -3 .and. td(t)%nlen == 0)) call fail('the length of a character component must be constant')
    isalloc = .false.
    access = 0
    given = ' '
    do while (accept(','))
      nm = get_name()
      call only_once(given, nm)
      select case (nm)
      case ('allocatable'); isalloc = .true.
      case ('pointer');     isptr = .true.
      case ('public');      access = 1
      case ('private');     access = 2
      case ('dimension')
        attr_dims = ip
        call expect('(')
        call array_spec(dimattr)
      case default
        call fail("attribute '" // trim(nm) // "' is not supported for components yet")
      end select
    end do
    if (.not. accept('::')) then
      if (isalloc .or. isptr .or. access /= 0 .or. dimattr%rank > 0) call fail("'::' expected")
      call no_value()
    end if
    if (isalloc .and. isptr) call fail("'pointer' and 'allocatable' exclude each other")
    do
      call reserve()
      nm = get_name()
      shape = dimattr
      dims = attr_dims
      if (is_op('(')) dims = ip
      if (accept('(')) call array_spec(shape)
      sized = .false.
      if (isalloc .or. isptr) then
        if (clen == -3) call fail("the length of '" // trim(nm) // "' must be constant or ':'")
        if (lens /= 0 .and. .not. fixed_lengths(lens)) &
          call fail("the length parameters of '" // trim(nm) // "' must be constant or ':'")
        if (shape%rank > 0 .and. .not. shape%deferred) &
          call fail("allocatable or pointer component '" // trim(nm) // "' must be declared with (:)")
      else
        sized = clen == -3 .or. .not. shape%constshape
        if (shape%deferred .or. shape%assumed_size .or. (sized .and. td(t)%nlen == 0)) &
          call fail("the bounds of component '" // trim(nm) // "' must be constant")
        if (lens /= 0 .and. .not. known_lengths(lens)) &
          call fail("the length parameters of '" // trim(nm) // "' need values; * and : are not possible here")
        if (ty == TY_DER) then
          if (.not. td(kd)%complete) call fail('a type can only contain itself as allocatable or pointer component')
        end if
      end if
      home = curscope
      curscope = td(t)%scope
      if (td(t)%parent /= 0) then
        if (member_of(td(t)%parent, nm) /= 0) call fail("'" // trim(nm) // "' exists already in the parent type")
      end if
      if (td(t)%pscope /= 0) then
        if (find_in(nm, td(t)%pscope) /= 0) call fail("'" // trim(nm) // "' is already a parameter of the type")
      end if
      if (poly .and. .not. (isalloc .or. isptr)) call fail('class components must be allocatable or pointers')
      if (td(t)%bindc) then
        if (isalloc .or. isptr) call fail('a type with bind(c) cannot have allocatable or pointer components; use type(c_ptr)')
        call check_c_type(ty, kd, clen, "component '" // trim(nm) // "' of a type with bind(c)", tk_line(ip))
      end if
      c = new_symbol(nm, C_COMP)
      curscope = home
      sy(c)%ty = ty
      sy(c)%poly = poly
      sy(c)%kd = kd
      sy(c)%clen = max(clen, -1)
      sy(c)%deflen = clen == -2
      if (clen == -2 .and. .not. (isalloc .or. (isptr .and. shape%rank == 0))) &
        call fail('len=: needs an allocatable component or a pointer to a scalar')
      sy(c)%access = access
      sy(c)%alloc = isalloc
      sy(c)%pointer = isptr
      sy(c)%rank = shape%rank
      sy(c)%constshape = shape%constshape
      sy(c)%lb = shape%lb
      sy(c)%ext = shape%ext
      sy(c)%lens = lens
      if (sized) then
        sy(c)%sized = .true.
        sy(c)%alloc = .true.
        sy(c)%deflen = clen == -3
        sy(c)%constshape = shape%rank == 0
        sy(c)%lb = 1
        sy(c)%ext = 0
        call note_sized(t, nm, spec, spec_end, dims)
      else if (ty == TY_DER .and. .not. (isalloc .or. isptr)) then
        if (td(kd)%creates) call note_part(t, c, nm, from, to)
      end if
      if (last == 0) then
        td(t)%first = c
      else
        sy(last)%nextcomp = c
      end if
      last = c
      if (isptr) then                      ! no pointer is ever undefined
        if (.not. accept('=>')) call fail("pointer component '" // trim(nm) // "' needs the default value => null()")
        if (.not. at_null()) call fail('only null() can be the initial value of a pointer yet')
        n = target_expr()
      else if (accept('=')) then
        if (isalloc) call fail('an allocatable component cannot have an initial value')
        value = ip
        n = expr()
        if (sized) then                    ! the creator does it
          sy(c)%preset = .true.
          call note('(self)', T_NAME)
          call note('%', T_OP)
          call note(nm, T_NAME)
          call note('=', T_OP)
          do k = value, ip - 1
            call note_token(t, k)
          end do
          call note(' ', T_EOS)
          if (.not. accept(',')) exit
          cycle
        end if
        n = component_value(c, folded(n))
        if (.not. is_constant(n)) call fail('initial value must be a constant expression')
        sy(c)%initial = n
      end if
      if (.not. accept(',')) exit
    end do
    call expect_eos()

  contains

    subroutine note(text, kind)
      character(len=*), intent(in) :: text
      integer, intent(in) :: kind
      call note_text(t, text, kind)
    end subroutine note
  end subroutine component_declaration

  logical function fixed_lengths(lens)     ! only constants and :
    integer, intent(in) :: lens
    integer :: n
    n = lens
    fixed_lengths = .true.
    do while (n /= 0)
      if (nd(n)%op /= N_ICON .and. nd(n)%op /= N_NULL) fixed_lengths = .false.
      n = nd(n)%next
    end do
  end function fixed_lengths

  ! ---------------------------------------------------------------- creators
  ! An object of a type with length parameters, or with such a component, is made by a procedure, the creator of the type:
  !   subroutine (create)((self), n)
  !     (self)%n = n
  !     allocate (real(8) :: (self)%a(n))
  !     (self)%a = 0                       default value
  !     call (create of another type)((self)%part, n + 1)
  ! Its statements are collected while the definition of the type is read: note_type, note_tok. They are tokens
  subroutine note_token(t, k)
    integer, intent(in) :: t, k
    integer, allocatable :: a(:)
    if (.not. allocated(note_type)) allocate(note_type(500), note_tok(500))
    if (nnote == size(note_tok)) then
      allocate(a(2 * nnote))
      a(1:nnote) = note_type
      call move_alloc(a, note_type)
      allocate(a(2 * nnote))
      a(1:nnote) = note_tok
      call move_alloc(a, note_tok)
    end if
    nnote = nnote + 1
    note_type(nnote) = t
    note_tok(nnote) = k
  end subroutine note_token

  subroutine note_text(t, text, kind)
    integer, intent(in) :: t, kind
    character(len=*), intent(in) :: text
    call add_token(kind, text, tk_line(max(1, ip - 1)))
    call note_token(t, ntok)
  end subroutine note_text

  ! allocate (type :: (self)%name (bounds)); the type is given by the tokens from first to last, the bounds start at dims
  subroutine note_sized(t, name, first, last, dims)
    integer, intent(in) :: t, first, last, dims
    character(len=*), intent(in) :: name
    integer :: k, a, b
    a = first
    b = last
    if (tk_text(a) == 'type') then         ! only what is between the parentheses
      a = a + 2
      b = b - 1
    end if
    call note_text(t, 'allocate', T_NAME)
    call note_text(t, '(', T_OP)
    do k = a, b
      call note_token(t, k)
    end do
    call note_text(t, '::', T_OP)
    call note_text(t, '(self)', T_NAME)
    call note_text(t, '%', T_OP)
    call note_text(t, name, T_NAME)
    if (dims > 0) then
      do k = dims, match_paren(dims)
        call note_token(t, k)
      end do
    end if
    call note_text(t, ')', T_OP)
    call note_text(t, ' ', T_EOS)
  end subroutine note_sized

  ! call (create)((self)%name, parameters) for the component c, whose type has a creator, in loops for an array.
  ! from, to: tokens of the values
  subroutine note_part(t, c, name, from, to)
    integer, intent(in) :: t, c, from(MAXPARAM), to(MAXPARAM)
    character(len=*), intent(in) :: name
    integer :: k, d, f, i
    td(t)%creates = .true.
    do d = 1, sy(c)%rank
      call note_text(t, 'do', T_NAME)
      call note_text(t, '(i' // achar(iachar('a') + d) // ')', T_NAME)
      call note_text(t, '=', T_OP)
      call note_number(sy(c)%lb(d))
      call note_text(t, ',', T_OP)
      call note_number(sy(c)%lb(d) + sy(c)%ext(d) - 1)
      call note_text(t, ' ', T_EOS)
    end do
    k = sy(c)%kd
    call note_text(t, 'call', T_NAME)
    call note_text(t, creator_name(k), T_NAME)
    call note_text(t, '(', T_OP)
    call note_text(t, '(self)', T_NAME)
    call note_text(t, '%', T_OP)
    call note_text(t, name, T_NAME)
    do d = 1, sy(c)%rank
      call note_text(t, merge('(', ',', d == 1), T_OP)
      call note_text(t, '(i' // achar(iachar('a') + d) // ')', T_NAME)
      if (d == sy(c)%rank) call note_text(t, ')', T_OP)
    end do
    f = td(k)%family
    if (f /= 0) then
      do i = 1, td(f)%nparam
        if (.not. td(f)%islen(i)) cycle
        call note_text(t, ',', T_OP)
        call note_text(t, 'int', T_NAME)
        call note_text(t, '(', T_OP)
        if (from(i) == 0) then
          call note_number(td(f)%pval(i))
        else
          do d = from(i), to(i)
            call note_token(t, d)
          end do
        end if
        call note_text(t, ',', T_OP)
        call note_text(t, 'kind', T_NAME)
        call note_text(t, '=', T_OP)
        call note_number(td(f)%pkd(i))
        call note_text(t, ')', T_OP)
      end do
    end if
    call note_text(t, ')', T_OP)
    call note_text(t, ' ', T_EOS)
    do d = 1, sy(c)%rank
      call note_text(t, 'enddo', T_NAME)
      call note_text(t, ' ', T_EOS)
    end do

  contains

    subroutine note_number(n)
      integer, intent(in) :: n
      character(len=12) :: w
      write (w, '(i0)') abs(n)
      if (n < 0) call note_text(t, '-', T_OP)
      call note_text(t, trim(w), T_INT)
    end subroutine note_number
  end subroutine note_part

  ! the creators of all types that need one
  subroutine make_creators()
    integer :: t, p, i, k, f, start, old_ip, old_scope, old_top, s, n
    if (.not. any(td(1:ntype)%creates)) return
    old_ip = ip
    old_scope = curscope
    old_top = ftop
    do t = 1, ntype
      if (.not. td(t)%creates .or. td(t)%create /= 0) cycle
      if (sc(td(t)%home)%kind == SC_BLOCK) call fail_at(td(t)%line, &
        'a type with components of types with length parameters cannot be defined in a block construct')
      call reserve()
      ip = td(t)%deftok
      if (td(t)%family /= 0) ip = td(td(t)%family)%deftok
      if (ip == 0) ip = 1
      f = td(t)%family
      call add_token(T_EOS, ' ', td(t)%line)
      start = ntok + 1
      call put('subroutine', T_NAME)
      call put(creator_name(t), T_NAME)
      call put('(', T_OP)
      call put('(self)', T_NAME)
      do i = 1, nparams(f)
        if (.not. td(f)%islen(i)) cycle
        call put(',', T_OP)
        call put(td(f)%pname(i), T_NAME)
      end do
      call put(')', T_OP)
      call put(' ', T_EOS)
      curscope = td(t)%home
      s = new_symbol('(type)' // creator_name(t), C_TYPE)
      sy(s)%kd = t
      call put(merge('class', 'type ', td(t)%abstract), T_NAME)
      call put('(', T_OP)
      call put('(type)' // creator_name(t), T_NAME)
      call put(')', T_OP)
      call put(',', T_OP)
      call put('intent', T_NAME)
      call put('(', T_OP)
      call put('inout', T_NAME)
      call put(')', T_OP)
      call put('::', T_OP)
      call put('(self)', T_NAME)
      call put(' ', T_EOS)
      do i = 1, nparams(f)
        if (.not. td(f)%islen(i)) cycle
        call put('integer', T_NAME)
        call put('(', T_OP)
        call put(merge('8', '4', td(f)%pkd(i) == 8), T_INT)
        call put(')', T_OP)
        call put(',', T_OP)
        call put('intent', T_NAME)
        call put('(', T_OP)
        call put('in', T_NAME)
        call put(')', T_OP)
        call put('::', T_OP)
        call put(td(f)%pname(i), T_NAME)
        call put(' ', T_EOS)
      end do
      do k = 1, MAXRANK
        call put('integer', T_NAME)
        call put('::', T_OP)
        call put('(i' // achar(iachar('a') + k) // ')', T_NAME)
        call put(' ', T_EOS)
      end do
      if (td(t)%parent /= 0) then
        if (td(td(t)%parent)%creates) then
          call put('call', T_NAME)
          call put(creator_name(td(t)%parent), T_NAME)
          call put('(', T_OP)
          call put('(self)', T_NAME)
          call put('%', T_OP)
          call put(sy(td(t)%parentcomp)%name, T_NAME)
          k = td(td(t)%parent)%family
          do i = 1, nparams(k)
            if (.not. td(k)%islen(i)) cycle
            call put(',', T_OP)
            call put(td(k)%pname(i), T_NAME)
          end do
          call put(')', T_OP)
          call put(' ', T_EOS)
        end if
      end if
      i = td(t)%first
      do while (i /= 0)
        if (sy(i)%lenpar) then
          call put('(self)', T_NAME)
          call put('%', T_OP)
          call put(sy(i)%name, T_NAME)
          call put('=', T_OP)
          call put(sy(i)%name, T_NAME)
          call put(' ', T_EOS)
        end if
        i = sy(i)%nextcomp
      end do
      do k = 1, nnote
        if (note_type(k) == t) call copy_token(note_tok(k))
      end do
      call put('end', T_NAME)
      call put('subroutine', T_NAME)
      call put(' ', T_EOS)
      call add_token(T_EOF, ' ', td(t)%line)
      ip = start
      curscope = td(t)%home
      if (td(t)%pscope /= 0) curscope = td(t)%pscope
      call heading(0, p)
      pr(p)%creator = .true.
      pr(p)%length = -1
      write (context, '(a)') 'in type(' // trim(td(t)%name) // ')'
      pr(p)%name = context(1:min(NAMELEN, len_trim(context)))
      context = ' '
      n = find_in(creator_name(t), sc(pr(p)%scope)%parent)
      td(t)%create = n
    end do
    do p = 1, nproc
      if (.not. pr(p)%creator .or. pr(p)%frame > 0) cycle
      call reserve()
      context = pr(p)%name
      curscope = pr(p)%scope
      do t = 1, ntype                      ! all creators are known here
        if (.not. td(t)%creates) cycle
        if (sc(curscope)%parent == sy(td(t)%create)%scope) cycle
        call more_symbols()
        s = new_symbol(creator_name(t), C_PROC)
        sy(s)%proc = sy(td(t)%create)%proc
      end do
      ftop = 0
      ip = pr(p)%body
      call spec_part()
      pr(p)%body = ip
      call finish_arguments(p)
      pr(p)%frame = max(ftop, 1)
      context = ' '
    end do
    ip = old_ip
    curscope = old_scope
    ftop = old_top

  contains

    subroutine put(text, kind)
      character(len=*), intent(in) :: text
      integer, intent(in) :: kind
      integer :: k
      k = kind
      call add_token(k, trim(text), td(t)%line)
    end subroutine put

    integer function nparams(f)
      integer, intent(in) :: f
      nparams = 0
      if (f /= 0) nparams = td(f)%nparam
    end function nparams
  end subroutine make_creators

  function creator_name(t) result(name)
    integer, intent(in) :: t
    character(len=NAMELEN) :: name
    write (name, '(a,i0,a)') '(create ', t, ')'
  end function creator_name

  subroutine make_template(t)              ! object with the default values
    integer, intent(in) :: t
    integer :: c, i, k, q, p
    call data_align(WORD)
    p = ndata
    do i = 1, td(t)%size
      call data_byte(achar(0))
    end do
    td(t)%template = p
    c = td(t)%first
    do while (c /= 0)
      if (sy(c)%initial /= 0) then
        call put_constant(p + sy(c)%addr, c, sy(c)%initial)
      else if (sy(c)%ty == TY_DER .and. .not. has_desc(c)) then
        q = td(sy(c)%kd)%template
        if (q >= 0) then
          do k = 0, total_size(c) - 1
            do i = 1, td(sy(c)%kd)%size
              call data_patch(p + sy(c)%addr + k * td(sy(c)%kd)%size + i - 1, data_char(q + i))
            end do
          end do
        end if
      end if
      c = sy(c)%nextcomp
    end do
  end subroutine make_template

  ! notes the attribute nm in given, a list of names
  subroutine only_once(given, nm)
    character(len=*), intent(inout) :: given
    character(len=*), intent(in) :: nm
    character(len=NAMELEN) :: w
    w = nm
    if (nm == 'public') w = 'private'      ! one of them
    if (index(given, ' ' // trim(w) // ' ') > 0) call fail("'" // trim(nm) // "' is given twice")
    given = trim(given) // ' ' // w
  end subroutine only_once

  subroutine no_value()                    ! without :: there are no initial values
    integer :: k, depth
    depth = 0
    k = ip
    do while (tk_type(k) /= T_EOS .and. tk_type(k) /= T_EOF)
      if (tk_type(k) == T_OP) then
        if (tk_text(k) == '(') depth = depth + 1
        if (tk_text(k) == ')') depth = depth - 1
        if (depth == 0 .and. (tk_text(k) == '=' .or. tk_text(k) == '=>')) &
          call fail("'::' expected; an initial value needs it")
      end if
      k = k + 1
    end do
  end subroutine no_value

  subroutine declaration()
    integer :: ty, kd, clen, intent, s, n, access, lenn, lens
    character(len=200) :: given
    logical :: isparam, saved, init, prot, isalloc, isopt, isptr, istarget, poly, byvalue, typegen, rankgen, known, ranked, cdim, co
    logical :: open_attr
    type(cobound_t) :: cob_attr
    type(symbol) :: dimattr, shape
    character(len=NAMELEN) :: nm
    typegen = .false.
    rankgen = .false.
    ranked = .false.
    cdim = .false.
    open_attr = .false.
    known = .false.
    class_ok = .true.
    if (in_generic()) call generic_type(ty, kd, clen, typegen, known)
    if (.not. known) call type_spec(ty, kd, clen)
    class_ok = .false.
    poly = ts_class
    lens = ts_lens
    lenn = 0
    if (clen == -3) lenn = ts_len
    isopt = .false.
    byvalue = .false.
    intent = 0
    isparam = .false.
    saved = .false.
    prot = .false.
    isalloc = .false.
    isptr = .false.
    istarget = .false.
    access = 0
    given = ' '
    do while (accept(','))
      nm = get_name()
      call only_once(given, nm)
      select case (nm)
      case ('parameter'); isparam = .true.
      case ('save');      saved = .true.
      case ('allocatable'); isalloc = .true.
      case ('pointer');   isptr = .true.
      case ('target');    istarget = .true.
      case ('optional');  isopt = .true.
      case ('value');     byvalue = .true.
      case ('public', 'private', 'protected')
        if (sc(curscope)%kind /= SC_MODULE) call fail("'" // trim(nm) // "' is only allowed in a module")
        if (nm == 'public') access = 1
        if (nm == 'private') access = 2
        if (nm == 'protected') prot = .true.
      case ('codimension')
        call image_dimension()
        cdim = .true.
        cob_attr = given_cob
        open_attr = open_dimension
      case ('dimension')
        if (ranked) call fail("'rank' and 'dimension' exclude each other")
        call expect('(')
        call array_spec(dimattr)
      case ('rank')
        if (index(given, ' dimension ') > 0) call fail("'rank' and 'dimension' exclude each other")
        call rank_clause(dimattr, rankgen)
        ranked = .true.
      case ('intent')
        call expect('(')
        if (accept_name('inout')) then
          intent = 3
        else if (accept_name('in')) then
          intent = 1
          if (accept_name('out')) intent = 3
        else if (accept_name('out')) then
          intent = 2
        else
          call fail('in, out or inout expected')
        end if
        call expect(')')
      case default
        call fail("attribute '" // trim(nm) // "' is not supported yet")
      end select
    end do
    if (.not. accept('::')) then
      if (given /= ' ') call fail("'::' expected")
      call no_value()
    end if
    if (isptr .and. (isalloc .or. istarget)) call fail("'pointer' excludes 'allocatable' and 'target'")
    if (istarget .and. isparam) call fail('a constant cannot be a target')
    do
      call reserve()
      nm = get_name()
      shape = dimattr
      if (ranked .and. is_op('(')) call fail('the attribute rank gives the dimensions already')
      if (accept('(')) call array_spec(shape)
      co = cdim
      if (cdim) then
        given_cob = cob_attr
        open_dimension = open_attr
      end if
      if (is_op('[')) then
        call image_dimension()
        co = .true.
      end if
      if (is_op('*') .and. ty == TY_CHR) call fail('use character(len=...) :: name')
      s = find_in(nm, curscope)
      if (s /= 0) then
        if (.not. (sy(s)%isdummy .or. sy(s)%isresult) .or. sy(s)%ty /= TY_NONE) &
          call fail("'" // trim(nm) // "' is already declared")
      else
        s = new_symbol(nm, C_VAR)
      end if
      if (typegen .or. rankgen) then
        if (.not. sy(s)%isdummy) &
          call fail("'" // trim(nm) // "' is not an argument, which could have several types or ranks")
        if (isopt) call fail("the generic argument '" // trim(nm) // "' cannot be optional")
      end if
      if (ranked) then
        if (.not. (sy(s)%isdummy .or. isalloc .or. isptr .or. isparam)) &
          call fail("the attribute rank is only possible for arguments, allocatable variables, pointers and constants: '" // &
                    trim(nm) // "'")
        if (isparam .and. shape%rank > 0) then             ! the shape is that of the value
          if (shape%rank > 1) call fail('constants with rank(2) or more are not supported yet')
          shape%deferred = .false.
          shape%constshape = .true.
          shape%assumed_size = .true.
          shape%ext(1) = 0
        end if
      end if
      sy(s)%typegen = typegen
      sy(s)%rankgen = rankgen
      if (intent /= 0 .and. .not. sy(s)%isdummy) call fail("intent given for non-argument '" // trim(nm) // "'")
      if (intent == 0 .and. sy(s)%isdummy .and. .not. byvalue) &
        call fail("argument '" // trim(nm) // "' needs an intent attribute (in, out or inout) or value")
      sy(s)%ty = ty
      sy(s)%kd = kd
      sy(s)%clen = clen
      if (clen < -1) sy(s)%clen = -1
      sy(s)%lenn = lenn
      sy(s)%lens = lens
      sy(s)%deflen = clen == -2
      if (clen == -2 .and. .not. (isalloc .or. (isptr .and. shape%rank == 0))) &
        call fail('len=: needs an allocatable variable or a pointer to a scalar')
      if (isopt .and. .not. sy(s)%isdummy) call fail("optional given for non-argument '" // trim(nm) // "'")
      sy(s)%optional = isopt
      sy(s)%intent = intent
      sy(s)%access = access
      sy(s)%protected = prot
      sy(s)%pointer = isptr
      sy(s)%target = istarget
      sy(s)%poly = poly
      if (poly) then
        if (.not. (sy(s)%isdummy .or. isalloc .or. isptr)) &
          call fail("class variable '" // trim(nm) // "' must be an argument, allocatable or a pointer")
        if (shape%rank > 0 .and. .not. shape%deferred) &
          call fail("the class array '" // trim(nm) // "' must be declared with (:)")
      end if
      sy(s)%rank = shape%rank
      sy(s)%constshape = shape%constshape
      sy(s)%assumed_size = shape%assumed_size
      sy(s)%lb = shape%lb
      sy(s)%ext = shape%ext
      sy(s)%lbn = shape%lbn
      sy(s)%ubn = shape%ubn
      if (byvalue) then
        if (.not. sy(s)%isdummy) call fail("value given for non-argument '" // trim(nm) // "'")
        if (intent > 1 .or. isalloc .or. isptr .or. shape%assumed_size .or. saved) &
          call fail("attributes of '" // trim(nm) // "' are in conflict")
        if (isopt) call fail("'value' and 'optional' together are not supported")
        if (poly) call fail("'value' is not supported for class arguments")
        if (shape%deferred .or. .not. shape%constshape .or. clen < 0) &
          call fail("the shape and length of the value argument '" // trim(nm) // "' must be constant")
        if (ty == TY_DER) then
          if (td(kd)%has_final) call fail("'value' is not supported for types with finalization")
        end if
        call hide_argument(s)
      end if
      init = is_op('=') .or. (isptr .and. is_op('=>'))
      sy(s)%keep = saved .or. init
      if (sy(s)%keep .and. .not. isparam .and. in_pure()) &
        call fail("a pure procedure cannot have the saved variable '" // trim(nm) // "'")
      if (isalloc) then
        if (shape%rank > 0 .and. .not. shape%deferred .or. any(shape%lbn /= 0) .or. any(shape%lb /= 1)) &
          call fail("allocatable array '" // trim(nm) // "' must be declared with (:)")
        if (isparam .or. init) call fail("attributes of '" // trim(nm) // "' are in conflict")
        if (clen == -1 .or. clen == -3) call fail('this length is not allowed for allocatable variables yet')
        sy(s)%alloc = .true.
      else if (isptr) then
        if (shape%rank > 0 .and. .not. shape%deferred .or. any(shape%lbn /= 0) .or. any(shape%lb /= 1)) &
          call fail("pointer array '" // trim(nm) // "' must be declared with (:)")
        if (isparam .or. is_op('=')) call fail("attributes of '" // trim(nm) // "' are in conflict")
        if (clen == -1 .or. clen == -3) call fail('this length is not allowed for pointers yet')
        if (init) then
          ip = ip + 1
          if (.not. at_null()) call fail('only null() can be the initial value of a pointer yet')
          n = target_expr()
          init = .false.
        end if
      else if (shape%deferred) then
        if (.not. sy(s)%isdummy) &
          call fail("(:) needs the attribute allocatable or pointer, or an argument: '" // trim(nm) // "'")
        sy(s)%ashape = .true.
      else if (.not. sy(s)%isdummy) then
        if (sy(s)%assumed_size .and. .not. (isparam .and. init)) &
          call fail('assumed size is only allowed for arguments')
        if (.not. sy(s)%constshape) then
          if (.not. dynamic_scope() .or. saved .or. init .or. isparam) &
            call fail("the bounds of '" // trim(nm) // "' must be constant here")
          sy(s)%automatic = .true.
        end if
        if (clen == -3 .and. sy(s)%rank > 0 .and. dynamic_scope()) then    ! character(len=n) :: s(10)
          sy(s)%automatic = .true.
          sy(s)%constshape = .false.
        end if
      else if (clen < 0 .and. sy(s)%rank > 0) then
        call fail('arrays with len=* must be assumed-shape')
      end if
      if ((sy(s)%isdummy .or. sy(s)%isresult) .and. (sy(s)%keep .or. isparam)) &
        call fail("attributes of '" // trim(nm) // "' are in conflict")
      if (isparam) then
        if (ty == TY_DER) call check_lengths(s, isparam)
        if (.not. init) call fail("constant '" // trim(nm) // "' needs a value")
        sy(s)%cls = C_PARAM
      end if
      if (clen == -3 .and. (isparam .or. saved .or. .not. dynamic_scope())) &
        call fail('the length must be constant here')
      if (clen == -1 .and. .not. (isparam .or. sy(s)%isdummy)) &
        call fail('len=* is only allowed for arguments and named constants')
      if (init) then
        ip = ip + 1
        if (sy(s)%rank > 0) then
          call init_array(s)
        else
          n = folded(expr())
          call need_scalar(n)
          if (.not. is_constant(n)) call fail('initial value must be a constant expression')
          call init_scalar(s, n)
        end if
      else if (lenn /= 0 .and. sy(s)%rank == 0 .and. .not. sy(s)%isdummy .and. .not. sy(s)%isresult) then
        sy(s)%store = S_DUMMY              ! address and length in the frame
        sy(s)%addr = temp(PAIR)
      else if (.not. sy(s)%isdummy .and. .not. sy(s)%isresult) then
        if (has_desc(s)) then
          n = desc_bytes(s)
        else
          n = total_size(s) * esize(s)
        end if
        if ((.not. dynamic_scope() .or. saved) .and. needs_template(s)) then
          call data_align(WORD)
          sy(s)%store = S_DATA
          sy(s)%addr = ndata
          do n = 1, total_size(s)
            call emit_default(kd)
          end do
        else if (co) then                  ! in the common memory
          sy(s)%store = S_BSS
        else if ((sc(owner(curscope))%kind /= SC_PROC .and. (main_locals == 0 .or. n > LARGE)) .or. sy(s)%keep) then
          sy(s)%store = S_BSS
          sy(s)%addr = bss_alloc(n)
        else
          sy(s)%store = S_FRAME
          sy(s)%addr = temp(max(n, 4))
        end if
      end if
      if (ty == TY_DER) call check_lengths(s, isparam)
      if (co) then
        call declare_coarray(s, given, init)
      else if (is_event(ty, kd) .and. .not. (library .or. in_library)) then
        call fail("a variable of event_type must be a coarray: '" // trim(sy(s)%name) // "'")
      end if
      if (.not. accept(',')) exit
      if (typegen .or. rankgen) call fail('only one argument can be declared here; use typeof for others of the same type')
    end do
    call expect_eos()
  end subroutine declaration

  ! ---------------------------------------------------------------- coarrays
  ! The symbol of a coarray t becomes a pointer array, whose target is the part of this image in the common memory. The
  ! symbol t[] stands for the parts of all images: a pointer array with one more dimension, for the image. Both get their
  ! descriptors at the start of the main program, see lib/f_coarray.f90
  subroutine image_dimension()             ! [*], [2,*], [0:1,0:*] or, if allocatable, [:,:]; the result is in given_cob
    type(cobound_t) :: c
    integer :: e, k
    call expect('[')
    given_cob = c
    open_dimension = is_op(':')
    if (open_dimension) then
      do
        k = given_cob%n + 1
        call expect(':')
        given_cob%n = k
        if (k == MAXCO .or. .not. accept(',')) exit
      end do
      call expect(']')
      return
    end if
    do
      k = given_cob%n + 1
      given_cob%n = k
      if (accept('*')) exit
      e = folded(int_expr())
      if (accept(':')) then
        given_cob%lown(k) = e
        if (accept('*')) exit
        e = folded(int_expr())
      end if
      given_cob%highn(k) = e
      if (k == MAXCO .or. .not. is_op(',')) call fail('the last image dimension must be *')
      ip = ip + 1
    end do
    call expect(']')
    do k = 1, given_cob%n                  ! constants
      e = given_cob%lown(k)
      if (e /= 0) then
        if (nd(e)%op == N_ICON) then
          given_cob%low(k) = nd(e)%ival
          given_cob%lown(k) = 0
        end if
      end if
      e = given_cob%highn(k)
      if (e /= 0) then
        if (nd(e)%op == N_ICON) then
          given_cob%high(k) = nd(e)%ival
          given_cob%highn(k) = 0
          if (given_cob%lown(k) == 0 .and. given_cob%high(k) < given_cob%low(k)) call fail('an image dimension is empty')
        end if
      end if
    end do
  end subroutine image_dimension

  ! the image dimensions of the coarray s. Bounds that are not constant get variables: static ones for an allocatable
  ! coarray, which allocate sets, or local ones for an argument, see coarray_arguments
  subroutine keep_cobounds(s)
    integer, intent(in) :: s
    integer :: k
    logical :: fixed
    fixed = .not. (any(given_cob%lown /= 0) .or. any(given_cob%highn /= 0))
    if (given_cob%n == 1 .and. fixed .and. given_cob%low(1) == 1) return
    if (.not. (fixed .or. sy(s)%isdummy)) call fail("the image dimensions of '" // trim(sy(s)%name) // "' must be constant")
    if (ncobs == size(cobs)) call fail('there are too many coarrays')
    ncobs = ncobs + 1
    do k = 1, given_cob%n
      if (sy(s)%alloc .or. given_cob%lown(k) /= 0) given_cob%lows(k) = cobound_variable(sy(s)%alloc)
      if (k == given_cob%n) exit
      if (sy(s)%alloc .or. given_cob%highn(k) /= 0) given_cob%highs(k) = cobound_variable(sy(s)%alloc)
    end do
    cobs(ncobs) = given_cob
    sy(s)%cob = ncobs
  end subroutine keep_cobounds

  integer function cobound_variable(static) result(v)
    logical, intent(in) :: static
    character(len=20) :: nm
    write(nm, '(a,i0)') '(cobound)', nsym
    v = new_symbol(nm, C_VAR)
    sy(v)%ty = TY_INT
    sy(v)%kd = 4
    sy(v)%defined = .true.
    sy(v)%target = .true.                  ! not in a register
    sy(v)%keep = .true.
    if (static) then
      sy(v)%store = S_BSS
      sy(v)%addr = bss_alloc(4)
    else
      sy(v)%store = S_FRAME
      sy(v)%addr = temp(4)
    end if
  end function cobound_variable

  subroutine set_cobounds(c, given)        ! the variables get their values
    integer, intent(in) :: c
    type(cobound_t), intent(in) :: given
    integer :: k
    do k = 1, cobs(c)%n
      if (cobs(c)%lows(k) /= 0) call set_cobound(cobs(c)%lows(k), given%lown(k), given%low(k))
      if (cobs(c)%highs(k) /= 0) call set_cobound(cobs(c)%highs(k), given%highn(k), given%high(k))
    end do
  end subroutine set_cobounds

  subroutine set_cobound(v, e, value)
    integer, intent(in) :: v, e, value     ! an expression or 0 and a constant
    if (e /= 0) then
      call gen_index(e)
    else
      call load_imm(EAX, value)
    end if
    if (sy(v)%store == S_BSS) then
      call store_int(EAX, static_op(SEG_BSS, sy(v)%addr))
    else
      call store_int(EAX, frame(sy(v)%addr))
    end if
  end subroutine set_cobound

  subroutine declare_coarray(s, given, init)
    integer, intent(in) :: s
    character(len=*), intent(in) :: given
    logical, intent(in) :: init
    character(len=NAMELEN) :: nm
    integer :: a, k, info, first, n
    integer(i8) :: bytes
    nm = sy(s)%name
    if (sy(s)%isresult) call fail("a function result cannot be a coarray: '" // trim(nm) // "'")
    if (sy(s)%pointer) call fail("the coarray '" // trim(nm) // "' cannot be a pointer")
    if (sy(s)%cls == C_PARAM) call fail("the constant '" // trim(nm) // "' cannot be a coarray")
    if (open_dimension .neqv. sy(s)%alloc) &
      call fail("[:] and the attribute allocatable belong together: '" // trim(nm) // "'")
    if (sy(s)%poly .or. sy(s)%clen == -2 .or. sy(s)%deflen) &
      call fail("this type is not possible for the coarray '" // trim(nm) // "'")
    if (in_generic()) call fail("a coarray cannot be declared here: '" // trim(nm) // "'")
    if (.not. sy(s)%isdummy) then
      if (sc(curscope)%kind == SC_PROC .and. index(given, ' save ') == 0 .and. .not. init) &
        call fail("the coarray '" // trim(nm) // "' in a procedure needs the attribute save")
      if (sc(curscope)%kind == SC_BLOCK .or. types_closed) &
        call fail("a coarray cannot be declared here: '" // trim(nm) // "'")
    else if (sy(s)%alloc .or. sy(s)%optional .or. sy(s)%value /= 0) then
      call fail("the attributes of the coarray argument '" // trim(nm) // "' are not supported yet")
    end if
    if (sy(s)%ty == TY_DER) then
      if (td(sy(s)%kd)%has_word .or. td(sy(s)%kd)%has_final) &
        call fail("coarrays with allocatable, pointer or class components or finalization are not supported yet: '" // &
                  trim(nm) // "'")
    end if
    call keep_cobounds(s)
    n = sy(s)%rank
    if (n + given_cob%n > MAXRANK) call fail("there are too many dimensions in the coarray '" // trim(nm) // "'")
    a = new_symbol(trim(nm(1:NAMELEN-2)) // '[]', C_VAR)
    k = sy(a)%prevsym
    sy(a) = sy(s)
    sy(a)%prevsym = k
    sy(a)%name = trim(nm(1:NAMELEN-2)) // '[]'
    sy(a)%images = .true.
    sy(a)%rank = n + 1
    sy(a)%value = 0
    sy(a)%nextcomp = 0
    sy(s)%co = a
    if (sy(s)%isdummy) then                ! see coarray_arguments
      sy(a)%isdummy = .false.
      sy(a)%ashape = .false.
      sy(a)%intent = 0
      sy(a)%ival = -1
      call make_pointer(a)
      sy(a)%store = S_FRAME
      sy(a)%addr = temp(desc_bytes(a))
      sy(s)%target = .true.                ! its value can change at any time, and it must stay where it is
      return
    end if
    bytes = 0
    if (.not. sy(s)%alloc) bytes = esize(s) * int(total_size(s), kind=i8)
    first = -1
    if (sy(s)%alloc) then
      if (needs_init(sy(s)%ty, sy(s)%kd)) then
        call data_align(8)
        first = ndata
        call emit_default(sy(s)%kd)
      end if
    else if (sy(s)%store == S_DATA) then
      first = sy(s)%addr
    end if
    call data_align(8)
    info = ndata
    call data_long(co_bytes)
    call data_long(bytes)
    call data_long(int(n, kind=i8))
    call data_long(int(esize(s), kind=i8))
    call data_long(merge(1_i8, 0_i8, first >= 0))
    do k = 1, n
      call data_long(int(sy(s)%lb(k), kind=i8))
      call data_long(int(sy(s)%ext(k), kind=i8))
    end do
    call data_long(int(len_trim(nm), kind=i8))
    do k = 1, 64                           ! for messages
      call data_byte(merge(nm(min(k, len(nm)):min(k, len(nm))), ' ', k <= len_trim(nm)))
    end do
    co_bytes = co_bytes + (bytes + 63) / 64 * 64
    sy(a)%initial = first
    sy(a)%comp = s
    sy(s)%coalloc = sy(s)%alloc
    sy(s)%alloc = .false.
    sy(a)%alloc = .false.
    call make_pointer(s)
    call make_pointer(a)
    sy(a)%ival = info
    if (sy(s)%coalloc) then                ! the data words are there, but without the bounds
      co_heap = .true.
      sy(a)%coalloc = .true.
      sy(a)%ival = -1
      sy(a)%lval = info
      return
    end if
    if (co_last == 0) then
      co_first = a
    else
      sy(co_last)%nextcomp = a
    end if
    co_last = a
  end subroutine declare_coarray

  ! at the start of a procedure: the descriptors of all parts of the coarrays among the arguments
  subroutine coarray_arguments(p)
    integer, intent(in) :: p
    integer :: i, s, d, at, n
    type(opnd) :: o
    type(nest_t) :: c
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      if (sy(s)%co == 0) cycle
      if (sy(s)%cob /= 0) call set_cobounds(sy(s)%cob, cobs(sy(s)%cob))
      co_quiet = .true.
      n = whole_node(s)
      if (sy(s)%rank == 0) then
        d = temp(desc_size(0))
        call gen_addr(n, o)
        call lea(EAX, o)
        call store_word(EAX, frame(d))
      else
        d = arr_desc(n, c, .false.)
      end if
      co_quiet = .false.
      call data_align(8)
      at = ndata
      call data_int(sy(s)%rank)
      call push_op(static_op(SEG_DATA, at))
      call push_op(frame(d))
      call push_op(frame(sy(sy(s)%co)%addr))
      call calllab(co_label('co_argument'))
      call drop_arguments(3 * WORD)
    end do
  end subroutine coarray_arguments

  ! allocate (t(n)[*] [, source=scalar]); ip is behind the name. All images do it together
  subroutine allocate_coarray(s, n, src)
    integer, intent(in) :: s, n, src
    integer :: t, d, at, a
    call only_outside('allocate')
    a = sy(s)%co
    t = temp(max(1, sy(s)%rank) * 16)
    if (sy(s)%rank > 0) then
      if (.not. is_op('(')) call fail("the shape of '" // trim(sy(s)%name) // "' is missing")
      call expect('(')
      do d = 1, sy(s)%rank
        call gen_index(int_expr())
        if (accept(':')) then
          call store_word(EAX, frame(t + 16 * (d - 1)))
          call gen_index(int_expr())
        else
          call push(EAX)
          call store_const_word(frame(t + 16 * (d - 1)), 1)
          call pop(EAX)
        end if
        call store_word(EAX, frame(t + 16 * (d - 1) + 8))
        if (d < sy(s)%rank) call expect(',')
      end do
      call expect(')')
    end if
    if (.not. is_op('[')) call fail("[*] is missing for the coarray '" // trim(sy(s)%name) // "'")
    call image_dimension()
    if (open_dimension) call fail("[*] is expected for the coarray '" // trim(sy(s)%name) // "'")
    if (sy(s)%cob == 0) then
      if (given_cob%n > 1 .or. given_cob%low(1) /= 1 .or. given_cob%lown(1) /= 0) &
        call fail("only [*] is possible for '" // trim(sy(s)%name) // "', because it is declared with [:]")
    else
      if (given_cob%n /= cobs(sy(s)%cob)%n) call fail("wrong number of image dimensions for '" // trim(sy(s)%name) // "'")
      call set_cobounds(sy(s)%cob, given_cob)
    end if
    call data_align(8)
    at = ndata
    call data_int(check_line)
    call push_op(static_op(SEG_DATA, at))
    call push_op(frame(t))
    call load_imm(EAX, 1)                  ! the length of the strings
    call push(EAX)
    call push_op(static_op(SEG_DATA, merge(sy(a)%initial, int(sy(a)%lval), sy(a)%initial >= 0)))
    call push_op(static_op(SEG_DATA, int(sy(a)%lval)))
    call push_op(static_op(SEG_BSS, sy(a)%addr))
    call push_op(static_op(SEG_BSS, sy(s)%addr))
    call calllab(co_label('co_allocate'))
    call drop_arguments(7 * WORD)
    co_quiet = .true.
    if (src /= 0) call assign(n, src)
    co_quiet = .false.
    call co_call('co_sync_all', 1, 0)
  end subroutine allocate_coarray

  subroutine deallocate_coarray(s)
    integer, intent(in) :: s
    integer :: at, a
    call only_outside('deallocate')
    a = sy(s)%co
    call data_align(8)
    at = ndata
    call data_int(check_line)
    call push_op(static_op(SEG_DATA, at))
    call push_op(static_op(SEG_DATA, int(sy(a)%lval)))
    call push_op(static_op(SEG_BSS, sy(a)%addr))
    call push_op(static_op(SEG_BSS, sy(s)%addr))
    call calllab(co_label('co_deallocate'))
    call drop_arguments(4 * WORD)
  end subroutine deallocate_coarray

  subroutine only_outside(what)            ! a statement that waits for other images
    character(len=*), intent(in) :: what
    if (in_pure()) call fail("'" // what // "' is not possible for a coarray in a pure procedure")
    if (conc_depth > 0) call fail("'" // what // "' is not possible for a coarray inside do concurrent")
    if (critical_line > 0) call fail("'" // what // "' is not possible for a coarray inside critical")
  end subroutine only_outside

  subroutine make_pointer(s)
    integer, intent(in) :: s
    sy(s)%pointer = .true.
    sy(s)%deferred = sy(s)%rank > 0
    sy(s)%constshape = .false.
    sy(s)%keep = .true.
    sy(s)%lb = 1
    sy(s)%ext = 0
    sy(s)%lbn = 0
    sy(s)%ubn = 0
    sy(s)%store = S_BSS
    sy(s)%addr = bss_alloc(desc_bytes(s))
    sy(s)%defined = .true.
  end subroutine make_pointer

  subroutine data_long(v)
    integer(i8), intent(in) :: v
    integer :: w(2)
    w = transfer(v, w)
    call data_int(w(1))
    call data_int(w(2))
  end subroutine data_long

  integer function co_label(name)          ! a procedure of lib/f_coarray.f90
    character(len=*), intent(in) :: name
    co_label = pr(sy(find_in(name, co_scope))%proc)%label
  end function co_label

  type(opnd) function static_op(seg, at)
    integer, intent(in) :: seg, at
    type(opnd) :: o
    o%seg = seg
    o%disp = at
    static_op = o
  end function static_op

  subroutine start_images()                ! the first thing that the main program does
    integer :: a, at, names, n, k
    character(len=256) :: file
    call data_align(8)
    names = ndata                          ! of the source files, for messages
    n = 0
    do
      file = source_name((n + 1) * LINEBASE)
      if (file == ' ') exit
      file = file(max(index(file, '/', back=.true.), index(file, achar(92), back=.true.))+1:)
      do k = 1, 40
        call data_byte(file(k:k))
      end do
      n = n + 1
      if (n == 500) exit
    end do
    call data_align(8)
    at = ndata
    call data_long(co_bytes)
    call data_int(opt_images)
    call data_int(0)
    call data_int(n)
    call data_int(merge(1, 0, opt_check))
    call data_int(merge(1, 0, co_heap))
    if (opt_check) co_note = co_label('co_access')
    call push_op(static_op(SEG_DATA, at + 24))
    call push_op(static_op(SEG_DATA, at + 20))
    call push_op(static_op(SEG_DATA, at + 16))
    call load_imm(EAX, 40)                 ! the length of the strings
    call push(EAX)
    call push_op(static_op(SEG_DATA, names))
    call push_op(static_op(SEG_DATA, at + 8))
    call push_op(static_op(SEG_DATA, at))
    call calllab(co_label('co_start'))
    call drop_arguments(7 * WORD)
    a = co_first
    do while (a /= 0)
      call push_op(static_op(SEG_DATA, merge(sy(a)%initial, sy(a)%ival, sy(a)%initial >= 0)))
      call push_op(static_op(SEG_DATA, sy(a)%ival))
      call push_op(static_op(SEG_BSS, sy(a)%addr))
      call push_op(static_op(SEG_BSS, sy(sy(a)%comp)%addr))
      call calllab(co_label('co_declare'))
      call drop_arguments(4 * WORD)
      a = sy(a)%nextcomp
    end do
    call push_op(static_op(SEG_DATA, at + 12))
    call calllab(co_label('co_sync_all'))  ! line 0: the start
    call drop_arguments(WORD)
  end subroutine start_images

  subroutine co_call(name, n, a)           ! call name(a, line) or call name(line) or call name()
    character(len=*), intent(in) :: name
    integer, intent(in) :: n, a            ! number of arguments; 0 or the first one
    integer :: args(MAXARG), s, first
    character(len=NAMELEN) :: kws(MAXARG)
    s = find_in(name, co_scope)
    kws = ' '
    args = 0
    if (a /= 0) args(1) = a
    if (n > 0) args(n) = mk_int(check_line)
    call bind_args(sy(s)%proc, args, kws, n, first)
    call gen_call(s, first, 0)
  end subroutine co_call

  recursive subroutine sync_stmt()         ! ip is behind sync
    character(len=NAMELEN) :: what
    integer :: a
    what = get_name()
    if (in_pure()) call fail("'sync' is not possible in a pure procedure")
    if (conc_depth > 0) call fail("'sync' is not possible inside do concurrent")
    if (critical_line > 0) call fail("'sync' is not possible inside critical")
    select case (what)
    case ('all', 'memory')
      if (accept('(')) then
        if (.not. accept(')')) call fail("'stat=' and 'errmsg=' are not supported here yet")
      end if
      if (what == 'all') then
        call co_call('co_sync_all', 1, 0)
      else
        call co_call('co_sync_memory', 0, 0)
      end if
    case ('images')
      call expect('(')
      if (accept('*')) then
        a = mk_int(0)
      else
        a = expr()
        if (nd(a)%ty /= TY_INT .or. nd(a)%rank > 1) &
          call fail('the number of an image or an integer array of rank 1 is expected')
        if (nd(a)%kd /= 4) a = convert(a, TY_INT, 4)
      end if
      if (is_op(',')) call fail("'stat=' and 'errmsg=' are not supported here yet")
      call expect(')')
      if (nd(a)%rank > 0) then
        call co_call('co_sync_set', 2, a)
      else
        call co_call('co_sync_one', 2, a)
      end if
    case default
      call fail("sync all, sync images or sync memory expected")
    end select
  end subroutine sync_stmt

  recursive subroutine event_stmt()        ! event post (ev[k]), event wait (ev [, until_count=n]); ip is behind event
    character(len=NAMELEN) :: what, kws(MAXARG)
    integer :: args(MAXARG), s, first, n
    what = get_name()
    if (in_pure()) call fail("'event " // trim(what) // "' is not possible in a pure procedure")
    if (conc_depth > 0) call fail("'event " // trim(what) // "' is not possible inside do concurrent")
    if (critical_line > 0) call fail("'event " // trim(what) // "' is not possible inside critical")
    call expect('(')
    args = 0
    kws = ' '
    args(1) = expr()
    if (.not. is_event(nd(args(1))%ty, nd(args(1))%kd) .or. nd(args(1))%rank > 0) &
      call fail('a scalar variable of event_type is expected')
    n = 1
    if (what == 'wait') then
      if (sy(nd(args(1))%sym)%images) call fail("'event wait' is only possible for an event of this image")
      n = 3
      args(2) = mk_int(1)
      if (is_op(',') .and. tk_text(ip+1) == 'until_count') then
        ip = ip + 2
        call expect('=')
        args(2) = expr()
        if (nd(args(2))%ty /= TY_INT .or. nd(args(2))%rank > 0) call fail('a scalar integer is expected')
        if (nd(args(2))%kd /= 4) args(2) = convert(args(2), TY_INT, 4)
      end if
      args(3) = mk_int(check_line)
    end if
    if (is_op(',')) call fail("'stat=' and 'errmsg=' are not supported here yet")
    call expect(')')
    s = find_in('co_' // trim(what), co_scope)
    in_event = .true.
    call bind_args(sy(s)%proc, args, kws, n, first)
    in_event = .false.
    call gen_call(s, first, 0)
  end subroutine event_stmt

  recursive subroutine critical_stmt(name, line)           ! critical ... end critical: one image after the other
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: outside
    ip = ip + 1
    if (accept('(')) then
      if (.not. accept(')')) call fail("'stat=' and 'errmsg=' are not supported here yet")
    end if
    call expect_eos()
    if (in_pure()) call fail("'critical' is not possible in a pure procedure")
    if (conc_depth > 0) call fail("'critical' is not possible inside do concurrent")
    if (critical_line > 0) call fail("there is a 'critical' construct around this one")
    call co_call('co_enter', 1, 0)
    critical_line = line
    outside = first_loop
    first_loop = nloop + 1                 ! exit and cycle cannot leave it
    call block()
    first_loop = outside
    critical_line = 0
    call set_line(tk_line(ip))
    call co_call('co_leave', 0, 0)
    call end_construct('critical', name, line)
  end subroutine critical_stmt

  subroutine check_lengths(s, isparam)     ! the length parameters of the variable s
    integer, intent(in) :: s
    logical, intent(in) :: isparam
    integer :: n
    if (.not. td(sy(s)%kd)%creates) return
    if (isparam) call fail("constants of types with length parameters are not supported: '" // trim(sy(s)%name) // "'")
    if (sy(s)%poly .and. sy(s)%isdummy .and. sy(s)%intent == 2 .and. .not. (sy(s)%alloc .or. sy(s)%pointer)) &
      call fail("class(...), intent(out) is not supported for types with length parameters; use intent(inout): '" // &
                trim(sy(s)%name) // "'")
    n = sy(s)%lens
    do while (n /= 0)
      if (nd(n)%op == N_ABSENT .and. .not. (sy(s)%isdummy .or. sy(s)%value > 0)) &
        call fail("* as a length parameter is only possible for arguments: '" // trim(sy(s)%name) // "'")
      if (nd(n)%op == N_NULL .and. .not. (sy(s)%alloc .or. sy(s)%pointer)) &
        call fail("(:) as a length parameter needs the attribute allocatable or pointer: '" // trim(sy(s)%name) // "'")
      if (nd(n)%op /= N_ABSENT .and. nd(n)%op /= N_NULL .and. nd(n)%op /= N_ICON .and. &
          (.not. dynamic_scope() .or. sy(s)%keep)) &
        call fail("the length parameters of '" // trim(sy(s)%name) // "' must be constant here")
      n = nd(n)%next
    end do
  end subroutine check_lengths

  subroutine hide_argument(s)              ! s has the attribute value and becomes a local variable
    integer, intent(in) :: s
    integer :: p, i, h
    call more_symbols()
    nsym = nsym + 1
    h = nsym
    sy(h) = sy(s)
    sy(h)%intent = 1
    sy(h)%target = .false.
    sy(h)%value = -1
    sy(s)%prevsym = h                      ! find_in finds s first
    sy(s)%value = h
    sy(s)%isdummy = .false.
    sy(s)%defined = .true.
    sy(s)%store = 0
    p = sc(curscope)%proc
    do i = 1, pr(p)%nargs
      if (pr(p)%arg(i) == s) pr(p)%arg(i) = h
    end do
  end subroutine hide_argument

  logical function dynamic_scope()         ! do variables of this scope come and go?
    dynamic_scope = sc(curscope)%kind == SC_PROC .or. sc(curscope)%kind == SC_BLOCK
  end function dynamic_scope

  logical function needs_template(s)       ! static object with default values
    integer, intent(in) :: s
    needs_template = .false.
    if (sy(s)%ty == TY_DER .and. .not. has_desc(s)) needs_template = td(sy(s)%kd)%has_init
  end function needs_template

  integer function total_size(s)
    integer, intent(in) :: s
    integer :: d
    real(dp) :: r
    total_size = 1
    r = esize(s)
    do d = 1, sy(s)%rank
      r = r * sy(s)%ext(d)
      if (r > merge(2.13e9_dp, 1.0e9_dp, x64)) call fail("array '" // trim(sy(s)%name) // "' is too large" // &
                                                        merge('; use allocatable', '                 ', x64))
      total_size = total_size * sy(s)%ext(d)
    end do
  end function total_size

  recursive subroutine array_spec(t)                 ! ip is behind '('
    type(symbol), intent(out) :: t
    real(dp) :: r
    integer :: d, a, b, ndef
    ndef = 0
    do
      b = 0
      if (t%rank == MAXRANK) call fail('too many dimensions')
      t%rank = t%rank + 1
      d = t%rank
      if (t%assumed_size) call fail('* must be the last dimension')
      if (is_op(':')) then
        ip = ip + 1
        t%deferred = .true.
        t%constshape = .false.
        ndef = ndef + 1
        if (accept(')')) exit
        call expect(',')
        cycle
      end if
      a = 0
      if (.not. is_op('*')) then
        b = expr()
        if (accept(':')) then
          a = b
          if (.not. is_op('*')) then
            if (is_op(',') .or. is_op(')')) then
              b = 0
            else
              b = expr()
            end if
          end if
        end if
      end if
      a = shorten(folded(a))
      b = shorten(folded(b))
      if (a /= 0) then
        call need_scalar(a)
        if (nd(a)%ty /= TY_INT) call fail('array bound must be an integer')
        if (nd(a)%op == N_ICON .and. nd(a)%kd == 4) then
          t%lb(d) = nd(a)%ival
        else
          t%lbn(d) = a
          t%constshape = .false.
        end if
      end if
      if (accept('*')) then
        t%assumed_size = .true.
        t%ext(d) = 0
      else if (b == 0) then                ! lower:
        t%deferred = .true.
        t%constshape = .false.
        ndef = ndef + 1
      else
        call need_scalar(b)
        if (nd(b)%ty /= TY_INT) call fail('array bound must be an integer')
        t%ubn(d) = b
        if (nd(b)%op == N_ICON .and. nd(b)%lval - t%lb(d) < 2147483647_i8) then
          t%ext(d) = int(max(0_i8, nd(b)%lval - t%lb(d) + 1))
        else
          t%constshape = .false.
        end if
      end if
      if (accept(')')) exit
      call expect(',')
    end do
    if (ndef /= 0 .and. ndef /= t%rank) call fail('(:) must be used for all dimensions or none')
    if (t%constshape) t%ubn = 0
    if (t%constshape) then                 ! the address of the element 0 must have 32 bits
      r = 0
      do d = t%rank, 1, -1
        r = r * t%ext(d) + abs(real(t%lb(d), kind=dp))
      end do
      if (r > 2.5e8_dp) call fail('constant lower bounds that are so far away from 0 are not possible')
    end if
  end subroutine array_spec

  subroutine init_scalar(s, n0)
    integer, intent(in) :: s, n0
    integer :: n
    n = convert(n0, sy(s)%ty, sy(s)%kd)
    if (sy(s)%cls == C_PARAM .and. sy(s)%ty /= TY_CHR .and. .not. by_address(sy(s)%ty)) then
      sy(s)%ival = nd(n)%ival
      sy(s)%lval = nd(n)%lval
      sy(s)%rval = nd(n)%rval
      return
    end if
    if (sy(s)%clen < 0) sy(s)%clen = nd(n)%clen
    if (sy(s)%ty /= TY_CHR) call data_align(WORD)
    sy(s)%store = S_DATA
    sy(s)%addr = ndata
    sy(s)%ival = ndata
    call emit_value(s, n)
  end subroutine init_scalar

  ! initial values: constructor (with implied do), reshape(constructor, shape) or one scalar
  subroutine init_array(s)
    integer, intent(in) :: s
    integer :: n, k, total, count, first, last, ty, kd, clen, next, start
    logical :: old, shaped, single
    start = ip
    shaped = is_name('reshape') .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '('
    if (shaped) then
      k = match_paren(ip + 1) + 1
      ip = ip + 2
    end if
    old = is_op('(') .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '/'
    single = is_op('[') .or. old
    if (single .and. .not. shaped) k = match_paren(ip) + 1
    if (single) single = (tk_type(k) == T_EOS .or. tk_type(k) == T_OP .and. tk_text(k) == ',')
    if (.not. single) then
      ip = start                           ! not a single constructor
      call init_whole(s)
      return
    end if
    ty = TY_NONE
    clen = -1
    ip = ip + 1
    if (old) ip = ip + 1
    if (is_type_name()) then               ! [type :: ...]
      k = ip + 1
      if (tk_type(k) == T_OP .and. tk_text(k) == '(') k = match_paren(k) + 1
      if (tk_type(k) == T_OP .and. tk_text(k) == '::') then
        call type_spec(ty, kd, clen)
        if (ty == TY_CHR .and. clen < 0) call fail('the length must be constant in an array constructor')
        call expect('::')
      end if
    else if (derived_prefix(k)) then
      ty = TY_DER
      kd = k
    end if
    count = 0
    first = 0
    last = 0
    if (.not. (ty /= TY_NONE .and. (is_op(']') .or. is_op('/')))) call const_items(0, first, last, count)
    n = first
    if (ty == TY_NONE .and. count > 0) then
      ty = nd(first)%ty
      kd = nd(first)%kd
      clen = nd(first)%clen
      do while (n /= 0)
        if (nd(n)%ty /= ty .or. nd(n)%kd /= kd) &
          call fail('elements of an array constructor differ in type; use [type :: ...]')
        if (ty == TY_CHR .and. nd(n)%clen /= clen) &
          call fail('strings of an array constructor differ in length; use [character(len=n) :: ...]')
        n = nd(n)%next
      end do
    else if (ty == TY_DER) then
      do while (n /= 0)
        if (nd(n)%ty /= ty .or. nd(n)%kd /= kd) call fail('type mismatch in the array constructor')
        n = nd(n)%next
      end do
    else if (ty /= TY_NONE) then           ! the values get this type first
      first = 0
      do while (n /= 0)
        next = nd(n)%next
        if (ty == TY_CHR .neqv. nd(n)%ty == TY_CHR) call fail('type mismatch in the array constructor')
        if (ty == TY_CHR) then
          n = resized(n, clen)
        else
          n = convert(n, ty, kd)
        end if
        if (first == 0) then
          first = n
        else
          nd(last)%next = n
        end if
        last = n
        nd(n)%next = 0
        n = next
      end do
    end if
    if (sy(s)%clen < 0 .and. ty == TY_CHR) sy(s)%clen = clen
    if (old) call expect('/')
    if (old) call expect(')')
    if (.not. old) call expect(']')
    if (shaped) then
      call expect(',')
      if (is_name('shape') .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=') ip = ip + 2
      n = folded(expr())
      if (.not. is_op(')')) then           ! pad, order
        ip = start
        call init_whole(s)
        return
      end if
      call expect(')')
      if (nd(n)%rank /= 1 .or. nd(n)%ty /= TY_INT .or. .not. is_constant(n)) call fail('the shape must be constant')
      call fit_shape(s, sy(nd(n)%sym)%ext(1), [(nd(narrow(constant_at(nd(n)%sym, k - 1)))%ival, k = 1, &
                      min(MAXRANK, sy(nd(n)%sym)%ext(1)))])
      if (count < total_size(s)) call fail('not enough values for this shape')
    else
      if (sy(s)%rank /= 1) call fail('an array constructor has rank 1; use reshape')
      if (sy(s)%assumed_size) sy(s)%ext(1) = count
      if (count /= sy(s)%ext(1)) call fail('number of initial values does not match the array size')
    end if
    sy(s)%assumed_size = .false.
    total = total_size(s)
    if (sy(s)%ty == TY_CHR .and. sy(s)%cls == C_PARAM .and. total > 0) then
      if (in_place(first, total, sy(s)%clen)) then
        sy(s)%store = S_DATA
        sy(s)%addr = nd(first)%ival
        return
      end if
    end if
    call data_align(8)                     ! after all strings of the list
    sy(s)%store = S_DATA
    sy(s)%addr = ndata
    do k = 1, total
      call emit_value(s, first)
      first = nd(first)%next
    end do
  end subroutine init_array

  subroutine fit_shape(s, rank, ext)      ! ext must be the shape of the array s
    integer, intent(in) :: s, rank, ext(:)
    integer :: k
    if (rank /= sy(s)%rank) call fail('the shape does not fit the array')
    do k = 1, rank
      if (sy(s)%assumed_size .and. k == rank) sy(s)%ext(k) = max(0, ext(k))
      if (max(0, ext(k)) /= sy(s)%ext(k)) call fail('the shape does not fit the array')
    end do
    sy(s)%assumed_size = .false.
  end subroutine fit_shape

  subroutine init_whole(s)                 ! the value is any constant expression
    integer, intent(in) :: s
    integer :: n, m, k, total
    n = folded(expr())
    if (.not. is_constant(n) .or. nd(n)%op == N_NULL) call fail('initial value must be a constant expression')
    if (sy(s)%clen < 0 .and. nd(n)%ty == TY_CHR) sy(s)%clen = nd(n)%clen
    m = 0
    if (nd(n)%rank > 0) then
      m = nd(n)%sym
      call fit_shape(s, nd(n)%rank, sy(m)%ext(1:nd(n)%rank))
    end if
    if (sy(s)%assumed_size) call fail('the size of the constant is unknown')
    total = total_size(s)
    call data_align(8)
    sy(s)%store = S_DATA
    sy(s)%addr = ndata
    do k = 0, total - 1
      if (m /= 0) n = value_at(m, k)
      call emit_value(s, n)
    end do
  end subroutine init_whole

  logical function typed_strings()         ! [character(len=...) :: ...]
    typed_strings = tk_type(ip) == T_OP .and. (tk_text(ip+1) == 'character' .or. &
                    (tk_text(ip) == '(' .and. tk_text(ip+2) == 'character'))
  end function typed_strings

  ! do the strings of a list already lie one after the other in the data section?
  logical function in_place(first, total, length)
    integer, intent(in) :: first, total, length
    integer :: n, k
    in_place = .false.
    n = first
    do k = 0, total - 1
      if (nd(n)%op /= N_SCON .or. nd(n)%clen /= length) return
      if (nd(n)%ival /= nd(first)%ival + k * length) return
      n = nd(n)%next
    end do
    in_place = .true.
  end function in_place

  ! constant values with implied do loops, which are expanded here by reading the text again
  recursive subroutine const_items(stopat, first, last, count)
    integer, intent(in) :: stopat
    integer, intent(inout) :: first, last, count   ! linked list of constants
    integer :: n, close, comma, start, v, a, b, c, i
    do
      call reserve()
      comma = 0
      if (is_op('(')) then
        close = match_paren(ip)
        comma = implied_do(ip, close)
      end if
      if (comma /= 0) then
        start = ip + 1
        ip = comma + 1
        if (lookup(tk_text(ip)) == 0) call fail("'" // trim(tk_text(ip)) // "' is not declared")
        call check_nested(tk_text(ip))
        ip = comma + 3
        a = const_int('implied-do bound')
        call expect(',')
        b = const_int('implied-do bound')
        c = 1
        if (accept(',')) c = const_int('implied-do step')
        if (c == 0) call fail('do step is zero')
        call more_symbols()
        if (nalias == MAXALIAS) call fail('implied-do loops nested too deeply')
        nsym = nsym + 1
        v = nsym
        sy(v)%name = '(implied do)'
        sy(v)%scope = curscope
        sy(v)%cls = C_PARAM
        sy(v)%ty = TY_INT
        sy(v)%kd = sy(lookup(tk_text(comma + 1)))%kd
        nalias = nalias + 1
        al_name(nalias) = tk_text(comma + 1)
        al_sym(nalias) = v
        do i = a, b, c
          sy(v)%ival = i
          sy(v)%lval = i
          ip = start
          call const_items(comma, first, last, count)
        end do
        nalias = nalias - 1
        ip = close + 1
      else
        n = folded(expr())
        if (nd(n)%rank > 0) then            ! all elements of a named constant
          if (.not. is_constant(n)) call fail('initial value must be a constant expression')
          v = nd(n)%sym
          do i = 0, total_size(v) - 1
            n = value_at(v, i)
            if (last == 0) then
              first = n
            else
              nd(last)%next = n
            end if
            last = n
            count = count + 1
          end do
          if (ip == stopat) exit
          if (.not. accept(',')) exit
          cycle
        end if
        if (.not. is_constant(n)) call fail('initial value must be a constant expression')
        if (last == 0) then
          first = n
        else
          nd(last)%next = n
        end if
        last = n
        count = count + 1
      end if
      if (ip == stopat) exit
      if (.not. accept(',')) exit
    end do
    if (stopat /= 0 .and. ip /= stopat) call fail("',' expected" // found())
  end subroutine const_items

  ! ================================================================ executable statements
  ! keyword that ends a block, with "end if" and "endif" normalised; blank otherwise
  function block_end() result(r)
    character(len=NAMELEN) :: r
    r = ' '
    if (tk_type(ip) == T_EOF) then
      r = 'eof'
      return
    end if
    if (tk_type(ip) /= T_NAME) return
    if (is_assignment()) return
    r = tk_text(ip)
    if (((r == 'type' .or. r == 'class') .and. tk_text(ip+1) == 'is' .and. tk_text(ip+2) == '(') .or. &
        (r == 'class' .and. tk_text(ip+1) == 'default')) then
      r = 'typeguard'
      return
    end if
    if ((r == 'end' .or. r == 'else') .and. tk_type(ip+1) == T_NAME) then
      if (r == 'end' .or. tk_text(ip+1) == 'if' .or. tk_text(ip+1) == 'where') r = trim(r) // tk_text(ip+1)
    end if
    select case (r)
    case ('end', 'else', 'elseif', 'elsewhere', 'case', 'contains')
      return
    end select
    if (r(1:3) == 'end' .and. r /= 'endfile') return
    r = ' '
  end function block_end

  recursive subroutine block()
    do while (block_end() == ' ')
      call statement()
    end do
  end subroutine block

  ! consumes "end what [name]" where what is if, do or select
  subroutine end_construct(what, name, line)
    character(len=*), intent(in) :: what, name
    integer, intent(in) :: line
    if (block_end() /= 'end' // what) then
      call note_at(line, 'construct starts here')
      call fail("'end " // what // "' expected" // found())
    end if
    if (tk_text(ip) == 'end') ip = ip + 1
    ip = ip + 1
    if (tk_type(ip) == T_NAME) then
      if (tk_text(ip) /= name) call fail('construct name does not match')
      ip = ip + 1
    else if (name /= ' ') then
      call fail("construct name '" // trim(name) // "' expected")
    end if
    call expect_eos()
  end subroutine end_construct

  recursive subroutine statement()
    integer :: save_top, save_nodes, line
    character(len=NAMELEN) :: name
    call check_reals()
    call reserve()
    if (inline_depth == 0) spent = 0
    save_top = ftop
    save_nodes = nnode
    line = tk_line(ip)
    call set_line(line)
    if (tk_type(ip) == T_INT) call fail('statement labels are not supported')
    name = ' '
    if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == ':') then
      name = get_name()
      ip = ip + 1
      if (.not. (is_name('do') .or. is_name('if') .or. is_name('select') .or. is_name('selectcase') .or. &
                is_name('block') .or. is_name('associate') .or. is_name('where') .or. is_name('forall') .or. &
                is_name('critical'))) &
        call fail('only do, if, select case, block, associate, critical, where and forall can be named')
    end if
    call note_statement()
    in_loop = (in_loop .and. inline_depth > 0) .or. any(loops(1:nloop)%kind == C_LOOP) .or. any(loops(1:nloop)%kind == C_CONC)
    if (is_assignment()) then
      plain_assignment = .true.
      call assignment()
      call expect_eos()
    else if (is_name('if')) then
      call if_stmt(name, line)
    else if (is_name('where') .and. tk_text(ip+1) == '(') then
      call where_stmt(name, line, 0)
      if (tk_type(ip-1) /= T_EOS) call expect_eos()
    else if (is_name('forall') .and. tk_text(ip+1) == '(') then
      call forall_stmt(name, line)
      if (tk_type(ip-1) /= T_EOS) call expect_eos()
    else if (is_name('do') .or. is_name('dowhile')) then
      call do_stmt(name, line)
    else if (is_name('block') .and. tk_type(ip+1) == T_EOS) then
      call block_stmt(name, line)
    else if (is_name('critical') .and. co_scope /= 0) then
      call critical_stmt(name, line)
    else if (is_name('associate') .and. tk_text(ip+1) == '(') then
      call associate_stmt(name, line)
    else if (is_name('select') .or. is_name('selectcase')) then
      call select_stmt(name, line)
    else
      call action()
      call expect_eos()
    end if
    plain_assignment = .false.
    ftop = save_top
    nnode = save_nodes                     ! expressions are not needed any more
  end subroutine statement

  ! statements that may follow a one-line if
  recursive subroutine action()
    character(len=NAMELEN) :: nm
    integer :: s, a, i
    logical :: through
    integer :: noargs(MAXARG)
    character(len=12), parameter :: later(2) = [character(len=12) :: 'data', 'format']
    if (is_assignment()) then
      call assignment()
      return
    end if
    if (has_operator('=>')) then
      call pointer_stmt()
      return
    end if
    if (tk_type(ip) /= T_NAME) call fail('statement expected' // found())
    if ((is_name('where') .or. is_name('forall')) .and. tk_text(ip+1) == '(') then
      a = match_paren(ip + 1) + 1          ! only the one-line form can follow if (...)
      if (tk_type(a) == T_EOS) call fail('this statement cannot follow a one-line if')
      if (is_name('where')) then
        call where_stmt(' ', tk_line(ip), 0)
      else
        call forall_stmt(' ', tk_line(ip))
      end if
      return
    end if
    if (is_type_name()) call fail('declarations must come before executable statements')
    nm = get_name()
    select case (nm)
    case ('print')
      in_transfer = .true.
      call print_stmt()
      in_transfer = .false.
    case ('write', 'read')
      in_transfer = .true.
      call transfer_stmt(nm == 'read')
      in_transfer = .false.
    case ('sync')
      if (co_scope == 0) call fail('sync all, sync images or sync memory expected')
      call sync_stmt()
    case ('event')
      if (co_scope == 0 .or. .not. (is_name('post') .or. is_name('wait'))) call fail('event post or event wait expected')
      call event_stmt()
    case ('open', 'close', 'inquire', 'rewind', 'backspace', 'endfile', 'flush')
      call file_stmt(nm)
    case ('call')
      nm = get_name()
      through = is_op('%')
      if (is_op('(')) through = tk_type(match_paren(ip)+1) == T_OP
      if (through) then
        ip = ip - 1                        ! call object%procedure(...)
        call object_call()
        return
      else
        s = lookup(nm)
      end if
      if (s == 0) then
        if (nm == 'move_alloc') then
          call move_alloc_call()
          return
        end if
        if (nm == 'get_command_argument') then
          call command_argument_call()
          return
        end if
        if (is_intrinsic(nm) .and. nm /= 'cpu_time') call fail("'" // trim(nm) // "' is a function")
        if (nm == 'get_environment_variable' .or. nm == 'execute_command_line') &
          call fail("'" // trim(nm) // "' is not supported yet")
        if (nm /= 'cpu_time') call fail("subroutine '" // trim(nm) // "' is not known")
        call cpu_time_call()
        return
      end if
      if (sy(s)%cls == C_CFUN) then
        i = sy(s)%ival                     ! not by reference, the table may move
        call c_subroutine(i, nm)
        return
      end if
      if (generic_of(s) /= 0) then
        if (for_dos .and. nm == 'date_and_time' .and. s == library_symbol(nm)) &
          call fail("'date_and_time' is not available in programs for DOS yet")
        if (co_scope /= 0 .and. nm(1:3) == 'co_') then
          if (s == library_symbol(nm)) then
            if (critical_line > 0) call fail("'" // trim(nm) // "' is not possible inside critical")
            call co_call('co_at', 1, 0)    ! the line, for messages
          end if
        end if
        call generic_call(nm)
        return
      end if
      if (sy(s)%cls /= C_PROC .and. sy(s)%proc <= 0) call fail("'" // trim(nm) // "' is not a subroutine")
      call check_simple_use(s)
      if (pr(sy(s)%proc)%result /= 0) call fail("'" // trim(nm) // "' is a function")
      if (pr(sy(s)%proc)%abstract .and. .not. is_indirect(s)) call fail("'" // trim(nm) // "' is only an interface")
      if (is_op('(')) then
        i = sy(s)%proc                     ! not by reference, the table may move
        a = actual_args(i)
      else
        noargs = 0
        call link_arguments(sy(s)%proc, noargs, a)
      end if
      call perform_call(s, a)
    case ('allocate')
      call allocate_stmt()
    case ('deallocate')
      call deallocate_stmt()
    case ('nullify')
      call nullify_stmt()
    case ('exit', 'cycle')
      if (tk_type(ip) == T_NAME) then
        do a = nloop, first_loop, -1
          if (loops(a)%name == tk_text(ip)) exit
        end do
        if (a < first_loop) call fail("no enclosing construct named '" // trim(tk_text(ip)) // "'")
        if (nm == 'cycle' .and. loops(a)%kind /= C_LOOP .and. loops(a)%kind /= C_CONC) &
          call fail("'" // trim(tk_text(ip)) // "' is not a loop")
        ip = ip + 1
      else
        do a = nloop, first_loop, -1
          if (loops(a)%kind == C_LOOP .or. loops(a)%kind == C_CONC) exit
        end do
        if (a < first_loop) call fail("'" // trim(nm) // "' outside a loop")
      end if
      do i = a, nloop
        if (loops(i)%kind /= C_CONC .or. (i == a .and. nm == 'cycle')) cycle
        call fail("'" // trim(nm) // "' cannot leave a do concurrent construct")
      end do
      call leave_blocks(a)
      if (nm == 'exit') then
        call jmp(loops(a)%exit)
      else
        call jmp(loops(a)%cycle)
      end if
    case ('return')
      if (sc(owner(curscope))%kind == SC_MAIN .and. inline_depth == 0) &
        call fail("'return' is not allowed in the main program")
      if (conc_depth > 0) call fail("'return' cannot leave a do concurrent construct")
      if (critical_line > 0 .and. inline_depth == 0) call fail("'return' cannot leave a critical construct")
      call note_return()
      if (vec_kind > 0 .and. mask_slot /= 0) then
        call vload(vec_kind, frame(mask_slot))
        if (gone) then
          call vload(vec_kind, frame(gone_slot))
          call vmask(.false.)
        end if
        call vstore(vec_kind, frame(gone_slot))
        gone = .true.
        return
      end if
      call leave_blocks(first_loop)
      call jmp(retlabel)
      if (inline_depth > 0) then           ! the rest is not executed, see inline_body
        vec_kind = 0
        vec_loop = 0
      end if
    case ('stop')
      if (in_pure()) call fail("'stop' is not possible in a pure procedure; use error stop")
      call stop_stmt(.false.)
    case ('error')
      if (.not. accept_name('stop')) call fail("'error stop' expected")
      call stop_stmt(.true.)
    case ('errorstop')
      call stop_stmt(.true.)
    case ('continue')
      continue
    case ('goto', 'go')
      call fail("'go to' is not part of this language subset; use exit, cycle or if")
    case default
      do i = 1, size(later)
        if (nm == later(i)) call fail("'" // trim(nm) // "' is not supported yet")
      end do
      ip = ip - 1
      call fail("unknown statement '" // trim(nm) // "'")
    end select
  end subroutine action

  ! call c_f_pointer(cptr, fptr [, shape] [, lower]), c_f_procpointer(cptr, fptr), c_f_strpointer(cptr or array,
  ! fstrptr [, nchars]) of iso_c_binding; ip is behind the name
  subroutine c_subroutine(id, name)
    integer, intent(in) :: id
    character(len=*), intent(in) :: name
    integer :: args(MAXARG), a(MAXARG), na, k, i, l, s, t
    character(len=NAMELEN) :: kws(MAXARG)
    character(len=40) :: list
    if (id <= CF_SIZEOF) call fail("'" // trim(name) // "' is a function")
    list = 'cptr fptr shape lower'
    if (id == CF_PROCPOINTER) list = 'cptr fptr'
    if (id == CF_STRPOINTER) list = 'cstrptr fstrptr nchars'
    call parse_args(args, kws, na)
    a = 0
    do k = 1, na
      i = k
      if (kws(k) == 'cstrarray') kws(k) = 'cstrptr'
      if (kws(k) /= ' ') i = argument_number(list, kws(k))
      if (i == 0) call fail("'" // trim(kws(k)) // "' is not an argument of '" // trim(name) // "'")
      if (i > argument_number(trim(list) // ' $', '$') - 1) call fail("too many arguments for '" // trim(name) // "'")
      if (a(i) /= 0) call fail("argument '" // trim(kws(k)) // "' is given twice")
      a(i) = args(k)
    end do
    if (a(1) == 0 .or. a(2) == 0) call fail("too few arguments for '" // trim(name) // "'")
    t = c_ptr_type
    if (id == CF_PROCPOINTER) t = c_funptr_type
    l = a(1)
    if (.not. (nd(l)%ty == TY_DER .and. nd(l)%kd == t .and. nd(l)%rank == 0) .and. &
        .not. (id == CF_STRPOINTER .and. nd(l)%ty == TY_CHR .and. nd(l)%rank == 1)) &
      call fail("the first argument of '" // trim(name) // "' must be a scalar of type(" // trim(td(t)%name) // ')')
    l = a(2)
    if (id == CF_PROCPOINTER) then
      if (.not. is_proc_pointer(l)) call fail("the second argument of 'c_f_procpointer' must be a procedure pointer")
      nd(l)%op = N_VAR
      call check_associable(l)
      if (.not. pr(sy(nd(l)%sym)%proc)%bindc .and. .not. in_own_text()) &
        call fail('the interface of the procedure pointer needs bind(c)')
      call pointer_from_c(id, l, a)
      return
    end if
    call check_associable(l)
    s = nd(l)%sym
    if (sy(s)%poly) call fail("the second argument of '" // trim(name) // "' cannot be polymorphic")
    if (id == CF_STRPOINTER) then
      if (.not. sy(s)%deflen) call fail("'fstrptr' must be a pointer with the type character(len=:)")
      if (nd(a(1))%ty == TY_CHR) then
        if (.not. is_target(a(1)) .or. nd(a(1))%clen /= 1) &
          call fail("'cstrarray' must be an array of characters with the attribute target")
        if (a(3) == 0 .and. .not. sy(nd(a(1))%sym)%assumed_size) a(3) = size_node(a, 1)
      else if (a(3) == 0) then
        call fail("'nchars' is missing")
      end if
      if (a(3) /= 0) then
        call need_scalar(a(3))
        if (nd(a(3))%ty /= TY_INT) call fail("'nchars' must be an integer")
      end if
    else
      if (sy(s)%deflen) call fail("the character length of 'fptr' must be constant; see c_f_strpointer")
      if (nd(l)%rank > 0 .neqv. a(3) /= 0) &
        call fail("'shape' must be given for an array pointer, and only for it")
      do k = 3, 4
        if (a(k) == 0) cycle
        if (a(3) == 0) call fail("'lower' needs 'shape'")
        if (nd(a(k))%ty /= TY_INT .or. nd(a(k))%rank /= 1) &
          call fail("'" // trim(merge('shape', 'lower', k == 3)) // "' must be an integer array of rank 1")
        i = const_ext(a(k), 1)
        if (i >= 0 .and. i /= nd(l)%rank) call fail('the number of extents differs from the rank of the pointer')
      end do
    end if
    call pointer_from_c(id, l, a)
  end subroutine c_subroutine

  ! call object%name(...): type-bound procedure or procedure pointer
  recursive subroutine object_call()
    integer :: s, n, p, obj, first
    s = lookup(tk_text(ip))
    if (s == 0) call fail("'" // trim(tk_text(ip)) // "' is not declared")
    if (sy(s)%cls /= C_VAR) call fail("'" // trim(tk_text(ip)) // "' is not a variable")
    call check_simple_use(s)
    ip = ip + 1
    n = whole_node(s)
    do
      if (is_op('(')) then
        p = match_paren(ip) + 1
        if (.not. (tk_type(p) == T_OP .and. tk_text(p) == '%')) call fail("a procedure is expected behind 'call'")
        n = subscripted(n)
      else if (accept('%')) then
        if (at_binding(n)) then
          call bound_reference(n, s, first)
          exit
        end if
        obj = n
        n = component(n)
        if (.not. is_proc_pointer(n)) cycle
        s = nd(n)%sym
        call component_args(obj, s, first)
        sy(s)%selector = n
        exit
      else
        call fail("a procedure is expected behind 'call'")
      end if
    end do
    if (pr(sy(s)%proc)%result /= 0) call fail("'" // trim(sy(s)%name) // "' is a function")
    call perform_call(s, first)
  end subroutine object_call

  recursive subroutine perform_call(s, first)
    integer, intent(in) :: s, first
    if (for_kernel) then                   ! m_kernel translates it
      called = s
      called_args = first
    else if (elemental_arrays(s, first)) then
      call elemental_call(s, first, 0)
    else
      call gen_call(s, first, 0)
    end if
  end subroutine perform_call

  recursive subroutine generic_call(name)  ! call of a subroutine by its generic name
    character(len=*), intent(in) :: name
    integer :: args(MAXARG), na, s, first
    character(len=NAMELEN) :: kws(MAXARG)
    na = 0
    if (is_op('(')) call parse_args(args, kws, na)
    s = resolve(name, args, kws, na)
    if (s == 0) call fail("no specific subroutine of '" // trim(name) // "' fits " // type_list(args, na))
    if (pr(sy(s)%proc)%result /= 0) call fail("'" // trim(name) // "' is a function")
    call bind_args(sy(s)%proc, args, kws, na, first)
    call perform_call(s, first)
  end subroutine generic_call

  ! l = r by a subroutine from an interface assignment(=); false if there is none for these types
  recursive logical function defined_assignment(l, r0, mask) result(done)
    integer, intent(in) :: l, r0, mask     ! mask: logical array of a where construct or 0
    integer :: args(MAXARG), s, first, r, d
    character(len=NAMELEN) :: kws(MAXARG)
    type(nest_t) :: c
    done = .false.
    if (.not. have_assign) return
    r = r0
    args(1) = l
    args(2) = r
    kws(1:2) = ' '
    s = resolve('assignment(=)', args, kws, 2)
    if (s == 0) call bound_operator('assignment(=)', args, 2, s)
    if (s == 0) return
    done = .true.
    if (is_variable(r) .and. touches(r, l)) then     ! r has its old value
      if (has_alloc_comp(nd(r)%ty, nd(r)%kd) .and. nd(r)%rank == 0) &
        call fail('defined assignment of a variable to itself is not supported for this type yet')
      if (nd(r)%rank == 0) then            ! as an expression in parentheses
        args(2) = raw(N_PAREN, nd(r)%ty, nd(r)%kd, r, 0)
        nd(args(2))%clen = nd(r)%clen
        nd(args(2))%sym = nd(r)%sym
      else
        call eval_temp(r, d)
        call add_heap(c, d, r, .false.)
        args(2) = leaf_node(N_DESC, nd(r)%ty, nd(r)%kd, nd(r)%clen, d)
        nd(args(2))%ls = nd(r)%ls
        nd(args(2))%rank = nd(r)%rank
        nd(args(2))%sym = nd(r)%sym
      end if
    end if
    call bind_args(sy(s)%proc, args, kws, 2, first)
    if (forall_var /= 0) call check_reach(s, forall_var)
    if (mask /= 0 .and. .not. pr(sy(s)%proc)%elemental) &
      call fail("'" // trim(sy(s)%name) // "' must be elemental for an assignment inside where")
    if (elemental_arrays(s, first)) then
      call elemental_call(s, first, mask)
    else
      call gen_call(s, first, 0)
    end if
    call nest_free(c)
  end function defined_assignment

  logical function elemental_arrays(s, first)
    integer, intent(in) :: s, first
    integer :: i
    elemental_arrays = .false.
    if (.not. pr(sy(s)%proc)%elemental) return
    i = first
    do while (i /= 0)
      if (nd(i)%rank > 0) elemental_arrays = .true.
      i = nd(i)%next
    end do
  end function elemental_arrays

  subroutine elemental_call(s, first, mask)     ! call of an elemental subroutine for all elements
    integer, intent(in) :: s, first, mask      ! mask: logical array or 0
    integer :: i, last, k, skip
    type(nest_t) :: c
    last = 0
    i = first
    do while (i /= 0)
      if (nd(i)%rank > 0) then
        if (last /= 0) k = common_rank(last, i)
        last = i
        c%rank = nd(i)%rank
      end if
      i = nd(i)%next
    end do
    i = first
    do while (i /= 0)
      if (nd(i)%rank > 0) call prepare(i, c)
      i = nd(i)%next
    end do
    if (mask /= 0) call prepare(mask, c)
    skip = newlabel()
    call nest_start(c)
    if (mask /= 0) call gen_cond(mask, skip, .false.)
    call gen_call(s, first, 0)
    call setlabel(skip)
    call nest_end(c)
    call nest_free(c)
  end subroutine elemental_call

  recursive subroutine stop_stmt(iserr)    ! stop [code] [, quiet = logical]
    logical, intent(in) :: iserr
    integer :: n, q, l
    n = 0
    q = 0
    l = 0
    if (tk_type(ip) /= T_EOS .and. .not. is_op(',')) then
      n = expr()
      call need_scalar(n)
      if (nd(n)%ty /= TY_INT .and. nd(n)%ty /= TY_CHR) &
        call fail('stop code must be an integer or a character string')
    end if
    if (accept(',')) then
      if (.not. accept_name('quiet')) call fail('quiet= expected' // found())
      call expect('=')
      q = expr()
      call need_scalar(q)
      if (nd(q)%ty /= TY_LOG) call fail('quiet= needs a logical value')
      l = newlabel()
      call gen_cond(q, l, .false.)
      if (n == 0) then
        call load_imm(EAX, merge(1, 0, iserr))
      else if (nd(n)%ty == TY_INT) then
        call gen_int(n)
      else
        call load_imm(EAX, merge(1, 0, iserr))
      end if
      call load_imm(ECX, 0)
      call load_imm(EDX, 0)
      call callrt(RT_STOPI)
      call setlabel(l)
    end if
    if (n == 0) then
      call load_imm(EAX, merge(1, 0, iserr))
      call load_imm(ECX, merge(1, 0, iserr))
      call load_imm(EDX, 0)
      call callrt(RT_STOPI)
    else if (nd(n)%ty == TY_INT) then
      call gen_int(n)
      call load_imm(ECX, merge(1, 0, iserr))
      call load_imm(EDX, 1)
      call callrt(RT_STOPI)
    else
      call gen_chr(n)
      call load_imm(ECX, merge(1, 0, iserr))
      call callrt(RT_STOPS)
    end if
  end subroutine stop_stmt

  subroutine command_argument_call()       ! number [, value] [, length] [, status]
    character(len=6), parameter :: names(4) = [character(len=6) :: 'number', 'value', 'length', 'status']
    integer :: a(4), k, n, t
    type(opnd) :: o
    if (in_pure() .or. conc_depth > 0) &
      call fail("'get_command_argument' is not pure and cannot be called here")
    a = 0
    k = 0
    call expect('(')
    do
      if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=') then
        n = findloc(names, tk_text(ip), dim=1)
        if (n == 0) call fail("unknown argument keyword '" // trim(tk_text(ip)) // "'")
        ip = ip + 2
        k = 4
      else
        k = k + 1
        n = k
        if (k > 4) call fail('too many arguments')
      end if
      if (a(n) /= 0) call fail("argument '" // trim(names(n)) // "' is given twice")
      a(n) = expr()
      call need_scalar(a(n))
      if (n > 1) call check_definable(a(n))
      if ((nd(a(n))%ty == TY_CHR) .neqv. (n == 2)) call fail("wrong type of argument '" // trim(names(n)) // "'")
      if (n /= 2 .and. (nd(a(n))%ty /= TY_INT .or. nd(a(n))%kd == 8)) call fail("wrong type of argument '" // trim(names(n)) // "'")
      if (.not. accept(',')) exit
    end do
    call expect(')')
    if (a(1) == 0) call fail("argument 'number' is missing")
    t = temp(PAIR)
    call gen_int(a(1))
    call store_word(EAX, frame(t))
    if (a(2) /= 0) then
      call gen_chr(a(2))
      call mov(EDI, EAX)
    else
      call load_imm(EDI, 0)
    end if
    call load_word(EAX, frame(t))
    call callrt(RT_GETARG)
    call store_word(EAX, frame(t))
    call store_word(EDX, frame(t + WORD))
    do k = 3, 4
      if (a(k) == 0) cycle
      call gen_addr(a(k), o)
      call load_word(EDX, frame(t + WORD * (k - 3)))
      call store_int(EDX, o)
    end do
  end subroutine command_argument_call

  subroutine cpu_time_call()
    integer :: n
    type(opnd) :: o
    if (in_pure() .or. conc_depth > 0) call fail("'cpu_time' is not pure and cannot be called here")
    call expect('(')
    n = expr()
    call expect(')')
    call need_scalar(n)
    call check_definable(n)
    if (nd(n)%ty /= TY_REAL) call fail('cpu_time needs a real variable')
    call callrt(RT_CPUTIME)
    call gen_addr(n, o)
    call fstore(nd(n)%kd, o)
  end subroutine cpu_time_call

  ! ---------------------------------------------------------------- assignment
  recursive subroutine assignment()
    integer :: l, r
    l = assigned_variable()
    call expect('=')
    r = expr()
    if (defined_assignment(l, r, 0)) return
    if (nd(l)%ty == TY_DER .and. nd(l)%rank == 0 .and. nd(l)%op /= N_PTR .and. .not. is_class(l)) then
      if (td(nd(l)%kd)%nlen > 0 .and. .not. grows(max(nd(l)%sym, 1))) then
        call assign_same_lengths(l, r)
        return
      end if
    end if
    call assign(l, r)
  end subroutine assignment

  ! the length parameters of an object that is not allocatable must stay the same
  recursive subroutine assign_same_lengths(l, r)
    integer, intent(in) :: l, r
    integer :: old, save_top
    save_top = ftop
    old = kept_lengths(lens_of(l))
    call assign(l, r)
    call compare_lengths(old, lens_of(l))
    ftop = save_top
  end subroutine assign_same_lengths

  subroutine compare_lengths(a0, b0)       ! two lists of length parameters; an error if they differ
    integer, intent(in) :: a0, b0
    integer :: a, b, t, ok, bad
    a = a0
    b = b0
    bad = newlabel()
    ok = newlabel()
    t = temp(8)
    do while (a /= 0 .and. b /= 0)
      if (nd(a)%op /= N_ABSENT .and. nd(a)%op /= N_NULL) then
        if (is_long(a)) then
          call gen_long(a)
          call save_long(frame(t))
          call gen_long(b)
          call load_op_word(OP_CMP, EAX, frame(t))
        else
          call gen_int(a)
          call store_int(EAX, frame(t))
          call gen_int(b)
          call load_op_int(OP_CMP, EAX, frame(t))
        end if
        call jcc(CC_NE, bad)
      end if
      a = nd(a)%next
      b = nd(b)%next
    end do
    call jmp(ok)
    call setlabel(bad)
    call load_imm(EAX, 4)
    call check_status(check_line)
    call setlabel(ok)
  end subroutine compare_lengths

  subroutine check_dummies(p)              ! with -check: explicit length parameters of the arguments
    integer, intent(in) :: p
    integer :: i, s, save_top
    do i = 1, pr(p)%nargs
      s = pr(p)%arg(i)
      if (sy(s)%cls /= C_VAR .or. sy(s)%ty /= TY_DER .or. sy(s)%lens == 0 .or. sy(s)%rank > 0) cycle
      if (sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%poly .or. sy(s)%optional .or. sy(s)%value /= 0) cycle
      save_top = ftop
      call compare_lengths(sy(s)%lens, lens_of(whole_node(s)))
      ftop = save_top
    end do
  end subroutine check_dummies

  ! pointer => target, pointer(lower:, ...) => target, pointer(lower:upper, ...) => target
  recursive subroutine pointer_stmt()
    integer :: l, r, s, nb, lo(MAXRANK), hi(MAXRANK), upper, k
    integer(i8) :: total, have
    l = object_ref()
    s = nd(l)%sym
    call check_associable(l)
    if (is_proc_pointer(l)) then
      call expect('=>')
      r = procedure_target()
      call check_procedure_target(s, r)
      call warn_procedure(l, r)
      call procedure_assign(l, r)
      return
    end if
    nb = 0
    lo = 0
    hi = 0
    upper = 0
    if (accept('(')) then
      do
        if (nb == sy(s)%rank) call fail("too many bounds for '" // trim(sy(s)%name) // "'")
        nb = nb + 1
        if (is_op(':')) call fail('a lower bound is required')
        lo(nb) = int_expr()
        call expect(':')
        if (.not. (is_op(',') .or. is_op(')'))) then
          hi(nb) = int_expr()
          upper = upper + 1
        end if
        if (accept(')')) exit
        call expect(',')
      end do
      if (nb /= sy(s)%rank) call fail("too few bounds for '" // trim(sy(s)%name) // "'")
      if (upper /= 0 .and. upper /= nb) call fail('either all upper bounds must be given or none')
    end if
    call expect('=>')
    r = target_expr()
    call check_target(s, r)
    if (nd(r)%op == N_NULL) then
      if (nb > 0) call fail('null() has no bounds')
      nd(r)%rank = sy(s)%rank
    else if (upper > 0) then
      if (nd(r)%rank == 0) call fail('the target must be an array')
      if (nd(r)%rank > 1 .and. .not. contiguous(r)) &
        call fail('with new bounds the target must have rank 1 or be a whole array without gaps')
      total = 1
      have = 1
      do k = 1, nb
        if (nd(lo(k))%op /= N_ICON .or. nd(hi(k))%op /= N_ICON) total = 0
        if (total > 0) total = total * max(0_i8, nd(hi(k))%lval - nd(lo(k))%lval + 1)
      end do
      do k = 1, nd(r)%rank
        if (const_ext(r, k) < 0 .or. have < 0) have = -1
        if (have >= 0) have = have * const_ext(r, k)
      end do
      if (total > have .and. have >= 0) call fail('the target is too small for these bounds')
    else if (nd(r)%rank /= sy(s)%rank) then
      call fail("the ranks of pointer '" // trim(sy(s)%name) // "' and its target differ")
    end if
    call warn_lifetime(l, r)
    call pointer_assign(l, r, nb, lo, hi)
  end subroutine pointer_stmt

  ! a pointer should not live longer than its target
  subroutine warn_lifetime(l, r)
    integer, intent(in) :: l, r
    integer :: p, t, s
    if (nd(r)%op == N_NULL) return
    if (behind_pointer(r)) return
    t = root_of(base_symbol(r))
    if (t == 0) return
    if (sy(t)%isdummy .or. sy(t)%keep .or. sc(owner(sy(t)%scope))%kind /= SC_PROC) return
    p = base_symbol(l)
    if (behind_pointer(l) .and. nd(l)%bind /= 0) return
    p = root_of(p)
    s = sc(sy(t)%scope)%parent             ! the scopes around that of the target
    do while (s /= 0 .and. s /= sy(p)%scope)
      s = sc(s)%parent
    end do
    if (s /= 0 .or. ((sy(p)%isdummy .or. sy(p)%isresult .or. sy(p)%keep) .and. .not. sy(t)%isresult)) &
      call warn_at(check_line, "pointer '" // trim(sy(p)%name) // "' may outlive its target '" // trim(sy(t)%name) // "'")
  end subroutine warn_lifetime

  subroutine warn_procedure(l, r)          ! an internal procedure needs its host to be active
    integer, intent(in) :: l, r
    integer :: h, s
    if (nd(r)%op /= N_PROC) return
    s = nd(r)%sym
    if (is_indirect(s)) return
    h = pr(sy(s)%proc)%hostproc
    if (h == 0) return
    if (nd(l)%bind == 0) then
      if (owner(sy(root_of(nd(l)%sym))%scope) == pr(h)%scope .and. .not. sy(root_of(nd(l)%sym))%isdummy .and. &
          .not. sy(root_of(nd(l)%sym))%keep) return
    end if
    call warn_at(check_line, "the pointer may outlive '" // trim(sy(s)%name) // "', which is internal to '" // &
                 trim(pr(h)%name) // "'")
  end subroutine warn_procedure

  subroutine nullify_stmt()
    integer :: n
    call expect('(')
    do
      n = object_ref()
      call check_associable(n)
      call nullify_node(n)
      if (.not. accept(',')) exit
    end do
    call expect(')')
  end subroutine nullify_stmt

  recursive integer function assigned_variable() result(l)    ! left side of an assignment
    integer :: s
    s = lookup(tk_text(ip))
    if (s == 0) call fail("'" // trim(tk_text(ip)) // "' is not declared")
    if (sy(s)%cls /= C_VAR .and. sy(s)%cls /= C_PARAM) call fail("'" // trim(tk_text(ip)) // "' is not a variable")
    if (sy(s)%cls == C_PARAM) call fail("constant '" // trim(sy(s)%name) // "' cannot be changed")
    ip = ip + 1
    value_start = ip - 1
    l = designator(s)
    if (is_proc_pointer(l)) call fail('a procedure pointer gets its target with =>')
    call check_definable(l)
  end function assigned_variable

  ! has a component of type t a type-bound assignment for its own type? It would have to be used for l = r
  recursive logical function own_assignment(t) result(r)
    integer, intent(in) :: t
    integer :: c, k
    r = .false.
    c = next_component(t, 0)
    do while (c /= 0 .and. .not. r)
      if (sy(c)%ty == TY_DER .and. sy(c)%kd /= t .and. sy(c)%kd > 0 .and. .not. sy(c)%pointer) then
        do k = 1, nbound
          if (gb_name(k) /= 'assignment(=)') cycle
          if (.not. extends(sy(c)%kd, gb_type(k))) cycle
          if (takes_itself(sy(c)%kd, k)) r = .true.
        end do
        if (.not. r) r = own_assignment(sy(c)%kd)
      end if
      c = next_component(t, c)
    end do
  end function own_assignment

  logical function takes_itself(t, k)      ! does the bound assignment k accept a right side of type t?
    integer, intent(in) :: t, k
    integer :: p, a
    takes_itself = .false.
    p = sy(member_of(t, tk_text(gb_tok(k))))%proc
    if (pr(p)%nargs /= 2) return
    a = pr(p)%arg(2)
    if (sy(a)%ty /= TY_DER) return
    takes_itself = sy(a)%kd == t
    if (sy(a)%poly) takes_itself = extends(t, sy(a)%kd)
  end function takes_itself

  recursive subroutine assign(l, r0)       ! intrinsic assignment
    integer, intent(in) :: l, r0
    integer :: r
    logical :: scalar
    if (nd(r0)%ty == TY_DER) then
      if (td(nd(r0)%kd)%has_ptr) call check_pure_target(r0)
      if (nbound > 0) then
        if (own_assignment(nd(r0)%kd)) call fail('type(' // trim(td(nd(r0)%kd)%name) // ') has a component with an ' // &
          'assignment(=) of its own; assigning the whole object is not supported yet, assign the components')
      end if
    end if
    if (is_class(l) .and. nd(l)%rank > 0) then
      if (nd(l)%op /= N_VAR .or. .not. sy(nd(l)%sym)%alloc) &
        call fail("the class array '" // trim(sy(nd(l)%sym)%name) // "' must be allocatable to get new values; use select type")
      if (.not. accepts(nd(l)%sym, nd(r0)%ty, nd(r0)%kd)) call fail('type mismatch: ' // &
        trim(declared_type(nd(l)%sym)) // ' cannot take ' // trim(tyname(nd(r0)%ty, nd(r0)%kd)))
      if (nd(r0)%rank /= 0 .and. nd(r0)%rank /= nd(l)%rank) call fail('array shapes differ')
      call class_array_assign(l, r0)
      return
    end if
    if (nd(l)%rank > 0) then
      call array_assignment(l, r0)
      return
    end if
    call need_scalar(r0)
    if (is_class(l)) then                  ! takes the type of the right side
      if (.not. sy(nd(l)%sym)%alloc .or. nd(l)%op /= N_VAR) call fail("the class variable '" // trim(sy(nd(l)%sym)%name) // &
        "' must be allocatable to get a new value; a parent component or select type may help")
      if (.not. accepts(nd(l)%sym, nd(r0)%ty, nd(r0)%kd)) call fail('type mismatch: ' // &
        trim(declared_type(nd(l)%sym)) // ' cannot take ' // trim(tyname(nd(r0)%ty, nd(r0)%kd)))
      call class_assign(l, r0)
      return
    end if
    r = convert(r0, nd(l)%ty, nd(l)%kd)
    call note_assignment(l, r, scalar)
    if (vec_kind > 0) then
      call vector_store(l, r)
    else
      call store_value(l, r)
      if (scalar) call note_scalar(l)      ! after the functions in r
    end if
  end subroutine assign

  subroutine gen_total(s)                  ! number of elements into eax
    integer, intent(in) :: s
    integer :: d
    type(opnd) :: o
    if (sy(s)%assumed_size) call fail("whole assumed-size array '" // trim(sy(s)%name) // "' cannot be used here")
    if (sy(s)%constshape) then
      call load_imm(EAX, total_size(s))
      return
    end if
    call load_word(EAX, dim_op(s, 1, 1))
    do d = 2, sy(s)%rank
      o = dim_op(s, d, 1)
      call load_mul_word(EAX, o)
    end do
  end subroutine gen_total

  ! s = q for whole arrays; an allocatable s takes the shape of q
  subroutine copy_array(s, q, realloc)
    integer, intent(in) :: s, q
    logical, intent(in) :: realloc
    integer :: t, es
    type(opnd) :: o
    if (sy(q)%ty /= sy(s)%ty .or. sy(q)%kd /= sy(s)%kd .or. sy(q)%clen /= sy(s)%clen .or. sy(s)%clen < 0) &
      call fail('array assignment with type conversion is not supported yet')
    if (sy(q)%rank /= sy(s)%rank) call fail('array shapes differ')
    if (sy(q)%assumed_size .or. sy(s)%assumed_size) call fail('an assumed-size array has no shape')
    if (sy(s)%constshape .and. sy(q)%constshape) then
      if (any(sy(q)%ext /= sy(s)%ext)) call fail('array shapes differ')
    end if
    call need_allocated(q)
    es = esize(s)
    if (realloc .or. (opt_check .and. .not. (sy(s)%constshape .and. sy(q)%constshape))) then
      if (.not. realloc) call need_allocated(s)
      t = temp(WORD)
      call gen_desc(q)
      call store_word(EAX, frame(t))
      call gen_desc(s)
      call load_word(EBX, frame(t))
      call load_imm(ECX, sy(s)%rank)
      if (realloc) then
        call load_imm(EDX, es)
        call callrt(RT_REALLOC)
      else
        call callrt(RT_CONFORM)
      end if
      call check_status(check_line)
    end if
    call gen_total(s)
    if (mod(es, 4) == 0) then
      call mul_const_word(es / 4)
    else
      call mul_const_word(es)
    end if
    call push(EAX)
    o = base_op(q)
    call lea(ESI, o)
    o = base_op(s)
    call lea(EDI, o)
    call pop(ECX)
    if (mod(es, 4) == 0) then
      call copy_ints()
    else
      call copy_bytes_up()
    end if
  end subroutine copy_array

  ! ---------------------------------------------------------------- allocate
  subroutine allocate_stmt()               ! ip is behind 'allocate'
    integer :: close, p, d, depth, first, src, mold, stat, msg, s, t, lerr, n, save_top
    logical :: whole, final
    type(nest_t) :: c
    integer :: sd, r, ty, kd, clen, lenslot, owned, classdesc, low, high, slot, srclen
    character(len=200) :: given
    character(len=NAMELEN) :: nm
    close = match_paren(ip)
    call expect('(')
    ty = TY_NONE
    lenslot = 0
    whole = .false.
    if (.not. is_type_name()) whole = derived_prefix(kd)
    alloc_lens = 0
    if (whole) then                        ! allocate(circle :: shape)
      ty = TY_DER
      alloc_lens = ts_lens
      if (.not. known_lengths(alloc_lens)) call fail('the length parameters need values here')
    else if (is_type_name()) then          ! allocate(character(len=n) :: s)
      call type_spec(ty, kd, clen)
      call expect('::')
      if (ty == TY_CHR .and. clen /= -1 .and. clen /= -2) then
        lenslot = temp(WORD)
        if (clen == -3) then
          call gen_int(ts_len)
          call clamp_eax()
        else
          call load_imm(EAX, clen)
        end if
        call store_word(EAX, frame(lenslot))
      end if
    end if
    first = ip
    src = 0
    mold = 0
    stat = 0
    msg = 0
    depth = 0
    given = ' '
    p = close
    do n = ip, close - 1                   ! options first: they are needed for every object
      if (tk_type(n) /= T_OP) cycle
      if (tk_text(n) == '(' .or. tk_text(n) == '[') depth = depth + 1
      if (tk_text(n) == ')' .or. tk_text(n) == ']') depth = depth - 1
      if (tk_text(n) == '::' .and. depth == 0) call fail('allocate with a type is not supported yet')
      if (depth /= 0 .or. tk_text(n) /= ',') cycle
      if (.not. (tk_type(n+1) == T_NAME .and. tk_type(n+2) == T_OP .and. tk_text(n+2) == '=')) cycle
      if (p == close) p = n
      ip = n + 1
      nm = get_name()
      call expect('=')
      call only_once(given, nm)
      select case (nm)
      case ('source'); src = expr()
      case ('mold');   mold = expr()
      case ('stat');   stat = stat_variable()
      case ('errmsg'); msg = message_variable()
      case default;    call fail("'" // trim(nm) // "=' is not supported in allocate")
      end select
      if (.not. (is_op(',') .or. ip == close)) call fail("',' or ')' expected" // found())
    end do
    if (src /= 0 .and. mold /= 0) call fail('source= and mold= exclude each other')
    if (msg /= 0 .and. stat == 0) call fail(no_status('errmsg', 'stat'))
    if (mold /= 0) src = mold
    if (src /= 0 .and. ty /= TY_NONE) call fail('a type and source= or mold= exclude each other')
    whole = .false.
    sd = 0
    classdesc = 0
    owned = 0                              ! a temporary object to be freed at the end
    slot = 0
    srclen = 0
    if (src /= 0) whole = nd(src)%rank > 0
    if (whole) then
      sd = arr_desc(src, c, .false.)
    else if (src /= 0 .and. (is_class(max(src, 1)) .or. owned_result(max(src, 1)))) then
      classdesc = object_desc(src)
    else if (src /= 0) then
      if ((nd(src)%op == N_CALL .or. nd(src)%op == N_STRUCT) .and. has_alloc_comp(nd(src)%ty, nd(src)%kd)) owned = src
      final = nd(src)%op == N_CALL
      call hoist(src)
    end if
    if (src /= 0) then
      if (nd(src)%ty == TY_CHR .and. .not. is_class(src)) then
        srclen = temp(WORD)
        call gen_len(src)
        call store_word(EDX, frame(srclen))
      end if
    end if
    if (mold /= 0) then
      if (nd(mold)%ty == TY_DER) then
        if (td(nd(mold)%kd)%creates) then
          if (is_class(mold) .or. nd(mold)%rank > 0) &
            call fail('mold= is only supported for scalars of type(...) if there are length parameters')
          alloc_lens = lens_of(mold)
        end if
      end if
    end if
    if (alloc_lens /= 0) alloc_lens = kept_lengths(alloc_lens)
    ip = first
    lerr = newlabel()
    do
      save_top = ftop
      n = object_ref()
      s = nd(n)%sym
      nm = sy(s)%name
      if (is_proc_pointer(n)) call fail('a procedure pointer cannot be allocated or deallocated')
      if (sy(s)%coalloc) then
        if (stat /= 0 .or. mold /= 0 .or. whole .or. ty /= TY_NONE) &
          call fail('only source= with a scalar is supported for coarrays here')
        call allocate_coarray(s, n, src)
        ftop = save_top
        if (ip == p) exit
        call expect(',')
        cycle
      end if
      if (sy(s)%pointer) then
        call check_associable(n)
      else
        call check_definable(n)
      end if
      if (src /= 0 .and. .not. sy(s)%poly) then
        if (.not. same_type(nd(src)%ty, nd(src)%kd, sy(s)%ty, sy(s)%kd)) call fail("source= or mold= has the type " // &
          trim(tyname(nd(src)%ty, nd(src)%kd)) // ", but '" // trim(nm) // "' is " // trim(declared_type(s)))
      end if
      if (sy(s)%poly .and. sy(s)%rank == 0) then
        call allocate_class_object(n, ty, kd, lenslot, src, mold, classdesc, stat, lerr)
        ftop = save_top
        if (ip == p) exit
        call expect(',')
        cycle
      end if
      if (ty /= TY_NONE .and. .not. sy(s)%poly .and. (ty /= sy(s)%ty .or. (kd /= sy(s)%kd .and. ty /= TY_CHR))) &
        call fail("wrong type for '" // trim(nm) // "'")
      if (sy(s)%rank == 0) then
        call allocate_scalar_object(n, src, mold, lenslot, classdesc, stat, lerr)
        ftop = save_top
        if (ip == p) exit
        call expect(',')
        cycle
      end if
      t = temp(PAIR * sy(s)%rank)
      if (accept('(')) then
        do d = 1, sy(s)%rank
          if (is_op(':')) call fail('an upper bound is required')
          first = int_expr()
          low = 1
          if (is_op(':')) then
            low = huge(1)
            if (nd(first)%op == N_ICON) low = nd(first)%ival
          end if
          if (accept(':')) then
            call gen_index(first)
            call store_word(EAX, frame(t + PAIR * (d - 1)))
            first = int_expr()
          else
            call store_const_word(frame(t + PAIR * (d - 1)), 1)
          end if
          if (whole .and. low /= huge(1) .and. nd(first)%op == N_ICON) then
            high = nd(first)%ival
            if (nd(src)%rank /= sy(s)%rank) call fail('array shapes differ')
            r = const_ext(src, d)
            if (r >= 0 .and. mold == 0 .and. r /= max(0, high - low + 1)) call fail('array shapes differ')
          end if
          call gen_index(first)
          call store_word(EAX, frame(t + PAIR * (d - 1) + WORD))
          if (d < sy(s)%rank) call expect(',')
        end do
        call expect(')')
      else
        if (.not. whole) call fail("the shape of '" // trim(nm) // "' is missing")
        if (nd(src)%rank /= sy(s)%rank) call fail('array shapes differ')
        do d = 1, sy(s)%rank
          call copy_word(sd + lb_at(d), t + PAIR * (d - 1))
          call load_word(EAX, frame(sd + lb_at(d)))
          call load_op_word(OP_ADD, EAX, frame(sd + ext_at(d)))
          call op_const_word(OP_SUB, 1)
          call store_word(EAX, frame(t + PAIR * (d - 1) + WORD))
        end do
      end if
      if (sy(s)%poly) then
        call allocate_class_array(n, t, ty, kd, lenslot, src, mold, merge(sd, 0, whole), classdesc, stat, lerr)
        ftop = save_top
        if (ip == p) exit
        call expect(',')
        cycle
      end if
      call bind_node(n)
      if (own_length(s)) then
        if (lenslot == 0 .and. src == 0) &
          call fail("the length of '" // trim(nm) // "' is missing: allocate (character(len=...) :: ...)")
        slot = lenslot
        if (slot == 0) slot = srclen
      end if
      call allocate_call(s, t, slot)
      call finish_status(stat, lerr)
      if (needs_init(sy(s)%ty, sy(s)%kd)) call init_array_elements(s)
      if (src == 0 .or. mold /= 0) call create_allocated(s, 0)
      if (src /= 0 .and. mold == 0) then
        fresh = 1
        if (whole) then
          r = mk(N_DESC, nd(src)%ty, nd(src)%kd)
          nd(r)%cur = sd
          nd(r)%rank = nd(src)%rank
          nd(r)%clen = nd(src)%clen
          nd(r)%sym = nd(src)%sym
          nd(r)%ls = nd(src)%ls
          call assign_array(n, r, 0, .false.)
        else
          call array_assignment(n, src)
        end if
        fresh = 0
      end if
      ftop = save_top
      if (ip == p) exit
      call expect(',')
    end do
    call end_status(stat, msg, lerr)
    call nest_free(c)
    if (owned /= 0) call free_object(nd(owned)%cur, nd(owned)%kd, final)
    if (src /= 0) then
      if (owned_result(src)) call free_result(classdesc)
    end if
    ip = close + 1
  end subroutine allocate_stmt

  ! class(...): the new object has the type of source= or mold=, the given or the declared type
  subroutine allocate_class_object(n, ty, kd, lenslot, src, mold, classdesc, stat, lerr)
    integer, intent(in) :: n, ty, kd, lenslot, src, mold, classdesc, stat, lerr
    integer :: s, d, q
    s = nd(n)%sym
    d = classdesc
    if (src /= 0) then
      if (nd(src)%rank > 0) call fail('source= and mold= must be scalars here')
      if (.not. accepts(s, nd(src)%ty, nd(src)%kd)) &
        call fail("the type of '" // trim(sy(s)%name) // "' does not fit source= or mold=")
      if (d == 0) d = any_object(src)
    else
      d = temp(PAIR)
      call given_type(s, ty, kd, lenslot)
      call store_word(EAX, frame(d + WORD))
    end if
    call bind_node(n)
    call new_object(desc_op(s, 0), sy(s)%pointer, d + WORD)
    call finish_status(stat, lerr)
    call load_word(EAX, frame(d + WORD))
    call store_word(EAX, desc_op(s, WORD))
    q = temp(WORD)
    call load_word(EAX, desc_op(s, 0))
    call store_word(EAX, frame(q))
    if (src /= 0 .and. mold == 0) then
      call copy_object(q, d, .false.)
    else
      call init_new_object(q, d + WORD)
      if (src == 0) call create_allocated(s, merge(kd, 0, ty == TY_DER))
    end if
  end subroutine allocate_class_object

  ! new objects at the place of the allocatable or pointer s. kd: their type if it is not that of s
  subroutine create_allocated(s, kd)
    integer, intent(in) :: s, kd
    integer :: t, lens, d
    if (sy(s)%ty /= TY_DER) return
    t = sy(s)%kd
    if (kd /= 0) t = kd
    if (.not. td(t)%creates) return
    lens = alloc_lens
    if (lens == 0) lens = sy(s)%lens
    if (.not. known_lengths(lens)) call fail("the length parameters of '" // trim(sy(s)%name) // &
      "' are missing: allocate (type(parameters) :: ...)")
    if (sy(s)%rank == 0) then
      call load_word(EAX, desc_op(s, 0))
      call load_imm(ECX, 1)
    else
      call load_word(EAX, dim_op(s, 1, 1))
      do d = 2, sy(s)%rank
        call load_mul_word(EAX, dim_op(s, d, 1))
      end do
      call push(EAX)
      call load_word(EAX, desc_op(s, 0))
      call pop(ECX)
    end if
    call create_objects(t, lens)
  end subroutine create_allocated

  ! type information for allocate(type :: s) or allocate(s) into EAX
  subroutine given_type(s, ty, kd, lenslot)
    integer, intent(in) :: s, ty, kd, lenslot
    integer :: k
    if (ty /= TY_NONE .and. ty /= TY_DER) then
      if (sy(s)%kd /= ANY_TYPE) call fail("wrong type for '" // trim(sy(s)%name) // "'")
      if (ty == TY_CHR) then
        if (lenslot == 0) call fail('the length of the string is missing')
        call load_word(EDX, frame(lenslot))
        call string_type()
      else
        call static_type(EAX, ty, kd, 0)
      end if
      return
    end if
    k = sy(s)%kd
    if (ty /= TY_NONE) k = kd
    if (.not. extends(k, sy(s)%kd)) &
      call fail('type(' // trim(td(k)%name) // ") is not an extension of the type of '" // trim(sy(s)%name) // "'")
    if (td(k)%abstract) call fail("the type of '" // trim(sy(s)%name) // "' is abstract; name the type of the new object")
    call load_type_info(EAX, k)
  end subroutine given_type

  ! the same for an array; its bounds are at frame offset t. sd: descriptor of an array source=
  subroutine allocate_class_array(n, t, ty, kd, lenslot, src, mold, sd, classdesc, stat, lerr)
    integer, intent(in) :: n, t, ty, kd, lenslot, src, mold, sd, classdesc, stat, lerr
    integer :: s, w, q, x
    s = nd(n)%sym
    w = temp(WORD)
    if (src /= 0) then
      if (.not. accepts(s, nd(src)%ty, nd(src)%kd)) &
        call fail("the type of '" // trim(sy(s)%name) // "' does not fit source= or mold=")
      if (sd /= 0 .and. nd(src)%rank /= sy(s)%rank) call fail('array shapes differ')
      if (classdesc /= 0) then
        call load_word(EAX, frame(classdesc + WORD))
      else
        call type_word(src)
      end if
    else
      call given_type(s, ty, kd, lenslot)
    end if
    call store_word(EAX, frame(w))
    call bind_node(n)
    call lea(EAX, desc_op(s, 0))
    call lea(EBX, frame(t))
    call load_imm(ECX, sy(s)%rank)
    call load_word(EDX, frame(w))
    call load_int(EDX, indirect(EDX, 0))
    call call_allocate(s)
    call finish_status(stat, lerr)
    call load_word(EAX, frame(w))
    call store_word(EAX, desc_op(s, type_at(sy(s)%rank)))
    q = temp(desc_size(sy(s)%rank))
    call fetch_desc(s, q)
    call init_class_array(q, w, sy(s)%rank)
    if (src == 0) call create_allocated(s, merge(kd, 0, ty == TY_DER))
    if (src == 0 .or. mold /= 0) return
    x = src
    if (classdesc /= 0) then
      x = leaf_node(N_CUR, TY_DER, nd(src)%kd, 0, classdesc)
      nd(x)%c = w
    end if
    call copy_class_array(q, w, sy(s)%rank, x, sd, 1)
  end subroutine allocate_class_array

  subroutine allocate_scalar_object(n, src, mold, lenslot, classdesc, stat, lerr)
    integer, intent(in) :: n, src, mold, lenslot, classdesc, stat, lerr
    integer :: s, slot, q
    s = nd(n)%sym
    call bind_node(n)
    if (sy(s)%deflen) then
      slot = lenslot
      if (slot == 0) then
        if (src == 0) call fail('the length of the string is missing')
        slot = temp(WORD)
        call gen_len(src)
        call store_word(EDX, frame(slot))
      end if
      call lea(EAX, desc_op(s, 0))
      call load_imm(EBX, 0)
      call load_imm(ECX, 0)
      call load_word(EDX, frame(slot))
      call call_allocate(s)
      call finish_status(stat, lerr)
      call load_word(EDX, frame(slot))
      call store_word(EDX, desc_op(s, WORD))
    else
      call allocate_scalar(s)
      call finish_status(stat, lerr)
      if (needs_init(sy(s)%ty, sy(s)%kd)) call init_scalar_object(s)
      if (src == 0 .or. mold /= 0) call create_allocated(s, 0)
    end if
    if (src == 0 .or. mold /= 0) return
    if (classdesc /= 0) then               ! its value is already there
      if (.not. same_type(nd(src)%ty, nd(src)%kd, sy(s)%ty, sy(s)%kd)) &
        call fail("the type of '" // trim(sy(s)%name) // "' does not fit source=")
      q = temp(WORD)
      call load_word(EAX, desc_op(s, 0))
      call store_word(EAX, frame(q))
      call load_type_info(EAX, sy(s)%kd)   ! only the declared part
      call store_word(EAX, frame(classdesc + WORD))
      call copy_object(q, classdesc, .false.)
      return
    end if
    fresh = 1
    call store_value(n, convert(src, sy(s)%ty, sy(s)%kd))
    fresh = 0
  end subroutine allocate_scalar_object

  integer function stat_variable()
    stat_variable = expr()
    call need_scalar(stat_variable)
    call check_definable(stat_variable)
    if (nd(stat_variable)%ty /= TY_INT .or. nd(stat_variable)%kd /= 4) call fail('stat= needs a default integer variable')
  end function stat_variable

  subroutine finish_status(stat, lerr)     ! eax = status of one object
    integer, intent(in) :: stat, lerr
    if (stat == 0) then
      call check_status(check_line)
    else
      call test_reg(EAX)
      call jcc(CC_NE, lerr)
    end if
  end subroutine finish_status

  integer function message_variable() result(n)
    n = expr()
    call need_scalar(n)
    if (nd(n)%ty /= TY_CHR) call fail('errmsg= needs a character variable')
    call check_definable(n)
  end function message_variable

  subroutine end_status(stat, msg, lerr)   ! store 0 or the failing status, and the message then
    integer, intent(in) :: stat, msg, lerr
    integer :: l, t
    type(opnd) :: o
    if (stat /= 0) then
      l = newlabel()
      call load_imm(EAX, 0)
      call jmp(l)
      call setlabel(lerr)
      if (msg /= 0) then
        t = temp(WORD)
        call store_word(EAX, frame(t))
        call gen_text_place(msg)
        call load_word(ECX, frame(t))
        call callrt(RT_ERRTEXT)
        call load_word(EAX, frame(t))
      end if
      call op_const_int(OP_ADD, STAT_BASE)
      call setlabel(l)
      call push(EAX)
      call gen_addr(stat, o)
      call pop(EDX)
      call store_int(EDX, o)
    end if
  end subroutine end_status

  subroutine deallocate_stmt()
    integer :: s, stat, msg, lerr, n, close, k
    character(len=200) :: given
    character(len=NAMELEN) :: nm
    close = match_paren(ip)
    call expect('(')
    stat = 0
    msg = 0
    given = ' '
    k = ip
    do n = ip, close                       ! options first
      if (.not. (tk_type(n) == T_NAME .and. tk_text(n+1) == '=' .and. tk_type(n+1) == T_OP)) cycle
      nm = tk_text(n)
      ip = n + 2
      call only_once(given, nm)
      select case (nm)
      case ('stat');   stat = stat_variable()
      case ('errmsg'); msg = message_variable()
      case default;    call fail("'" // trim(nm) // "=' is not possible in deallocate")
      end select
      if (.not. (is_op(',') .or. ip == close)) call fail("',' or ')' expected" // found())
    end do
    ip = k
    if (msg /= 0 .and. stat == 0) call fail(no_status('errmsg', 'stat'))
    lerr = newlabel()
    do
      if ((is_name('stat') .or. is_name('errmsg')) .and. tk_text(ip+1) == '=') then
        ip = close
        exit
      end if
      n = object_ref()
      s = nd(n)%sym
      if (is_proc_pointer(n)) call fail('a procedure pointer cannot be allocated or deallocated')
      if (sy(s)%coalloc) then
        if (stat /= 0) call fail("'stat=' is not supported for coarrays here yet")
        call deallocate_coarray(s)
        if (.not. accept(',')) exit
        cycle
      end if
      if (sy(s)%pointer) then
        call check_associable(n)
      else
        call check_definable(n)
      end if
      call bind_node(n)
      call gen_dealloc(s)
      call finish_status(stat, lerr)
      if (.not. accept(',')) exit
    end do
    call end_status(stat, msg, lerr)
    call expect(')')
  end subroutine deallocate_stmt

  subroutine move_alloc_call()             ! move_alloc(from, to)
    integer :: a, b, s, q
    call expect('(')
    a = expr()
    call expect(',')
    b = expr()
    call expect(')')
    if (nd(a)%op /= N_VAR .or. nd(b)%op /= N_VAR) call fail('move_alloc needs allocatable variables')
    s = nd(a)%sym
    q = nd(b)%sym
    if (.not. (grows(s) .and. grows(q))) call fail('move_alloc needs allocatable variables')
    if (sy(s)%poly .and. .not. sy(q)%poly) call fail('move_alloc cannot move a class object to a type(...) variable')
    if (.not. accepts(q, sy(s)%ty, sy(s)%kd) .or. sy(s)%rank /= sy(q)%rank .or. &
        sy(s)%clen /= sy(q)%clen) call fail('arguments of move_alloc differ in type or rank')
    call check_definable(a)
    call check_definable(b)
    if (s == q) return
    call bind_node(a)
    call bind_node(b)
    call gen_dealloc(q)
    call lea(ESI, desc_op(s, 0))
    call lea(EDI, desc_op(q, 0))
    call load_imm(ECX, 2 + 3 * sy(s)%rank + merge(1, 0, sy(s)%poly .and. sy(s)%rank > 0))
    call copy_words()
    if (sy(q)%poly .and. .not. sy(s)%poly) then
      call load_type_info(EAX, sy(s)%kd)
      call store_word(EAX, desc_op(q, type_at(sy(q)%rank)))
    end if
    call store_const_word(desc_op(s, 0), 0)
  end subroutine move_alloc_call

  ! can the array returned by the function reference r simply become the new allocatable array l?
  ! A target has to keep its place if the shape stays the same
  logical function movable_result(l, r)
    integer, intent(in) :: l, r
    movable_result = .false.
    if (pr(sy(nd(r)%sym)%proc)%elemental .or. pointer_result(r)) return
    if (sy(pr(sy(nd(r)%sym)%proc)%result)%inplace) return
    if (sy(root_of(nd(l)%sym))%target .or. .not. same_type(nd(l)%ty, nd(l)%kd, nd(r)%ty, nd(r)%kd)) return
    if (nd(l)%ty == TY_CHR .and. (nd(l)%clen < 0 .or. nd(l)%clen /= nd(r)%clen)) return
    if (nd(l)%ty == TY_DER) then
      if (td(nd(l)%kd)%has_final) return
    end if
    movable_result = .true.
  end function movable_result

  recursive subroutine take_result(l, r)
    integer, intent(in) :: l, r
    integer :: d, s, k, rank, lnew, lsame
    s = nd(l)%sym
    rank = nd(l)%rank
    d = temp(desc_size(rank))
    call store_const_word(frame(d), 0)
    call gen_call(nd(r)%sym, nd(r)%a, d)
    call bind_node(l)
    lnew = newlabel()
    lsame = newlabel()
    call const_op_word(OP_CMP, desc_op(s, 0), 0)         ! with the same shape the bounds stay as well
    call jcc(CC_E, lnew)
    call lea(EAX, desc_op(s, 0))
    call lea(EBX, frame(d))
    call load_imm(ECX, rank)
    call callrt(RT_CONFORM)
    call test_reg(EAX)
    call jcc(CC_E, lsame)
    call setlabel(lnew)
    do k = 1, rank
      call store_const_word(dim_op(s, k, 0), 1)
    end do
    call setlabel(lsame)
    call gen_dealloc(s)
    call lea(EAX, frame(d))
    call lea(EBX, desc_op(s, 0))
    call load_imm(ECX, rank)
    call callrt(RT_ASHAPE)
  end subroutine take_result

  ! simple cases with string instructions, everything else as a loop nest
  subroutine array_assignment(l, r0)
    integer, intent(in) :: l, r0
    integer :: r, s, q, t
    logical :: whole, simple
    type(opnd) :: o
    s = nd(l)%sym
    whole = nd(l)%op == N_VAR
    if (whole) then
      if (sy(s)%assumed_size) call fail('a whole assumed-size array cannot be assigned')
    end if
    if (whole .and. grows(s) .and. nd(r0)%op == N_CALL .and. nd(r0)%rank == nd(l)%rank) then
      if (movable_result(l, r0)) then
        call take_result(l, r0)
        return
      end if
    end if
    simple = .false.
    if (whole) simple = .not. strided(s)
    if (simple .and. is_whole_array(r0)) then
      q = nd(r0)%sym
      if (.not. strided(q) .and. sy(q)%ty == sy(s)%ty .and. sy(q)%kd == sy(s)%kd .and. &
          sy(q)%clen == sy(s)%clen .and. sy(q)%rank == sy(s)%rank .and. &
          .not. has_alloc_comp(sy(s)%ty, sy(s)%kd)) then
        call bind_node(l)
        call bind_node(r0)
        call copy_array(s, q, grows(s))
        return
      end if
    end if
    if (.not. simple .or. nd(r0)%rank > 0 .or. sy(s)%ty >= TY_CHR) then
      call assign_array(l, r0, 0, whole .and. grows(s))
      return
    end if
    call bind_node(l)
    call need_allocated(s)
    r = convert(r0, sy(s)%ty, sy(s)%kd)
    t = temp(8)
    if (sy(s)%ty == TY_REAL) then
      call gen_real(r, .false.)
      call fstore(sy(s)%kd, frame(t))
    else if (is_long(r)) then
      call gen_long(r)
      call save_long(frame(t))
    else
      call gen_int(r)
      call store_int(EAX, frame(t))
    end if
    call gen_total(s)
    call push(EAX)
    o = base_op(s)
    call lea(EDI, o)
    call pop(ECX)
    if (sy(s)%kd == 8) then
      call load_long(frame(t))
      call fill_longs()
    else
      call load_int(EAX, frame(t))
      call fill_ints()
    end if
  end subroutine array_assignment

  ! ---------------------------------------------------------------- if
  recursive subroutine if_stmt(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: n, lnext, lend
    character(len=NAMELEN) :: e
    logical :: seen_else
    type(guard_t) :: g
    ip = ip + 1
    n = condition()
    if (vec_kind > 0) then
      call masked_if(name, line, n)
      return
    end if
    lnext = newlabel()
    call gen_cond(n, lnext, .false.)
    call guard_start(g)
    call guard_next(g, n)
    if (.not. accept_name('then')) then
      if (name /= ' ') call fail("'then' expected" // found())
      if (is_name('if') .or. is_name('do') .or. is_name('select')) then
        if (.not. is_assignment()) call fail('this statement cannot follow a one-line if')
      end if
      call note_statement()
      plain_assignment = is_assignment()
      call action()
      plain_assignment = .false.
      call expect_eos()
      call setlabel(lnext)
      call guard_end(g)
      return
    end if
    call expect_eos()
    lend = newlabel()
    seen_else = .false.
    if (name /= ' ') call push_loop(C_OTHER, name, 0, lend)
    do
      call block()
      e = block_end()
      if (e == 'elseif' .and. .not. seen_else) then
        call jmp(lend)
        call setlabel(lnext)
        lnext = newlabel()
        if (tk_text(ip) == 'else') ip = ip + 1
        ip = ip + 1
        call set_line(tk_line(ip))
        dead = g%dead .or. g%taken
        call note_statement()              ! functions in the condition belong to it
        n = condition()
        if (.not. accept_name('then')) call fail("'then' expected" // found())
        call gen_cond(n, lnext, .false.)
        call guard_next(g, n)
      else if (e == 'else' .and. .not. seen_else) then
        call jmp(lend)
        call setlabel(lnext)
        lnext = newlabel()
        seen_else = .true.
        ip = ip + 1
        call guard_next(g, 0)
      else
        exit
      end if
      if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
      call expect_eos()
    end do
    call setlabel(lnext)
    call setlabel(lend)
    call end_construct('if', name, line)
    call guard_end(g)
    if (name /= ' ') nloop = nloop - 1
  end subroutine if_stmt

  ! if in a loop for several elements at once: all branches are executed. outer: mask of the statement;
  ! open: iterations without a true condition so far
  recursive subroutine masked_if(name, line, first)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line, first
    integer :: n, outer, open, this
    logical :: taken
    character(len=NAMELEN) :: e
    n = first
    outer = mask_slot
    open = outer
    this = 0
    taken = .false.
    if (.not. accept_name('then')) then
      call branch(.true.)
      call expect_eos()
      call finish()
      return
    end if
    call expect_eos()
    if (name /= ' ') call push_loop(C_OTHER, name, 0, newlabel())
    call branch(.false.)
    do
      e = block_end()
      if (e /= 'elseif' .and. e /= 'else') exit
      if (this /= 0) then
        n = temp(vector_bytes)
        call remove(this, open, n)
        if (gone) call remove(gone_slot, n, n)
        open = n
      end if
      if (e == 'elseif') then
        if (tk_text(ip) == 'else') ip = ip + 1
        ip = ip + 1
        call set_line(tk_line(ip))
        n = condition()
        if (.not. accept_name('then')) call fail("'then' expected" // found())
      else
        ip = ip + 1
        n = 0
      end if
      if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
      call expect_eos()
      call branch(.false.)
    end do
    call end_construct('if', name, line)
    if (name /= ' ') then
      call setlabel(loops(nloop)%exit)
      nloop = nloop - 1
    end if
    call finish()

  contains

    recursive subroutine branch(single)
      logical, intent(in) :: single
      integer :: kd, no, skip
      logical :: never
      never = taken
      this = 0
      if (n == 0 .or. never) then
        mask_slot = open
      else if (nd(n)%op == N_LCON) then
        mask_slot = open
        if (nd(n)%ival == 0) never = .true.
        if (nd(n)%ival /= 0) taken = .true.
      else
        call hoist_calls(n)
        call gen_mask(n, .false.)
        if (open /= 0) then
          call vload(vec_kind, frame(open))
          call vmask(.true.)
        end if
        this = temp(vector_bytes)
        call vstore(vec_kind, frame(this))
        mask_slot = this
      end if
      kd = vec_kind
      no = vec_loop
      if (never) then                      ! as usual, but it will not be executed
        skip = newlabel()
        call jmp(skip)
        vec_kind = 0
        vec_loop = 0
        mask_slot = 0
      end if
      if (single) then
        call action()
      else
        call block()
      end if
      if (never) then
        call setlabel(skip)
        vec_kind = kd
        vec_loop = no
      end if
    end subroutine branch

    subroutine finish()                    ! the iterations that go on
      mask_slot = outer
      if (.not. gone) return
      if (outer == 0) then
        mask_slot = rest_slot
        call remove(gone_slot, 0, rest_slot)
      else
        call remove(gone_slot, outer, outer)
      end if
    end subroutine finish

    subroutine remove(what, from, to)      ! to = from and not what
      integer, intent(in) :: what, from, to
      if (from == 0) then
        call load_ones()
      else
        call vload(vec_kind, frame(from))
      end if
      call vload(vec_kind, frame(what))
      call vbut_not()
      call vstore(vec_kind, frame(to))
    end subroutine remove
  end subroutine masked_if

  integer function condition()             ! ( logical scalar )
    call expect('(')
    condition = expr()
    call expect(')')
    call need_scalar(condition)
    if (nd(condition)%ty /= TY_LOG) call fail('logical expression expected')
  end function condition

  ! ---------------------------------------------------------------- where
  ! masks are kept in hidden allocatable arrays: the current mask and the elements still open
  ! outer: mask of the enclosing where construct or 0
  recursive subroutine where_stmt(name, line, outer)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line, outer
    integer :: m, n, open, start
    character(len=NAMELEN) :: e, inner
    logical :: last
    ip = ip + 1
    n = mask_expr()
    if (outer /= 0) then
      if (nd(n)%rank /= sy(outer)%rank) call fail('the masks of nested where constructs differ in rank')
      n = mk_logic(N_AND, mask_node(outer), n)
    end if
    m = hidden_mask(n)
    if (tk_type(ip) /= T_EOS) then         ! one-line form
      if (name /= ' ') call fail('a one-line where cannot be named')
      call masked_assignment(m)
      call free_mask(m)
      return
    end if
    call expect_eos()
    n = mk_logic(N_NOT, mask_node(m), 0)
    if (outer /= 0) n = mk_logic(N_AND, mask_node(outer), n)
    open = hidden_mask(n)
    last = .false.
    do
      do while (block_end() == ' ')
        call reserve()
        call set_line(tk_line(ip))
        if (is_assignment()) then
          call masked_assignment(m)
        else
          start = tk_line(ip)
          inner = ' '
          if (tk_type(ip) == T_NAME .and. tk_text(ip+1) == ':') then
            inner = get_name()
            ip = ip + 1
          end if
          if (.not. is_name('where')) call fail('only array assignments and where are allowed inside where')
          call where_stmt(inner, start, m)
          if (tk_type(ip-1) == T_EOS) cycle            ! behind end where
        end if
        call expect_eos()
      end do
      e = block_end()
      if (e /= 'elsewhere' .or. last) exit
      if (tk_text(ip) == 'else') ip = ip + 1
      ip = ip + 1
      call set_line(tk_line(ip))
      if (is_op('(')) then
        call assign_array(mask_node(m), mask_expr(), 0, .false.)
        call assign_array(mask_node(m), mk_logic(N_AND, mask_node(open), mask_node(m)), 0, .false.)
        call assign_array(mask_node(open), mk_logic(N_AND, mask_node(open), &
                          mk_logic(N_NOT, mask_node(m), 0)), 0, .false.)
      else
        last = .true.
        call assign_array(mask_node(m), mask_node(open), 0, .false.)
      end if
      if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
      call expect_eos()
    end do
    call end_construct('where', name, line)
    call free_mask(m)
    call free_mask(open)
  end subroutine where_stmt

  integer function mask_expr()             ! ( logical array )
    call expect('(')
    mask_expr = expr()
    call expect(')')
    if (nd(mask_expr)%ty /= TY_LOG .or. nd(mask_expr)%rank == 0) call fail('where needs a logical array')
  end function mask_expr

  integer function hidden_mask(n)          ! symbol of a new array holding the mask
    integer, intent(in) :: n
    integer :: s, d
    call more_symbols()
    nsym = nsym + 1
    s = nsym
    sy(s)%name = '(mask)'
    sy(s)%scope = curscope
    sy(s)%ty = TY_LOG
    sy(s)%rank = nd(n)%rank
    sy(s)%constshape = .false.
    sy(s)%alloc = .true.
    sy(s)%store = S_FRAME
    sy(s)%addr = temp(desc_size(nd(n)%rank))
    call store_const_word(frame(sy(s)%addr), 0)
    do d = 1, nd(n)%rank
      sy(s)%ext(d) = const_ext(n, d)       ! or -1, see masked_assignment
    end do
    call assign_array(mask_node(s), n, 0, .true.)
    hidden_mask = s
  end function hidden_mask

  integer function mask_node(s)
    integer, intent(in) :: s
    mask_node = mk(N_VAR, TY_LOG, 4)
    nd(mask_node)%sym = s
    nd(mask_node)%rank = sy(s)%rank
  end function mask_node

  subroutine free_mask(s)
    integer, intent(in) :: s
    call lea(EAX, desc_op(s, 0))
    call callrt(RT_DEALLOC)
    sy(s)%alloc = .false.                  ! not to be freed again at the end of the procedure
    sy(s)%store = 0
  end subroutine free_mask

  subroutine masked_assignment(m)
    integer, intent(in) :: m
    integer :: l, r, save_top, d
    type(header_t) :: none
    save_top = ftop
    if (tk_type(ip) /= T_NAME) call fail('assignment expected' // found())
    l = assigned_variable()
    if (nd(l)%rank /= sy(m)%rank) call fail('mask and assigned array differ in rank')
    do d = 1, nd(l)%rank
      if (sy(m)%ext(d) >= 0 .and. const_ext(l, d) >= 0 .and. sy(m)%ext(d) /= const_ext(l, d)) &
        call fail('mask and assigned array differ in shape')
    end do
    call expect('=')
    r = expr()
    if (other_elements(r, l, none)) call fail("where: '" // trim(sy(root_of(base_symbol(l)))%name) // &
      "' is assigned here, so only the same elements of it may be used on the right side")
    if (.not. defined_assignment(l, r, mask_node(m))) call assign_array(l, r, mask_node(m), .false.)
    ftop = save_top
  end subroutine masked_assignment

  ! ---------------------------------------------------------------- do
  recursive subroutine do_stmt(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: n, top, cyc, nstr0, begin, old, numbers(3), u, again, old_line
    integer, allocatable :: symbols(:)
    type(count_t) :: c
    type(vector_t) :: v
    logical :: iswhile
    iswhile = is_name('dowhile')
    ip = ip + 1
    if (.not. iswhile) then
      if (is_name('concurrent') .and. tk_text(ip+1) == '(') then
        ip = ip + 1
        call do_concurrent(name, line)
        return
      end if
      if (is_name('while') .and. tk_text(ip+1) == '(') then
        ip = ip + 1
        iswhile = .true.
      end if
    end if
    if (tk_type(ip) == T_INT) call fail('labelled do loops are not part of this language subset')
    if (nloop == MAXLOOP) call fail('loops nested too deeply')
    if (iswhile .or. tk_type(ip) == T_EOS) then
      top = newlabel()
      cyc = newlabel()
      nstr0 = nstr
      call push_loop(C_LOOP, name, cyc, newlabel())
      if (.not. iswhile) call setlabel(top)
      again = 0
      if (iswhile) then
        begin = ip
        old_line = check_line
        if (x64 .and. opt_registers .and. .not. opt_check) then
          n = condition()                  ! with a second test at the end there is one jump less
          if (.not. nd(n)%call .and. ip - begin < 60) again = begin
          ip = begin
        end if
        if (again == 0) call setlabel(top)
        n = condition()
        call gen_cond(n, loops(nloop)%exit, .false.)
        if (again /= 0) call setlabel(top)
      end if
      call expect_eos()
      call block()
      call end_construct('do', name, line)
      call setlabel(cyc)
      if (nstr > nstr0) call release_strings(strmark)
      if (again /= 0) then
        begin = ip
        ip = again
        call set_line(old_line)
        n = condition()
        call gen_cond(n, top, .true.)
        ip = begin
      else
        call jmp(top)
      end if
      call setlabel(loops(nloop)%exit)
    else
      may_vectorize = .true.
      call do_control(c)
      c%nstr = nstr
      call expect_eos()
      call push_loop(C_LOOP, name, c%cyc, c%done)
      if (c%vec) then                      ! the body is translated twice
        begin = ip
        allocate(symbols(nscope))
        symbols = sc(1:nscope)%lastsym
        old = nsym
        numbers = [ncounted, spent, spent_total]
        call pack_start(c, v)
        do u = 0, v%copies - 1
          copy_no = u
          ip = begin
          call block()
          call forget_symbols(old, symbols)
          ncounted = numbers(1)
          spent = numbers(2)
          spent_total = numbers(3)
        end do
        copy_no = 0
        call pack_end(c, v)
        call setlabel(c%top)
        ip = begin
      end if
      call block()
      call end_construct('do', name, line)
      call do_finish(c)
    end if
    nloop = nloop - 1
  end subroutine do_stmt

  ! ---------------------------------------------------------------- block
  recursive subroutine block_stmt(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: home, scope, s, lexit, oldmark
    logical :: strings
    ip = ip + 1
    call expect_eos()
    home = curscope
    scope = new_scope(name, SC_BLOCK, home)
    curscope = scope
    call spec_part()
    call find_interfaces(curscope)
    strings = .false.
    do s = sc(scope)%firstsym, nsym                         ! strings of variable length
      if (sy(s)%scope /= scope .or. sy(s)%isclone .or. sy(s)%lenn == 0 .or. sy(s)%rank > 0) cycle
      call string_storage(s)
      strings = .true.
    end do
    oldmark = strmark
    if (strings) then                      ! loops inside the block must not release them
      nstr = nstr + 1
      strmark = temp(WORD)
      call save_mark(strmark)
    end if
    call enter_scope(scope, line)
    lexit = newlabel()
    call push_loop(C_BLOCK, name, 0, lexit)
    loops(nloop)%scope = scope
    call block()
    call leave_scope(scope)
    call setlabel(lexit)
    if (strings) call release_strings(oldmark)
    strmark = oldmark
    call end_construct('block', name, line)
    nloop = nloop - 1
    curscope = home
  end subroutine block_stmt

  ! associate (name => selector, ...): another name for a variable, or the value of an expression
  recursive subroutine associate_stmt(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer, parameter :: MAXNAME = 50
    character(len=NAMELEN) :: names(MAXNAME)
    integer :: sel(MAXNAME), n, k, home, scope, lexit, oldmark, nstr0
    ip = ip + 1
    call expect('(')
    n = 0
    do                                     ! the names are not known in the selectors
      if (n == MAXNAME) call fail('too many associate names')
      n = n + 1
      names(n) = get_name()
      call expect('=>')
      sel(n) = expr()
      if (nd(sel(n))%rank > 0 .and. nd(sel(n))%op == N_VAR) then
        if (sy(nd(sel(n))%sym)%assumed_size) call fail('an assumed-size array cannot be a selector')
      end if
      if (.not. accept(',')) exit
    end do
    call expect(')')
    call expect_eos()
    home = curscope
    scope = new_scope(name, SC_BLOCK, home)
    curscope = scope
    nstr0 = nstr
    do k = 1, n
      call associate_name(names(k), sel(k))
    end do
    oldmark = strmark
    if (nstr > nstr0) then                 ! loops inside the construct must keep the strings
      strmark = temp(WORD)
      call save_mark(strmark)
    end if
    lexit = newlabel()
    call push_loop(C_BLOCK, name, 0, lexit)
    loops(nloop)%scope = scope
    call block()
    call leave_scope(scope)
    call setlabel(lexit)
    if (strmark /= oldmark) call release_strings(oldmark)
    strmark = oldmark
    call end_construct('associate', name, line)
    nloop = nloop - 1
    curscope = home
  end subroutine associate_stmt

  subroutine associate_name(name, n)
    character(len=*), intent(in) :: name
    integer, intent(in) :: n
    integer :: s, d, k, l
    logical :: alias
    type(opnd) :: o
    type(nest_t) :: c
    if (nd(n)%ty == TY_NONE) call fail('a value or variable is expected')
    alias = is_variable(n) .or. nd(n)%op == N_PTR
    if (nd(n)%op == N_CALL .and. nd(n)%rank > 0) alias = pointer_result(n)
    if (nd(n)%rank > 0) then
      if (nd(n)%op == N_VAR) alias = .true.          ! constant arrays need no copy either
      if (nd(n)%op == N_SUBSTR) alias = .false.
      if (nd(n)%op == N_SECT) alias = alias .and. .not. has_vector(n)
    end if
    s = new_symbol(name, C_VAR)
    sy(s)%ty = nd(n)%ty
    sy(s)%kd = nd(n)%kd
    sy(s)%rank = nd(n)%rank
    sy(s)%clen = nd(n)%clen
    if (sy(s)%ty /= TY_CHR) sy(s)%clen = 1
    if (alias) then
      sy(s)%selector = n
      sy(s)%root = root_of(base_symbol(n))
    end if
    if (nd(n)%rank == 0 .and. is_class(n)) then             ! (address, type) in the frame
      sy(s)%store = S_DUMMY
      sy(s)%poly = .true.
      sy(s)%addr = object_desc(n)
      if (owned_result(n)) call keep_result(sy(s)%addr, nd(n)%kd)
    else if (nd(n)%rank == 0 .and. owned_result(n)) then
      sy(s)%store = S_BASED
      sy(s)%bslot = object_desc(n)
      call keep_result(sy(s)%bslot, nd(n)%kd)
    else if (nd(n)%rank == 0 .and. nd(n)%ty == TY_CHR) then ! (address, length) in the frame
      sy(s)%store = S_DUMMY
      sy(s)%addr = temp(PAIR)
      call gen_chr(n)
      if (.not. alias) then
        call callrt(RT_SCOPY)
        nstr = nstr + 1
      end if
      call store_word(EAX, frame(sy(s)%addr))
      call store_word(EDX, frame(sy(s)%addr + WORD))
    else if (nd(n)%rank == 0 .and. alias) then
      sy(s)%store = S_BASED
      sy(s)%bslot = temp(WORD)
      call gen_addr(n, o)
      call lea(EAX, o)
      call store_word(EAX, frame(sy(s)%bslot))
    else if (nd(n)%rank == 0) then
      sy(s)%store = S_FRAME
      sy(s)%addr = temp(max(8, esize(s)))
      if (needs_init(sy(s)%ty, sy(s)%kd)) call init_object(whole_node(s), 1)
      sy(s)%nofinal = nd(n)%op /= N_CALL
      fresh = 3                            ! the result of a function lives until the end
      call store_value(whole_node(s), n)
      fresh = 0
    else if (alias) then                   ! a descriptor of its own
      sy(s)%constshape = .false.
      sy(s)%ashape = .true.
      sy(s)%store = S_DUMMY
      sy(s)%addr = temp(PAIR)
      sy(s)%dslot = temp(desc_size(sy(s)%rank))
      if (is_class(n)) then
        sy(s)%poly = .true.
        call type_word(n)
        call store_word(EAX, frame(sy(s)%addr + WORD))
      end if
      if (sy(s)%ty == TY_CHR) then
        call gen_len(n)
        call store_word(EDX, frame(sy(s)%addr + WORD))
      end if
      l = 0
      if (nd(n)%op == N_VAR) l = 1         ! a whole array keeps its lower bounds
      d = arr_desc(n, c, .false.)
      do k = 1, sy(s)%rank
        if (l == 1) then
          call copy_word(d + lb_at(k), sy(s)%dslot + lb_at(k))
        else
          call store_const_word(frame(sy(s)%dslot + lb_at(k)), 1)
        end if
      end do
      call lea(EAX, frame(d))
      call lea(EBX, frame(sy(s)%dslot))
      call load_imm(ECX, sy(s)%rank)
      call callrt(RT_ASHAPE)
    else                                   ! the value in an array on the heap
      if (sy(s)%ty == TY_CHR .and. sy(s)%clen < 0) &
        call fail('an array of strings whose length is not constant cannot be a selector yet')
      sy(s)%constshape = .false.
      sy(s)%alloc = .true.
      sy(s)%store = S_FRAME
      sy(s)%addr = temp(desc_size(sy(s)%rank))
      call store_const_word(frame(sy(s)%addr), 0)
      call assign_array(whole_node(s), n, 0, .true.)
      sy(s)%alloc = .false.
      sy(s)%automatic = .true.
      sy(s)%nofinal = .true.
    end if
    sy(s)%assoc = .true.
  end subroutine associate_name

  ! hidden variable of the current scope for the result of an allocatable function (descriptor d)
  subroutine keep_result(d, kd)
    integer, intent(in) :: d, kd
    call more_symbols()
    nsym = nsym + 1
    sy(nsym)%name = '(result)'
    sy(nsym)%scope = curscope
    sy(nsym)%ty = TY_DER
    sy(nsym)%kd = kd
    sy(nsym)%poly = .true.
    sy(nsym)%alloc = .true.
    sy(nsym)%store = S_FRAME
    sy(nsym)%addr = d
  end subroutine keep_result

  recursive integer function base_symbol(n) result(s)
    integer, intent(in) :: n
    if (nd(n)%op == N_COMP .or. nd(n)%op == N_SUBSTR) then
      s = base_symbol(nd(n)%a)
    else if (nd(n)%bind /= 0) then
      s = base_symbol(nd(n)%bind)
    else
      s = nd(n)%sym
    end if
  end function base_symbol

  ! ([integer ::] i = a:b[:c], ... [, mask]) of do concurrent and forall; ip is at the parenthesis.
  ! The indices get a scope of their own; the mask is evaluated for all values of the indices here
  recursive subroutine index_header(name, line, h)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    type(header_t), intent(out) :: h
    character(len=NAMELEN) :: names(MAXRANK)
    integer :: a(MAXRANK), b(MAXRANK), st(MAXRANK), kinds(MAXRANK)
    integer :: n, k, q, open, close, s, ty, kd, clen
    logical :: typed
    open = ip
    close = match_paren(ip)
    call expect('(')
    typed = is_type_name() .and. tk_text(ip+1) /= '='
    if (typed) then
      call type_spec(ty, kd, clen)
      if (ty /= TY_INT) call fail('an index must be an integer')
      kinds = kd
      call expect('::')
    end if
    n = 0
    do                                     ! index = first : last [: step]
      if (tk_type(ip) /= T_NAME .or. tk_type(ip+1) /= T_OP .or. tk_text(ip+1) /= '=') exit
      if (n == MAXRANK) call fail('too many indices')
      n = n + 1
      names(n) = get_name()
      do k = 1, n - 1
        if (names(k) == names(n)) call fail("index '" // trim(names(n)) // "' is given twice")
      end do
      if (.not. typed) then
        s = lookup(names(n))
        if (s == 0) call fail("'" // trim(names(n)) // "' is not declared; write (integer :: " // &
                              trim(names(n)) // ' = ...)')
        if (sy(s)%cls /= C_VAR .or. sy(s)%ty /= TY_INT .or. sy(s)%rank > 0) &
          call fail("'" // trim(names(n)) // "' must be a scalar integer variable")
        kinds(n) = sy(s)%kd
      end if
      ip = ip + 1
      a(n) = int_expr()
      call expect(':')
      b(n) = int_expr()
      st(n) = mk_int(1)
      if (accept(':')) st(n) = narrow(int_expr())
      if (nd(st(n))%op == N_ICON) then
        if (nd(st(n))%ival == 0) call fail('step is zero')
      end if
      if (ip == close) exit
      if (.not. accept(',')) call fail("',' or ')' expected" // found())
    end do
    if (n == 0) call fail('index = first : last expected' // found())
    if (ip < close) then
      q = ip                               ! start of the mask
    else
      q = close
    end if
    call index_in_bounds(names, n, open + 1, q)
    h%home = curscope
    h%scope = new_scope(name, SC_BLOCK, h%home)
    do k = 1, n                            ! all bounds are evaluated first
      call hoist(a(k))
      call hoist(b(k))
      call hoist(st(k))
      if (k == n) cycle
      call keep_limit(a(k))                ! those of the inner loops are used again
      call keep_limit(b(k))
      call keep_limit(st(k))
    end do
    curscope = h%scope
    h%n = n
    h%a(1:n) = a(1:n)
    h%b(1:n) = b(1:n)
    h%st(1:n) = st(1:n)
    do k = 1, n
      s = new_symbol(names(k), C_VAR)
      h%idx(k) = s
      sy(s)%ty = TY_INT
      sy(s)%kd = kinds(k)
      sy(s)%store = S_FRAME
      sy(s)%addr = temp(8)
      sy(s)%loopvar = .true.
      h%c(k)%s = s
      h%c(k)%step = 1
      if (nd(st(k))%op == N_ICON) h%c(k)%step = nd(st(k))%ival
    end do
    conc_depth = conc_depth + 1
    if (ip < close) then                   ! --- mask
      h%mask_at = ip
      h%mask_end = close
      call more_symbols()
      nsym = nsym + 1
      s = nsym
      h%mask = s
      sy(s)%name = '(mask)'
      sy(s)%scope = h%scope
      sy(s)%ty = TY_LOG
      sy(s)%rank = 1
      sy(s)%constshape = .false.
      sy(s)%alloc = .true.
      sy(s)%store = S_FRAME
      sy(s)%addr = temp(desc_size(1))
      call store_const_word(frame(sy(s)%addr), 0)
      h%pos = temp(WORD)
    end if
    ip = close + 1
  end subroutine index_header

  subroutine keep_limit(n)                 ! the variable n may change in the body
    integer, intent(inout) :: n
    integer :: t
    if (nd(n)%op /= N_VAR) return
    if (sy(nd(n)%sym)%cls == C_PARAM) return
    t = leaf_node(N_TMP, TY_INT, nd(n)%kd, 0, temp(8))
    call store_value(t, n)
    n = copy_leaf(t)
  end subroutine keep_limit

  subroutine evaluate_mask(h, line)        ! one logical value for every iteration, before the first one
    type(header_t), intent(inout) :: h
    integer, intent(in) :: line
    integer :: k, t, total, save_ip, kd
    if (h%mask == 0) return
    save_ip = ip
    kd = count_kind(h)
    total = mk_integer(1_i8, kd)
    do k = 1, h%n
      total = raw(N_MUL, TY_INT, kd, total, iterations(h, k, kd))
    end do
    t = temp(PAIR)
    call store_const_word(frame(t), 1)
    call gen_index(total)
    call store_word(EAX, frame(t + WORD))
    call allocate_call(h%mask, t, 0)
    call check_status(line)
    call store_const_word(frame(h%pos), 0)
    call heads(h)
    k = mask_expression(h)
    call inc_word(frame(h%pos))
    call store_value(mask_element(h), k)
    call tails(h)
    ip = save_ip
  end subroutine evaluate_mask

  integer function mask_expression(h) result(mask)
    type(header_t), intent(in) :: h
    ip = h%mask_at
    mask = expr()
    if (nd(mask)%ty /= TY_LOG .or. nd(mask)%rank /= 0) call fail('the mask must be a logical scalar')
    if (ip /= h%mask_end) call fail("')' expected" // found())
  end function mask_expression

  subroutine heads(h)                      ! start of the loops; the last index changes most slowly
    type(header_t), intent(inout) :: h
    integer :: i, p
    do i = h%n, 1, -1
      p = 0
      if (nd(h%st(i))%op /= N_ICON) p = copy_node(h%st(i))
      if (i == 1 .and. h%plain) then
        may_vectorize = .true.
        independent = .true.
      end if
      call do_head(h%c(i), copy_node(h%a(i)), copy_node(h%b(i)), p)
      h%c(i)%nstr = nstr
    end do
  end subroutine heads

  integer function count_kind(h)           ! 8 if there is an index of this kind, except for 32-bit programs
    type(header_t), intent(in) :: h
    integer :: k
    count_kind = 4
    do k = 1, h%n
      if (x64 .and. sy(h%idx(k))%kd == 8) count_kind = 8
    end do
  end function count_kind

  integer function iterations(h, k, kd) result(n)          ! of the index k
    type(header_t), intent(in) :: h
    integer, intent(in) :: k, kd
    integer :: a, b, st, t
    a = convert(copy_node(h%a(k)), TY_INT, kd)
    b = convert(copy_node(h%b(k)), TY_INT, kd)
    st = convert(copy_node(h%st(k)), TY_INT, kd)
    t = raw(N_DIV, TY_INT, kd, raw(N_ADD, TY_INT, kd, raw(N_SUB, TY_INT, kd, b, a), st), copy_node(st))
    n = raw(N_INTR, TY_INT, kd, mk_integer(0_i8, kd), 0)
    nd(n)%ival = I_MAX
    nd(nd(n)%a)%next = t
  end function iterations

  subroutine masked_heads(h)               ! the same, leaving out what the mask excludes
    type(header_t), intent(inout) :: h
    integer :: total, k, kd
    if (h%mask /= 0 .and. h%offset == 0) call store_const_word(frame(h%pos), 0)
    if (h%mask /= 0 .and. h%offset /= 0) then              ! some of the iterations of the last index
      kd = count_kind(h)
      total = leaf_node(N_TMP, TY_INT, kd, 0, h%offset)
      do k = 1, h%n - 1
        total = raw(N_MUL, TY_INT, kd, total, iterations(h, k, kd))
      end do
      call gen_index(total)
      call store_word(EAX, frame(h%pos))
    end if
    call heads(h)
    if (h%mask == 0) return
    call inc_word(frame(h%pos))
    call gen_cond(mask_element(h), h%c(1)%cyc, .false.)
  end subroutine masked_heads

  subroutine tails(h)
    type(header_t), intent(in) :: h
    integer :: k
    do k = 1, h%n
      call do_finish(h%c(k))
      sy(h%idx(k))%loopvar = .true.        ! it stays protected until the end of the construct
    end do
  end subroutine tails

  integer function mask_element(h) result(n)
    type(header_t), intent(in) :: h
    n = mk(N_ELEM, TY_LOG, 4)
    nd(n)%sym = h%mask
    nd(n)%a = leaf_node(N_TMP, TY_INT, count_kind(h), 0, h%pos)
  end function mask_element

  ! do concurrent (header) [locality]. The iterations are executed one after the other
  recursive subroutine do_concurrent(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: k, old_scope, old_first, old_shared, ncopy, first(MAXARG), from(MAXARG), begin, old, numbers(3), u, &
      gpu_done, inner_none, inner_first, outer_n, outer_sym(MAXREDUCE), outer_op(MAXREDUCE)
    integer, allocatable :: symbols(:)
    type(header_t) :: h
    type(vector_t) :: v
    type(par_t) :: par
    call index_header(name, line, h)
    ! --- locality
    old_scope = none_scope
    old_first = none_first
    old_shared = nshared
    ncopy = 0
    outer_n = nreduce                      ! this construct may be inside of another one, also by an inline function
    outer_sym = re_sym
    outer_op = re_op
    nreduce = 0
    call locality()
    call expect_eos()
    call gpu_construct(h, name, line, ncopy, first, from, gpu_done)
    if (opt_parallel) main_locals = main_locals + 1
    call scan_construct(h, line, ncopy, first, from, par)
    if (h%mask /= 0) then                  ! names in the header mean the variables outside
      call outer_names(.true.)
      call evaluate_mask(h, line)
      call outer_names(.false.)
    end if
    if (par%on) call par_begin(par, h)
    h%plain = h%mask == 0 .and. ncopy == 0
    call masked_heads(h)
    do k = 1, ncopy                        ! local, local_init
      if (needs_init(sy(first(k))%ty, sy(first(k))%kd)) &
        call init_object(whole_node(first(k)), total_size(first(k)))
      if (from(k) == 0) cycle
      if (sy(first(k))%rank == 0) then
        call store_value(whole_node(first(k)), whole_node(from(k)))
      else
        call assign_array(whole_node(first(k)), whole_node(from(k)), 0, .false.)
      end if
    end do
    call push_loop(C_CONC, name, h%c(1)%cyc, 0)
    if (h%c(1)%vec) then
      begin = ip
      allocate(symbols(nscope))
      symbols = sc(1:nscope)%lastsym
      old = nsym
      numbers = [ncounted, spent, spent_total]
      call pack_start(h%c(1), v)
      do u = 0, v%copies - 1
        copy_no = u
        ip = begin
        call block()
        call forget_symbols(old, symbols)
        ncounted = numbers(1)
        spent = numbers(2)
        spent_total = numbers(3)
      end do
      copy_no = 0
      call pack_end(h%c(1), v)
      call setlabel(h%c(1)%top)
      ip = begin
    end if
    call block()
    call end_construct('do', name, line)
    nloop = nloop - 1
    call tails(h)
    if (par%on) call par_end(par)
    nreduce = outer_n
    re_sym = outer_sym
    re_op = outer_op
    if (opt_parallel) main_locals = main_locals - 1
    if (gpu_done /= 0) call setlabel(gpu_done)
    none_scope = old_scope
    none_first = old_first
    nshared = old_shared
    conc_depth = conc_depth - 1
    call leave_scope(h%scope)
    curscope = h%home

  contains

    subroutine outer_names(on)             ! hide the local variables and forget default(none)
      logical, intent(in) :: on
      integer :: i
      if (on) then
        inner_none = none_scope
        inner_first = none_first
        none_scope = old_scope
        none_first = old_first
      else
        none_scope = inner_none
        none_first = inner_first
      end if
      do i = 1, ncopy
        associate (c => sy(first(i))%name(1:1))
          c = achar(ieor(iachar(c), 64))   ! no longer a letter, and back
        end associate
      end do
    end subroutine outer_names

    subroutine locality()
      character(len=NAMELEN) :: what, nm
      integer :: i, v, newsym, op
      do while (tk_type(ip) == T_NAME)
        what = get_name()
        call expect('(')
        select case (what)
        case ('default')
          if (.not. accept_name('none')) call fail("default(none) expected" // found())
          none_scope = h%scope
          none_first = old_shared + 1
        case ('shared', 'local', 'local_init', 'reduce')
          if (what == 'reduce') then
            call reduce_operator(op)
          end if
          do
            nm = get_name()
            do i = 1, h%n
              if (sy(h%idx(i))%name == nm) call fail("index '" // trim(nm) // "' cannot have a locality")
            end do
            v = search(nm, h%home, .false.)
            if (v == 0) call fail("'" // trim(nm) // "' is not declared")
            if (sy(v)%cls /= C_VAR) call fail("'" // trim(nm) // "' is not a variable")
            if (find_in(nm, h%scope) /= 0) call fail("the locality of '" // trim(nm) // "' is given twice")
            do i = old_shared + 1, nshared
              if (shared(i) == v) call fail("the locality of '" // trim(nm) // "' is given twice")
            end do
            if (what == 'shared' .or. what == 'reduce') then
              if (what == 'reduce') then
                call check_definable(whole_node(v))
                select case (op)
                case (RE_ADD, RE_MUL)
                  if (.not. numeric(sy(v)%ty)) call fail("'" // trim(nm) // "' is not numeric")
                case (RE_MAX, RE_MIN)
                  if (sy(v)%ty /= TY_INT .and. sy(v)%ty /= TY_REAL) &
                    call fail("'" // trim(nm) // "' is neither integer nor real")
                case (RE_IAND, RE_IOR, RE_IEOR)
                  if (sy(v)%ty /= TY_INT) call fail("'" // trim(nm) // "' is not an integer")
                case default
                  if (sy(v)%ty /= TY_LOG) call fail("'" // trim(nm) // "' is not logical")
                end select
                nreduce = nreduce + 1
                if (nreduce <= MAXREDUCE) then
                  re_sym(nreduce) = v
                  re_op(nreduce) = op
                end if
              end if
              if (nshared == MAXSHARED) call fail('too many shared variables')
              nshared = nshared + 1
              shared(nshared) = v
            else
              do i = h%mask_at, h%mask_end - 1
                if (what == 'local_init' .or. h%mask_at == 0) exit
                if (tk_type(i) == T_NAME .and. tk_text(i) == nm .and. tk_text(i-1) /= '%' .and. tk_text(i+1) /= '=') &
                  call fail("'" // trim(nm) // "' cannot be local: it is used in the mask")
              end do
              if (sy(v)%intent == 1) call fail("intent(in) argument '" // trim(nm) // "' cannot be local")
              if (sy(v)%poly) call fail("class variable '" // trim(nm) // "' cannot be local")
              if (sy(v)%pointer) call fail("pointer '" // trim(nm) // "' cannot be local")
              if (sy(v)%alloc) call fail("allocatable variable '" // trim(nm) // "' cannot be local")
              if (.not. sy(v)%constshape .or. sy(v)%clen < 0 .or. sy(v)%assoc .or. &
                  has_alloc_comp(sy(v)%ty, sy(v)%kd)) &
                call fail("'" // trim(nm) // "' cannot be local: its size must be constant")
              newsym = new_symbol(nm, C_VAR)
              sy(newsym)%ty = sy(v)%ty
              sy(newsym)%kd = sy(v)%kd
              sy(newsym)%clen = sy(v)%clen
              sy(newsym)%rank = sy(v)%rank
              sy(newsym)%lb = sy(v)%lb
              sy(newsym)%ext = sy(v)%ext
              i = total_size(newsym) * esize(newsym)
              if (sc(owner(curscope))%kind == SC_PROC .or. (opt_parallel .and. i <= LARGE)) then
                sy(newsym)%store = S_FRAME
                sy(newsym)%addr = temp(i)
              else
                sy(newsym)%store = S_BSS
                sy(newsym)%addr = bss_alloc(i)
              end if
              if (ncopy == MAXARG) call fail('too many local variables')
              ncopy = ncopy + 1
              first(ncopy) = newsym
              from(ncopy) = 0
              if (what == 'local_init') from(ncopy) = v
            end if
            if (.not. accept(',')) exit
          end do
        case default
          call fail('local, local_init, shared, reduce or default(none) expected')
        end select
        call expect(')')
      end do
    end subroutine locality

    subroutine reduce_operator(op)         ! + : or max : ...; on the CPU executed in order, nothing else to do
      integer, intent(out) :: op
      op = 0
      select case (tk_text(ip))
      case ('+')
        op = RE_ADD
      case ('*')
        op = RE_MUL
      case ('.and.')
        op = RE_AND
      case ('.or.')
        op = RE_OR
      case ('.eqv.')
        op = RE_EQV
      case ('.neqv.')
        op = RE_NEQV
      case ('max')
        op = RE_MAX
      case ('min')
        op = RE_MIN
      case ('iand')
        op = RE_IAND
      case ('ior')
        op = RE_IOR
      case ('ieor')
        op = RE_IEOR
      end select
      if (op == 0) call fail('reduction operator expected' // found())
      ip = ip + 1
      call expect(':')
    end subroutine reduce_operator
  end subroutine do_concurrent

  ! [name:] forall (header) assignments: every assignment is carried out for all values of the
  ! indices before the next one. Seen as a masked array assignment, not as a loop: the
  ! assigned variable may only be used with the very element that is assigned
  recursive subroutine forall_stmt(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    type(header_t) :: h
    ip = ip + 1
    call index_header(name, line, h)
    call evaluate_mask(h, line)
    if (tk_type(ip) /= T_EOS) then
      if (name /= ' ') call fail('a one-line forall cannot be named')
      call forall_assignment(h)
    else
      call expect_eos()
      do while (block_end() == ' ')
        call set_line(tk_line(ip))
        call forall_assignment(h)
        call expect_eos()
      end do
      call end_construct('forall', name, line)
    end if
    conc_depth = conc_depth - 1
    call leave_scope(h%scope)
    curscope = h%home
  end subroutine forall_stmt

  recursive subroutine forall_assignment(h)
    type(header_t), intent(inout) :: h
    integer :: l, r, k, s, save_top, save_nodes
    character(len=NAMELEN) :: nm
    save_top = ftop
    save_nodes = nnode
    if (is_name('forall') .and. lookup('forall') == 0) call fail('write all indices in one forall')
    if (is_name('where') .and. lookup('where') == 0) call fail('where cannot be used inside forall')
    if (.not. is_assignment()) call fail('only assignments are allowed inside forall')
    call masked_heads(h)
    l = assigned_variable()
    call expect('=')
    r = expr()
    s = root_of(base_symbol(l))
    nm = sy(s)%name
    do k = 1, h%n
      if (.not. mentions(l, h%idx(k))) call fail("forall: index '" // trim(sy(h%idx(k))%name) // &
        "' does not select the assigned element")
    end do
    if (other_elements(r, l, h) .or. in_subscripts(l, s)) call fail("forall: '" // trim(nm) // &
      "' is assigned here, so only the same element of it may be used; use an array assignment instead")
    call check_calls(l, s)
    call check_calls(r, s)
    forall_var = s
    if (.not. defined_assignment(l, r, 0)) call assign(l, r)
    forall_var = 0
    call tails(h)
    ftop = save_top
    nnode = save_nodes
  end subroutine forall_assignment

  recursive logical function in_subscripts(l, s) result(r)    ! is variable s used in the subscripts of l?
    integer, intent(in) :: l, s
    if (nd(l)%op == N_COMP) then
      r = in_subscripts(nd(l)%a, s)
    else if (nd(l)%op == N_SUBSTR) then
      r = in_subscripts(nd(l)%a, s) .or. mentions(nd(l)%b, s) .or. mentions(nd(l)%c, s)
    else
      r = mentions(nd(l)%a, s)
      if (nd(l)%bind /= 0) r = r .or. in_subscripts(nd(l)%bind, s)
    end if
  end function in_subscripts

  ! does expression n use elements of the variable assigned by l other than the one assigned?
  ! With h: inside the loops of a forall. Without: array assignment in a where construct
  recursive logical function other_elements(n, l, h) result(r)
    integer, intent(in) :: n, l
    type(header_t), intent(in) :: h
    integer :: k, i, part(3), ln, ll
    r = .false.
    if (n == 0) return
    if (h%n == 0) then                     ! evaluated before the first element is stored
      if (nd(n)%rank == 0) return
      select case (nd(n)%op)               ! the elements are rearranged or combined
      case (N_ARRC, N_XFORM, N_RED)
        r = .true.
      case (N_CALL)
        r = .not. pr(sy(nd(n)%sym)%proc)%elemental
      end select
      if (r) then
        r = mentions(nd(n)%a, root_of(base_symbol(l))) .or. mentions(nd(n)%b, root_of(base_symbol(l))) .or. &
            mentions(nd(n)%c, root_of(base_symbol(l)))
        return
      end if
    end if
    if (is_variable(n)) then
      if (root_of(base_symbol(n)) == root_of(base_symbol(l))) then
        if (same_elements(n, l) .or. disjoint(n, l)) return
        ln = element_of(n)
        ll = element_of(l)
        if (ln /= n .and. ll /= l) then    ! other components of the same element
          r = .not. same_item(ln, ll)
          do k = 1, h%n
            if (.not. mentions(ll, h%idx(k))) r = .true.
          end do
          return
        end if
        r = .true.
        return
      end if
      if (h%n > 0) then
        if (same_storage(n, l)) call fail("forall: '" // trim(sy(base_symbol(n))%name) // "' could share storage with '" // &
          trim(sy(root_of(base_symbol(l)))%name) // "', which is assigned here")
      end if
      r = in_subscripts(n, root_of(base_symbol(l))) .and. h%n > 0
      return
    end if
    part = [nd(n)%a, nd(n)%b, nd(n)%c]
    do k = 1, 3
      i = part(k)
      do while (i /= 0)
        if (other_elements(i, l, h)) then
          r = .true.
          return
        end if
        i = nd(i)%next
      end do
    end do
  end function other_elements

  logical function same_elements(a, b)     ! a(:) is the same as a
    integer, intent(in) :: a, b
    same_elements = same_item(a, b)
    if (.not. same_elements .and. same_object(a, b)) same_elements = whole(a) .and. whole(b)
  end function same_elements

  logical function whole(n)
    integer, intent(in) :: n
    integer :: i
    whole = nd(n)%op == N_VAR
    if (nd(n)%op /= N_SECT) return
    i = nd(n)%a
    do while (i /= 0)
      if (nd(i)%op /= N_TRIP .or. nd(i)%a /= 0 .or. nd(i)%b /= 0 .or. nd(i)%c /= 0) return
      i = nd(i)%next
    end do
    whole = .true.
  end function whole

  ! forall: a function that could read variable s behind our back must be simple
  recursive subroutine check_calls(n, s)
    integer, intent(in) :: n, s
    if (n == 0) return
    if (nd(n)%op == N_CALL) call check_reach(nd(n)%sym, s)
    call check_calls(nd(n)%a, s)
    call check_calls(nd(n)%b, s)
    call check_calls(nd(n)%c, s)
    call check_calls(nd(n)%bind, s)
    call check_calls(nd(n)%next, s)
  end subroutine check_calls

  subroutine check_reach(f, s)             ! f: procedure symbol, s: variable
    integer, intent(in) :: f, s
    integer :: p, u, home
    p = sy(f)%proc
    if (pr(p)%simple) return
    if (is_indirect(f) .or. sy(f)%vslot >= 0) call fail("forall: '" // trim(sy(f)%name) // "' could use '" // trim(sy(s)%name) // &
                                  "', which is assigned here; it needs a simple interface")
    home = owner(sy(s)%scope)
    u = pr(p)%scope
    do while (u /= 0 .and. u /= home)      ! host association
      if (sc(u)%kind == SC_MODULE) exit
      u = sc(u)%parent
    end do
    if (u == 0) return
    if (sc(home)%kind == SC_MODULE) then
      if (sc(u)%kind == SC_MODULE .and. u < home .and. .not. has_submodules) return   ! an earlier module cannot use it
    else if (u /= home) then
      return
    end if
    call fail("forall: '" // trim(sy(f)%name) // "' could use '" // trim(sy(s)%name) // &
              "', which is assigned here; make it a simple procedure")
  end subroutine check_reach

  recursive integer function element_of(n) result(e)      ! the object that component n belongs to
    integer, intent(in) :: n
    e = n
    if (nd(n)%op == N_COMP .or. nd(n)%op == N_SUBSTR) then
      e = element_of(nd(n)%a)
    else if (nd(n)%bind /= 0) then
      e = element_of(nd(n)%bind)
    end if
  end function element_of

  integer function copy_node(n)            ! generating code may change a node
    integer, intent(in) :: n
    copy_node = mk(nd(n)%op, nd(n)%ty, nd(n)%kd)
    nd(copy_node) = nd(n)
  end function copy_node

  ! the bounds (tokens from the opening parenthesis up to q) cannot use the indices
  subroutine index_in_bounds(names, n, from, q)
    character(len=*), intent(in) :: names(:)
    integer, intent(in) :: n, from, q
    integer :: i, k
    do i = from, q - 1
      if (tk_type(i) /= T_NAME) cycle
      if (tk_text(i+1) == '=' .or. tk_text(i-1) == '%') cycle
      do k = 1, n
        if (tk_text(i) == names(k)) call fail("index '" // trim(names(k)) // "' cannot be used in the bounds")
      end do
    end do
  end subroutine index_in_bounds

  subroutine leave_blocks(target)          ! on the way out to construct number target
    integer, intent(in) :: target
    integer :: k
    do k = nloop, target, -1
      if (loops(k)%kind == C_BLOCK) call leave_scope(loops(k)%scope)
    end do
  end subroutine leave_blocks

  subroutine push_loop(kind, name, lcycle, lexit)
    integer, intent(in) :: kind
    character(len=*), intent(in) :: name
    integer, intent(in) :: lcycle, lexit
    integer :: k
    if (nloop == MAXLOOP) call fail('constructs nested too deeply')
    if (name /= ' ') then
      do k = first_loop, nloop
        if (loops(k)%name == name) call fail("an enclosing construct is already named '" // trim(name) // "'")
      end do
    end if
    nloop = nloop + 1
    loops(nloop)%kind = kind
    loops(nloop)%scope = 0
    loops(nloop)%name = name
    loops(nloop)%cycle = lcycle
    loops(nloop)%exit = lexit
  end subroutine push_loop

  ! ---------------------------------------------------------------- select case
  ! select type ([name =>] object); type is (...), class is (...), class default. ip is at (
  recursive subroutine select_type_stmt(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer, parameter :: MAXGUARD = 100
    integer :: kind(MAXGUARD), type(MAXGUARD), label(MAXGUARD)       ! kind: 1 type is, 2 class is, 3 default
    integer :: ty(MAXGUARD)                ! type of the guard; type: its kind
    integer :: n, d, k, j, m, s, home, scope, ltest, lend, best, declared, rank, w, q, clen
    character(len=NAMELEN) :: nm
    call expect('(')
    nm = ' '
    if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=>') then
      nm = get_name()
      ip = ip + 1
      n = expr()
    else
      if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == ')') nm = tk_text(ip)
      n = expr()
      if (nm == ' ') call fail('give the object a name: select type (name => object)')
    end if
    call expect(')')
    if (.not. is_class(n)) call fail('select type needs a polymorphic object (class)')
    if (owned_result(n)) call fail('give the result of this function a name with associate, or assign it, before select type')
    call expect_eos()
    declared = nd(n)%kd
    rank = nd(n)%rank
    if (rank == 0) d = object_desc(n)
    if (rank > 0) d = typed_desc(n)
    w = d + type_at(rank)                  ! frame word with the type
    q = 0
    if (rank > 0) then                     ! for class is: like an argument
      q = temp(PAIR)
      call copy_word(w, q + WORD)
    end if
    if (sy(nd(n)%sym)%alloc .and. opt_check .and. nd(n)%op == N_VAR) call need_target(d)
    ltest = newlabel()
    lend = newlabel()
    if (name /= ' ') call push_loop(C_OTHER, name, 0, lend)
    call jmp(ltest)
    m = 0
    home = curscope
    do while (block_end() == 'typeguard')
      if (m == MAXGUARD) call fail('too many blocks in select type')
      m = m + 1
      kind(m) = 1
      if (tk_text(ip) == 'class') kind(m) = 2
      type(m) = declared
      ty(m) = TY_DER
      clen = 1
      ip = ip + 1
      if (accept_name('default')) then
        kind(m) = 3
      else
        ip = ip + 1
        call expect('(')
        if (kind(m) == 1 .and. is_type_name()) then
          if (declared /= ANY_TYPE) call fail('an intrinsic type is only possible for class(*)')
          call type_spec(ty(m), type(m), clen)
          if (ty(m) == TY_CHR .and. clen /= -1) call fail('the length must be *: type is (character(len=*))')
          call expect(')')
        else
          k = lookup(tk_text(ip))
          if (k /= 0) then
            if (sy(k)%cls /= C_TYPE) k = 0
          end if
          if (k == 0) call fail("type '" // trim(tk_text(ip)) // "' is not defined")
          ip = ip + 1
          type(m) = with_parameters((sy(k)%kd))
          k = ts_lens
          do while (k /= 0)
            if (nd(k)%op /= N_ABSENT) call fail('the length parameters must be * here')
            k = nd(k)%next
          end do
          call expect(')')
          if (.not. extends(type(m), declared)) &
            call fail('type(' // trim(td(type(m))%name) // ') is not an extension of type(' // trim(td(declared)%name) // ')')
          if (kind(m) == 1 .and. td(type(m))%abstract) call fail('no object has an abstract type; use class is')
        end if
      end if
      if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
      do j = 1, m - 1
        if (kind(j) == kind(m) .and. type(j) == type(m) .and. ty(j) == ty(m)) call fail('this case occurs twice')
      end do
      call expect_eos()
      label(m) = newlabel()
      call setlabel(label(m))
      scope = new_scope(' ', SC_BLOCK, home)
      curscope = scope
      s = new_symbol(nm, C_VAR)
      sy(s)%ty = ty(m)
      sy(s)%kd = type(m)
      sy(s)%clen = clen
      sy(s)%rank = rank
      sy(s)%assoc = .true.
      sy(s)%selector = n
      sy(s)%root = root_of(base_symbol(n))
      if (rank > 0) then
        sy(s)%constshape = .false.
        sy(s)%ashape = .true.
        sy(s)%store = S_DUMMY
        sy(s)%addr = q
        sy(s)%dslot = d
        sy(s)%poly = kind(m) /= 1
      end if
      if (ty(m) == TY_CHR) then            ! the length is the size of the dynamic type
        sy(s)%store = S_DUMMY
        sy(s)%addr = temp(PAIR)
        call copy_word(d, sy(s)%addr)
        call load_word(EAX, frame(w))
        call load_int(EAX, indirect(EAX, 0))
        call store_word(EAX, frame(sy(s)%addr + WORD))
      else if (rank > 0) then
        continue
      else if (kind(m) == 1) then
        sy(s)%store = S_BASED
        sy(s)%bslot = d
      else
        sy(s)%store = S_DUMMY
        sy(s)%addr = d
        sy(s)%poly = .true.
      end if
      call block()
      curscope = home
      call jmp(lend)
    end do
    ! exact types first, then the most special class
    call setlabel(ltest)
    do k = 1, m
      if (kind(k) /= 1) cycle
      if (ty(k) == TY_CHR) then            ! any length
        call load_word(EAX, frame(w))
        call static_type(EBX, TY_CHR, 1, -1)
        call callrt(RT_EXTENDS)
        call test_reg(EAX)
        call jcc(CC_NE, label(k))
        cycle
      end if
      call static_type(EAX, ty(k), type(k), 0)
      call load_op_word(OP_CMP, EAX, frame(w))
      call jcc(CC_E, label(k))
    end do
    do
      best = 0
      do k = 1, m
        if (kind(k) /= 2) cycle
        if (best /= 0) then
          if (.not. extends(type(k), type(best))) cycle
        end if
        best = k
      end do
      if (best == 0) exit
      kind(best) = 0
      call load_word(EAX, frame(w))
      call load_type_info(EBX, type(best))
      call callrt(RT_EXTENDS)
      call test_reg(EAX)
      call jcc(CC_NE, label(best))
    end do
    do k = 1, m
      if (kind(k) == 3) call jmp(label(k))
    end do
    call setlabel(lend)
    call end_construct('select', name, line)
    if (name /= ' ') nloop = nloop - 1
  end subroutine select_type_stmt

  recursive subroutine select_stmt(name, line)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    integer :: n, sel, s, lend, lnext, lbody, ldefault, lo, hi, ncase
    type(range_t), allocatable :: cases(:)
    ip = ip + 1
    if (tk_text(ip-1) == 'select') then
      if (is_name('type') .and. tk_text(ip+1) == '(') then
        ip = ip + 1
        call select_type_stmt(name, line)
        return
      end if
      if (is_name('generic')) call fail('select generic is only possible for an argument of a generic procedure')
      if (.not. accept_name('case')) call fail("'select case' or 'select type' expected")
    end if
    call expect('(')
    n = expr()
    call expect(')')
    call need_scalar(n)
    if (.not. any(nd(n)%ty == [TY_INT, TY_LOG, TY_CHR])) &
      call fail('select case needs an integer, logical or character expression')
    call expect_eos()
    allocate (cases(16))
    ncase = 0
    if (nd(n)%ty == TY_CHR) then
      if (nd(n)%op /= N_VAR) call hoist(n)
      sel = n
    else                                   ! keep the value in a hidden variable
      call more_symbols()
      nsym = nsym + 1
      s = nsym
      sy(s)%name = '(select)'
      sy(s)%scope = curscope
      sy(s)%ty = nd(n)%ty
      sy(s)%kd = nd(n)%kd
      sy(s)%store = S_FRAME
      sy(s)%addr = temp(8)
      sel = mk(N_VAR, nd(n)%ty, nd(n)%kd)
      nd(sel)%sym = s
      call store_value(sel, n)
    end if
    lend = newlabel()
    lnext = newlabel()
    ldefault = 0
    if (name /= ' ') call push_loop(C_OTHER, name, 0, lend)
    call jmp(lnext)
    do while (block_end() == 'case')
      ip = ip + 1
      call setlabel(lnext)
      lnext = newlabel()
      lbody = newlabel()
      if (accept_name('default')) then
        if (ldefault /= 0) call fail("second 'case default'")
        ldefault = lbody
      else
        call expect('(')
        do
          lo = 0
          hi = 0
          if (.not. is_op(':')) lo = case_value(sel)
          if (accept(':')) then
            if (nd(sel)%ty == TY_LOG) call fail('no ranges for logical cases')
            if (.not. (is_op(',') .or. is_op(')'))) hi = case_value(sel)
            if (lo == 0 .and. hi == 0) call fail('case value expected')
            call note_case(cases, ncase, lo, hi)
            if (lo == 0) then
              call gen_cond(mk_cmp(K_LE, sel, hi), lbody, .true.)
            else if (hi == 0) then
              call gen_cond(mk_cmp(K_GE, sel, lo), lbody, .true.)
            else
              call gen_cond(mk_logic(N_AND, mk_cmp(K_GE, sel, lo), mk_cmp(K_LE, sel, hi)), lbody, .true.)
            end if
          else if (nd(sel)%ty == TY_LOG) then
            call note_case(cases, ncase, lo, lo)
            call gen_cond(sel, lbody, nd(lo)%ival /= 0)
          else
            call note_case(cases, ncase, lo, lo)
            call gen_cond(mk_cmp(K_EQ, sel, lo), lbody, .true.)
          end if
          if (accept(')')) exit
          call expect(',')
        end do
      end if
      call jmp(lnext)
      call setlabel(lbody)
      if (name /= ' ' .and. is_name(trim(name))) ip = ip + 1
      call expect_eos()
      call block()
      call jmp(lend)
    end do
    call setlabel(lnext)
    if (ldefault /= 0) call jmp(ldefault)
    call setlabel(lend)
    call end_construct('select', name, line)
    if (name /= ' ') nloop = nloop - 1
  end subroutine select_stmt

  ! the ranges of all cases of a construct must not overlap; lo or hi may be 0
  subroutine note_case(cases, n, lo, hi)
    type(range_t), allocatable, intent(inout) :: cases(:)
    integer, intent(inout) :: n
    integer, intent(in) :: lo, hi
    type(range_t), allocatable :: more(:)
    type(range_t) :: r
    integer :: k
    r%text = nd(max(lo, hi))%ty == TY_CHR
    if (lo /= 0) then
      r%lo = nd(lo)%lval
      if (nd(lo)%ty == TY_LOG .or. r%text) r%lo = nd(lo)%ival
      r%lolen = nd(lo)%clen
      r%haslo = .true.
    end if
    if (hi /= 0) then
      r%hi = nd(hi)%lval
      if (nd(hi)%ty == TY_LOG .or. r%text) r%hi = nd(hi)%ival
      r%hilen = nd(hi)%clen
      r%hashi = .true.
    end if
    if (lo /= 0 .and. hi /= 0) then
      if (.not. not_above(r, r)) return    ! an empty range
    end if
    do k = 1, n
      if (not_above(r, cases(k)) .and. not_above(cases(k), r)) call fail('the case ranges overlap')
    end do
    if (n == size(cases)) then
      allocate (more(2 * n))
      more(1:n) = cases
      call move_alloc(more, cases)
    end if
    n = n + 1
    cases(n) = r
  end subroutine note_case

  logical function not_above(a, b)         ! is the lower end of a not above the upper end of b?
    type(range_t), intent(in) :: a, b
    not_above = .true.
    if (.not. (a%haslo .and. b%hashi)) return
    if (a%text) then
      not_above = compare_strings(int(a%lo), a%lolen, int(b%hi), b%hilen) <= 0
    else
      not_above = a%lo <= b%hi
    end if
  end function not_above

  integer function case_value(sel)
    integer, intent(in) :: sel
    case_value = folded(expr())
    if (.not. is_const(case_value)) call fail('case value must be constant')
    if (nd(case_value)%ty /= nd(sel)%ty) call fail('case value has the wrong type')
  end function case_value
end module m_stmt
