! m_gpu - programs for the GPU: SPIR-V, the language that Vulkan understands, and the expressions in it.
!
! The body of a do concurrent construct becomes a program that is executed for every iteration (m_kernel has the
! statements). Everything it needs from outside is in buffers, which are arrays of 4-byte integers here:
!   binding 0  parameters: extents of the loops, then scalar variables that do not change, places of arrays
!   binding k  the memory of array k
! Scalar variables of an iteration are variables of the GPU program; the driver puts them into registers.
! Something that the GPU cannot do is noted by no(reason); then the loop is left to the CPU.
module m_gpu
  use m_lex
  use m_expr
  use m_x86, only: x64, fast, target_wasm
  use m_gen, only: mentions
  implicit none

  logical :: opt_gpu = .false.             ! option -gpu
  logical :: gpu_always = .false.          ! even for a few iterations, for tests
  logical :: possible = .true.
  character(len=120) :: reason = ' '
  integer :: reason_line = 0

  type :: word_list
    integer :: n = 0
    integer, allocatable :: w(:)
  end type word_list
  ! the parts of the program in the order of the file
  integer, parameter :: DECO = 1, TYPES = 2, FUNCS = 3, VARS = 4, START = 5, CODE = 6
  type(word_list) :: section(6)
  integer :: next_id = 1

  ! identification numbers of types and of things that exist once
  integer :: yt_void = 0, yt_bool = 0, yt_int = 0, yt_uint = 0, yt_real = 0, yt_main = 0, yt_uint3 = 0, yt_buffer = 0, &
    p_buffer = 0, p_word = 0, p_bool = 0, p_int = 0, p_real = 0, p_uint3 = 0, p_push = 0, p_push_int = 0, &
    v_input = 0, v_push = 0, glsl = 0, c_true = 0, c_false = 0
  integer, parameter :: MAXCONST = 1000
  integer :: nconst = 0, co_type(MAXCONST) = 0, co_bits(MAXCONST) = 0, co_id(MAXCONST) = 0
  integer :: ntarray = 0, ta_type(50) = 0, ta_size(50) = 0, ta_id(50) = 0, ta_pointer(50) = 0

  ! parameters: position (from 0) in buffer 0
  integer, parameter :: MAXPAR = 400, FIRST_PAR = 4
  integer :: npar = 0
  integer :: loaded(0:MAXPAR) = 0          ! their values in the present function
  integer :: nscalar = 0, sc_node(100) = 0, sc_pos(100) = 0
  integer, parameter :: MAXARRAY = 15
  integer :: narray = 0
  type :: garray_t
    integer :: sym = 0, node = 0, pos = 0, rank = 0, buffer = 0
    logical :: written = .false., may_alias = .false.
    ! which elements are read by the mask, and which are changed: -1 none, > 0 the one of the iteration, 0 others
    integer :: read_by_mask = -1, changed = -1
    logical :: in_function = .false.
    logical :: whole = .false.             ! elements are stored as a whole although only a part has changed
    integer :: calls_line = 0              ! assigned in a loop whose right side calls functions
    integer :: view = 0                    ! a second variable for the same memory, as groups of 4 words
  end type garray_t
  type(garray_t) :: ar(MAXARRAY)
  logical :: in_mask = .false., mask_calls = .false.       ! a mask is being translated; it has called a function
  integer :: nindex = 0, indices(3) = 0    ! symbols of the indices of the loop
  integer :: last_element = 0              ! see element_kind, for the last reference to an array
  integer :: last_place = 0, last_offset = 0               ! its place in groups of 4 words, or 0, and words to be added
  ! elements of a derived type with a multiple of 16 bytes are read in groups of 4 words, which is faster. This is only
  ! possible if they begin at a multiple of 16; aligned is a constant that is set at the start of the program
  ! integer(8) is the type TY_LONG here. In memory, also in objects, it consists of two words, the lower one first
  integer, parameter :: TY_LONG = 90, WIDE = 100000        ! WIDE marks parameters with two words
  integer :: yt_long = 0, yt_pair = 0, p_long = 0
  integer :: aligned = 0, yt_int4 = 0, p_int4 = 0, p_buffer4 = 0
  integer :: close = 0                     ! the same: do the elements of all arrays follow each other without gaps?
  integer :: from_zero = 0                 ! the same: is the first element of every array the first word of its buffer?

  ! reductions: every iteration has its own variable, which begins with a neutral value. They are put together in
  ! groups of 64 iterations, what remains by the CPU
  integer, parameter :: GROUP = 64
  ! An array with a few elements is a group of such variables, red_at: number of the element or -1
  integer, parameter :: MAXSLOT = 44
  integer :: nred = 0, results = 0
  integer, dimension(MAXSLOT) :: red_sym = 0, red_id = 0, red_op = 0, red_ty = 0, red_at = 0
  ! other arrays: every "h(k) = h(k) + x" is an atomic operation in the array of the program itself, see atomic_update
  integer :: natomic = 0, at_sym(8) = 0, at_op(8) = 0
  logical :: updating = .false.            ! the array is reached by atomic_update
  logical :: atomic_failed = .false.       ! it is used in another way
  integer, parameter :: G_VALUE = 101, G_ARRAY = 102, G_ELEM = 103           ! nodes, see element_of
  integer :: nwhole = 0, whole(200) = 0    ! objects outside that are read as a whole
  integer, parameter :: MAXWORDS = 64      ! size of objects that are copied as a whole
  integer, parameter :: MAXFEW = 36        ! up to so many elements are treated without a loop
  ! values that the present array assignment has already calculated: nodes and numbers
  logical :: memo = .false.
  integer :: nmemo = 0, me_node(50) = 0, me_id(50) = 0
  type :: loops_t
    integer :: rank = 0, cost = 0, test = 0
    integer, dimension(MAXRANK) :: n = 0, i = 0, now = 0, head = 0, next = 0, out = 0
  end type loops_t
  integer, parameter :: MAXTEMP = 1024     ! elements of a temporary array
  integer, parameter :: MAXDELAY = 64
  ! other elements of the assigned array that are used, see find_shifts: the element that is read in the iteration e of the
  ! loops for an array assignment is changed in the iteration e + shift
  integer :: nshift = 0, shift(MAXRANK, 40) = 0, overlaps = 0        ! overlaps: a symbol if this is unknown
  ! a subscript as a sum: constant + coefficients * indices of the loops + factors * other terms, see linear
  integer :: li_const = 0, li_index(MAXRANK) = 0, nterm = 0, te_node(20) = 0, te_factor(20) = 0
  logical :: li_ok = .true.
  integer :: v_chunk = 0                   ! variable that is added to the first index, see reduce_group

  ! names of the present function: pointer to a variable, or (value) an argument that never changes
  type :: name_t
    integer :: sym = 0, id = 0, ty = 0
    logical :: value = .false.
    logical :: outer = .false.             ! a variable of the program that is private for every iteration
    logical :: words = .false.             ! an object of derived type as an array of words
    logical :: varies = .false.            ! can the value be different for different iterations?
    logical :: private = .false.           ! an array of the storage class Private
    ! an index: its value is that of zero + first; zero is the number of a value or, counted, of a variable
    integer :: zero = 0, first = 0
    logical :: counted = .false.
  end type name_t
  type(name_t) :: nam(300)
  integer :: nname = 0
  integer :: nouter = 0, outers(100) = 0   ! those of the loop itself

  ! functions that are called: procedure, number
  integer :: nfun = 0, fu_proc(100) = 0, fu_id(100) = 0, fu_type(100) = 0
  integer, parameter :: MAXLINK = 1000
  integer :: nlink = 0, li_from(MAXLINK) = 0, li_to(MAXLINK) = 0       ! function calls function
  integer :: this_fun = 0                  ! 0: the body of the loop

  ! costs: loops inside the body with their weight and number of iterations (nodes or 0)
  integer, parameter :: MAXCOST = 60
  integer :: ncost = 0, cost_up(MAXCOST) = 0, cost_weight(MAXCOST) = 0, cost_lo(MAXCOST) = 0, cost_hi(MAXCOST) = 0, &
    cost_guess(MAXCOST) = 0, cost_now = 0

  integer :: par_buffer = 0                ! the variable for buffer 0
  integer, parameter :: INT_CMP(6) = [170, 171, 177, 179, 173, 175], REAL_CMP(6) = [180, 183, 184, 188, 186, 190]
  integer, parameter :: SC_INPUT = 1, SC_UNIFORM = 2, SC_FUNCTION = 7, SC_PUSH = 9      ! storage classes

contains

  subroutine no(text, line)                ! the GPU cannot do this
    character(len=*), intent(in) :: text
    integer, intent(in) :: line
    if (.not. possible) return
    possible = .false.
    reason = text
    reason_line = line
  end subroutine no

  ! ---------------------------------------------------------------- words
  subroutine add_word(k, v)
    integer, intent(in) :: k, v
    integer, allocatable :: t(:)
    if (.not. allocated(section(k)%w)) allocate(section(k)%w(500))
    if (section(k)%n == size(section(k)%w)) then
      allocate(t(2 * section(k)%n))
      t(1:section(k)%n) = section(k)%w
      call move_alloc(t, section(k)%w)
    end if
    section(k)%n = section(k)%n + 1
    section(k)%w(section(k)%n) = v
  end subroutine add_word

  subroutine put(k, op, list)              ! an instruction
    integer, intent(in) :: k, op, list(:)
    integer :: i
    call add_word(k, ior(ishft(size(list) + 1, 16), op))
    do i = 1, size(list)
      call add_word(k, list(i))
    end do
  end subroutine put

  subroutine put_text(k, op, before, text, after)          ! with a string between numbers
    integer, intent(in) :: k, op, before(:), after(:)
    character(len=*), intent(in) :: text
    integer :: i, j, v, n
    n = len(text) / 4 + 1
    call add_word(k, ior(ishft(size(before) + n + size(after) + 1, 16), op))
    do i = 1, size(before)
      call add_word(k, before(i))
    end do
    do i = 0, n - 1
      v = 0
      do j = 3, 0, -1
        v = ishft(v, 8)
        if (4 * i + j + 1 <= len(text)) v = v + iachar(text(4*i+j+1:4*i+j+1))
      end do
      call add_word(k, v)
    end do
    do i = 1, size(after)
      call add_word(k, after(i))
    end do
  end subroutine put_text

  integer function new_id()
    new_id = next_id
    next_id = next_id + 1
  end function new_id

  integer function op1(op, ty, a) result(r)                ! r = op a
    integer, intent(in) :: op, ty, a
    r = new_id()
    call put(CODE, op, [ty, r, a])
    call exactly(op, r)
  end function op1

  integer function op2(op, ty, a, b) result(r)
    integer, intent(in) :: op, ty, a, b
    r = new_id()
    call put(CODE, op, [ty, r, a, b])
    call exactly(op, r)
  end function op2

  ! Without this, Vulkan allows drivers to calculate (a + b) - a as b, to change the order of additions and to round
  ! a * b + c only once. Like for the CPU, only -fast permits that, but never in the functions of the library:
  ! x - k * pi/2 in gpu_sin needs the order. NaN, infinity and the sign of 0 are not covered, see finish_kernel
  subroutine exactly(op, r)
    integer, intent(in) :: op, r
    if (fast) then
      if (this_fun == 0) return
      if (.not. from_library(fu_proc(this_fun))) return
    end if
    if (any(op == [127, 129, 131, 133, 136])) call put(DECO, 71, [r, 42])  ! - + - * / of real numbers: NoContraction
  end subroutine exactly

  ! with an integer constant as the last operand. (An expression with two new numbers in its arguments would depend on
  ! the order in which a compiler evaluates them)
  integer function op2c(op, ty, a, c) result(r)
    integer, intent(in) :: op, ty, a, c
    integer :: b
    b = int_const(c)
    r = op2(op, ty, a, b)
  end function op2c

  integer function op3(op, ty, a, b, c) result(r)
    integer, intent(in) :: op, ty, a, b, c
    r = new_id()
    call put(CODE, op, [ty, r, a, b, c])
  end function op3

  integer function ext(number, ty, list) result(r)         ! function of GLSL.std.450
    integer, intent(in) :: number, ty, list(:)
    r = new_id()
    call put(CODE, 12, [ty, r, glsl, number, list])
  end function ext

  integer function define_type(op, list) result(r)
    integer, intent(in) :: op, list(:)
    r = new_id()
    call put(TYPES, op, [r, list])
  end function define_type

  integer function constant(ty, bits) result(r)
    integer, intent(in) :: ty, bits
    integer :: i
    do i = 1, nconst
      if (co_type(i) == ty .and. co_bits(i) == bits) then
        r = co_id(i)
        return
      end if
    end do
    r = new_id()
    call put(TYPES, 43, [ty, r, bits])
    if (nconst == MAXCONST) return
    nconst = nconst + 1
    co_type(nconst) = ty
    co_bits(nconst) = bits
    co_id(nconst) = r
  end function constant

  integer function int_const(v)
    integer, intent(in) :: v
    int_const = constant(yt_int, v)
  end function int_const

  integer function real_constant(x)
    real, intent(in) :: x
    real_constant = constant(yt_real, transfer(x, 0))
  end function real_constant

  ! ---------------------------------------------------------------- start
  subroutine start_kernel()
    integer :: i
    do i = 1, size(section)
      section(i)%n = 0
    end do
    possible = .true.
    reason = ' '
    next_id = 1
    nconst = 0
    ntarray = 0
    npar = FIRST_PAR
    loaded = 0
    nscalar = 0
    narray = 0
    ar = garray_t()
    nname = 0
    nouter = 0
    nfun = 0
    nlink = 0
    nwhole = 0
    nred = 0
    v_chunk = 0
    natomic = 0
    updating = .false.
    atomic_failed = .false.
    aligned = 0
    close = 0
    yt_long = 0
    from_zero = 0
    in_mask = .false.
    mask_calls = .false.
    this_fun = 0
    ncost = 1
    cost_now = 1
    cost_up(1) = 0
    cost_weight(1) = 0
    cost_lo(1) = 0
    cost_hi(1) = 0
    cost_guess(1) = 1
    glsl = new_id()
    yt_void = define_type(19, [integer ::])
    yt_bool = define_type(20, [integer ::])
    yt_int = define_type(21, [32, 1])
    yt_uint = define_type(21, [32, 0])
    yt_real = define_type(22, [32])
    yt_main = define_type(33, [yt_void])
    yt_uint3 = define_type(23, [yt_uint, 3])
    p_uint3 = define_type(32, [SC_INPUT, yt_uint3])
    p_bool = define_type(32, [SC_FUNCTION, yt_bool])
    p_int = define_type(32, [SC_FUNCTION, yt_int])
    p_real = define_type(32, [SC_FUNCTION, yt_real])
    p_word = define_type(32, [SC_UNIFORM, yt_int])
    i = define_type(29, [yt_int])                           ! integer array without a size
    call put(DECO, 71, [i, 6, 4])                          ! ArrayStride 4
    yt_buffer = define_type(30, [i])
    call put(DECO, 72, [yt_buffer, 0, 35, 0])               ! Offset 0
    call put(DECO, 71, [yt_buffer, 3])                      ! BufferBlock
    p_buffer = define_type(32, [SC_UNIFORM, yt_buffer])
    i = define_type(30, [yt_int])
    call put(DECO, 72, [i, 0, 35, 0])
    call put(DECO, 71, [i, 2])                             ! Block
    p_push = define_type(32, [SC_PUSH, i])
    p_push_int = define_type(32, [SC_PUSH, yt_int])
    v_input = new_id()
    call put(TYPES, 59, [p_uint3, v_input, SC_INPUT])
    call put(DECO, 71, [v_input, 11, 28])                  ! BuiltIn GlobalInvocationId
    v_push = new_id()
    call put(TYPES, 59, [p_push, v_push, SC_PUSH])
    ar(1)%buffer = 0
    c_true = new_id()
    call put(TYPES, 41, [yt_bool, c_true])
    c_false = new_id()
    call put(TYPES, 42, [yt_bool, c_false])
    par_buffer = buffer_variable(0, .true., .false.)
  end subroutine start_kernel

  integer function buffer_variable(binding, readonly, aliased) result(r)
    integer, intent(in) :: binding
    logical, intent(in) :: readonly, aliased
    r = new_id()
    call put(TYPES, 59, [p_buffer, r, SC_UNIFORM])
    call put(DECO, 71, [r, 34, 0])                         ! DescriptorSet
    call put(DECO, 71, [r, 33, binding])
    if (readonly) call put(DECO, 71, [r, 24])              ! NonWritable
    if (aliased) call put(DECO, 71, [r, 20])
  end function buffer_variable

  integer function type_of(ty)
    integer, intent(in) :: ty
    type_of = yt_int
    if (ty == TY_REAL) type_of = yt_real
    if (ty == TY_LOG) type_of = yt_bool
    if (ty == TY_LONG) type_of = long_type()
  end function type_of

  integer function long_type()
    if (target_wasm) call no('integer(8), which WebGPU does not have', tk_line(ip))
    if (yt_long == 0) then
      yt_long = define_type(21, [64, 1])
      yt_pair = define_type(23, [yt_int, 2])
      p_long = define_type(32, [SC_FUNCTION, yt_long])
    end if
    long_type = yt_long
  end function long_type

  integer function node_type(n)            ! TY_LONG for integer(8)
    integer, intent(in) :: n
    node_type = nd(n)%ty
    if (node_type == TY_INT .and. nd(n)%kd == 8) node_type = TY_LONG
  end function node_type

  integer function symbol_kind(s)          ! the same for a symbol
    integer, intent(in) :: s
    symbol_kind = sy(s)%ty
    if (symbol_kind == TY_INT .and. sy(s)%kd == 8) symbol_kind = TY_LONG
  end function symbol_kind

  integer function long_const(v) result(r)
    integer(i8), intent(in) :: v
    integer :: t, lo, hi
    t = long_type()
    if (v >= -huge(1) .and. v <= huge(1)) then
      lo = int_const(int(v))
      r = op1(114, t, lo)
    else
      lo = int_const(transfer(v, 0))
      hi = int_const(int(shifta(v, 32)))
      r = joined(lo, hi)
    end if
  end function long_const

  integer function number_const(ty, v) result(r)           ! an integer of the type ty
    integer, intent(in) :: ty, v
    if (ty == TY_LONG) then
      r = long_const(int(v, kind=i8))
    else
      r = int_const(v)
    end if
  end function number_const

  integer function joined(lo, hi) result(r)                ! two words
    integer, intent(in) :: lo, hi
    integer :: t, x
    t = long_type()
    x = new_id()
    call put(CODE, 80, [yt_pair, x, lo, hi])
    r = op1(124, t, x)
  end function joined

  subroutine split(v, lo, hi)
    integer, intent(in) :: v
    integer, intent(out) :: lo, hi
    integer :: x
    x = op1(124, yt_pair, v)
    lo = new_id()
    call put(CODE, 81, [yt_int, lo, x, 0])
    hi = new_id()
    call put(CODE, 81, [yt_int, hi, x, 1])
  end subroutine split

  recursive integer function index_value(i) result(r)      ! its value, for the GPU always 32 bits
    integer, intent(in) :: i
    r = value(i)
    if (possible .and. nd(i)%kd == 8) r = op1(114, yt_int, r)
  end function index_value

  integer function pointer_to(ty)          ! to a variable of the function
    integer, intent(in) :: ty
    pointer_to = p_int
    if (ty == TY_REAL) pointer_to = p_real
    if (ty == TY_LOG) pointer_to = p_bool
    if (ty == TY_LONG) then
      pointer_to = long_type()
      pointer_to = p_long
    end if
  end function pointer_to

  integer function local_variable(ty) result(r)
    integer, intent(in) :: ty
    r = new_id()
    call put(VARS, 59, [pointer_to(ty), r, SC_FUNCTION])
  end function local_variable

  integer function array_type(ty, n) result(k)             ! number in the table
    integer, intent(in) :: ty, n
    integer :: t
    do k = 1, ntarray
      if (ta_type(k) == ty .and. ta_size(k) == n) return
    end do
    if (ntarray == size(ta_type)) then
      call no('too many sorts of arrays', tk_line(ip))
      k = 1
      return
    end if
    ntarray = ntarray + 1
    k = ntarray
    ta_type(k) = ty
    ta_size(k) = n
    t = constant(yt_uint, n)
    ta_id(k) = define_type(28, [type_of(ty), t])
    ta_pointer(k) = define_type(32, [SC_FUNCTION, ta_id(k)])
  end function array_type

  integer function local_array(ty, n) result(r)            ! n elements
    integer, intent(in) :: ty, n
    integer :: k
    k = array_type(ty, n)
    r = new_id()
    call put(VARS, 59, [ta_pointer(k), r, SC_FUNCTION])
  end function local_array

  ! ---------------------------------------------------------------- jumps
  subroutine label(id)
    integer, intent(in) :: id
    call put(CODE, 248, [id])
  end subroutine label

  subroutine branch(id)
    integer, intent(in) :: id
    call put(CODE, 249, [id])
  end subroutine branch

  subroutine branch_if(c, yes, otherwise)
    integer, intent(in) :: c, yes, otherwise
    call put(CODE, 250, [c, yes, otherwise])
  end subroutine branch_if

  subroutine selection(merge_at)
    integer, intent(in) :: merge_at
    call put(CODE, 247, [merge_at, 0])
  end subroutine selection

  ! ---------------------------------------------------------------- names
  integer function find_name(s) result(k)
    integer, intent(in) :: s
    do k = nname, 1, -1
      if (nam(k)%sym == s) return
    end do
    k = 0
  end function find_name

  integer function add_name(s, id, value) result(k)
    integer, intent(in) :: s, id
    logical, intent(in) :: value
    if (nname < size(nam)) nname = nname + 1
    if (nname == size(nam)) call no('too many variables', tk_line(ip))
    k = nname
    nam(k) = name_t(sym=s, id=id, ty=sy(s)%ty, value=value)
  end function add_name

  logical function possible_type(ty, kd)
    integer, intent(in) :: ty, kd
    possible_type = any(ty == [TY_INT, TY_REAL, TY_LOG]) .and. kd == 4 .or. ty == TY_INT .and. kd == 8
  end function possible_type

  subroutine check_type(n, what)           ! only default integers, reals and logicals
    integer, intent(in) :: n
    character(len=*), intent(in) :: what
    if (possible_type(nd(n)%ty, nd(n)%kd)) return
    call no(what // ' of type ' // trim(tyname(nd(n)%ty, nd(n)%kd)), nd(n)%line)
  end subroutine check_type

  integer function declare_local(s) result(k)              ! a variable of every iteration
    integer, intent(in) :: s
    integer :: n, d
    k = 0
    if (sy(s)%ty == TY_DER .and. .not. (sy(s)%alloc .or. sy(s)%pointer)) then
      n = 0
      if (plain_type(sy(s)%kd) .and. (sy(s)%rank == 0 .or. sy(s)%constshape)) n = td(sy(s)%kd)%size / 4
      if (sy(s)%rank > 0 .and. n > 0) n = n * elements_of(s)
      if (n < 1 .or. n > 256) then
        call no("the local variable '" // trim(sy(s)%name) // "', which is " // trim(what_is(s)), tk_line(ip))
        return
      end if
      k = add_name(s, local_array(TY_INT, n), .false.)
      nam(k)%words = .true.
      if (td(sy(s)%kd)%has_init) call default_values(whole_node(s))
      return
    end if
    if (.not. possible_type(sy(s)%ty, sy(s)%kd)) then
      call no("the variable '" // trim(sy(s)%name) // "' has the type " // trim(tyname(sy(s)%ty, sy(s)%kd)), tk_line(ip))
      return
    end if
    if (sy(s)%rank == 0) then
      k = add_name(s, local_variable(symbol_kind(s)), .false.)
      return
    end if
    n = 1
    do d = 1, sy(s)%rank
      n = n * sy(s)%ext(d)
    end do
    if (.not. sy(s)%constshape .or. sy(s)%alloc .or. sy(s)%pointer .or. n < 1 .or. n > 256) then
      call no("the local array '" // trim(sy(s)%name) // "' is too large or has no constant shape", tk_line(ip))
      return
    end if
    k = add_name(s, local_array(symbol_kind(s), n), .false.)
  end function declare_local

  ! ---------------------------------------------------------------- parameters
  integer function parameter_value(pos) result(r)          ! loaded at the start of the function
    integer, intent(in) :: pos
    integer :: a
    r = loaded(pos)
    if (r /= 0) return
    a = new_id()
    call put(START, 65, [p_word, a, par_buffer, int_const(0), int_const(pos)])
    r = new_id()
    call put(START, 61, [yt_int, r, a])
    loaded(pos) = r
  end function parameter_value

  integer function new_parameter() result(pos)
    pos = npar
    if (npar < MAXPAR) npar = npar + 1
    if (npar == MAXPAR) call no('too many variables', tk_line(ip))
  end function new_parameter

  ! a value from outside that is the same for all iterations: the CPU calculates it before the start
  integer function from_outside(n) result(r)
    integer, intent(in) :: n
    integer :: k, hi
    do k = 1, nscalar
      if (node_type(sc_node(k)) == node_type(n) .and. same_item(sc_node(k), n)) exit
    end do
    if (k > nscalar) then
      if (nscalar == size(sc_node)) then
        call no('too many variables', nd(n)%line)
        r = 0
        return
      end if
      nscalar = nscalar + 1
      sc_node(k) = n
      sc_pos(k) = new_parameter()
      if (node_type(n) == TY_LONG) hi = new_parameter()
    end if
    r = parameter_value(sc_pos(k))
    if (node_type(n) == TY_LONG) then
      hi = parameter_value(sc_pos(k) + 1)
      r = joined(r, hi)
    end if
    if (nd(n)%ty == TY_LOG) r = op2(171, yt_bool, r, int_const(0))
    if (nd(n)%ty == TY_REAL) r = op1(124, yt_real, r)
  end function from_outside

  recursive logical function same_for_all(n) result(r)     ! does the object n not depend on the iteration?
    integer, intent(in) :: n
    integer :: s
    r = .false.
    select case (nd(n)%op)
    case (N_VAR)
      if (nd(n)%bind /= 0) return
      s = nd(n)%sym
      if (find_name(s) /= 0 .or. find_name(root_of(s)) /= 0) return
      if (this_fun /= 0 .and. sc(owner(sy(s)%scope))%kind == SC_PROC) return
      r = .not. (sy(root_of(s))%optional .or. sy(s)%pointer .or. sy(s)%alloc)
    case (N_COMP)
      r = same_for_all(nd(n)%a)
    end select
  end function same_for_all

  ! ---------------------------------------------------------------- arrays
  integer function array_number(s, line) result(k)
    integer, intent(in) :: s, line
    if (.not. updating .and. any(at_sym(1:natomic) == root_of(s))) then
      atomic_failed = .true.
      call no("this use of the array '" // trim(sy(s)%name) // "' in reduce; an assignment like h(i) = h(i) + x is possible", line)
      k = 0
      return
    end if
    do k = 1, narray
      if (ar(k)%sym == s) return
    end do
    k = 0
    if (narray == MAXARRAY) then
      call no('too many arrays', line)
      return
    end if
    if (sy(root_of(s))%optional) call no("'" // trim(sy(s)%name) // "' is an optional argument", line)
    if (sy(s)%assumed_size) call no("the size of the array '" // trim(sy(s)%name) // "' is unknown", line)
    if (sy(s)%poly) call no("'" // trim(sy(s)%name) // "' is polymorphic", line)
    if (this_fun /= 0) then
      if (sc(owner(sy(s)%scope))%kind == SC_PROC .and. sy(s)%cls /= C_PARAM) &
        call no("the function uses the local or dummy array '" // trim(sy(s)%name) // "'", line)
    end if
    if (.not. possible) return
    narray = narray + 1
    k = narray
    ar(k)%sym = s
    ar(k)%node = whole_node(s)
    ar(k)%rank = sy(s)%rank
    ar(k)%pos = npar                       ! place of element 0, then the strides
    npar = npar + 1 + sy(s)%rank
    if (npar >= MAXPAR) call no('too many variables', line)
    ar(k)%may_alias = may_overlap(s)
    ar(k)%buffer = new_id()
  end function array_number

  ! pointer to the word for the element n of an array outside, offset bytes further; 0: not possible
  ! ---------------------------------------------------------------- derived types
  ! A local variable of a derived type is an array of words in the function (nam%words); word_of finds its components
  logical function plain_type(t)           ! can the type t be used as a sequence of words?
    integer, intent(in) :: t
    plain_type = .false.
    if (td(t)%has_alloc .or. td(t)%has_ptr .or. td(t)%has_final .or. t == ANY_TYPE) return
    plain_type = td(t)%size > 0 .and. mod(td(t)%size, 4) == 0
  end function plain_type

  ! The variable that the object n belongs to; offset: bytes that its components are away from the beginning
  subroutine find_base(n, s, offset)
    integer, intent(in) :: n
    integer, intent(out) :: s
    integer, intent(inout) :: offset
    s = nd(n)%sym
    do while (sy(s)%isclone .and. sy(s)%parent /= 0)
      offset = offset + sy(sy(s)%comp)%addr
      s = sy(s)%parent
    end do
  end subroutine find_base

  logical function in_local_object(n) result(r)            ! does n belong to a local variable of a derived type?
    integer, intent(in) :: n
    integer :: i, s, k
    i = n
    do
      if (nd(i)%op == N_COMP) then
        i = nd(i)%a
      else if ((nd(i)%op == N_VAR .or. nd(i)%op == N_ELEM .or. nd(i)%op == N_SECT) .and. nd(i)%bind /= 0) then
        i = nd(i)%bind
      else
        exit
      end if
    end do
    r = .false.
    if (nd(i)%op /= N_VAR .and. nd(i)%op /= N_ELEM .and. nd(i)%op /= N_SECT) return
    k = 0
    call find_base(i, s, k)
    k = find_name(s)
    if (k > 0) r = nam(k)%words
  end function in_local_object

  ! the first words of an object of derived type
  recursive subroutine object_words(n0, count, v)
    integer, intent(in) :: n0, count
    integer, intent(out) :: v(MAXWORDS)
    integer :: n, i, x, k, e(MAXRANK), ext(MAXRANK), a, at, c, total, zero
    integer :: part(MAXWORDS)
    v = 0
    n = n0
    do while (nd(n)%op == N_PAREN)
      n = nd(n)%a
    end do
    if (count > MAXWORDS .or. .not. plain_type(nd(n)%kd)) then
      call no("an object of type '" // trim(td(nd(n)%kd)%name) // "'", nd(n)%line)
      return
    end if
    select case (nd(n)%op)
    case (N_CALL)
      x = call_function(n)
      do i = 1, count
        if (.not. possible) return
        v(i) = new_id()
        call put(CODE, 81, [yt_int, v(i), x, i - 1])
      end do
    case (N_STRUCT)
      if (td(nd(n)%kd)%size / 4 > MAXWORDS) then
        call no("an object of type '" // trim(td(nd(n)%kd)%name) // "'", nd(n)%line)
        return
      end if
      zero = int_const(0)
      v = zero
      c = td(nd(n)%kd)%first
      do while (c /= 0 .and. possible)
        i = nd(n)%a
        do while (i /= 0)
          if (nd(i)%sym == c) exit
          i = nd(i)%next
        end do
        a = 0
        if (i /= 0) a = nd(i)%a
        if (i == 0) a = sy(c)%initial
        at = sy(c)%addr / 4
        if (a == 0) then
          if (sy(c)%ty == TY_DER .and. sy(c)%rank == 0) then
            a = mk(N_STRUCT, TY_DER, sy(c)%kd)             ! all default values
          else
            call no("the component '" // trim(sy(c)%name) // "'", nd(n)%line)
          end if
        end if
        if (.not. possible) return
        if (sy(c)%ty == TY_DER) then
          if (sy(c)%rank > 0) call no("the component '" // trim(sy(c)%name) // "'", nd(n)%line)
          if (.not. possible) return
          total = type_size(TY_DER, sy(c)%kd, 0) / 4
          call object_words(a, total, part)
          v(at+1:at+total) = part(1:total)
        else if (.not. possible_type(sy(c)%ty, sy(c)%kd) .or. mod(sy(c)%addr, 4) /= 0) then
          call no("the component '" // trim(sy(c)%name) // "' of type " // trim(tyname(sy(c)%ty, sy(c)%kd)), nd(n)%line)
        else if (sy(c)%rank == 0) then
          x = value(convert(a, sy(c)%ty, sy(c)%kd))
          if (.not. possible) return
          if (sy(c)%kd == 8) call split(x, v(at+1), v(at+2))
          if (sy(c)%kd == 4) v(at+1) = as_word(x, sy(c)%ty)
        else
          e = 0
          ext = 0
          do k = 1, sy(c)%rank
            ext(k) = mk_int(sy(c)%ext(k))
            e(k) = mk_int(0)
          end do
          a = settle(convert(a, sy(c)%ty, sy(c)%kd))
          do k = 1, elements_of(c)
            if (.not. possible) return
            x = value(element_of(a, e))
            if (.not. possible) return
            if (sy(c)%kd == 8) call split(x, v(at+2*k-1), v(at+2*k))
            if (sy(c)%kd == 4) v(at+k) = as_word(x, sy(c)%ty)
            call next_element(e, ext)
          end do
        end if
        c = sy(c)%nextcomp
      end do
    case (N_VAR, N_ELEM, N_COMP)
      if (same_for_all(n)) then            ! outside: each word is a parameter
        if (nwhole == size(whole)) call no('too many objects', nd(n)%line)
        if (.not. possible) return
        nwhole = nwhole + 1
        whole(nwhole) = root_of(nd(base_element(n))%sym)
        do i = 1, count
          x = mk(N_COMP, TY_INT, 4)
          nd(x)%a = n
          nd(x)%ival = 4 * (i - 1)
          nd(x)%sym = nd(n)%sym
          v(i) = from_outside(x)
        end do
      else
        do i = 1, count
          if (.not. possible) return
          v(i) = stored_word(n, 4 * (i - 1))
        end do
      end if
    case default
      call no('this expression of a derived type', nd(n)%line)
    end select
  end subroutine object_words

  integer function as_word(v, ty) result(r)
    integer, intent(in) :: v, ty
    integer :: one
    r = v
    if (.not. possible) return
    if (ty == TY_REAL) r = op1(124, yt_int, v)
    if (ty == TY_LOG) then
      one = int_const(1)
      r = op3(169, yt_int, v, one, int_const(0))
    end if
  end function as_word

  ! v: new words of an object outside or a local one. old: 0 or the words before a call: what has not changed is not
  ! stored, because other iterations may be changing these parts of the object
  subroutine store_words(n, count, v, old)
    integer, intent(in) :: n, count, v(MAXWORDS), old(MAXWORDS)
    integer :: i, p, k, m, m2, yes, out
    logical :: alone
    if (.not. in_local_object(n)) call check_place(n)
    if (.not. possible) return
    m = settle_place(n)                    ! its subscripts may be among the words that change
    do i = 1, count
      if (.not. possible) return
      p = word_of(m, 4 * (i - 1), k, 0)
      if (.not. possible) return
      alone = k == 0 .or. old(i) == 0
      if (k > 0) then
        ar(k)%written = .true.
        call note_element(ar(k)%changed)
        if (last_element > 0 .and. old(i) /= 0) then       ! the element of this iteration
          ar(k)%whole = .true.
          alone = .true.
        end if
      end if
      if (alone) then
        call put_store(p, v(i))
      else
        yes = new_id()
        out = new_id()
        m2 = op2(171, yt_bool, v(i), old(i))
        call selection(out)
        call branch_if(m2, yes, out)
        call label(yes)
        call put_store(p, v(i))
        call branch(out)
        call label(out)
      end if
    end do
  end subroutine store_words

  recursive subroutine default_values(l)   ! of the components of the local object or array l
    integer, intent(in) :: l
    integer :: c, t, m, i, k, e(MAXRANK), ext(MAXRANK), v(MAXWORDS), old(MAXWORDS)
    logical :: few
    type(loops_t) :: loops
    t = nd(l)%kd
    if (.not. td(t)%has_init) return
    if (nd(l)%rank > 0) then
      call common_shape(l, 0, ext, few)
      if (.not. possible) return
      if (.not. few) then
        call open_loops(nd(l)%rank, ext, e, loops)
        if (possible) call default_values(element_of(l, e))
        call close_loops(loops)
        return
      end if
      e = 0
      do k = 1, nd(l)%rank
        e(k) = mk_int(0)
      end do
      if (.not. possible) return
      do i = 1, count_of(ext)
        if (possible) call default_values(element_of(l, e))
        call next_element(e, ext)
      end do
      return
    end if
    if (nnode + 500 > size(nd)) then
      call no('so many default values', nd(l)%line)
      return
    end if
    c = td(t)%first
    do while (c /= 0 .and. possible)
      if (sy(c)%initial /= 0 .or. sy(c)%ty == TY_DER) then
        m = comp_of(l, c)
        if (sy(c)%ty == TY_DER .and. sy(c)%initial == 0) then
          call default_values(m)
        else if (sy(c)%ty == TY_DER) then
          if (sy(c)%rank > 0) call no("the default value of the component '" // trim(sy(c)%name) // "'", nd(l)%line)
          k = td(sy(c)%kd)%size / 4
          if (possible) call object_words(sy(c)%initial, k, v)
          old = 0
          if (possible) call store_words(m, k, v, old)
        else if (.not. possible_type(sy(c)%ty, sy(c)%kd)) then
          call no("the component '" // trim(sy(c)%name) // "' of type " // trim(tyname(sy(c)%ty, sy(c)%kd)), nd(l)%line)
        else if (sy(c)%rank > 0) then
          call array_assignment(m, convert(sy(c)%initial, sy(c)%ty, sy(c)%kd))
        else
          call store_element(m, value(convert(sy(c)%initial, sy(c)%ty, sy(c)%kd)))
        end if
      end if
      c = sy(c)%nextcomp
    end do
  end subroutine default_values

  ! ---------------------------------------------------------------- arguments
  logical function passable(s)             ! can the dummy argument s be a value or a pointer to a variable?
    integer, intent(in) :: s
    passable = .false.
    if (sy(s)%cls /= C_VAR .or. sy(s)%optional .or. sy(s)%pointer .or. sy(s)%alloc) return
    if (sy(s)%rank > 0) then
      passable = small_array(s)
    else if (sy(s)%ty == TY_DER) then
      passable = plain_type(sy(s)%kd)
      if (passable) passable = td(sy(s)%kd)%size / 4 <= MAXWORDS
    else
      passable = possible_type(sy(s)%ty, sy(s)%kd)
    end if
  end function passable

  recursive integer function argument_value(n, s) result(r)                  ! of the actual argument n for s
    integer, intent(in) :: n, s
    integer :: v(MAXWORDS), w
    if (sy(s)%rank > 0) then
      r = array_value(n, s)
    else if (sy(s)%ty == TY_DER) then
      w = td(sy(s)%kd)%size / 4
      call object_words(n, w, v)
      r = 0
      if (.not. possible) return
      w = symbol_type(s)
      r = new_id()
      call put(CODE, 80, [w, r, v(1:td(sy(s)%kd)%size/4)])
    else
      r = value(n)
    end if
  end function argument_value

  recursive integer function word_of(n, offset, k, further) result(r)
    integer, intent(in) :: n, offset
    integer, intent(out) :: k              ! number of the array
    integer, intent(in) :: further         ! words to be added at run time, or 0
    integer :: s, i, d, at, x, y, z, stride, away, base, words, fours, at0, fours0
    r = 0
    k = 0
    if (nd(n)%op == N_COMP) then
      if (mod(nd(n)%ival, 4) /= 0) then
        call no('component at an odd address', nd(n)%line)
      else
        r = word_of(nd(n)%a, offset + nd(n)%ival, k, further)
      end if
      return
    end if
    s = nd(n)%sym
    if ((nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM) .and. nd(n)%bind == 0) then
      if (in_local_object(n)) then
        away = offset
        call find_base(n, base, away)
        at = further
        if (nd(n)%op == N_ELEM) then       ! an array component, or an array of objects
          i = nd(n)%a
          stride = type_size(sy(s)%ty, sy(s)%kd, sy(s)%clen) / 4
          do d = 1, sy(s)%rank
            x = op2c(130, yt_int, index_value(i), sy(s)%lb(d))
            if (stride > 1) x = op2(132, yt_int, x, int_const(stride))
            if (at /= 0) x = op2(128, yt_int, at, x)
            at = x
            stride = stride * sy(s)%ext(d)
            i = nd(i)%next
          end do
        end if
        if (.not. possible) return
        if (mod(away, 4) /= 0) call no('component at an odd address', nd(n)%line)
        if (at == 0) then
          at = int_const(away / 4)
        else if (away /= 0) then
          at = op2c(128, yt_int, at, away / 4)
        end if
        last_place = 0
        r = new_id()
        call put(CODE, 65, [pointer_to(TY_INT), r, nam(find_name(base))%id, at])
        return
      end if
    end if
    if (nd(n)%op /= N_ELEM) then
      call no('this kind of variable', nd(n)%line)
      return
    end if
    if (nd(n)%bind /= 0) then
      if (sy(s)%alloc .or. sy(s)%pointer) then
        call no("the component '" // trim(sy(s)%name) // "' of an array element, an array elsewhere", nd(n)%line)
        return
      end if
      at = further
      i = nd(n)%a
      stride = type_size(sy(s)%ty, sy(s)%kd, sy(s)%clen) / 4
      do d = 1, sy(s)%rank
        x = op2c(130, yt_int, index_value(i), sy(s)%lb(d))
        if (stride > 1) x = op2(132, yt_int, x, int_const(stride))
        if (at /= 0) x = op2(128, yt_int, at, x)
        at = x
        stride = stride * sy(s)%ext(d)
        i = nd(i)%next
      end do
      r = word_of(nd(n)%bind, offset + sy(s)%addr, k, at)
      return
    end if
    k = array_number(s, nd(n)%line)
    if (.not. possible) return
    if (this_fun /= 0) ar(k)%in_function = .true.
    at = parameter_value(ar(k)%pos)
    words = type_size(sy(s)%ty, sy(s)%kd, sy(s)%clen) / 4
    fours = 0
    fours0 = 0
    at0 = 0
    if (further == 0 .and. sy(s)%ty == TY_DER .and. mod(words, 4) == 0) fours = op2c(195, yt_int, at, 2)
    i = nd(n)%a
    do d = 1, sy(s)%rank
      x = index_value(i)
      if (.not. possible) return
      if (nd(i)%kd == 8) then
        z = op2c(130, yt_int, x, assumed_bound(s, d))
      else
        z = distance(i, x, assumed_bound(s, d))
      end if
      y = 0
      if (d > 1 .or. sy(s)%pointer .or. sy(s)%ashape) y = parameter_value(ar(k)%pos + d)
      if (fours /= 0) then                 ! the strides are multiples of 4, too, if this is used
        if (y == 0) then
          stride = int_const(words / 4)
        else
          stride = op2c(195, yt_int, y, 2)
          if (d == 1) stride = without_gaps(words / 4, stride)
        end if
        call add_product(fours, x, stride)
        call add_product(fours0, z, stride)
      end if
      if (y == 0) then
        stride = int_const(words)
      else
        stride = y
        if (d == 1) stride = without_gaps(words, y)
      end if
      call add_product(at, x, stride)
      call add_product(at0, z, stride)
      i = nd(i)%next
    end do
    if (from_zero == 0) then
      from_zero = new_id()
      call put(TYPES, 48, [yt_bool, from_zero])
      call put(DECO, 71, [from_zero, 1, 2])
    end if
    at = op3(169, yt_int, from_zero, at0, at)
    if (fours /= 0) fours = op3(169, yt_int, from_zero, fours0, fours)
    last_place = fours
    last_offset = offset / 4
    if (further /= 0) at = op2(128, yt_int, at, further)
    if (offset /= 0) at = op2(128, yt_int, at, int_const(offset / 4))
    r = new_id()
    call put(CODE, 65, [p_word, r, ar(k)%buffer, int_const(0), at])
    last_element = element_kind(n)
    if (in_mask) call note_element(ar(k)%read_by_mask)
    call cost(2)
  end function word_of

  subroutine add_product(sum, x, y)
    integer, intent(inout) :: sum          ! 0: none yet
    integer, intent(in) :: x, y
    integer :: p
    p = x
    if (y /= int_const(1)) p = op2(132, yt_int, x, y)
    if (sum == 0) then
      sum = p
    else
      sum = op2(128, yt_int, sum, p)
    end if
  end subroutine add_product

  integer function assumed_bound(s, d) result(r)           ! lower bound, 1 if it is only known at run time
    integer, intent(in) :: s, d
    r = 1
    if (sy(s)%constshape .or. (sy(s)%lbn(d) == 0 .and. .not. (sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%assoc))) r = sy(s)%lb(d)
  end function assumed_bound

  ! x - bound, where x is the value of the subscript n. If n is an index of a loop + a constant, then it is easy to see for
  ! the compiler of the GPU, too, that nothing remains but the number of the iteration
  integer function distance(n, x, bound) result(r)
    integer, intent(in) :: n, x, bound
    integer :: k, m, more
    m = n
    more = -bound
    do
      select case (nd(m)%op)
      case (N_PAREN)
        m = nd(m)%a
      case (N_ADD)
        if (nd(nd(m)%b)%op == N_ICON) then
          more = more + nd(nd(m)%b)%ival
          m = nd(m)%a
        else if (nd(nd(m)%a)%op == N_ICON) then
          more = more + nd(nd(m)%a)%ival
          m = nd(m)%b
        else
          exit
        end if
      case (N_SUB)
        if (nd(nd(m)%b)%op /= N_ICON) exit
        more = more - nd(nd(m)%b)%ival
        m = nd(m)%a
      case default
        exit
      end select
      if (abs(more) > 1000000) exit
    end do
    r = 0
    if (nd(m)%op == N_ICON .and. abs(more) <= 1000000) then
      if (abs(nd(m)%ival) <= 1000000) then
        r = int_const(nd(m)%ival + more)
        return
      end if
    else if (nd(m)%op == G_VALUE) then
      r = nd(m)%ival
    else if (nd(m)%op == N_VAR .and. nd(m)%bind == 0) then
      k = find_name(nd(m)%sym)
      if (k > 0) then
        if (nam(k)%zero > 0) then
          r = nam(k)%zero
          if (nam(k)%counted) r = load(TY_INT, r)
          more = more + nam(k)%first
        end if
      end if
    end if
    if (r == 0 .or. abs(more) > 1000000) then
      r = op2c(130, yt_int, x, bound)
    else if (more /= 0) then
      r = op2c(128, yt_int, r, more)
    end if
  end function distance

  integer function without_gaps(n, stride) result(r)       ! a stride: n if that is known when the program is started
    integer, intent(in) :: n, stride
    integer :: c
    if (close == 0) then
      close = new_id()
      call put(TYPES, 48, [yt_bool, close])
      call put(DECO, 71, [close, 1, 1])
    end if
    c = int_const(n)
    r = op3(169, yt_int, close, c, stride)
  end function without_gaps

  recursive integer function local_element(k, n) result(r)              ! pointer to the element n of a local array
    integer, intent(in) :: k, n
    integer :: s, d, i, x, at, stride
    s = nd(n)%sym
    i = nd(n)%a
    at = int_const(0)
    stride = 1
    do d = 1, sy(s)%rank
      x = index_value(i)
      x = op2(130, yt_int, x, int_const(sy(s)%lb(d)))
      if (stride > 1) x = op2(132, yt_int, x, int_const(stride))
      if (d == 1) at = x
      if (d > 1) at = op2(128, yt_int, at, x)
      stride = stride * sy(s)%ext(d)
      i = nd(i)%next
    end do
    i = pointer_to(symbol_kind(s))
    if (nam(k)%private) i = define_type(32, [6, type_of(symbol_kind(s))])
    r = new_id()
    call put(CODE, 65, [i, r, nam(k)%id, at])
  end function local_element

  subroutine cost(w)
    integer, intent(in) :: w
    cost_weight(cost_now) = cost_weight(cost_now) + w
  end subroutine cost

  ! ---------------------------------------------------------------- expressions
  integer function load(ty, p) result(r)
    integer, intent(in) :: ty, p
    r = new_id()
    call put(CODE, 61, [type_of(ty), r, p])
  end function load

  recursive integer function value(n) result(r)
    integer, intent(in) :: n
    integer :: k, t, a, b, x
    r = 0
    if (.not. possible) return
    if (nd(n)%rank > 0) then
      call no('an array expression', nd(n)%line)
      return
    end if
    call check_type(n, 'an expression')
    if (.not. possible) return
    t = type_of(node_type(n))
    select case (nd(n)%op)
    case (N_ICON)
      r = int_const(nd(n)%ival)
      if (nd(n)%kd == 8) r = long_const(nd(n)%lval)
    case (N_RCON)
      r = real_constant(real(nd(n)%rval))
    case (N_LCON)
      r = merge(c_true, c_false, nd(n)%ival /= 0)
    case (N_PAREN)
      r = value(nd(n)%a)
    case (N_VAR, N_COMP)
      k = 0
      if (nd(n)%op == N_VAR .and. nd(n)%bind == 0) k = find_name(nd(n)%sym)
      if (k > 0) then
        r = nam(k)%id
        if (.not. nam(k)%value) r = load(node_type(n), r)
      else if (same_for_all(n)) then
        if (nd(n)%op == N_VAR .and. sy(nd(n)%sym)%value > 0 .and. this_fun /= 0) call no('this argument', nd(n)%line)
        r = from_outside(n)
      else if (nd(n)%op == N_COMP .or. in_local_object(n)) then
        r = stored(n)
      else
        call no("'" // trim(sy(nd(n)%sym)%name) // "' is " // trim(what_is(nd(n)%sym)), nd(n)%line)
      end if
    case (N_ELEM)
      k = 0
      if (nd(n)%bind == 0) k = find_name(nd(n)%sym)
      if (k > 0) then
        r = load(node_type(n), local_element(k, n))
      else
        r = stored(n)
      end if
    case (N_EXT, N_LBD)
      if (nd(n)%bind /= 0) then
        call no('the shape of a component of an array element', nd(n)%line)
        return
      end if
      if (sy(root_of(nd(n)%sym))%optional) call no('an optional argument', nd(n)%line)
      if (this_fun /= 0 .and. sc(owner(sy(nd(n)%sym)%scope))%kind == SC_PROC) call no('an array argument', nd(n)%line)
      r = from_outside(n)
      if (nd(n)%kd == 8) call no('this bound of type integer(8)', nd(n)%line)
    case (N_TMP)                           ! bounds of the loops
      r = from_outside(n)
    case (N_ADD, N_SUB, N_MUL)
      a = value(nd(n)%a)
      b = value(nd(n)%b)
      k = merge(128, 129, nd(n)%ty == TY_INT)
      if (nd(n)%op == N_SUB) k = k + 2
      if (nd(n)%op == N_MUL) k = k + 4
      r = op2(k, t, a, b)
      call cost(1)
    case (N_DIV)
      a = value(nd(n)%a)
      b = nd(n)%b
      if (nd(b)%op == N_PAREN) b = nd(b)%a
      if (nd(n)%ty == TY_REAL .and. nd(b)%op == N_POW .and. nd(nd(b)%b)%op == N_ICON) then
        k = nd(nd(b)%b)%ival               ! a / sqrt(x) ** 3
        x = nd(b)%a
        if (nd(x)%op == N_INTR .and. nd(x)%ival == I_SQRT .and. k >= 2 .and. k <= 4) then
          x = value(nd(x)%a)
          if (.not. possible) return
          x = ext(32, t, [x])
          do b = 1, k
            a = op2(133, t, a, x)
          end do
          r = a
          call cost(k + 3)
          return
        end if
      end if
      if (nd(n)%ty == TY_REAL .and. nd(b)%op == N_INTR .and. nd(b)%ival == I_SQRT) then
        r = ext(32, t, [value(nd(b)%a)])   ! InverseSqrt
        if (nd(nd(n)%a)%op /= N_RCON) then
          r = op2(133, t, a, r)
        else if (abs(nd(nd(n)%a)%rval - 1) > 0) then
          r = op2(133, t, a, r)
        end if
        call cost(4)
        return
      end if
      b = value(nd(n)%b)
      r = op2(merge(135, 136, nd(n)%ty == TY_INT), t, a, b)
      call cost(4)
    case (N_NEG)
      r = op1(merge(126, 127, nd(n)%ty == TY_INT), t, value(nd(n)%a))
      call cost(1)
    case (N_POW)
      r = power(n)
    case (N_CMP)
      if (nd(nd(n)%a)%ty /= TY_INT .and. nd(nd(n)%a)%ty /= TY_REAL) then
        call no('this comparison', nd(n)%line)
        return
      end if
      a = value(nd(n)%a)
      b = value(nd(n)%b)
      if (nd(nd(n)%a)%ty == TY_INT) then
        k = INT_CMP(nd(n)%ival)
      else
        k = REAL_CMP(nd(n)%ival)
      end if
      r = op2(k, yt_bool, a, b)
      call cost(1)
    case (N_NOT)
      r = op1(168, yt_bool, value(nd(n)%a))
    case (N_AND, N_OR)
      if (harmless(nd(n)%b)) then
        a = value(nd(n)%a)
        b = value(nd(n)%b)
        r = op2(merge(167, 166, nd(n)%op == N_AND), yt_bool, a, b)
      else                                 ! the second operand only if it is needed
        x = local_variable(TY_LOG)
        a = value(nd(n)%a)
        call put(CODE, 62, [x, a])
        k = new_id()
        b = new_id()
        call selection(b)
        if (nd(n)%op == N_AND) call branch_if(a, k, b)
        if (nd(n)%op == N_OR) call branch_if(a, b, k)
        call label(k)
        call put_store(x, value(nd(n)%b))
        call branch(b)
        call label(b)
        r = load(TY_LOG, x)
      end if
      call cost(1)
    case (N_EQV, N_NEQV)
      a = value(nd(n)%a)
      b = value(nd(n)%b)
      r = op2(merge(164, 165, nd(n)%op == N_EQV), yt_bool, a, b)
    case (N_CVT)
      a = nd(n)%a
      if (nd(a)%ty == TY_CPX) call no('complex numbers', nd(n)%line)
      if (.not. possible) return
      x = value(a)
      if (nd(a)%ty == nd(n)%ty .and. nd(a)%kd /= nd(n)%kd) then
        r = op1(114, t, x)                 ! integers of different size
      else if (nd(a)%ty == nd(n)%ty) then
        r = x
      else if (nd(a)%kd == 8) then
        r = library_call('gpu_from_long', [x], t, n)
      else
        r = op1(merge(111, 110, nd(n)%ty == TY_REAL), t, x)
      end if
      call cost(1)
    case (N_CALL)
      r = call_function(n)
    case (N_INTR)
      r = intrinsic_value(n)
    case (N_TRANSFER)
      a = nd(n)%a
      if (nd(a)%rank > 0 .or. .not. possible_type(nd(a)%ty, nd(a)%kd) .or. nd(a)%ty == TY_LOG .or. nd(n)%ty == TY_LOG .or. &
          nd(a)%kd /= nd(n)%kd) &
        call no("this use of 'transfer'", nd(n)%line)
      r = value(a)
      if (nd(a)%ty /= nd(n)%ty) r = op1(124, t, r)
    case (N_RED)
      r = reduction_value(n)
    case (N_SIZE)
      r = size_value(n)
      if (nd(n)%kd == 8 .and. possible) r = op1(114, t, r)
    case (G_VALUE)
      r = nd(n)%ival
    case (G_ELEM)
      a = value(nd(n)%a)
      r = new_id()
      call put(CODE, 65, [pointer_to(node_type(n)), r, nd(n)%ival, a])
      r = load(node_type(n), r)
    case default
      call no('this expression', nd(n)%line)
    end select
  end function value

  subroutine put_store(p, v)
    integer, intent(in) :: p, v
    call put(CODE, 62, [p, v])
  end subroutine put_store

  recursive logical function harmless(n) result(r)         ! may it be calculated even if it is not needed?
    integer, intent(in) :: n
    integer :: a
    r = .true.
    if (n == 0) return
    r = .not. any(nd(n)%op == [N_ELEM, N_COMP, N_CALL, N_DIV, N_INTR, N_AND, N_OR, N_RED, N_SIZE])
    if (.not. r .or. nd(n)%op == N_VAR .or. nd(n)%op == N_EXT .or. nd(n)%op == N_LBD) return
    a = nd(n)%a
    r = harmless(a)
    if (r) r = harmless(nd(n)%b)
  end function harmless

  function what_is(s) result(r)
    integer, intent(in) :: s
    character(len=40) :: r
    r = 'not possible here'
    if (sy(s)%pointer) r = 'a pointer'
    if (sy(s)%alloc) r = 'allocatable'
    if (sy(root_of(s))%optional) r = 'an optional argument'
  end function what_is

  subroutine start_view(k)
    integer, intent(in) :: k
    integer :: i
    if (aligned == 0) then
      yt_int4 = define_type(23, [yt_int, 4])
      p_int4 = define_type(32, [SC_UNIFORM, yt_int4])
      i = define_type(29, [yt_int4])
      call put(DECO, 71, [i, 6, 16])
      i = define_type(30, [i])
      call put(DECO, 72, [i, 0, 35, 0])
      call put(DECO, 71, [i, 3])
      p_buffer4 = define_type(32, [SC_UNIFORM, i])
      aligned = new_id()
      call put(TYPES, 48, [yt_bool, aligned])              ! OpSpecConstantTrue
      call put(DECO, 71, [aligned, 1, 0])                  ! SpecId 0
    end if
    if (ar(k)%view == 0) ar(k)%view = new_id()
  end subroutine start_view

  ! ---------------------------------------------------------------- arrays
  ! An operation with arrays is written as expressions for single elements: element by element if there are only a few,
  ! otherwise with a loop. Nodes that exist only here:
  !   G_VALUE  a value that has been calculated, ival: its number
  !   G_ARRAY  an array in a variable of the function, ival: the variable, sym: a symbol with its shape
  !   G_ELEM   an element of it, a: its place, counted from 0

  ! the element of n with the offsets e, which are nodes, too: 0 for the first element of every dimension
  recursive integer function element_of(n, e) result(r)
    integer, intent(in) :: n, e(MAXRANK)
    integer :: s, k, q, i, x, last, f(MAXRANK), c
    r = mk(nd(n)%op, nd(n)%ty, nd(n)%kd)
    nd(r) = nd(n)
    nd(r)%next = 0
    if (nd(n)%rank == 0 .or. .not. possible) return
    if (nnode + 200 > size(nd)) then
      call no('such a long statement', nd(n)%line)
      return
    end if
    nd(r)%rank = 0
    s = nd(n)%sym
    select case (nd(n)%op)
    case (N_VAR, N_SECT)
      nd(r)%op = N_ELEM
      last = 0
      q = 0
      i = nd(n)%a
      do k = 1, sy(s)%rank
        if (nd(n)%op == N_VAR) then
          x = mk_bin(N_ADD, lower_bound(n, k), e(k))
        else if (nd(i)%op == N_TRIP) then
          q = q + 1
          x = e(q)
          c = nd(i)%c
          if (c /= 0) x = mk_bin(N_MUL, x, element_of(c, e))
          if (nd(i)%a /= 0) then
            x = mk_bin(N_ADD, element_of(nd(i)%a, e), x)
          else                             ! also if the step is negative
            x = mk_bin(N_ADD, lower_bound(n, k), x)
          end if
        else if (nd(i)%rank > 0) then
          q = q + 1
          f = 0
          f(1) = e(q)
          x = element_of(i, f)
        else
          x = element_of(i, e)
        end if
        if (nd(n)%op == N_SECT) i = nd(i)%next
        if (last == 0) nd(r)%a = x
        if (last /= 0) nd(last)%next = x
        last = x
      end do
      if (sy(s)%cls == C_PARAM .and. sy(s)%ty /= TY_DER .and. nd(n)%bind == 0) call known_element(r)
    case (N_COMP)
      x = element_of(nd(n)%a, e)
      nd(r)%a = x
    case (G_ARRAY)
      nd(r)%op = G_ELEM
      x = e(sy(s)%rank)
      do k = sy(s)%rank - 1, 1, -1
        x = mk_bin(N_ADD, mk_bin(N_MUL, x, mk_int(sy(s)%ext(k))), e(k))
      end do
      nd(r)%a = x
    case (N_ARRC)
      if (nd(e(1))%op /= N_ICON) then
        call no('a long array constructor', nd(n)%line)
        return
      end if
      i = nd(n)%a
      do k = 1, nd(e(1))%ival
        i = nd(i)%next
      end do
      r = element_of(i, e)
    case (N_INTR, N_CALL)
      last = 0
      nd(r)%a = 0
      i = nd(n)%a
      do while (i /= 0)
        x = element_of(i, e)
        if (last == 0) nd(r)%a = x
        if (last /= 0) nd(last)%next = x
        last = x
        i = nd(i)%next
      end do
    case (N_XFORM)
      r = moved_element(n, e)
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_CMP, N_AND, N_OR, N_EQV, N_NEQV, N_NEG, N_NOT, N_CVT, N_PAREN)
      x = element_of(nd(n)%a, e)
      nd(r)%a = x
      if (nd(n)%b /= 0) then
        x = element_of(nd(n)%b, e)
        nd(r)%b = x
      end if
    case default
      call no('this array expression', nd(n)%line)
    end select
  end function element_of

  recursive integer function moved_element(n, e) result(r)                   ! transpose, matmul, spread, reshape
    integer, intent(in) :: n, e(MAXRANK)
    integer :: k, q, x, y, f(MAXRANK), at
    r = mk_int(0)
    f = 0
    select case (nd(n)%ival)
    case (I_TRANSPOSE)
      f(1) = e(2)
      f(2) = e(1)
      r = element_of(nd(n)%a, f)
    case (I_SPREAD)
      if (nd(nd(n)%a)%rank > 0) then
        q = 0
        do k = 1, nd(n)%rank
          if (k == nd(n)%c) cycle
          q = q + 1
          f(q) = e(k)
        end do
      end if
      if (nd(n)%c < 0 .and. nd(nd(n)%a)%rank > 0) f(1) = mk_int(0)
      r = element_of(nd(n)%a, f)
    case (I_MATMUL)
      q = const_ext(nd(n)%b, 1)
      if (q < 0) q = const_ext(nd(n)%a, nd(nd(n)%a)%rank)
      if (q < 0 .or. q > 16) then
        call no("'matmul' with large arrays or an unknown shape", nd(n)%line)
        return
      end if
      r = convert(mk_int(0), nd(n)%ty, nd(n)%kd)
      do k = 1, q
        f = 0
        f(1) = mk_int(k - 1)
        if (nd(nd(n)%a)%rank == 2) f(2) = f(1)
        if (nd(nd(n)%a)%rank == 2) f(1) = e(1)
        x = element_of(nd(n)%a, f)
        f = 0
        f(1) = mk_int(k - 1)
        if (nd(nd(n)%b)%rank == 2) f(2) = e(nd(nd(n)%a)%rank)
        y = element_of(nd(n)%b, f)
        x = convert(x, nd(n)%ty, nd(n)%kd)
        y = convert(y, nd(n)%ty, nd(n)%kd)
        x = mk_bin(N_MUL, x, y)
        if (k == 1) r = x
        if (k > 1) r = mk_bin(N_ADD, r, x)
      end do
    case (I_RESHAPE)
      at = 0
      do k = nd(n)%rank, 1, -1
        q = const_ext(n, k)
        if (q < 0 .or. nd(e(k))%op /= N_ICON) then
          call no("'reshape' with large arrays or an unknown shape", nd(n)%line)
          return
        end if
        at = at * q + nd(e(k))%ival
      end do
      do k = 1, nd(nd(n)%a)%rank
        q = const_ext(nd(n)%a, k)
        if (q < 0 .and. k < nd(nd(n)%a)%rank) then
          call no("'reshape' with large arrays or an unknown shape", nd(n)%line)
          return
        end if
        if (k == nd(nd(n)%a)%rank) q = at + 1
        f(k) = mk_int(mod(at, max(1, q)))
        at = at / max(1, q)
      end do
      r = element_of(nd(n)%a, f)
    case default
      call no("'" // trim(iname(nd(n)%ival)) // "' with an array as result", nd(n)%line)
    end select
  end function moved_element

  subroutine known_element(r)              ! element of a constant array, if the subscripts are constant
    integer, intent(inout) :: r
    integer :: i, k, s, at, stride
    s = nd(r)%sym
    i = nd(r)%a
    at = 0
    stride = 1
    do k = 1, sy(s)%rank
      if (nd(i)%op /= N_ICON) return
      at = at + (nd(i)%ival - sy(s)%lb(k)) * stride
      stride = stride * sy(s)%ext(k)
      i = nd(i)%next
    end do
    if (at < 0 .or. at >= stride) return
    i = constant_at(s, at)
    r = i
  end subroutine known_element

  integer function lower_bound(n, k)       ! of the array that n refers to
    integer, intent(in) :: n, k
    integer :: s
    s = nd(n)%sym
    if (sy(s)%constshape .or. (sy(s)%lbn(k) == 0 .and. .not. (sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%assoc))) then
      lower_bound = mk_int(sy(s)%lb(k))
      return
    end if
    lower_bound = mk(N_LBD, TY_INT, 4)
    nd(lower_bound)%sym = s
    nd(lower_bound)%bind = nd(n)%bind
    nd(lower_bound)%ival = k
  end function lower_bound

  integer function extent_of_dimension(n, k) result(r)
    integer, intent(in) :: n, k
    integer :: s
    s = nd(n)%sym
    if (sy(s)%constshape) then
      r = mk_int(sy(s)%ext(k))
      return
    end if
    r = mk(N_EXT, TY_INT, 4)
    nd(r)%sym = s
    nd(r)%bind = nd(n)%bind
    nd(r)%ival = k
  end function extent_of_dimension

  recursive integer function variable_extent(n, d) result(e)                 ! 0: not possible
    integer, intent(in) :: n, d
    integer :: i, k, lo, hi
    e = const_ext(n, d)
    if (e >= 0) then
      e = mk_int(e)
      return
    end if
    e = 0
    if (nd(n)%rank == 0) return
    select case (nd(n)%op)
    case (N_VAR)
      e = extent_of_dimension(n, d)
    case (N_SECT)
      k = 0
      i = nd(n)%a
      do hi = 1, sy(nd(n)%sym)%rank
        if (nd(i)%op == N_TRIP .or. nd(i)%rank > 0) k = k + 1
        if (k == d) exit
        i = nd(i)%next
      end do
      k = hi
      if (nd(i)%op /= N_TRIP) then
        e = variable_extent(i, 1)
        return
      end if
      if (nd(i)%a == 0 .and. nd(i)%b == 0 .and. nd(i)%c == 0) then
        e = extent_of_dimension(n, k)
        return
      end if
      lo = nd(i)%a
      hi = nd(i)%b
      if (lo == 0) lo = lower_bound(n, k)
      if (hi == 0) hi = mk_bin(N_SUB, mk_bin(N_ADD, lower_bound(n, k), extent_of_dimension(n, k)), mk_int(1))
      if (nd(i)%c /= 0) then
        e = mk_bin(N_DIV, mk_bin(N_ADD, mk_bin(N_SUB, hi, lo), nd(i)%c), nd(i)%c)
      else
        e = mk_bin(N_ADD, mk_bin(N_SUB, hi, lo), mk_int(1))
      end if
    case (N_INTR, N_CALL)
      i = nd(n)%a
      if (nd(n)%op == N_CALL) then
        if (.not. pr(sy(nd(n)%sym)%proc)%elemental) return
      end if
      do while (i /= 0 .and. e == 0)
        e = variable_extent(i, d)
        i = nd(i)%next
      end do
    case (N_XFORM)
      if (nd(n)%ival == I_TRANSPOSE) e = variable_extent(nd(n)%a, 3 - d)
      if (nd(n)%ival == I_MATMUL .and. d == 1 .and. nd(nd(n)%a)%rank == 2) e = variable_extent(nd(n)%a, 1)
      if (nd(n)%ival == I_MATMUL .and. e == 0) e = variable_extent(nd(n)%b, nd(nd(n)%b)%rank)
      if (nd(n)%ival == I_SPREAD) then
        if (nd(n)%c < 0 .or. d == nd(n)%c) then
          e = nd(n)%b
        else
          e = variable_extent(nd(n)%a, merge(d, d - 1, d < nd(n)%c))
        end if
      end if
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_CMP, N_AND, N_OR, N_EQV, N_NEQV, N_NEG, N_NOT, N_CVT, N_PAREN, N_COMP)
      e = variable_extent(nd(n)%a, d)
      if (e == 0 .and. nd(n)%b /= 0) e = variable_extent(nd(n)%b, d)
    end select
  end function variable_extent

  ! extents of the arrays a and b (0: only a); few: they are known, and there are not many elements
  subroutine common_shape(a, b, ext, few)
    integer, intent(in) :: a, b
    integer, intent(out) :: ext(MAXRANK)
    logical, intent(out) :: few
    integer :: k, x, total
    ext = 0
    few = .true.
    total = 1
    do k = 1, nd(a)%rank
      x = const_ext(a, k)
      if (x < 0 .and. b /= 0) x = const_ext(b, k)
      if (x >= 0) then
        ext(k) = mk_int(x)
        total = min(total * min(x, 1000), 1000000)
      else
        few = .false.
        ext(k) = variable_extent(a, k)
        if (ext(k) == 0 .and. b /= 0) ext(k) = variable_extent(b, k)
        if (ext(k) == 0) call no('an array expression with an unknown shape', nd(a)%line)
      end if
    end do
    if (total > MAXFEW) few = .false.
  end subroutine common_shape

  ! a copy of n in which everything is calculated that does not depend on the element
  recursive integer function settle(n) result(r)
    integer, intent(in) :: n
    integer :: i, k, x, last
    logical :: keep
    r = mk(nd(n)%op, nd(n)%ty, nd(n)%kd)
    nd(r) = nd(n)
    nd(r)%next = 0
    if (.not. possible) return
    if (nd(n)%rank == 0 .and. nd(n)%op /= N_TRIP) then
      if (is_const(n) .or. nd(n)%op == G_VALUE) return
      if (nd(n)%op == N_VAR .and. nd(n)%bind == 0) then    ! indices stay visible
        k = find_name(nd(n)%sym)
        if (k > 0) then
          if (nam(k)%value) return
        end if
      end if
      x = 0
      if (memo) then
        do k = 1, nmemo
          if (same_item(me_node(k), n)) x = me_id(k)
        end do
      end if
      if (x == 0) then
        keep = memo
        memo = .false.
        x = value(n)
        memo = keep
        if (memo .and. nmemo < size(me_node)) then
          nmemo = nmemo + 1
          me_node(nmemo) = n
          me_id(nmemo) = x
        end if
      end if
      nd(r) = node(op=G_VALUE, ty=nd(n)%ty, kd=nd(n)%kd, ival=x, line=nd(n)%line)
      return
    end if
    select case (nd(n)%op)
    case (N_CALL)
      if (.not. pr(sy(nd(n)%sym)%proc)%elemental) then
        keep = memo
        memo = .false.
        x = call_function(n)
        memo = keep
        if (.not. possible) return
        k = pr(sy(nd(n)%sym)%proc)%result
        i = local_array(symbol_kind(k), elements_of(k))
        call put_store(i, x)
        nd(r) = node(op=G_ARRAY, ty=nd(n)%ty, kd=nd(n)%kd, rank=nd(n)%rank, ival=i, sym=k, line=nd(n)%line)
        return
      end if
      call settle_list(n, r)
    case (N_SECT, N_INTR, N_ARRC)
      call settle_list(n, r)
      if (nd(n)%op == N_SECT .and. nd(n)%bind /= 0) then   ! the object with this component
        x = settle_place(nd(n)%bind)
        nd(r)%bind = x
      end if
    case (N_VAR)
      if (nd(n)%bind /= 0) then
        x = settle_place(nd(n)%bind)
        nd(r)%bind = x
      end if
      return
    case default
      if (nd(n)%op == N_TRIP) then
        if (nd(n)%a /= 0) then
          if (nd(nd(n)%a)%kd == 8) call no('a section with bounds of type integer(8)', nd(n)%line)
        end if
        if (nd(n)%b /= 0) then
          if (nd(nd(n)%b)%kd == 8) call no('a section with bounds of type integer(8)', nd(n)%line)
        end if
      end if
      if (nd(n)%a /= 0) then
        x = settle(nd(n)%a)
        nd(r)%a = x
      end if
      if (nd(n)%b /= 0) then
        x = settle(nd(n)%b)
        nd(r)%b = x
      end if
      if (nd(n)%op == N_TRIP .and. nd(n)%c /= 0) then
        x = settle(nd(n)%c)
        nd(r)%c = x
      end if
    end select

  contains

    subroutine settle_list(n, r)
      integer, intent(in) :: n, r
      last = 0
      i = nd(n)%a
      nd(r)%a = 0
      do while (i /= 0)
        if (nd(i)%op == N_IDO .or. (nd(n)%op == N_ARRC .and. nd(i)%rank > 0)) then
          call no('this array constructor', nd(n)%line)
          return
        end if
        x = settle(i)
        if (last == 0) nd(r)%a = x
        if (last /= 0) nd(last)%next = x
        last = x
        i = nd(i)%next
      end do
    end subroutine settle_list
  end function settle

  integer function elements_of(s)          ! number of elements of an array with a constant shape
    integer, intent(in) :: s
    elements_of = product(sy(s)%ext(1:sy(s)%rank))
  end function elements_of

  subroutine next_element(e, ext)          ! constant offsets
    integer, intent(inout) :: e(MAXRANK)
    integer, intent(in) :: ext(MAXRANK)
    integer :: k, v
    do k = 1, MAXRANK
      if (ext(k) == 0) return
      v = nd(e(k))%ival + 1
      if (v >= nd(ext(k))%ival) v = 0
      e(k) = mk_int(v)
      if (v > 0) return
    end do
  end subroutine next_element

  integer function count_of(ext)
    integer, intent(in) :: ext(MAXRANK)
    integer :: k
    count_of = 1
    do k = 1, MAXRANK
      if (ext(k) /= 0) count_of = count_of * nd(ext(k))%ival
    end do
  end function count_of

  ! --- loops over the elements, the first dimension is the innermost one
  subroutine open_loops(rank, ext, e, l, back)
    integer, intent(in) :: rank, ext(MAXRANK)
    integer, intent(out) :: e(MAXRANK)
    type(loops_t), intent(out) :: l
    logical, intent(in), optional :: back(MAXRANK)         ! from the last element to the first
    integer :: k, n(MAXRANK), body, x
    l%rank = rank
    l%cost = cost_now
    e = 0
    do k = 1, rank
      n(k) = value(ext(k))
    end do
    l%n = n
    do k = rank, 1, -1
      if (.not. possible) return
      if (ncost == MAXCOST) then
        call no('too many loops', nd(ext(k))%line)
        return
      end if
      ncost = ncost + 1
      cost_up(ncost) = cost_now
      cost_weight(ncost) = 2
      cost_lo(ncost) = 0
      cost_hi(ncost) = 0
      if (known_outside(ext(k)) .and. this_fun == 0) then
        cost_lo(ncost) = mk_int(1)
        cost_hi(ncost) = ext(k)
      end if
      cost_guess(ncost) = 16
      cost_now = ncost
      l%i(k) = local_variable(TY_INT)
      call put_store(l%i(k), int_const(0))
      l%head(k) = new_id()
      l%next(k) = new_id()
      l%out(k) = new_id()
      body = new_id()
      call branch(l%head(k))
      call label(l%head(k))
      call put(CODE, 246, [l%out(k), l%next(k), 0])
      l%test = new_id()
      call branch(l%test)
      call label(l%test)
      l%now(k) = load(TY_INT, l%i(k))
      call branch_if(op2(177, yt_bool, l%now(k), n(k)), body, l%out(k))
      call label(body)
      e(k) = mk(G_VALUE, TY_INT, 4)
      x = l%now(k)
      if (present(back)) then
        if (back(k)) then
          x = op2(130, yt_int, n(k), x)
          x = op2c(130, yt_int, x, 1)
        end if
      end if
      nd(e(k))%ival = x
    end do
  end subroutine open_loops

  subroutine close_loops(l)
    type(loops_t), intent(in) :: l
    integer :: k
    do k = 1, l%rank
      if (possible) call close_loop(l, k)
    end do
    cost_now = l%cost
  end subroutine close_loops

  subroutine close_loop(l, k)
    type(loops_t), intent(in) :: l
    integer, intent(in) :: k
    call branch(l%next(k))
    call label(l%next(k))
    call put_store(l%i(k), op2c(128, yt_int, l%now(k), 1))
    call branch(l%head(k))
    call label(l%out(k))
  end subroutine close_loop

  ! l = r for an array l; the types are the same
  recursive subroutine array_assignment(l0, r0)
    integer, intent(in) :: l0, r0
    integer :: l, r, ext(MAXRANK), e(MAXRANK), k, i, v(MAXFEW), n, places(MAXFEW)
    logical :: few
    if (nd(r0)%rank > 0) then
      call common_shape(l0, r0, ext, few)
    else
      call common_shape(l0, 0, ext, few)
    end if
    if (.not. possible) return
    call check_place(l0)
    memo = .true.                          ! the same subscripts on both sides get the same numbers
    nmemo = 0
    r = settle(r0)
    l = settle(l0)
    memo = .false.
    if (.not. possible) return
    if (few) then                          ! all values and subscripts first
      n = count_of(ext)
      e = 0
      do k = 1, nd(l)%rank
        e(k) = mk_int(0)
      end do
      do i = 1, n
        if (nd(r)%rank == 0 .and. i > 1) then
          v(i) = v(1)
        else
          v(i) = value(element_of(r, e))
        end if
        places(i) = element_of(l, e)
        call settle_subscripts(places(i))
        if (.not. possible) return
        call next_element(e, ext)
      end do
      do i = 1, n
        call store_element(places(i), v(i))
        if (.not. possible) return
      end do
    else
      call large_assignment(l, r, ext)
    end if
  end subroutine array_assignment

  ! l = r for many elements, both after settle. No element may be changed before it is read for another one. If other
  ! elements of l are used on the right side, there are several possibilities:
  !   the loops run in the suitable direction                               a(2:n) = a(1:n-1)
  !   the values of the innermost loop are stored some iterations later     a(2:n-1) = a(1:n-2) + a(3:n)
  !   a temporary array, if the size is a small constant
  recursive subroutine large_assignment(l, r, ext)
    integer, intent(in) :: l, r, ext(MAXRANK)
    integer :: e(MAXRANK), f(MAXRANK), g(MAXRANK), k, i, v, links, delay, total, at, p, ring, x, y, element, yes, out
    logical :: back(MAXRANK), good, active(size(shift, dim=2))
    type(loops_t) :: loops, rest
    total = 1
    do k = 1, nd(l)%rank
      e(k) = mk(G_VALUE, TY_INT, 4)        ! only marks
      nd(e(k))%ival = -k
      if (nd(ext(k))%op /= N_ICON) total = 0
      if (total > 0) total = total * min(nd(ext(k))%ival, MAXTEMP + 1)
      if (total > MAXTEMP) total = 0
    end do
    e(nd(l)%rank+1:) = 0
    element = element_of(l, e)
    nshift = 0
    overlaps = 0
    k = base_element(element)
    do while (possible)                    ! subscripts on the left side
      call find_shifts(element, nd(k)%a)
      if (nd(k)%bind == 0) exit
      k = base_element(nd(k)%bind)
    end do
    if (.not. possible) return
    if (overlaps == 0 .and. nshift > 0) overlaps = nd(k)%sym
    if (overlaps /= 0) then
      call no("an array assignment that uses other elements of '" // trim(sy(root_of(overlaps))%name) // &
              "' on the left side", nd(l)%line)
      return
    end if
    i = element_of(r, e)
    if (possible) call find_shifts(element, i)
    if (.not. possible) return
    back = .false.
    delay = 0
    good = overlaps == 0
    active = .false.
    active(1:nshift) = .true.
    do k = nd(l)%rank, 1, -1               ! the outermost loop first
      if (any(active .and. shift(k, :) < 0)) then
        if (all(shift(k, :) <= 0 .or. .not. active)) then
          back(k) = .true.
        else if (k == 1) then
          delay = -minval(shift(k, :), mask=active)
          if (delay > MAXDELAY) good = .false.
        else
          good = .false.
        end if
      end if
      active = active .and. shift(k, :) == 0
    end do
    if (.not. good .and. total <= 0) then
      if (overlaps == 0) overlaps = nd(base_element(element))%sym
      call no("an array assignment that uses other elements of '" // trim(sy(root_of(overlaps))%name) // &
              "' on the right side", nd(l)%line)
      return
    end if
    links = nlink
    if (.not. good) then
      ring = local_array(node_type(l), max(total, 1))
      call open_loops(nd(l)%rank, ext, e, loops)
      v = value(element_of(r, e))
      if (.not. possible) return
      p = element_pointer(ring, node_type(l), position(e))
      call put_store(p, v)
      call close_loops(loops)
      links = nlink
      call open_loops(nd(l)%rank, ext, e, loops)
      p = element_pointer(ring, node_type(l), position(e))
      v = load(node_type(l), p)
      call store_element(element_of(l, e), v)
      call close_loops(loops)
    else if (delay == 0) then
      call open_loops(nd(l)%rank, ext, e, loops, back)
      v = value(element_of(r, e))
      if (possible) call store_element(element_of(l, e), v)
      call close_loops(loops)
    else                                   ! ring: the last values
      ring = local_array(node_type(l), delay)
      call open_loops(nd(l)%rank, ext, e, loops, back)
      v = value(element_of(r, e))
      if (.not. possible) return
      p = element_pointer(ring, node_type(l), op2c(139, yt_int, loops%now(1), delay))
      x = op2c(130, yt_int, loops%now(1), delay)
      yes = new_id()
      out = new_id()
      y = op2c(175, yt_bool, x, 0)
      call selection(out)
      call branch_if(y, yes, out)
      call label(yes)
      f = e
      f(1) = mk(G_VALUE, TY_INT, 4)
      nd(f(1))%ival = x
      at = load(node_type(l), p)
      call store_element(element_of(l, f), at)
      call branch(out)
      call label(out)
      call put_store(p, v)
      if (.not. possible) return
      call close_loop(loops, 1)
      cost_now = loops%cost
      g = 0                                ! those that remain
      g(1) = mk_int(delay)
      call open_loops(1, g, f, rest)
      if (.not. possible) return
      x = op2c(130, yt_int, loops%n(1), delay)
      x = op2(128, yt_int, x, rest%now(1))
      yes = new_id()
      out = new_id()
      y = op2c(175, yt_bool, x, 0)
      call selection(out)
      call branch_if(y, yes, out)
      call label(yes)
      f = e
      f(1) = mk(G_VALUE, TY_INT, 4)
      nd(f(1))%ival = x
      p = element_pointer(ring, node_type(l), op2c(139, yt_int, x, delay))
      at = load(node_type(l), p)
      call store_element(element_of(l, f), at)
      if (.not. possible) return
      call branch(out)
      call label(out)
      call close_loops(rest)
      do k = 2, loops%rank
        call close_loop(loops, k)
      end do
      cost_now = loops%cost
    end if
    if (possible .and. nlink > links) call assigned_with_calls(l)

  contains

    integer function position(e) result(r)                 ! of the element in the temporary array
      integer, intent(in) :: e(MAXRANK)
      integer :: k
      r = nd(e(nd(l)%rank))%ival
      do k = nd(l)%rank - 1, 1, -1
        r = op2c(132, yt_int, r, nd(ext(k))%ival)
        r = op2(128, yt_int, r, nd(e(k))%ival)
      end do
    end function position
  end subroutine large_assignment

  integer function element_pointer(array, ty, at) result(r)                  ! of a local array, at: from 0
    integer, intent(in) :: array, ty, at
    integer :: t
    t = pointer_to(ty)
    r = new_id()
    call put(CODE, 65, [t, r, array, at])
  end function element_pointer

  subroutine assigned_with_calls(l)        ! functions are called while l is changed: see check_calls_in_loops
    integer, intent(in) :: l
    integer :: i, k
    i = base_element(l)
    do while (nd(i)%bind /= 0)
      i = base_element(nd(i)%bind)
    end do
    if (find_name(nd(i)%sym) /= 0) return
    k = array_number(nd(i)%sym, nd(l)%line)
    if (possible) ar(k)%calls_line = max(1, nd(l)%line)
  end subroutine assigned_with_calls

  recursive integer function settle_place(n) result(r)       ! a copy
    integer, intent(in) :: n
    integer :: x
    r = mk(nd(n)%op, nd(n)%ty, nd(n)%kd)
    nd(r) = nd(n)
    if (nd(n)%op == N_COMP) then
      x = settle_place(nd(n)%a)
      nd(r)%a = x
    else
      call settle_subscripts(r)
    end if
  end function settle_place

  recursive subroutine settle_subscripts(n)          ! of an element
    integer, intent(in) :: n
    integer :: b, i, x, last
    b = base_element(n)
    if (nd(b)%op /= N_ELEM) return
    if (nd(b)%bind /= 0) then
      x = settle_place(nd(b)%bind)
      nd(b)%bind = x
    end if
    i = nd(b)%a
    last = 0
    do while (i /= 0 .and. possible)
      x = settle(i)
      if (last == 0) nd(b)%a = x
      if (last /= 0) nd(last)%next = x
      last = x
      i = nd(i)%next
    end do
  end subroutine settle_subscripts

  integer function base_element(n)         ! without components
    integer, intent(in) :: n
    base_element = n
    do while (nd(base_element)%op == N_COMP)
      base_element = nd(base_element)%a
    end do
  end function base_element

  ! the elements are changed one after the other: does r use others of the same array?
  ! The elements in the expression r and in what follows in the list that may be changed by an assignment to the element l;
  ! both contain the marks of large_assignment for the indices of the loops
  recursive subroutine find_shifts(l, r)
    integer, intent(in) :: l, r
    integer :: a, b, i, d(MAXRANK), relation
    if (r == 0 .or. overlaps /= 0 .or. .not. possible) return
    if (nd(r)%op == N_ELEM) then
      a = outermost(l)
      b = outermost(r)
      if (root_of(nd(a)%sym) == root_of(nd(b)%sym) .or. (may_overlap(nd(a)%sym) .and. may_overlap(nd(b)%sym))) then
        call compare_elements(base_element(l), r, relation, d)
        if (relation == 1 .and. any(d /= 0)) then
          if (nshift == size(shift, dim=2)) relation = 2
          if (relation == 1) then
            nshift = nshift + 1
            shift(:, nshift) = d
          end if
        end if
        if (relation == 2) overlaps = nd(a)%sym
      end if
    end if
    if (nd(r)%op /= G_VALUE) then
      call find_shifts(l, nd(r)%a)
      call find_shifts(l, nd(r)%b)
      call find_shifts(l, nd(r)%bind)
    end if
    i = nd(r)%next
    call find_shifts(l, i)
  end subroutine find_shifts

  integer function outermost(n)            ! the variable that the element n belongs to
    integer, intent(in) :: n
    outermost = base_element(n)
    do while (nd(outermost)%bind /= 0)
      outermost = base_element(nd(outermost)%bind)
    end do
  end function outermost

  ! relation: 0 never the same place, 1: the element b of the iteration e is the element a of the iteration e + d, 2 unknown
  subroutine compare_elements(a, b, relation, d)
    integer, intent(in) :: a, b
    integer, intent(out) :: relation, d(MAXRANK)
    integer :: la(10), lb(10), na, nb, j, x, y
    logical :: unknown, apart
    d = 0
    relation = 1
    if (same_item(a, b)) return
    relation = 2
    call levels(a, la, na)
    call levels(b, lb, nb)
    if (na == 0 .or. nb == 0) return
    if (nd(la(na))%sym /= nd(lb(nb))%sym) return
    unknown = na /= nb
    apart = .false.
    do j = 0, min(na, nb) - 1              ! the variable itself, then its components
      x = la(na-j)
      y = lb(nb-j)
      if (nd(x)%sym /= nd(y)%sym .or. nd(x)%op /= nd(y)%op) then
        unknown = .true.
        exit
      end if
      if (nd(x)%op /= N_ELEM) cycle
      x = nd(x)%a
      y = nd(y)%a
      do while (x /= 0 .and. y /= 0)
        call compare_subscripts(x, y, apart, unknown, d)
        x = nd(x)%next
        y = nd(y)%next
      end do
    end do
    if (.not. unknown) relation = 1
    if (apart) relation = 0

  contains

    subroutine levels(n, list, count)
      integer, intent(in) :: n
      integer, intent(out) :: list(10), count
      integer :: k
      count = 0
      k = n
      do
        if (count == 10) then
          count = 0
          return
        end if
        count = count + 1
        list(count) = k
        if (nd(k)%bind == 0) exit
        k = base_element(nd(k)%bind)
      end do
    end subroutine levels
  end subroutine compare_elements

  subroutine compare_subscripts(x, y, apart, unknown, d)
    integer, intent(in) :: x, y
    logical, intent(inout) :: apart, unknown
    integer, intent(inout) :: d(MAXRANK)
    integer :: k, c(MAXRANK)
    if (same_item(x, y)) return
    li_const = 0
    li_index = 0
    nterm = 0
    li_ok = .true.
    call linear(x, 1)
    c = li_index
    call linear(y, -1)
    if (.not. li_ok .or. any(li_index /= 0) .or. any(te_factor(1:nterm) /= 0)) then
      unknown = .true.
      return
    end if
    if (li_const == 0) return
    do k = 1, nterm
      if (marked(te_node(k))) then
        unknown = .true.
        return
      end if
    end do
    select case (count(c /= 0))
    case (0)
      apart = .true.
    case (1)
      k = maxloc(abs(c), dim=1)
      if (mod(li_const, c(k)) /= 0) then
        apart = .true.
      else
        d(k) = -li_const / c(k)
      end if
    case default
      unknown = .true.
    end select
  end subroutine compare_subscripts

  recursive subroutine linear(n, factor)   ! adds factor * n
    integer, intent(in) :: n, factor
    integer :: k
    if (abs(factor) > 30000) li_ok = .false.
    if (.not. li_ok) return
    select case (nd(n)%op)
    case (N_ICON)
      if (abs(nd(n)%ival) > 30000) then
        call add_term()
      else
        li_const = li_const + factor * nd(n)%ival
      end if
    case (N_ADD, N_SUB)
      call linear(nd(n)%a, factor)
      call linear(nd(n)%b, merge(factor, -factor, nd(n)%op == N_ADD))
    case (N_NEG)
      call linear(nd(n)%a, -factor)
    case (N_PAREN)
      call linear(nd(n)%a, factor)
    case (N_MUL)
      if (small(nd(n)%a)) then
        call linear(nd(n)%b, factor * nd(nd(n)%a)%ival)
      else if (small(nd(n)%b)) then
        call linear(nd(n)%a, factor * nd(nd(n)%b)%ival)
      else
        call add_term()
      end if
    case (G_VALUE)
      if (nd(n)%ival < 0) then
        li_index(-nd(n)%ival) = li_index(-nd(n)%ival) + factor
        return
      end if
      do k = 1, nmemo                      ! what it was before settle
        if (me_id(k) /= nd(n)%ival) cycle
        call linear(me_node(k), factor)
        return
      end do
      call add_term()
    case default
      call add_term()
    end select

  contains

    logical function small(k)
      integer, intent(in) :: k
      small = nd(k)%op == N_ICON
      if (small) small = abs(nd(k)%ival) < 1000
    end function small

    subroutine add_term()
      integer :: k
      do k = 1, nterm
        if (.not. same_item(te_node(k), n)) cycle
        te_factor(k) = te_factor(k) + factor
        return
      end do
      if (nterm == size(te_node)) then
        li_ok = .false.
        return
      end if
      nterm = nterm + 1
      te_node(nterm) = n
      te_factor(nterm) = factor
    end subroutine add_term
  end subroutine linear

  recursive logical function marked(n) result(r)           ! does it depend on the indices of the loops?
    integer, intent(in) :: n
    integer :: i
    r = .false.
    if (n == 0) return
    if (nd(n)%op == G_VALUE) then
      r = nd(n)%ival < 0
      return
    end if
    i = nd(n)%a
    do while (i /= 0 .and. .not. r)
      r = marked(i)
      i = nd(i)%next
    end do
    if (.not. r) r = marked(nd(n)%b)
    if (.not. r) r = marked(nd(n)%bind)
  end function marked

  logical function may_overlap(s)          ! can the array s be reached under another name?
    integer, intent(in) :: s
    integer :: x
    may_overlap = sy(s)%pointer .or. sy(root_of(s))%pointer .or. sy(root_of(s))%target .or. sy(s)%target
    x = s
    do while (x /= 0)                      ! an associate name hides a pointer in its selector
      if (sy(x)%assoc) may_overlap = .true.
      x = sy(x)%parent
    end do
  end function may_overlap

  ! An array outside of the construct is changed at the place l. If the place does not depend on all indices, several
  ! iterations change the same element: the program uses it like a local variable, and here they would disturb each other
  subroutine check_place(l)
    integer, intent(in) :: l
    logical :: seen(3), unknown, first(3), last(3), moves, ends
    integer :: b, i
    b = base_element(l)
    if (in_local_object(l)) return
    if (nd(b)%bind == 0) then
      if (find_name(nd(b)%sym) /= 0) return                ! local
    end if
    if (this_fun /= 0) return
    seen = .false.
    unknown = .false.
    do                                     ! where it begins; the upper bounds of sections do not matter
      i = nd(b)%a
      do while (i /= 0)
        first = .false.
        moves = .false.
        if (nd(i)%op /= N_TRIP) then
          call one_subscript(i, first, moves)
        else
          call one_subscript(nd(i)%a, first, moves)
          if (nd(i)%c /= 0) then           ! perhaps from above: both bounds must be different
            last = .false.
            ends = .false.
            call one_subscript(nd(i)%b, last, ends)
            if (.not. (ends .or. any(last))) first = .false.
            if (.not. (ends .or. any(last))) moves = .false.
          end if
        end if
        seen = seen .or. first
        unknown = unknown .or. moves
        i = nd(i)%next
      end do
      if (nd(b)%bind == 0) exit
      b = base_element(nd(b)%bind)
    end do
    if (unknown .or. all(seen(1:nindex))) return
    call no("the change of '" // trim(sy(root_of(nd(b)%sym))%name) // &
            "' at a place that is the same for several iterations; use local or block", nd(l)%line)

  contains

    subroutine one_subscript(n, seen, unknown)             ! without what follows
      integer, intent(in) :: n
      logical, intent(inout) :: seen(3), unknown
      integer :: next
      if (n == 0) return
      next = nd(n)%next
      nd(n)%next = 0
      call look_for_indices(n, .false., seen, unknown)
      nd(n)%next = next
    end subroutine one_subscript
  end subroutine check_place

  recursive subroutine look_for_indices(n, first, seen, unknown)
    integer, intent(in) :: n
    logical, intent(in) :: first
    logical, intent(inout) :: seen(3), unknown
    integer :: i, k
    if (n == 0) return
    if (nd(n)%op == N_CALL .or. nd(n)%op == G_VALUE) unknown = .true.
    if (nd(n)%op == N_VAR .and. nd(n)%bind == 0 .and. .not. first) then
      do k = 1, nindex
        if (indices(k) == nd(n)%sym) seen(k) = .true.
      end do
      k = find_name(nd(n)%sym)
      if (k > 0) then
        if (.not. nam(k)%value .and. nam(k)%varies) unknown = .true.
      end if
    end if
    if (nd(n)%op == N_ELEM .and. .not. first) then
      if (find_name(nd(n)%sym) /= 0) unknown = .true.
    end if
    if ((nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM .or. nd(n)%op == N_COMP) .and. .not. first) then
      if (in_local_object(n)) unknown = .true.
    end if
    i = nd(n)%a
    do while (i /= 0)
      call look_for_indices(i, .false., seen, unknown)
      i = nd(i)%next
    end do
    call look_for_indices(nd(n)%b, .false., seen, unknown)
    if (nd(n)%op == N_TRIP) call look_for_indices(nd(n)%c, .false., seen, unknown)
    call look_for_indices(nd(n)%bind, .true., seen, unknown)
  end subroutine look_for_indices

  ! sum, product, maxval, minval, count, any, all
  recursive integer function reduction_value(n) result(r)
    integer, intent(in) :: n
    integer :: a, m, id, ext(MAXRANK), e(MAXRANK), i, k, v, var, t, nothing, nodes, x, kept
    logical :: few
    type(loops_t) :: loops
    r = 0
    id = nd(n)%ival
    if (all(id /= [I_SUM, I_PRODUCT, I_MAXVAL, I_MINVAL, I_COUNT, I_ANY, I_ALL])) then
      call no("'" // trim(iname(id)) // "'", nd(n)%line)
      return
    end if
    call check_type(nd(n)%a, 'an array')
    if (.not. possible) return
    call common_shape(nd(n)%a, 0, ext, few)
    if (.not. possible) return
    a = settle(nd(n)%a)
    m = 0
    if (nd(n)%b /= 0) m = settle(nd(n)%b)
    if (.not. possible) return
    t = node_type(n)
    nothing = 0
    select case (id)
    case (I_SUM, I_PRODUCT)
      x = merge(0, 1, id == I_SUM)
      if (t == TY_INT .or. t == TY_LONG) nothing = number_const(t, x)
      if (t == TY_REAL) nothing = real_constant(real(x))
    case (I_COUNT)
      nothing = number_const(t, 0)
    case (I_MAXVAL)
      if (t == TY_INT) nothing = int_const(-huge(1) - 1)
      if (t == TY_LONG) nothing = long_const(-huge(1_i8) - 1)
      if (t == TY_REAL) nothing = real_constant(-huge(1.0))
    case (I_MINVAL)
      if (t == TY_INT) nothing = int_const(huge(1))
      if (t == TY_LONG) nothing = long_const(huge(1_i8))
      if (t == TY_REAL) nothing = real_constant(huge(1.0))
    case (I_ANY)
      nothing = c_false
    case default
      nothing = c_true
    end select
    if (nothing == 0) then
      call no("this use of '" // trim(iname(id)) // "'", nd(n)%line)
      return
    end if
    if (few) then
      r = nothing
      e = 0
      do k = 1, nd(a)%rank
        e(k) = mk_int(0)
      end do
      do i = 1, count_of(ext)
        nodes = nnode
        kept = nscalar + narray
        v = one_value()
        if (.not. possible) return
        if (i == 1) r = v
        if (i > 1) r = together(r, v)
        if (nscalar + narray == kept) nnode = nodes
        call next_element(e, ext)
      end do
    else
      var = local_variable(t)
      call put_store(var, nothing)
      call open_loops(nd(a)%rank, ext, e, loops)
      v = 0
      if (possible) v = one_value()
      if (.not. possible) return
      x = load(t, var)
      call put_store(var, together(x, v))
      call close_loops(loops)
      r = load(t, var)
    end if

  contains

    recursive integer function one_value() result(v)
      integer :: c, one
      v = value(element_of(a, e))
      if (.not. possible) return
      if (id == I_COUNT) then
        one = number_const(t, 1)
        c = number_const(t, 0)
        v = op3(169, type_of(t), v, one, c)
      end if
      if (m == 0) return
      c = value(element_of(m, e))
      if (possible) v = op3(169, type_of(t), c, v, nothing)
    end function one_value

    integer function together(x, y) result(z)
      integer, intent(in) :: x, y
      call cost(1)
      select case (id)
      case (I_SUM, I_COUNT)
        z = op2(merge(129, 128, t == TY_REAL), type_of(t), x, y)
      case (I_PRODUCT)
        z = op2(merge(133, 132, t == TY_REAL), type_of(t), x, y)
      case (I_MAXVAL)
        z = ext_fun(merge(40, 42, t == TY_REAL), type_of(t), x, y)
      case (I_MINVAL)
        z = ext_fun(merge(37, 39, t == TY_REAL), type_of(t), x, y)
      case (I_ANY)
        z = op2(166, yt_bool, x, y)
      case default
        z = op2(167, yt_bool, x, y)
      end select
    end function together
  end function reduction_value

  integer function ext_fun(number, ty, x, y) result(r)
    integer, intent(in) :: number, ty, x, y
    r = new_id()
    call put(CODE, 12, [ty, r, glsl, number, x, y])
  end function ext_fun

  integer function size_value(n) result(r)                 ! size of an array expression
    integer, intent(in) :: n
    integer :: ext(MAXRANK), k, x
    logical :: few
    r = 0
    call common_shape(nd(n)%a, 0, ext, few)
    do k = 1, nd(nd(n)%a)%rank
      if (.not. possible) return
      if (nd(n)%ival /= 0 .and. nd(n)%ival /= k) cycle
      x = value(ext(k))
      if (.not. possible) return
      if (nd(ext(k))%op /= N_ICON) x = ext_fun(42, yt_int, x, int_const(0))
      if (r /= 0) x = op2(132, yt_int, r, x)
      r = x
    end do
  end function size_value

  ! can the CPU calculate n before the start, for an estimate of the work?
  recursive logical function known_outside(n) result(r)
    integer, intent(in) :: n
    r = .false.
    select case (nd(n)%op)
    case (N_ICON, N_EXT, N_LBD)
      r = .true.
    case (N_VAR, N_COMP)
      r = same_for_all(n)
    case (N_ADD, N_SUB, N_MUL)
      r = nd(n)%ty == TY_INT
      if (r) r = known_outside(nd(n)%a)
      if (r) r = known_outside(nd(n)%b)
    case (N_PAREN)
      r = known_outside(nd(n)%a)
    end select
  end function known_outside

  recursive integer function stored(n) result(r)           ! value of an array element outside or of a component
    integer, intent(in) :: n
    integer :: hi
    r = stored_word(n, 0)
    if (.not. possible) return
    if (nd(n)%ty == TY_REAL) r = op1(124, yt_real, r)
    if (nd(n)%ty == TY_LOG) r = op2(171, yt_bool, r, int_const(0))
    if (nd(n)%kd == 8) then
      hi = stored_word(n, 4)
      if (possible) r = joined(r, hi)
    end if
  end function stored

  recursive integer function stored_word(n, offset) result(r)
    integer, intent(in) :: n, offset
    integer :: k, p, i, x
    r = 0
    p = word_of(n, offset, k, 0)
    if (.not. possible) return
    r = new_id()
    call put(CODE, 61, [yt_int, r, p])
    if (last_place /= 0 .and. k > 0) then
      call start_view(k)
      i = last_place
      if (last_offset >= 4) i = op2c(128, yt_int, i, last_offset / 4)
      p = op3a(p_int4, ar(k)%view, int_const(0), i)
      i = op1(61, yt_int4, p)
      x = new_id()
      call put(CODE, 81, [yt_int, x, i, mod(last_offset, 4)])
      r = op3(169, yt_int, aligned, x, r)  ! what is not needed disappears when the GPU's compiler knows the constant
    end if
  end function stored_word

  recursive subroutine store_element(n, v0)                ! outside or local
    integer, intent(in) :: n, v0
    integer :: k, p, v, hi
    v = v0
    k = 0
    if (nd(n)%op == N_ELEM .and. nd(n)%bind == 0) k = find_name(nd(n)%sym)
    if (k > 0) then
      if (.not. nam(k)%words) then
        call put_store(local_element(k, n), v)
        return
      end if
    end if
    if (.not. in_local_object(n)) call check_place(n)
    p = word_of(n, 0, k, 0)
    if (.not. possible) return
    if (k > 0) then
      ar(k)%written = .true.
      call note_element(ar(k)%changed)
    end if
    if (nd(n)%kd == 8) then
      call split(v0, v, hi)
      call put_store(p, v)
      p = word_of(n, 4, k, 0)
      call put_store(p, hi)
      return
    end if
    v = as_word(v, nd(n)%ty)
    call put_store(p, v)
  end subroutine store_element

  recursive integer function power(n) result(r)
    integer, intent(in) :: n
    integer :: a, b, e, t, x
    logical :: negative
    r = 0
    a = nd(n)%a
    b = nd(n)%b
    t = type_of(node_type(n))
    if ((nd(n)%kd == 8 .or. nd(b)%kd == 8) .and. nd(b)%op /= N_ICON) then
      call no('a power with integer(8)', nd(n)%line)
      return
    end if
    if (nd(b)%op == N_ICON .and. abs(nd(b)%ival) <= 64) then              ! repeated squaring
      e = abs(nd(b)%ival)
      negative = nd(b)%ival < 0
      x = value(a)
      if (nd(n)%ty == TY_INT .and. negative) then
        call no('a negative power of an integer', nd(n)%line)
        return
      end if
      do while (e > 0)
        if (mod(e, 2) == 1) then
          if (r == 0) then
            r = x
          else
            r = op2(merge(132, 133, nd(n)%ty == TY_INT), t, r, x)
          end if
        end if
        e = e / 2
        if (e > 0) x = op2(merge(132, 133, nd(n)%ty == TY_INT), t, x, x)
        call cost(2)
      end do
      if (r == 0 .and. nd(n)%ty == TY_INT) r = number_const(node_type(n), 1)
      if (r == 0) r = real_constant(1.0)
      if (negative) r = op2(136, t, real_constant(1.0), r)
    else if (nd(n)%ty == TY_INT) then
      r = library_call('gpu_ipow', [value(a), value(b)], t, n)
    else if (nd(b)%ty == TY_INT) then
      r = library_call('gpu_rpow', [value(a), value(b)], t, n)
    else
      r = library_call('gpu_pow', [value(a), value(b)], t, n)
    end if
  end function power

  recursive integer function intrinsic_value(n) result(r)
    integer, intent(in) :: n
    integer :: a, b, c, t, x, y, z, g, bits, w
    logical :: ints
    r = 0
    a = nd(n)%a
    b = 0
    c = 0
    if (a /= 0) b = nd(a)%next
    if (b /= 0) c = nd(b)%next
    g = node_type(n)
    t = type_of(g)
    bits = merge(63, 31, nd(a)%kd == 8)
    if (a == 0) then
      call no('this intrinsic function', nd(n)%line)
      return
    end if
    ints = nd(a)%ty == TY_INT
    call cost(2)
    select case (nd(n)%ival)
    case (I_ABS)
      if (nd(a)%ty == TY_CPX) call no('complex numbers', nd(n)%line)
      r = ext(merge(5, 4, ints), t, [value(a)])
    case (I_SQRT)
      r = ext(31, t, [value(a)])
      call cost(4)
    case (I_MIN, I_MAX)
      r = value(a)
      do while (b /= 0)
        x = value(b)
        y = merge(39, 37, ints)
        if (nd(n)%ival == I_MAX) y = y + 3
        r = ext(y, t, [r, x])
        b = nd(b)%next
      end do
    case (I_MOD, I_MODULO)
      x = value(a)
      y = value(b)
      call cost(5)
      if (ints) then                       ! a - (a / b) * b
        z = op2(135, t, x, y)
        r = op2(130, t, x, op2(132, t, z, y))
      else
        r = library_call('gpu_fmod', [x, y], t, n)
      end if
      if (nd(n)%ival == I_MODULO) then     ! + b, if the signs differ
        if (ints) then
          w = number_const(g, 0)
          z = op2(177, yt_bool, op2(198, t, r, y), w)
          z = op2(167, yt_bool, z, op2(171, yt_bool, r, w))
          r = op3(169, t, z, op2(128, t, r, y), r)
        else
          z = op2(184, yt_bool, op2(133, t, r, y), real_constant(0.0))
          r = op3(169, t, z, op2(129, t, r, y), r)
        end if
      end if
    case (I_SIGN)
      x = value(a)
      y = value(b)
      if (ints) then
        x = ext(5, t, [x])
        w = number_const(node_type(b), 0)
        z = op2(177, yt_bool, y, w)
        r = op3(169, t, z, op1(126, t, x), x)
      else                                 ! the bits
        x = op2c(199, yt_int, op1(124, yt_int, x), huge(1))
        y = op2c(199, yt_int, op1(124, yt_int, y), -huge(1) - 1)
        r = op1(124, yt_real, op2(197, yt_int, x, y))
      end if
    case (I_MERGE)
      if (harmless(a) .and. harmless(b)) then
        x = value(a)
        y = value(b)
        r = op3(169, t, value(c), x, y)
      else
        z = local_variable(g)
        x = new_id()
        y = new_id()
        r = new_id()
        c = value(c)
        call selection(r)
        call branch_if(c, x, y)
        call label(x)
        call put_store(z, value(a))
        call branch(r)
        call label(y)
        call put_store(z, value(b))
        call branch(r)
        call label(r)
        r = load(g, z)
      end if
    case (I_IAND)
      x = value(a)
      r = op2(199, t, x, value(b))
    case (I_IOR)
      x = value(a)
      r = op2(197, t, x, value(b))
    case (I_IEOR)
      x = value(a)
      r = op2(198, t, x, value(b))
    case (I_NOT)
      r = op1(200, t, value(a))
    case (I_ISHFT)
      x = value(a)
      if (nd(b)%op == N_ICON .and. abs(nd(b)%ival) <= bits) then
        r = op2(merge(196, 194, nd(b)%ival >= 0), t, x, int_const(abs(nd(b)%ival)))
      else
        y = index_value(b)
        r = op2(196, t, x, op2c(199, yt_int, y, bits))     ! the GPU uses only 5 bits of the number, or 6
        z = op1(126, yt_int, y)
        z = op2(194, t, x, op2c(199, yt_int, z, bits))
        r = op3(169, t, op2c(175, yt_bool, y, 0), r, z)
        w = number_const(g, 0)
        z = op2c(179, yt_bool, ext(5, yt_int, [y]), bits)
        r = op3(169, t, z, r, w)
      end if
    case (I_BTEST)
      x = value(a)
      y = index_value(b)
      w = number_const(node_type(a), 1)
      z = type_of(node_type(a))
      y = op2(196, z, w, y)
      w = number_const(node_type(a), 0)
      r = op2(171, yt_bool, op2(199, z, x, y), w)
    case (I_FLOOR)
      r = op1(110, t, ext(8, yt_real, [value(a)]))
    case (I_CEIL)
      r = op1(110, t, ext(9, yt_real, [value(a)]))
    case (I_AINT)
      r = ext(3, t, [value(a)])
    case (I_ANINT)
      r = library_call('gpu_anint', [value(a)], t, n)
    case (I_NINT)
      r = op1(110, t, library_call('gpu_anint', [value(a)], yt_real, n))
    case (I_EXP, I_LOG, I_LOG10, I_SIN, I_COS, I_TAN, I_ASIN, I_ACOS, I_ATAN, I_SINH, I_COSH, I_TANH)
      if (nd(a)%ty == TY_CPX) call no('complex numbers', nd(n)%line)
      r = library_call('gpu_' // trim(iname(nd(n)%ival)), [value(a)], t, n)
    case (I_ATAN2)
      x = value(a)
      r = library_call('gpu_atan2', [x, value(b)], t, n)
    case default
      if (nd(n)%ival <= size(iname)) then
        call no("the function '" // trim(iname(nd(n)%ival)) // "'", nd(n)%line)
      else
        call no('this intrinsic function', nd(n)%line)
      end if
    end select
  end function intrinsic_value

  ! ---------------------------------------------------------------- functions
  integer function function_number(p) result(k)            ! p is translated later
    integer, intent(in) :: p
    if (in_mask) mask_calls = .true.
    do k = 1, nfun
      if (fu_proc(k) == p) exit
    end do
    if (k > nfun) then
      if (nfun == size(fu_proc)) then
        call no('too many functions', tk_line(ip))
        k = 1
        return
      end if
      nfun = nfun + 1
      fu_proc(k) = p
      fu_id(k) = new_id()
      fu_type(k) = 0
    end if
    if (nlink == MAXLINK) return
    nlink = nlink + 1
    li_from(nlink) = this_fun
    li_to(nlink) = k
  end function function_number

  recursive integer function call_function(n) result(r)
    integer, intent(in) :: n
    integer :: p, k, a, i, s, na, args(MAXARG)
    r = 0
    s = nd(n)%sym
    p = sy(s)%proc
    if (is_indirect(s) .or. sy(s)%vslot >= 0) then
      call no("the procedure '" // trim(sy(s)%name) // "' is only known at run time", nd(n)%line)
      return
    end if
    if (pr(p)%impl > 0) p = pr(p)%impl
    if (pr(p)%external .or. pr(p)%hostproc > 0 .or. (from_library(p) .and. pr(p)%name(1:4) /= 'gpu_' .and. &
        pr(p)%name(1:5) /= 'ieee_')) then
      call no("the function '" // trim(pr(p)%name) // "'", nd(n)%line)
      return
    end if
    a = nd(n)%a
    na = 0
    do i = 1, pr(p)%nargs
      k = pr(p)%arg(i)
      if (sy(k)%intent /= 1 .or. .not. passable(k)) then
        call no("the argument '" // trim(sy(k)%name) // "' of '" // trim(pr(p)%name) // &
                "' is neither an intent(in) scalar of kind 4 nor a small array or object of constant size", nd(n)%line)
        return
      end if
      na = na + 1
      args(na) = argument_value(a, k)
      if (.not. possible) return
      a = nd(a)%next
    end do
    s = pr(p)%result
    if (.not. passable(s)) call no('a function with such a result', nd(n)%line)
    if (.not. possible) return
    k = function_number(p)
    if (.not. possible) return
    r = new_id()
    call put(CODE, 57, [symbol_type(s), r, fu_id(k), args(1:na)])
    call cost(40)                          ! nobody knows
  end function call_function

  logical function small_array(s)          ! that can be passed by value
    integer, intent(in) :: s
    small_array = .false.
    if (sy(s)%rank == 0 .or. sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%assumed_size .or. .not. sy(s)%constshape) return
    if (.not. possible_type(sy(s)%ty, sy(s)%kd)) return
    small_array = elements_of(s) >= 1 .and. elements_of(s) <= 64
  end function small_array

  integer function symbol_pointer(s)       ! type of a pointer to such a variable
    integer, intent(in) :: s
    if (sy(s)%ty == TY_DER) then
      symbol_pointer = ta_pointer(array_type(TY_INT, td(sy(s)%kd)%size / 4))
    else if (sy(s)%rank > 0) then
      symbol_pointer = ta_pointer(array_type(symbol_kind(s), elements_of(s)))
    else
      symbol_pointer = pointer_to(symbol_kind(s))
    end if
  end function symbol_pointer

  integer function symbol_type(s)          ! of a scalar or small array
    integer, intent(in) :: s
    if (sy(s)%ty == TY_DER) then
      symbol_type = ta_id(array_type(TY_INT, td(sy(s)%kd)%size / 4))
      return
    end if
    symbol_type = type_of(symbol_kind(s))
    if (sy(s)%rank > 0) symbol_type = ta_id(array_type(symbol_kind(s), elements_of(s)))
  end function symbol_type

  recursive integer function array_value(n, s) result(r)   ! the array expression n for the argument s
    integer, intent(in) :: n, s
    integer :: a, e(MAXRANK), ext(MAXRANK), k, i, nodes, kept, v(64)
    r = 0
    if (nd(n)%rank /= sy(s)%rank) then
      call no("an argument of another rank for '" // trim(sy(s)%name) // "'", nd(n)%line)
      return
    end if
    ext = 0
    e = 0
    do k = 1, nd(n)%rank
      i = const_ext(n, k)
      if ((i >= 0 .or. k < nd(n)%rank) .and. i /= sy(s)%ext(k)) &
        call no("an argument of another shape for '" // trim(sy(s)%name) // "'", nd(n)%line)
      ext(k) = mk_int(sy(s)%ext(k))
      e(k) = mk_int(0)
    end do
    a = settle(n)
    do i = 1, elements_of(s)
      if (.not. possible) return
      nodes = nnode
      kept = nscalar + narray
      v(i) = value(element_of(a, e))
      if (nscalar + narray == kept) nnode = nodes
      call next_element(e, ext)
    end do
    if (.not. possible) return
    i = symbol_type(s)
    r = new_id()
    call put(CODE, 80, [i, r, v(1:elements_of(s))])
  end function array_value

  integer function library_call(name, args, t, n) result(r)                ! of the module enfor_gpu_math
    character(len=*), intent(in) :: name
    integer, intent(in) :: args(:), t, n
    integer :: i, s, k
    r = 0
    if (.not. possible) return
    s = 0
    do i = 1, nlibrary
      s = find_in(name, lib_scope(i))
      if (s /= 0) exit
    end do
    if (s == 0) then
      call no("internal error: '" // name // "'", nd(n)%line)
      return
    end if
    k = function_number(sy(s)%proc)
    if (.not. possible) return
    r = new_id()
    call put(CODE, 57, [t, r, fu_id(k), args])
    call cost(20)
  end function library_call

  logical function recursive_calls()       ! the GPU does not have them
    logical :: reach(100)
    integer :: k, i, turn
    recursive_calls = .false.
    do k = 1, nfun
      reach = .false.
      reach(k) = .true.
      do turn = 1, nfun
        do i = 1, nlink
          if (li_from(i) == 0) cycle
          if (reach(li_from(i))) then
            if (li_to(i) == k) recursive_calls = .true.
            reach(li_to(i)) = .true.
          end if
        end do
        if (recursive_calls) return
      end do
    end do
  end function recursive_calls

  subroutine finish_function(head)         ! head: instructions in front of the first label
    type(word_list), intent(in) :: head
    integer :: i
    do i = 1, head%n
      call add_word(FUNCS, head%w(i))
    end do
    call put(FUNCS, 248, [new_id()])
    call append(VARS)
    call append(START)
    call append(CODE)
    call put(FUNCS, 56, [integer ::])
    section(VARS)%n = 0
    section(START)%n = 0
    section(CODE)%n = 0
    loaded = 0
  end subroutine finish_function

  subroutine append(k)
    integer, intent(in) :: k
    integer :: i
    do i = 1, section(k)%n
      call add_word(FUNCS, section(k)%w(i))
    end do
  end subroutine append

  ! ---------------------------------------------------------------- reductions
  subroutine start_chunks()
    integer :: p
    p = define_type(32, [6, yt_int])
    v_chunk = new_id()
    call put(TYPES, 59, [p, v_chunk, 6])
  end subroutine start_chunks

  subroutine start_gpu_reduction(s, op)        ! the variable s of the program
    integer, intent(in) :: s, op
    integer :: p, k, n, id, i
    n = 1
    p = type_of(symbol_kind(s))
    if (sy(s)%rank > 0) then
      n = elements_of(s)
      p = ta_id(array_type(symbol_kind(s), n))
    end if
    p = define_type(32, [6, p])
    id = new_id()
    call put(TYPES, 59, [p, id, 6])        ! storage class Private: also for functions
    do i = 1, n
      if (nred == MAXSLOT) then
        call no('so many variables in reduce', tk_line(ip))
        return
      end if
      nred = nred + 1
      red_sym(nred) = s
      red_id(nred) = id
      red_op(nred) = op
      red_ty(nred) = symbol_kind(s)
      red_at(nred) = merge(i - 1, -1, sy(s)%rank > 0)
    end do
    k = add_name(s, id, .false.)
    nam(k)%private = sy(s)%rank > 0
    if (nouter < size(outers)) nouter = nouter + 1
    outers(nouter) = s
  end subroutine start_gpu_reduction

  integer function reduction_pointer(k) result(r)          ! to the variable number k
    integer, intent(in) :: k
    integer :: p, i
    r = red_id(k)
    if (red_at(k) < 0) return
    p = define_type(32, [6, type_of(red_ty(k))])
    i = int_const(red_at(k))
    r = new_id()
    call put(CODE, 65, [p, r, red_id(k), i])
  end function reduction_pointer

  ! ---------------------------------------------------------------- atomic operations
  integer function atomic_number(l) result(r)              ! is l an element or a section of an array for atomic_update?
    integer, intent(in) :: l
    r = 0
    if (natomic == 0) return
    if (nd(l)%op /= N_VAR .and. nd(l)%op /= N_ELEM .and. nd(l)%op /= N_SECT) return
    r = findloc(at_sym(1:natomic), root_of(nd(l)%sym), dim=1)
  end function atomic_number

  subroutine atomic_update(l0, r0, k)      ! l = r where r is l op something
    integer, intent(in) :: l0, r0, k
    integer :: l, x, i, v, ext(MAXRANK), e(MAXRANK)
    logical :: few
    type(loops_t) :: loops
    x = 0
    if (nd(l0)%bind == 0) x = without(r0)
    i = nd(l0)%a
    do while (i /= 0 .and. x > 0)
      if (mentions(i, at_sym(k))) x = 0
      i = nd(i)%next
    end do
    if (x > 0) then
      if (mentions(x, at_sym(k))) x = 0
    end if
    if (x <= 0) then
      atomic_failed = .true.
      call no("this use of the array '" // trim(sy(at_sym(k))%name) // &
              "' in reduce; an assignment like h(i) = h(i) + x is possible", nd(l0)%line)
      return
    end if
    if (nd(l0)%rank == 0) then
      v = value(x)
      if (possible) call one_update(l0, v)
      return
    end if
    call common_shape(l0, merge(x, 0, nd(x)%rank > 0), ext, few)
    if (.not. possible) return
    memo = .true.
    nmemo = 0
    x = settle(x)
    l = settle(l0)
    memo = .false.
    if (.not. possible) return
    if (few) then
      e = 0
      do i = 1, nd(l)%rank
        e(i) = mk_int(0)
      end do
      do i = 1, count_of(ext)
        v = value(element_of(x, e))
        if (.not. possible) return
        call one_update(element_of(l, e), v)
        call next_element(e, ext)
      end do
    else
      call open_loops(nd(l)%rank, ext, e, loops)
      v = value(element_of(x, e))
      if (.not. possible) return
      call one_update(element_of(l, e), v)
      call close_loops(loops)
    end if

  contains

    ! x if n is l op x; -1 if n is l itself, 0 if it is something else
    recursive integer function without(n) result(r)
      integer, intent(in) :: n
      integer :: a, b, i, last, found
      r = 0
      if (n == 0) return
      if (same_item(n, l0)) then
        r = -1
        return
      end if
      select case (nd(n)%op)
      case (N_PAREN)
        r = without(nd(n)%a)
      case (N_ADD, N_MUL, N_AND, N_OR, N_EQV, N_NEQV, N_SUB)
        select case (at_op(k))
        case (1)
          if (nd(n)%op /= N_ADD .and. nd(n)%op /= N_SUB) return
        case (2)
          if (nd(n)%op /= N_MUL) return
        case (8:11)
          if (nd(n)%op /= logical_op(at_op(k))) return
        case default
          return
        end select
        a = without(nd(n)%a)
        if (a == -1 .and. nd(n)%op == N_SUB) then
          r = mk(N_NEG, nd(n)%ty, nd(n)%kd)
          nd(r)%rank = nd(nd(n)%b)%rank
          nd(r)%a = nd(n)%b
          nd(r)%line = nd(n)%line
        else if (a == -1) then
          r = nd(n)%b
        else if (a > 0) then
          r = copy_of(n)
          nd(r)%a = a
        else if (nd(n)%op /= N_SUB) then
          b = without(nd(n)%b)
          if (b == -1) then
            r = nd(n)%a
          else if (b > 0) then
            r = copy_of(n)
            nd(r)%b = b
          end if
        end if
        if (r > 0) then
          nd(r)%next = 0
          if (nd(r)%op == nd(n)%op .and. nd(r)%b /= 0 .and. r /= nd(n)%a .and. r /= nd(n)%b) &
            nd(r)%rank = max(nd(nd(r)%a)%rank, nd(nd(r)%b)%rank)
        end if
      case (N_INTR)
        if (at_op(k) < 3 .or. at_op(k) > 7) return
        if (nd(n)%ival /= intrinsic_op(at_op(k))) return
        found = 0
        i = nd(n)%a
        a = 0
        do while (i /= 0)
          b = 0
          if (found == 0) b = without(i)
          if (b /= 0) then
            found = i
          end if
          if (b >= 0) then                 ! this argument remains, or what is left of it
            if (b > 0) then
              b = copy_of(b)
            else
              b = copy_of(i)
            end if
            nd(b)%next = 0
            if (a == 0) a = b
            if (a /= b) nd(last)%next = b
            last = b
          end if
          i = nd(i)%next
        end do
        if (found == 0) return
        if (nd(a)%next == 0) then
          r = a
        else
          r = copy_of(n)
          nd(r)%a = a
          nd(r)%rank = 0
          i = a
          do while (i /= 0)
            nd(r)%rank = max(nd(r)%rank, nd(i)%rank)
            i = nd(i)%next
          end do
          nd(r)%next = 0
        end if
      end select
    end function without

    integer function copy_of(n)
      integer, intent(in) :: n
      copy_of = mk(nd(n)%op, nd(n)%ty, nd(n)%kd)
      nd(copy_of) = nd(n)
    end function copy_of

    integer function logical_op(op)
      integer, intent(in) :: op
      integer, parameter :: LIST(8:11) = [N_AND, N_OR, N_EQV, N_NEQV]
      logical_op = LIST(op)
    end function logical_op

    integer function intrinsic_op(op)
      integer, intent(in) :: op
      integer, parameter :: LIST(3:7) = [I_MAX, I_MIN, I_IAND, I_IOR, I_IEOR]
      intrinsic_op = LIST(op)
    end function intrinsic_op

    subroutine one_update(l, v)
      integer, intent(in) :: l, v
      integer :: p, k1
      updating = .true.
      p = word_of(l, 0, k1, 0)
      updating = .false.
      if (.not. possible) return
      ar(k1)%written = .true.
      call atomic(p, v, at_op(k), nd(l)%ty)
    end subroutine one_update
  end subroutine atomic_update

  subroutine atomic(p, v0, op, ty)         ! the word at p becomes p op v
    integer, intent(in) :: p, v0, op, ty
    integer :: v, a, b, c, code_of, device_scope, relaxed, now, head, test, next, out
    device_scope = int_const(1)
    relaxed = int_const(0)
    code_of = 0
    v = v0
    if (ty == TY_LOG) then                 ! .and.: 0 or -1, .or.: 1 or 0, .eqv.: change if false, .neqv.: change if true
      a = int_const(merge(-1, merge(0, 1, op == 10), op == 8))
      b = int_const(merge(1, 0, op == 10))
      v = op3(169, yt_int, v, a, b)
      code_of = 242
      if (op == 8) code_of = 240
      if (op == 9) code_of = 241
    else if (ty == TY_INT) then
      select case (op)
      case (1)
        code_of = 234
      case (3)
        code_of = 238
      case (4)
        code_of = 236
      case (5)
        code_of = 240
      case (6)
        code_of = 241
      case (7)
        code_of = 242
      end select
    end if
    if (code_of /= 0) then
      a = new_id()
      call put(CODE, code_of, [yt_int, a, p, device_scope, relaxed, v])
      call cost(10)
      return
    end if
    v = as_word(v, ty)                     ! try until nobody else has changed it in the meantime
    now = local_variable(TY_INT)
    a = new_id()
    call put(CODE, 227, [yt_int, a, p, device_scope, relaxed])
    call put_store(now, a)
    head = new_id()
    test = new_id()
    next = new_id()
    out = new_id()
    call branch(head)
    call label(head)
    call put(CODE, 246, [out, next, 0])
    call branch(test)
    call label(test)
    a = load(TY_INT, now)
    b = combined(op, ty, a, v)
    c = new_id()
    call put(CODE, 230, [yt_int, c, p, device_scope, relaxed, relaxed, b, a])
    call put_store(now, c)
    a = op2(170, yt_bool, a, c)
    call branch_if(a, out, next)
    call label(next)
    call branch(head)
    call label(out)
    call cost(40)
  end subroutine atomic

  integer function neutral(k) result(r)    ! 1 +, 2 *, 3 max, 4 min, 5 iand, 6 ior, 7 ieor, 8 .and., 9 .or., 10 .eqv., 11 .neqv.
    integer, intent(in) :: k
    integer :: v
    if (red_ty(k) == TY_LOG) then
      r = merge(c_true, c_false, red_op(k) == 8 .or. red_op(k) == 10)
      return
    end if
    if (red_ty(k) == TY_LONG) then
      select case (red_op(k))
      case (2)
        r = long_const(1_i8)
      case (3)
        r = long_const(-huge(1_i8) - 1)
      case (4)
        r = long_const(huge(1_i8))
      case (5)
        r = long_const(-1_i8)
      case default
        r = long_const(0_i8)
      end select
      return
    end if
    v = 0
    select case (red_op(k))
    case (1)
      if (red_ty(k) == TY_REAL) v = -huge(1) - 1            ! -0.0
    case (2)
      v = merge(transfer(1.0, 0), 1, red_ty(k) == TY_REAL)
    case (3)
      v = merge(-8388608, -huge(1) - 1, red_ty(k) == TY_REAL)        ! - infinity
    case (4)
      v = merge(2139095040, huge(1), red_ty(k) == TY_REAL)           ! + infinity
    case (5)
      v = -1
    end select
    r = constant(type_of(red_ty(k)), v)
  end function neutral

  integer function combined(op, ty, a, b) result(r)        ! a op b; the operands are words
    integer, intent(in) :: op, ty, a, b
    integer :: x, y, t
    if (ty == TY_REAL) then
      x = op1(124, yt_real, a)
      y = op1(124, yt_real, b)
      select case (op)
      case (1)
        r = op2(129, yt_real, x, y)
      case (2)
        r = op2(133, yt_real, x, y)
      case (3)
        r = ext(40, yt_real, [x, y])
      case default
        r = ext(37, yt_real, [x, y])
      end select
      r = op1(124, yt_int, r)
      return
    end if
    t = yt_int
    if (ty == TY_LONG) t = long_type()
    select case (op)
    case (1)
      r = op2(128, t, a, b)
    case (2)
      r = op2(132, t, a, b)
    case (3)
      r = ext(42, t, [a, b])
    case (4)
      r = ext(39, t, [a, b])
    case (5, 8)
      r = op2(199, t, a, b)
    case (6, 9)
      r = op2(197, t, a, b)
    case default
      r = op2(198, t, a, b)
      if (op == 10) r = op2c(198, yt_int, r, 1)
    end select
  end function combined

  ! the main program, which calls the function body for an iteration and puts the values of the group together. Because
  ! this needs time, everybody in the group calculates several iterations of the first index before; their number is
  ! chosen at run time (parameter 3). across: size of the group in this direction
  subroutine reduce_group(main, body, across, h, inputs)
    integer, intent(in) :: main, body, across
    type(word_list), intent(out) :: h
    integer, intent(out) :: inputs(3)
    integer :: k, t, p, i, a, b, c, x, y, z, step, yes, out, words(MAXSLOT), pw(MAXSLOT), pl, scope, semantics, &
      n, head, test, next
    allocate(h%w(5))
    h%w = [ior(ishft(5, 16), 54), yt_void, main, 0, yt_main]
    h%n = 5
    t = constant(yt_uint, GROUP)
    t = define_type(28, [yt_int, t])
    p = define_type(32, [4, t])                            ! storage class Workgroup
    pl = 0
    if (any(red_ty(1:nred) == TY_LONG)) then
      t = constant(yt_uint, GROUP)
      t = define_type(28, [long_type(), t])
      pl = define_type(32, [4, t])
    end if
    do k = 1, nred
      words(k) = new_id()
      pw(k) = p
      if (red_ty(k) == TY_LONG) pw(k) = pl
      call put(TYPES, 59, [pw(k), words(k), 4])
    end do
    p = define_type(32, [4, yt_int])
    if (pl /= 0) pl = define_type(32, [4, yt_long])
    pw(1:nred) = p
    where (red_ty(1:nred) == TY_LONG) pw(1:nred) = pl
    a = define_type(32, [SC_INPUT, yt_uint])
    do k = 1, 3                            ! LocalInvocationIndex, WorkgroupId, NumWorkgroups
      inputs(k) = new_id()
      call put(TYPES, 59, [merge(a, p_uint3, k == 1), inputs(k), SC_INPUT])
      call put(DECO, 71, [inputs(k), 11, merge(29, merge(26, 24, k == 2), k == 1)])
    end do
    do k = 1, nred
      a = reduction_pointer(k)
      b = neutral(k)
      call put_store(a, b)
    end do
    n = parameter_value(3)
    a = op1(61, yt_uint3, inputs(2))
    x = new_id()
    call put(CODE, 81, [yt_uint, x, a, 0])
    x = op1(124, yt_int, x)
    y = op2c(130, yt_int, n, 1)
    x = op2(132, yt_int, x, y)
    x = op2c(132, yt_int, x, across)       ! GlobalInvocationId is already added
    call put_store(v_chunk, x)
    c = local_variable(TY_INT)
    call put_store(c, int_const(0))
    head = new_id()
    test = new_id()
    yes = new_id()
    next = new_id()
    out = new_id()
    call branch(head)
    call label(head)
    call put(CODE, 246, [out, next, 0])
    call branch(test)
    call label(test)
    x = load(TY_INT, c)
    x = op2(177, yt_bool, x, n)
    call branch_if(x, yes, out)
    call label(yes)
    call put(CODE, 57, [yt_void, new_id(), body])
    call branch(next)
    call label(next)
    x = load(TY_INT, c)
    call put_store(c, op2c(128, yt_int, x, 1))
    x = load(TY_INT, v_chunk)
    call put_store(v_chunk, op2c(128, yt_int, x, across))
    call branch(head)
    call label(out)
    i = op1(61, yt_uint, inputs(1))
    i = op1(124, yt_int, i)
    do k = 1, nred
      a = reduction_pointer(k)
      a = load(red_ty(k), a)
      if (red_ty(k) == TY_REAL) a = op1(124, yt_int, a)
      if (red_ty(k) == TY_LOG) then
        b = int_const(1)
        a = op3(169, yt_int, a, b, int_const(0))
      end if
      call put_store(op2(65, pw(k), words(k), i), a)
    end do
    scope = int_const(2)                   ! Workgroup
    semantics = int_const(264)             ! AcquireRelease for the memory of the group
    step = GROUP / 2
    do while (step > 0)
      call put(CODE, 224, [scope, scope, semantics])
      c = op2c(177, yt_bool, i, step)
      yes = new_id()
      out = new_id()
      call selection(out)
      call branch_if(c, yes, out)
      call label(yes)
      b = op2c(128, yt_int, i, step)
      do k = 1, nred
        x = op2(65, pw(k), words(k), i)
        y = op2(65, pw(k), words(k), b)
        t = yt_int
        if (red_ty(k) == TY_LONG) t = yt_long
        a = op1(61, t, x)
        y = op1(61, t, y)
        call put_store(x, combined(red_op(k), red_ty(k), a, y))
      end do
      call branch(out)
      call label(out)
      step = step / 2
    end do
    c = op2c(170, yt_bool, i, 0)           ! the first one of the group writes the result
    yes = new_id()
    out = new_id()
    call selection(out)
    call branch_if(c, yes, out)
    call label(yes)
    a = op1(61, yt_uint3, inputs(2))
    b = op1(61, yt_uint3, inputs(3))
    x = new_id()
    call put(CODE, 81, [yt_uint, x, a, 2])
    y = new_id()
    call put(CODE, 81, [yt_uint, y, b, 1])
    x = op2(132, yt_uint, x, y)
    z = new_id()
    call put(CODE, 81, [yt_uint, z, a, 1])
    x = op2(128, yt_uint, x, z)
    y = new_id()
    call put(CODE, 81, [yt_uint, y, b, 0])
    x = op2(132, yt_uint, x, y)
    z = new_id()
    call put(CODE, 81, [yt_uint, z, a, 0])
    x = op2(128, yt_uint, x, z)
    x = op1(124, yt_int, x)
    n = nred + count(red_ty(1:nred) == TY_LONG)            ! words
    if (n > 1) x = op2(132, yt_int, x, int_const(n))
    n = 0
    results = buffer_variable(narray + 1, .false., .false.)
    z = int_const(0)
    do k = 1, nred
      a = op2(65, pw(k), words(k), z)
      if (red_ty(k) == TY_LONG) then
        a = op1(61, yt_long, a)
        y = a
        call split(y, a, b)
      else
        a = op1(61, yt_int, a)
      end if
      y = x
      if (n > 0) y = op2c(128, yt_int, x, n)
      call put_store(op3a(p_word, results, z, y), a)
      n = n + 1
      if (red_ty(k) /= TY_LONG) cycle
      y = op2c(128, yt_int, x, n)
      call put_store(op3a(p_word, results, z, y), b)
      n = n + 1
    end do
    call branch(out)
    call label(out)
    call put(CODE, 253, [integer ::])
  end subroutine reduce_group

  integer function op3a(ty, a, b, c) result(r)             ! OpAccessChain with two indices
    integer, intent(in) :: ty, a, b, c
    r = new_id()
    call put(CODE, 65, [ty, r, a, b, c])
  end function op3a

  ! ---------------------------------------------------------------- masks
  ! All masks belong in front of the first iteration, but here every iteration begins with its own. That is the same if
  ! the mask reads nothing that another iteration changes. The kind of an element: > 0 if the subscripts are just all
  ! indices (in an order given by the number), so that no two iterations have the same one
  integer function element_kind(n) result(r)
    integer, intent(in) :: n
    integer :: i, k
    logical :: used(3)
    r = 0
    used = .false.
    if (sy(nd(n)%sym)%rank /= nindex) return
    i = nd(n)%a
    do while (i /= 0)
      k = 0
      if (nd(i)%op == N_VAR .and. nd(i)%bind == 0) k = findloc(indices(1:nindex), nd(i)%sym, dim=1)
      if (k > 0) then
        if (used(k)) k = 0
      end if
      if (k == 0) then
        r = 0
        return
      end if
      used(k) = .true.
      r = 4 * r + k
      i = nd(i)%next
    end do
  end function element_kind

  subroutine note_element(kind)
    integer, intent(inout) :: kind
    if (kind == -1) kind = last_element
    if (kind /= last_element) kind = 0
  end subroutine note_element

  subroutine check_calls_in_loops()
    integer :: i, k
    do i = 1, narray
      if (ar(i)%calls_line == 0) cycle
      do k = 1, narray
        if (.not. ar(k)%in_function) cycle
        if (i == k .or. (ar(i)%may_alias .and. ar(k)%may_alias) .or. root_of(ar(i)%sym) == root_of(ar(k)%sym)) &
          call no("an array assignment whose functions read '" // trim(sy(ar(i)%sym)%name) // "'", ar(i)%calls_line)
      end do
    end do
  end subroutine check_calls_in_loops

  subroutine check_whole(line)             ! their words are read before the start
    integer, intent(in) :: line
    integer :: i
    do i = 1, narray
      if (.not. ar(i)%written) cycle
      if (ar(i)%whole .and. ar(i)%changed == 0) &
        call no("'" // trim(sy(ar(i)%sym)%name) // "' as an argument and changes of its other elements", line)
      if (any(whole(1:nwhole) == root_of(ar(i)%sym))) &
        call no("the use of '" // trim(sy(root_of(ar(i)%sym))%name) // "' as a whole, which is changed here", line)
    end do
  end subroutine check_whole

  subroutine check_mask(line)
    integer, intent(in) :: line
    integer :: i, k
    logical :: same
    do i = 1, narray
      if (mask_calls .and. ar(i)%in_function) ar(i)%read_by_mask = 0
      if (ar(i)%read_by_mask == -1) cycle
      do k = 1, narray
        if (.not. ar(k)%written) cycle
        if (i == k) then
          same = ar(k)%read_by_mask <= 0 .or. ar(k)%read_by_mask /= ar(k)%changed
        else
          same = (ar(i)%may_alias .and. ar(k)%may_alias) .or. root_of(ar(i)%sym) == root_of(ar(k)%sym)
        end if
        if (same) call no("a mask that reads elements of '" // trim(sy(ar(i)%sym)%name) // &
                          "' which other iterations may change", line)
      end do
    end do
  end subroutine check_mask

  ! the whole program; main: number of its function, groups: iterations calculated together in each dimension
  subroutine finish_kernel(main, groups, inputs, w)
    integer, intent(in) :: main, groups(3), inputs(:)      ! inputs: numbers of further built-in variables
    integer, allocatable, intent(out) :: w(:)
    type(word_list) :: h
    integer :: k, n
    logical :: loops
    ! NVIDIA's compiler for GPUs (seen with GB10, Linux, Vulkan 1.4.312, 2026) makes 8 iterations of a loop at a time and
    ! forgets then that an element was changed by the one before: 50 times y(i) = y(i) + 1 gives 8. Coherent prevents it.
    ! lib/f_gpu.f90 (plain_module) removes the word for the GPUs of others, because it can cost time
    loops = .false.
    if (.not. target_wasm) then
      k = 1
      do while (k <= section(FUNCS)%n .and. .not. loops)
        loops = iand(section(FUNCS)%w(k), 65535) == 246    ! OpLoopMerge
        k = k + max(1, ishft(section(FUNCS)%w(k), -16))
      end do
    end if
    do k = 1, narray
      call put(TYPES, 59, [p_buffer, ar(k)%buffer, SC_UNIFORM])
      call put(DECO, 71, [ar(k)%buffer, 34, 0])
      call put(DECO, 71, [ar(k)%buffer, 33, k])
      if (.not. ar(k)%written) call put(DECO, 71, [ar(k)%buffer, 24])
      if (ar(k)%written .and. loops) call put(DECO, 71, [ar(k)%buffer, 23])
      if ((ar(k)%may_alias .and. any(ar(1:narray)%written)) .or. (ar(k)%view /= 0 .and. ar(k)%written)) &
        call put(DECO, 71, [ar(k)%buffer, 20])
      if (ar(k)%view == 0) cycle
      call put(TYPES, 59, [p_buffer4, ar(k)%view, SC_UNIFORM])
      call put(DECO, 71, [ar(k)%view, 34, 0])
      call put(DECO, 71, [ar(k)%view, 33, k])
      call put(DECO, 71, [ar(k)%view, 24])
      if (ar(k)%written .and. loops) call put(DECO, 71, [ar(k)%view, 23])
      if (ar(k)%written .or. (ar(k)%may_alias .and. any(ar(1:narray)%written))) call put(DECO, 71, [ar(k)%view, 20])
    end do
    section(CODE)%n = 0                       ! used for the head of the file
    call add_word(CODE, 119734787)         ! magic number, version 1.0
    call add_word(CODE, 65536)
    call add_word(CODE, 0)
    call add_word(CODE, next_id)
    call add_word(CODE, 0)
    call put(CODE, 17, [1])                ! capability Shader
    if (yt_long /= 0) call put(CODE, 17, [11])             ! Int64
    if (.not. fast) then                   ! x - x is not always 0, see plain_module in lib/f_gpu.f90
      call put(CODE, 17, [4466])           ! SignedZeroInfNanPreserve
      call put_text(CODE, 10, [integer ::], 'SPV_KHR_float_controls', [integer ::])
    end if
    call put_text(CODE, 11, [glsl], 'GLSL.std.450', [integer ::])
    call put(CODE, 14, [0, 1])
    call put_text(CODE, 15, [5, main], 'main', [v_input, inputs])
    call put(CODE, 16, [main, 17, groups])
    if (.not. fast) call put(CODE, 16, [main, 4461, 32])
    h = section(CODE)
    section(CODE)%n = 0
    n = h%n + section(DECO)%n + section(TYPES)%n + section(FUNCS)%n
    allocate(w(n))
    w(1:h%n) = h%w(1:h%n)
    n = h%n
    do k = DECO, FUNCS
      w(n+1:n+section(k)%n) = section(k)%w(1:section(k)%n)
      n = n + section(k)%n
    end do
  end subroutine finish_kernel
end module m_gpu
