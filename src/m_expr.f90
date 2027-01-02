! m_expr - symbols, expression parser, type rules, constant folding
module m_expr
  use m_lex
  use m_emit, only: import_number, data_byte, data_int, &
    data_char, data_word, data_patch, data_align, data_label, ndata, WORD, desc_size, target_linux, x64
  use m_x86, only: note_define
  implicit none
  public
  integer, parameter :: TY_NONE = 0, TY_INT = 1, TY_REAL = 2, TY_LOG = 3, TY_CHR = 4, &
                        TY_DER = 5, &      ! derived type, kd = index into td
                        TY_CPX = 6         ! complex, kd = kind of the parts
  integer, parameter :: MAXRANK = 15, MAXARG = 40
  ! symbol classes
  integer, parameter :: C_VAR = 1, C_PARAM = 2, C_PROC = 3, C_TYPE = 4, C_COMP = 5, C_GENERIC = 6, &
                        C_BIND = 7, &      ! type-bound procedure
                        C_CFUN = 8         ! intrinsic procedure of iso_c_binding, ival: one of those below
  integer, parameter :: CF_LOC = 1, CF_FUNLOC = 2, CF_SIZEOF = 3, CF_POINTER = 4, CF_PROCPOINTER = 5, CF_STRPOINTER = 6
  ! storage classes
  integer, parameter :: S_DATA = 1, S_BSS = 2, S_FRAME = 3, S_DUMMY = 4, &
                        S_BASED = 5        ! at offset addr from the pointer in frame word bslot
  type :: symbol
    character(len=NAMELEN) :: name = ' '
    integer :: scope = 0                  ! index into sc
    integer :: cls = C_VAR
    integer :: ty = TY_NONE, kd = 4
    integer :: clen = 1                   ! character length, -1 = assumed
    integer :: rank = 0
    logical :: constshape = .true., assumed_size = .false.
    ! arrays described by a run-time descriptor (see rt32.asm):
    logical :: alloc = .false.            ! allocatable
    logical :: pointer = .false.          ! the target may have gaps
    logical :: ashape = .false.           ! assumed-shape argument, own copy at frame offset dslot
    logical :: automatic = .false.        ! local array with variable bounds, on the heap
    logical :: deferred = .false.         ! declared with (:)
    integer :: dslot = 0
    ! components: a reference like p%x(..) uses a copy of the component's symbol, placed at the
    ! address inside p ("clone"); root is the variable p
    logical :: keep = .false.             ! save attribute, explicit or by initialization
    integer :: bslot = 0, root = 0, comp = 0, parent = 0
    integer :: firstclone = 0, nextclone = 0
    integer :: nextcomp = 0, initial = 0  ! component list, default value (node)
    logical :: isclone = .false.
    logical :: deflen = .false.           ! character(len=:), allocatable
    integer :: lenn = 0                   ! length expression (then clen = -1)
    logical :: optional = .false.
    integer :: prevsym = 0                ! previous symbol of the same scope
    integer :: lb(MAXRANK) = 1, ext(MAXRANK) = 0
    integer :: lbn(MAXRANK) = 0, ubn(MAXRANK) = 0   ! bound expressions (dummy arrays)
    integer :: slot(MAXRANK) = 0          ! frame offsets of lb, ext (at +4)
    integer :: store = 0, addr = 0
    integer :: intent = 0                 ! 1 in, 2 out, 3 inout
    logical :: defined = .false.          ! some statement gives it a value
    ! associate names: the selector (a node) if it is a variable, or the name has a value of its own
    logical :: assoc = .false.
    integer :: selector = 0
    logical :: isdummy = .false., isresult = .false., loopvar = .false.
    ! argument with the attribute value: the name stands for a local variable, which gets the value of a hidden
    ! intent(in) argument of the same name at the start. value: the hidden symbol, -1 for the hidden symbol itself
    integer :: value = 0
    logical :: inplace = .false.          ! result with a small constant shape: the caller passes the address of a place
    integer :: ival = 0                   ! named constants
    integer(i8) :: lval = 0
    real(dp) :: rval = 0
    integer :: proc = 0                   ! C_PROC: procedure number
    integer :: gen = 0                    ! a generic interface of the same name (procedures, types)
    integer :: access = 0                 ! 0 default, 1 public, 2 private
    logical :: protected = .false.
    logical :: target = .false.
    logical :: poly = .false.             ! class(...): address and type information
    ! type-bound procedures and procedure components: which argument is the object? passtok: token
    ! with its name, 0 = the first one. vslot: number in the table of the type, vpass: position of
    ! the object in calls by that table
    logical :: nopass = .false., isdeferred = .false., fixed = .false.
    integer :: passtok = 0, impltok = 0, vslot = -1, vpass = 0
    logical :: nofinal = .false.          ! associate names for values: no finalization
    ! arguments of a procedure whose body is translated in place of the call: the name stands for
    ! this variable; is an optional argument there? 0 unknown, 1 yes, 2 no
    integer :: alias = 0, given = 0
    logical :: typegen = .false., rankgen = .false.   ! argument with a list of types, of ranks: see m_generic
    ! Types with length parameters. lens: the values (list of nodes; N_ABSENT: *, N_NULL: :) of a variable. The type has
    ! hidden components for them (lenpar). sized: a component whose bounds or length depend on them. It is stored like an
    ! allocatable one, but only the creator of the type allocates it; preset: it has a default value
    integer :: lens = 0
    logical :: lenpar = .false., sized = .false., preset = .false.
    integer :: co = 0                     ! coarray: the symbol of all its parts, whose last dimension is the image
    logical :: images = .false.           ! it is such a symbol
    logical :: coalloc = .false.          ! an allocatable coarray
    integer :: cob = 0                    ! coarray: number in the table cobs, 0 for [*]
    logical :: packed = .false.           ! holds the values of several iterations, see m_vec
  end type symbol
  type :: procedure_t
    character(len=NAMELEN) :: name = ' '
    integer :: nargs = 0, arg(MAXARG) = 0
    integer :: result = 0                 ! symbol of result variable, 0 = subroutine
    integer :: label = 0, body = 0, frame = 0, line = 0
    integer :: scope = 0
    logical :: abstract = .false.         ! only an interface
    integer :: adapter = 0                ! label of the entry used when passed as an argument
    logical :: elemental = .false.
    logical :: pure = .false.
    logical :: simple = .false.           ! Fortran 2023: also no reference to outer variables
    integer :: prefix = 0                 ! token position of the heading
    logical :: once = .false.             ! non_recursive
    logical :: generic = .false.          ! one version of a generic subprogram, see m_generic
    integer :: hostproc = 0               ! internal procedure of a procedure: gets a static link
    ! separate module procedures (submodules): the interface knows the procedure with the body and
    ! the other way round; both have the same label
    logical :: separate = .false.         ! only the interface
    integer :: impl = 0, face = 0
    integer :: spec = 0                   ! module procedure name: token of the declarations in the interface
    integer :: length = 0                 ! tokens of the body, -1: it cannot be translated in place, 0: unknown
    logical :: creator = .false.          ! made by the compiler for a type with length parameters
    logical :: done = .false.             ! library procedures: translated, because there is a call
    ! bind(c): external: a function in a DLL; else centry is the label of the entry for calls from C
    logical :: bindc = .false., external = .false.
    integer :: cname_at = 0, cname_len = 0, centry = 0     ! the name in the pool of the strings
  end type procedure_t

  ! scoping units; scopes 1 and 2 are the intrinsic module iso_fortran_env and the module c_kinds, on which the
  ! module iso_c_binding in lib/f_intrinsics.f90 is based
  integer, parameter :: SC_MODULE = 1, SC_MAIN = 2, SC_PROC = 3, SC_TYPE = 4, SC_BLOCK = 5
  ! effect of import statements on host association
  integer, parameter :: IMP_DEFAULT = 0, IMP_ONLY = 1, IMP_NONE = 2, IMP_ALL = 3
  type :: scope_t
    character(len=NAMELEN) :: name = ' '
    integer :: kind = 0, parent = 0, proc = 0
    integer :: lastsym = 0
    integer :: import = IMP_DEFAULT
    logical :: private = .false.          ! default accessibility
    logical :: complete = .false.         ! module may be used
    integer :: firstuse = 1, lastuse = 0  ! part of the list of names made accessible by use statements
    integer :: firstsym = 1               ! its symbols are not before this one
    integer :: inline_in = 0              ! the body of a procedure in place of a call: scope of the call
  end type scope_t
  integer, parameter :: MAXPARAM = 8
  ! A type with parameters is only a pattern: nparam > 0, and deftok is the token where its definition starts. For every
  ! set of values that is used the definition is read again, as if the parameters were named constants; that makes an
  ! ordinary type. family: the pattern of such a type; pscope: the scope with the parameters
  type :: derived_t
    character(len=NAMELEN) :: name = ' '
    integer :: scope = 0, home = 0        ! scope of the components, of the definition
    integer :: size = 0, first = 0, last = 0
    logical :: has_alloc = .false.        ! allocatable components, also inside components
    logical :: has_init = .false.         ! default initialization
    logical :: has_ptr = .false.          ! pointer components, also inside components
    logical :: has_word = .false.         ! descriptors, also inside components
    integer :: parent = 0, parentcomp = 0 ! extended type and the component that stands for it
    logical :: abstract = .false., resolved = .false.
    integer :: nslot = 0, line = 0        ! bindings; definition
    logical :: has_final = .false.        ! final procedure, also of components
    integer :: finaltok = 0, final = 0    ! token with its name; the procedure
    logical :: forward = .false.          ! mentioned before its definition
    logical :: private = .false., complete = .false.
    integer :: template = -1, info = -1   ! data addresses
    logical :: bindc = .false.            ! bind(c): the layout of C
    logical :: sequence = .false.
    integer :: align = 4
    integer :: nparam = 0, deftok = 0, family = 0, pscope = 0
    character(len=NAMELEN) :: pname(MAXPARAM) = ' '
    integer :: pval(MAXPARAM) = 0, pkd(MAXPARAM) = 4       ! values (of a pattern: defaults), kinds of the parameters
    logical :: pgiven(MAXPARAM) = .false.
    logical :: islen(MAXPARAM) = .false.                   ! length parameters are not part of the identity of the type
    integer :: nlen = 0                                    ! how many of them
    logical :: creates = .false.                           ! new objects need the creator, see make_creators
    integer :: create = 0                                  ! symbol of the creator
  end type derived_t
  type(derived_t), allocatable :: td(:)
  integer :: ntype = 0
  integer, parameter :: ANY_TYPE = 1       ! class(*)
  integer :: c_ptr_type = 0, c_funptr_type = 0             ! if the program uses iso_c_binding
  ! names made accessible by use statements
  type :: use_t
    integer :: scope = 0, sym = 0, access = 0
    character(len=NAMELEN) :: name = ' '
  end type use_t
  integer, parameter :: MAXIMPORT = 2000
  type(scope_t), allocatable :: sc(:)
  type(use_t), allocatable :: us(:)
  integer :: nscope = 0, nuse = 0
  ! specific procedures of generic interfaces; operators have names like operator(+)
  type :: generic_t
    integer :: gen = 0, sym = 0           ! the generic symbol; the procedure once it is known
    integer :: scope = 0, line = 0
    character(len=NAMELEN) :: name = ' '
    logical :: only_proc = .false.        ! written as module procedure
  end type generic_t
  type(generic_t), allocatable :: ge(:)
  integer :: nge = 0
  integer, parameter :: MAXINFO = 500
  integer :: infos_made = 0              ! how many type informations of all sorts there are
  integer :: ninfo = 0, info_key(3, MAXINFO), info_pos(MAXINFO)       ! see intrinsic_info
  logical :: have_ops = .false., have_assign = .false.     ! any defined operator, assignment
  ! names of import, only lists
  integer :: nimport = 0, im_scope(MAXIMPORT)
  character(len=NAMELEN) :: im_name(MAXIMPORT)
  type(symbol), allocatable :: sy(:)
  type(procedure_t), allocatable :: pr(:)
  integer :: nsym = 0, nproc = 0, curscope = 0
  integer, parameter :: GROW = 200         ! initial size of the other tables
  integer, parameter :: ROOM_SYM = 1000, ROOM_NODE = 5000   ! for one statement or list item
  integer :: inline_depth = 0              ! calls that are replaced by the body: the tables stay where they are

  ! expression nodes
  integer, parameter :: N_ICON = 1, N_RCON = 2, N_LCON = 3, N_SCON = 4, N_VAR = 5, N_ELEM = 6, &
    N_ADD = 7, N_SUB = 8, N_MUL = 9, N_DIV = 10, N_POW = 11, N_NEG = 12, N_CMP = 13, N_AND = 14, &
    N_OR = 15, N_NOT = 16, N_EQV = 17, N_NEQV = 18, N_CVT = 19, N_CALL = 20, N_INTR = 21, &
    N_PAREN = 22, N_EXT = 23, N_LBD = 24, &
    N_SECT = 25, N_TRIP = 26, N_ARRC = 27, N_IDO = 28, N_RED = 29, N_XFORM = 30, N_SIZE = 31, &
    N_CUR = 32, N_TMP = 33, N_DESC = 34, N_VEC = 35, &
    N_COMP = 36, N_STRUCT = 37, N_ITEM = 38, N_CAT = 39, N_SUBSTR = 40, N_ABSENT = 41, N_TSTR = 42, N_TRANSFER = 43, &
    N_PROC = 44, N_NULL = 45, &
    N_PTR = 46, &                         ! target of the pointer or allocatable returned by function a
    N_CPX = 47                            ! complex value with real part a and imaginary part b
  ! comparison codes in ival
  integer, parameter :: K_EQ = 1, K_NE = 2, K_LT = 3, K_LE = 4, K_GT = 5, K_GE = 6
  type :: node
    integer :: op = 0, ty = 0, kd = 4
    integer :: a = 0, b = 0, c = 0, next = 0, sym = 0
    integer :: rank = 0
    integer :: bind = 0                   ! object whose address the symbol is based on
    integer :: cur = 0                    ! frame offset: element pointer, value or descriptor
    integer :: ival = 0                   ! integer/logical value, data address, comparison
    integer(i8) :: lval = 0               ! integer constants; ival has the lower 32 bits
    integer :: clen = 0                   ! length of a string, -1: known at run time only
    integer :: ls = 0                     ! frame word with the length of the strings of a temporary array
    real(dp) :: rval = 0
    logical :: changed = .false.          ! a coarray that gets a value here; only for -check
    logical :: call = .false.             ! contains a user procedure reference
    integer :: line = 0
  end type node
  type(node), allocatable :: nd(:)
  type(node), parameter :: blank = node()
  integer :: nnode = 0
  ! names with statement scope (implied-do variables of array constructors)
  integer, parameter :: MAXALIAS = 20
  character(len=NAMELEN) :: al_name(MAXALIAS) = ' '
  integer :: al_sym(MAXALIAS) = 0, nalias = 0
  logical :: forward_ok = .false.         ! may type_spec meet a type that is defined later?
  ! names behind generic bindings: type, generic name, token of the binding
  integer, parameter :: MAXBOUND = 1000
  integer :: nbound = 0, gb_type(MAXBOUND), gb_tok(MAXBOUND)
  character(len=NAMELEN) :: gb_name(MAXBOUND)
  logical :: class_ok = .false., ts_class = .false.        ! may type_spec accept class? did it?
  character(len=100) :: option_text = ' '                  ! options of the command line
  logical :: check_sizes = .false.         ! option -check
  integer, parameter :: MUST_FIT = 77      ! N_CVT: error if a size is too large for integer(4)
  integer :: value_start = 0              ! token where the name of a procedure pointer may stand for itself
  ! length parameters of the last type_spec: list of nodes like sy%lens; tokens of the values of each parameter
  integer :: ts_lens = 0, pv_from(MAXPARAM) = 0, pv_to(MAXPARAM) = 0
  integer :: ts_len = 0                   ! length expression of the last type_spec
  ! do concurrent: nesting depth; the innermost scope with default(none) and its shared variables
  integer, parameter :: MAXSHARED = 200
  integer :: nlibrary = 0, lib_scope(MAXLIB)     ! modules with intrinsic procedures, see scan_library
  ! the image dimensions of a coarray that is not simply t[*]
  integer, parameter :: MAXCO = 7
  type :: cobound_t
    integer :: n = 0                       ! how many
    integer :: low(MAXCO) = 1, high(MAXCO) = 0             ! constant bounds; the last upper one is *
    integer :: lown(MAXCO) = 0, highn(MAXCO) = 0           ! or expressions
    integer :: lows(MAXCO) = 0, highs(MAXCO) = 0           ! and the variables with their values
  end type cobound_t
  type(cobound_t) :: cobs(200)
  integer :: ncobs = 0
  integer :: co_scope = 0                  ! the module in lib/f_coarray.f90; 0: there are no images
  logical :: in_event = .false.            ! inside event post or event wait
  integer :: co_image = 0                  ! the function of lib/f_coarray.f90 for the subscript in [ ]
  logical :: in_transfer = .false.         ! inside an input or output statement
  integer :: conc_depth = 0, none_scope = 0, none_first = 1, nshared = 0, shared(MAXSHARED) = 0

  ! intrinsic functions
  integer, parameter :: I_ABS = 1, I_MOD = 2, I_MODULO = 3, I_MIN = 4, I_MAX = 5, I_SQRT = 6, I_SIN = 7, &
    I_COS = 8, I_TAN = 9, I_ASIN = 10, I_ACOS = 11, I_ATAN = 12, I_ATAN2 = 13, I_EXP = 14, I_LOG = 15, &
    I_LOG10 = 16, I_SINH = 17, I_COSH = 18, I_TANH = 19, I_INT = 20, I_NINT = 21, I_FLOOR = 22, &
    I_CEIL = 23, I_REAL = 24, I_DBLE = 25, I_SIGN = 26, I_KIND = 27, I_HUGE = 28, I_TINY = 29, &
    I_EPS = 30, I_IAND = 31, I_IOR = 32, I_IEOR = 33, I_NOT = 34, I_ISHFT = 35, I_SRK = 36, &
    I_SIK = 37, I_LEN = 38, I_SIZE = 39, I_MERGE = 40, I_BTEST = 41, &
    I_ALLOCATED = 42, I_LBOUND = 43, I_UBOUND = 44, I_SUM = 45, I_PRODUCT = 46, I_MAXVAL = 47, &
    I_MINVAL = 48, I_COUNT = 49, I_ANY = 50, I_ALL = 51, I_DOT = 52, I_MATMUL = 53, I_TRANSPOSE = 54, &
    I_RESHAPE = 55, I_SPREAD = 56, I_PACK = 57, I_SHAPE = 58, I_MAXLOC = 59, I_MINLOC = 60, I_NORM2 = 61, &
    I_TRIM = 62, I_ADJUSTL = 63, I_ADJUSTR = 64, I_INDEX = 65, I_SCAN = 66, I_VERIFY = 67, I_REPEAT = 68, &
    I_LEN_TRIM = 69, I_ACHAR = 70, I_CHAR = 71, I_IACHAR = 72, I_ICHAR = 73, I_PRESENT = 74, I_NEW_LINE = 75, &
    I_IS_END = 76, I_IS_EOR = 77, I_TRANSFER = 78, I_FINDLOC = 79, I_ARGC = 80, &
    I_AINT = 81, I_ANINT = 82, I_ASSOCIATED = 83, I_SAME_TYPE = 84, I_EXTENDS = 85, I_AIMAG = 86, I_CONJG = 87, I_CMPLX = 88, &
    I_HYPOT = 89, &                       ! only for constants
    I_LOC = 90, I_FUNLOC = 91             ! see c_function
  character(len=22), parameter :: iname(88) = [character(len=22) :: 'abs', 'mod', 'modulo', 'min', 'max', &
    'sqrt', 'sin', 'cos', 'tan', 'asin', 'acos', 'atan', 'atan2', 'exp', 'log', 'log10', 'sinh', &
    'cosh', 'tanh', 'int', 'nint', 'floor', 'ceiling', 'real', 'dble', 'sign', 'kind', 'huge', &
    'tiny', 'epsilon', 'iand', 'ior', 'ieor', 'not', 'ishft', 'selected_real_kind', &
    'selected_int_kind', 'len', 'size', 'merge', 'btest', 'allocated', 'lbound', 'ubound', &
    'sum', 'product', 'maxval', 'minval', 'count', 'any', 'all', 'dot_product', 'matmul', 'transpose', &
    'reshape', 'spread', 'pack', 'shape', 'maxloc', 'minloc', 'norm2', &
    'trim', 'adjustl', 'adjustr', 'index', 'scan', 'verify', 'repeat', 'len_trim', 'achar', 'char', &
    'iachar', 'ichar', 'present', 'new_line', 'is_iostat_end', 'is_iostat_eor', &
    'transfer', 'findloc', 'command_argument_count', 'aint', 'anint', &
    'associated', 'same_type_as', 'extends_type_of', 'aimag', 'conjg', 'cmplx']
  ! names of the arguments, as far as they may be used as keywords
  character(len=22), parameter :: idummy(88) = [character(len=22) :: 'a', 'a p', 'a p', 'a1 a2 a3 a4', 'a1 a2 a3 a4', &
    'x', 'x', 'x', 'x', 'x', 'x', 'x', 'y x', 'x', 'x', 'x', 'x', 'x', 'x', 'a', 'a', 'a', 'a', 'a', 'a', 'a b', 'x', 'x', &
    'x', 'x', 'i j', 'i j', 'i j', 'i', 'i shift', 'p r radix', 'r', 'string', 'array', 'tsource fsource mask', &
    'i pos', ' ', 'array', 'array', 'array', 'array', 'array', 'array', 'mask', 'mask', 'mask', &
    'vector_a vector_b', 'matrix_a matrix_b', 'matrix', 'source shape pad order', 'source ncopies', 'array', &
    'source', 'array', 'array', 'x', 'string', 'string', 'string', 'string substring', 'string set', 'string set', &
    'string ncopies', &
    'string', 'i', 'i', 'c', 'c', 'a', 'a', 'i', 'i', 'source mold', 'array value', ' ', 'a', 'a', &
    'pointer target', 'a b', 'a mold', 'z', 'z', 'x y']
  ! intrinsic functions that are expressed by others or are constants, see derived_ref: name and arguments
  character(len=32), parameter :: derived(33) = [character(len=32) :: 'hypot x y', 'shiftl i shift', 'shiftr i shift', &
    'ibset i pos', 'ibclr i pos', 'ibits i pos len', 'maskl i kind', 'maskr i kind', 'bge i j', 'bgt i j', 'ble i j', &
    'blt i j', 'lge string_a string_b', 'lgt string_a string_b', 'lle string_a string_b', 'llt string_a string_b', &
    'dim x y', 'dprod x y', 'logical l kind', 'digits x', 'precision x', 'range x', 'maxexponent x', 'minexponent x', &
    'radix x', 'bit_size i', 'storage_size a kind', 'selected_char_kind name', 'rank a', 'is_contiguous array', &
    'compiler_version', 'compiler_options', 'max_rank corank kind']

  abstract interface
    integer function folding_i(n)
      integer, intent(in) :: n
    end function folding_i
    subroutine make_type_i(pattern, values, t)
      import :: MAXPARAM
      integer, intent(in) :: pattern, values(MAXPARAM)
      integer, intent(out) :: t
    end subroutine make_type_i
  end interface
  integer :: paren_depth = 0
  procedure(make_type_i), pointer :: make_type => null()   ! instance_of in m_stmt
  procedure(folding_i), pointer :: folding => null()       ! constant_value of m_const, which uses this module

contains

  subroutine expr_init()
    integer :: s, i
    character(len=28), parameter :: known(21) = [character(len=28) :: 'int32', 'int64', 'real32', 'real64', &
      'input_unit', 'output_unit', 'error_unit', 'iostat_end', 'iostat_eor', 'int8', 'int16', 'real128', &
      'numeric_storage_size', 'character_storage_size', 'file_storage_size', 'iostat_inquire_internal_unit', &
      'real16', 'logical8', 'logical16', 'logical32', 'logical64']
    integer, parameter :: val(21) = [4, 8, 4, 8, 5, 6, 0, -1, -2, -1, -1, -1, 32, 8, 8, 5018, -1, -1, -1, 4, -1]
    character(len=21), parameter :: cnames(34) = [character(len=21) :: 'c_intptr_t', 'c_ptrdiff_t', 'c_size_t', &
      'c_int', 'c_long', 'c_long_long', 'c_int32_t', 'c_int64_t', 'c_int_least32_t', 'c_int_least64_t', &
      'c_int_fast32_t', 'c_int_fast64_t', 'c_intmax_t', 'c_float', 'c_double', 'c_long_double', 'c_float_complex', &
      'c_double_complex', 'c_long_double_complex', 'c_char', 'c_signed_char', 'c_short', 'c_int8_t', 'c_int16_t', &
      'c_int_least8_t', 'c_int_least16_t', 'c_int_fast8_t', 'c_int_fast16_t', 'c_bool', 'c_float128', 'c_int128_t', &
      'c_float128_complex', 'c_int_least128_t', 'c_int_fast128_t']
    ! those of 64-bit Windows; -1: there is no such kind here
    integer, parameter :: cval(4:34) = [4, 4, 8, 4, 8, 4, 8, 4, 8, 8, 4, 8, 8, 4, 8, 8, 1, &
      -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1]
    character(len=16), parameter :: cfun(6) = [character(len=16) :: 'c_loc', 'c_funloc', 'c_sizeof', 'c_f_pointer', &
      'c_f_procpointer', 'c_f_strpointer']
    allocate(sy(2*ROOM_SYM), pr(GROW), nd(2*ROOM_NODE), sc(GROW), us(GROW), td(GROW), ge(GROW))
    curscope = new_scope('iso_fortran_env', SC_MODULE, 0)
    do i = 1, size(known)
      s = new_symbol(known(i), C_PARAM)
      sy(s)%ty = TY_INT
      sy(s)%ival = val(i)
      sy(s)%lval = val(i)
    end do
    sc(curscope)%complete = .true.
    curscope = new_scope('(c_kinds)', SC_MODULE, 0)
    do i = 1, size(cnames)
      s = new_symbol(cnames(i), C_PARAM)
      sy(s)%ty = TY_INT
      sy(s)%ival = WORD
      if (i > 3) sy(s)%ival = cval(i)
      if (target_linux) then
        if (cnames(i) == 'c_long' .or. cnames(i) == 'c_int_fast32_t') sy(s)%ival = 8
        if (cnames(i) == 'c_long_double' .or. cnames(i) == 'c_long_double_complex') sy(s)%ival = -1        ! 80 bits
      end if
      sy(s)%lval = sy(s)%ival
    end do
    do i = 1, size(cfun)
      s = new_symbol(cfun(i), C_CFUN)
      sy(s)%ival = i
    end do
    sc(curscope)%complete = .true.
    ntype = ANY_TYPE
    td(ntype)%name = '*'
    td(ntype)%home = curscope
    td(ntype)%abstract = .true.
    td(ntype)%resolved = .true.
    td(ntype)%complete = .true.
  end subroutine expr_init

  ! Symbols and nodes are passed around by reference, so their tables may only move where no
  ! such reference is in use: reserve is called between statements and between list items
  subroutine reserve()
    type(symbol), allocatable :: t(:)
    type(node), allocatable :: u(:)
    type(scope_t), allocatable :: v(:)
    if (inline_depth > 0) return
    if (nscope + 100 > size(sc)) then
      allocate(v(larger(nscope + 100)))
      v(1:nscope) = sc(1:nscope)
      call move_alloc(v, sc)
    end if
    if (nsym + ROOM_SYM > size(sy)) then
      allocate(t(larger(nsym + ROOM_SYM)))
      t(1:nsym) = sy(1:nsym)
      call move_alloc(t, sy)
    end if
    if (nnode + ROOM_NODE > size(nd)) then
      allocate(u(larger(nnode + ROOM_NODE)))
      u(1:nnode) = nd(1:nnode)
      call move_alloc(u, nd)
    end if
  end subroutine reserve

  subroutine more_symbols()
    if (nsym == size(sy)) call fail('this statement needs too many symbols')
  end subroutine more_symbols

  subroutine more_procs()
    type(procedure_t), allocatable :: t(:)
    if (nproc < size(pr)) return
    allocate(t(larger(nproc)))
    t(1:nproc) = pr
    call move_alloc(t, pr)
  end subroutine more_procs

  subroutine more_scopes()
    type(scope_t), allocatable :: t(:)
    if (nscope < size(sc)) return
    allocate(t(larger(nscope)))
    t(1:nscope) = sc
    call move_alloc(t, sc)
  end subroutine more_scopes

  subroutine more_uses()
    type(use_t), allocatable :: t(:)
    if (nuse < size(us)) return
    allocate(t(larger(nuse)))
    t(1:nuse) = us
    call move_alloc(t, us)
  end subroutine more_uses

  subroutine more_types()
    type(derived_t), allocatable :: t(:)
    if (ntype < size(td)) return
    allocate(t(larger(ntype)))
    t(1:ntype) = td
    call move_alloc(t, td)
  end subroutine more_types

  subroutine more_generics()
    type(generic_t), allocatable :: t(:)
    if (nge < size(ge)) return
    allocate(t(larger(nge)))
    t(1:nge) = ge
    call move_alloc(t, ge)
  end subroutine more_generics

  integer function larger(n)
    integer, intent(in) :: n
    larger = n + n / 2 + 1
  end function larger

  integer function new_scope(name, kind, parent)
    character(len=*), intent(in) :: name
    integer, intent(in) :: kind, parent
    call more_scopes()
    nscope = nscope + 1
    sc(nscope)%name = name
    sc(nscope)%kind = kind
    sc(nscope)%parent = parent
    sc(nscope)%firstsym = nsym + 1
    new_scope = nscope
  end function new_scope

  ! ---------------------------------------------------------------- tokens
  logical function is_op(s)
    character(len=*), intent(in) :: s
    is_op = tk_type(ip) == T_OP .and. tk_text(ip) == s
  end function is_op

  logical function is_name(s)
    character(len=*), intent(in) :: s
    is_name = tk_type(ip) == T_NAME .and. tk_text(ip) == s
  end function is_name

  logical function accept(s)
    character(len=*), intent(in) :: s
    accept = is_op(s)
    if (accept) ip = ip + 1
  end function accept

  logical function accept_name(s)
    character(len=*), intent(in) :: s
    accept_name = is_name(s)
    if (accept_name) ip = ip + 1
  end function accept_name

  subroutine expect(s)
    character(len=*), intent(in) :: s
    if (.not. accept(s)) call fail("'" // s // "' expected" // found())
  end subroutine expect

  function found() result(r)
    character(len=80) :: r
    select case (tk_type(ip))
    case (T_EOS, T_EOF); r = ' at end of statement'
    case (T_STR);        r = ' before character literal'
    case default;        r = " before '" // trim(tk_text(ip)) // "'"
    end select
  end function found

  subroutine expect_eos()
    if (tk_type(ip) /= T_EOS) call fail('end of statement expected' // found())
    ip = ip + 1
  end subroutine expect_eos

  function get_name() result(r)
    character(len=NAMELEN) :: r
    if (tk_type(ip) /= T_NAME) call fail('name expected' // found())
    r = tk_text(ip)
    ip = ip + 1
  end function get_name

  integer function match_paren(p)         ! token index of the ) matching ( at p
    integer, intent(in) :: p
    integer :: d
    d = 0
    match_paren = p
    do while (tk_type(match_paren) /= T_EOS .and. tk_type(match_paren) /= T_EOF)
      if (tk_type(match_paren) == T_OP) then
        if (tk_text(match_paren) == '(' .or. tk_text(match_paren) == '[') d = d + 1
        if (tk_text(match_paren) == ')' .or. tk_text(match_paren) == ']') then
          d = d - 1
          if (d == 0) return
        end if
      end if
      match_paren = match_paren + 1
    end do
    call fail("unbalanced parentheses")
  end function match_paren

  ! ---------------------------------------------------------------- symbols
  integer function find_in(name, scope)
    character(len=*), intent(in) :: name
    integer, intent(in) :: scope
    find_in = sc(scope)%lastsym
    do while (find_in /= 0)
      if (sy(find_in)%name == name) then
        if (sy(find_in)%alias /= 0) find_in = sy(find_in)%alias
        return
      end if
      find_in = sy(find_in)%prevsym
    end do
  end function find_in

  integer function find_use(name, scope)   ! symbol accessible by use association
    character(len=*), intent(in) :: name
    integer, intent(in) :: scope
    integer :: i
    find_use = 0
    do i = sc(scope)%firstuse, sc(scope)%lastuse
      if (us(i)%scope /= scope) cycle
      if (us(i)%name /= name) cycle
      if (find_use /= 0 .and. find_use /= us(i)%sym) then
        if (generic_of(find_use) /= 0 .and. generic_of(us(i)%sym) /= 0) cycle
        call fail("'" // trim(name) // "' is ambiguous: it comes from more than one module")
      end if
      find_use = us(i)%sym
    end do
  end function find_use

  integer function lookup(name)
    character(len=*), intent(in) :: name
    integer :: s
    do s = nalias, 1, -1
      if (al_name(s) == name) then
        lookup = al_sym(s)
        return
      end if
    end do
    lookup = search(name, curscope, .false.)
  end function lookup

  ! searches a scope and its hosts, as far as import statements allow it
  integer function search(name, scope, hostonly)
    character(len=*), intent(in) :: name
    integer, intent(in) :: scope
    logical, intent(in) :: hostonly        ! start with the host of scope
    integer :: s
    logical :: blocked
    blocked = .false.
    s = scope
    if (hostonly) s = sc(scope)%parent
    search = 0
    do while (s /= 0)
      search = find_in(name, s)
      if (search == 0) search = find_use(name, s)
      if (search /= 0) exit
      if (.not. passes_import(name, s)) blocked = .true.
      s = sc(s)%parent
    end do
    if (search == 0 .and. .not. hostonly) search = library_symbol(name)
    if (.not. blocked .or. search == 0) return
    search = library_symbol(name)
    if (search /= 0) return
    if (is_intrinsic(name)) return         ! the intrinsic procedure is still there
    call fail("'" // trim(name) // "' of the host is not accessible here because of the import statement")
  end function search

  integer function library_symbol(name) result(s)          ! generic name of an intrinsic procedure or 0
    character(len=*), intent(in) :: name
    integer :: i
    s = 0
    do i = 1, nlibrary
      s = find_in(name, lib_scope(i))
      if (s == 0) cycle
      if (generic_of(s) /= 0 .and. library_name(name)) return
      s = 0
    end do
  end function library_symbol

  logical function from_library(p)         ! is p one of the intrinsic procedures written in Fortran?
    integer, intent(in) :: p
    integer :: i, s
    s = sc(pr(p)%scope)%parent
    from_library = .false.
    do i = 1, nlibrary
      if (lib_scope(i) == s) from_library = .true.
    end do
  end function from_library

  subroutine add_library(scope)
    integer, intent(in) :: scope
    nlibrary = nlibrary + 1
    lib_scope(nlibrary) = scope
  end subroutine add_library

  logical function passes_import(name, s)  ! may name be taken from the host of scope s?
    character(len=*), intent(in) :: name
    integer, intent(in) :: s
    integer :: i
    passes_import = .true.
    if (sc(s)%import /= IMP_ONLY .and. sc(s)%import /= IMP_NONE) return
    if (sc(s)%kind == SC_PROC .and. sc(s)%name == name) return      ! its own name
    if (sc(s)%import == IMP_ONLY) then
      do i = 1, nimport
        if (im_scope(i) == s .and. im_name(i) == name) return
      end do
    end if
    passes_import = .false.
  end function passes_import

  logical function is_intrinsic(name)
    character(len=*), intent(in) :: name
    integer :: i
    is_intrinsic = name == 'cpu_time' .or. name == 'move_alloc' .or. name == 'null'
    do i = 1, size(iname)
      if (iname(i) == name) is_intrinsic = .true.
    end do
    if (.not. is_intrinsic) is_intrinsic = library_name(name)
    if (.not. is_intrinsic) is_intrinsic = derived_number(name) > 0
  end function is_intrinsic

  ! names imported explicitly must not be declared again
  subroutine check_not_imported(name)
    character(len=*), intent(in) :: name
    logical :: bad
    bad = .false.
    if (sc(curscope)%import == IMP_ONLY) bad = passes_import(name, curscope) .and. name /= sc(curscope)%name
    if (sc(curscope)%import == IMP_ALL) bad = search(name, curscope, .true.) /= 0
    if (bad) call fail("'" // trim(name) // "' is imported from the host and cannot be declared here")
  end subroutine check_not_imported

  ! program unit or procedure whose stack frame holds the variables of a scope
  integer function owner(scope)
    integer, intent(in) :: scope
    owner = scope
    do while (sc(owner)%kind == SC_BLOCK)
      if (sc(owner)%inline_in /= 0) then
        owner = sc(owner)%inline_in
      else
        owner = sc(owner)%parent
      end if
    end do
  end function owner

  integer function generic_of(s)          ! the generic interface a symbol stands for, or 0
    integer, intent(in) :: s
    generic_of = sy(s)%gen
    if (sy(s)%cls == C_GENERIC) generic_of = s
  end function generic_of

  ! symbol of the generic interface name in the current scope. A type or procedure of the same
  ! name keeps the name and gets a link to the generic symbol
  integer function generic_symbol(name) result(g)
    character(len=*), intent(in) :: name
    integer :: s
    s = find_in(name, curscope)
    if (s /= 0) then
      g = generic_of(s)
      if (g /= 0) return
      if (sy(s)%cls /= C_PROC .and. sy(s)%cls /= C_TYPE) call fail("'" // trim(name) // "' is already declared")
    else
      g = find_use(name, curscope)
      if (g /= 0) then
        if (generic_of(g) == 0 .and. sy(g)%cls /= C_PROC .and. sy(g)%cls /= C_TYPE) &
          call fail("'" // trim(name) // "' is already accessible by use")
      end if
    end if
    call more_symbols()
    nsym = nsym + 1
    g = nsym
    sy(g)%name = name
    sy(g)%cls = C_GENERIC
    sy(g)%scope = curscope
    if (s /= 0) then
      sy(g)%name = '(generic)'
      sy(s)%gen = g
    end if
    sy(g)%prevsym = sc(curscope)%lastsym
    sc(curscope)%lastsym = g
    if (name(1:min(9, len(name))) == 'operator(') have_ops = .true.
    if (name == 'assignment(=)') have_assign = .true.
  end function generic_symbol

  integer function new_symbol(name, cls)
    character(len=*), intent(in) :: name
    integer, intent(in) :: cls
    integer :: g
    g = 0
    if (cls == C_PROC .or. cls == C_TYPE) then       ! may have the name of a generic interface
      g = find_in(name, curscope)
      if (g /= 0) then
        if (sy(g)%cls == C_GENERIC) then
          sy(g)%name = '(generic)'
        else
          g = 0
        end if
      end if
    end if
    if (find_in(name, curscope) /= 0) call fail("'" // trim(name) // "' is already declared")
    if ((sc(curscope)%kind == SC_MODULE .or. sc(curscope)%kind == SC_MAIN) .and. sc(curscope)%name == name) &
      call fail("'" // trim(name) // "' is the name of this " // trim(merge('module ', 'program', sc(curscope)%kind == SC_MODULE)))
    if (find_use(name, curscope) /= 0) call fail("'" // trim(name) // "' is already accessible by use")
    if (sc(curscope)%import /= IMP_DEFAULT) call check_not_imported(name)
    call more_symbols()
    nsym = nsym + 1
    sy(nsym)%name = name
    sy(nsym)%scope = curscope
    sy(nsym)%cls = cls
    sy(nsym)%gen = g
    if (g /= 0) sy(nsym)%access = sy(g)%access
    sy(nsym)%prevsym = sc(curscope)%lastsym
    sc(curscope)%lastsym = nsym
    new_symbol = nsym
  end function new_symbol

  ! ---------------------------------------------------------------- nodes
  integer function mk(op, ty, kd)
    integer, intent(in) :: op, ty, kd
    if (nnode == size(nd)) call fail('this statement is too complex')
    nnode = nnode + 1
    nd(nnode) = blank
    nd(nnode)%op = op
    nd(nnode)%ty = ty
    nd(nnode)%kd = kd
    nd(nnode)%line = tk_line(ip)
    mk = nnode
  end function mk

  integer function mk_int(v)
    integer, intent(in) :: v
    mk_int = mk(N_ICON, TY_INT, 4)
    nd(mk_int)%ival = v
    nd(mk_int)%lval = v
  end function mk_int

  logical function below(v, limit)         ! abs(v) < limit; abs cannot do the smallest number
    integer(i8), intent(in) :: v, limit
    below = v > -limit .and. v < limit
  end function below

  integer function mk_long(v)
    integer(i8), intent(in) :: v
    mk_long = mk(N_ICON, TY_INT, 8)
    nd(mk_long)%ival = low_word(v)
    nd(mk_long)%lval = v
  end function mk_long

  integer function low_word(v)
    integer(i8), intent(in) :: v
    integer :: w(2)
    w = transfer(v, w)
    low_word = w(1)
  end function low_word

  integer function high_word(v)
    integer(i8), intent(in) :: v
    integer :: w(2)
    w = transfer(v, w)
    high_word = w(2)
  end function high_word

  integer function mk_integer(v, kd)
    integer(i8), intent(in) :: v
    integer, intent(in) :: kd
    if (kd == 8) then
      mk_integer = mk_long(v)
    else
      if (v > huge(1) .or. v < -huge(1) - 1_i8) call fail('integer overflow in constant expression')
      mk_integer = mk_int(int(v))
    end if
  end function mk_integer

  integer function narrow(n)               ! an integer constant of kind 8 where kind 4 is used
    integer, intent(in) :: n
    narrow = n
    if (n == 0) return
    if (nd(n)%op == N_ICON .and. nd(n)%kd == 8) narrow = mk_integer(nd(n)%lval, 4)
  end function narrow

  integer function shorten(n)              ! the same for subscripts and bounds, where large ones are possible
    integer, intent(in) :: n
    shorten = n
    if (n == 0) return
    if (x64) then
      if (nd(n)%op == N_ICON .and. .not. below(nd(n)%lval, 2147483647_i8)) return
    end if
    shorten = narrow(n)
  end function shorten

  logical function is_long(n)
    integer, intent(in) :: n
    is_long = nd(n)%ty == TY_INT .and. nd(n)%kd == 8
  end function is_long

  integer function mk_real(v, kd)
    real(dp), intent(in) :: v
    integer, intent(in) :: kd
    mk_real = mk(N_RCON, TY_REAL, kd)
    nd(mk_real)%rval = v
    if (.not. abs(v) <= huge(v)) call fail('real overflow or invalid operation in constant expression')
    if (kd == 4) then
      if (abs(v) > real(huge(1.0), kind=dp)) call fail('real(4) overflow in constant expression')
      nd(mk_real)%rval = real(real(v), kind=dp)
    end if
  end function mk_real

  integer function mk_log(v)
    logical, intent(in) :: v
    mk_log = mk(N_LCON, TY_LOG, 4)
    if (v) nd(mk_log)%ival = 1
  end function mk_log

  logical function is_const(n)
    integer, intent(in) :: n
    is_const = nd(n)%op >= N_ICON .and. nd(n)%op <= N_SCON
    if (nd(n)%op == N_CPX) is_const = nd(nd(n)%a)%op == N_RCON .and. nd(nd(n)%b)%op == N_RCON
  end function is_const

  logical function numeric(ty)
    integer, intent(in) :: ty
    numeric = ty == TY_INT .or. ty == TY_REAL .or. ty == TY_CPX
  end function numeric

  logical function by_address(ty)          ! scalar values are handled by their address
    integer, intent(in) :: ty
    by_address = ty == TY_DER .or. ty == TY_CPX
  end function by_address

  integer function mk_cpx(re, im)          ! two real nodes of the same kind
    integer, intent(in) :: re, im
    mk_cpx = mk(N_CPX, TY_CPX, nd(re)%kd)
    nd(mk_cpx)%a = re
    nd(mk_cpx)%b = im
    nd(mk_cpx)%rank = common_rank(re, im)
    nd(mk_cpx)%call = nd(re)%call .or. nd(im)%call
  end function mk_cpx

  integer function mk_part(n, k)           ! real (k = 0) or imaginary part (k = 1) of n
    integer, intent(in) :: n, k
    if (is_const(n)) then
      mk_part = nd(n)%a
      if (k == 1) mk_part = nd(n)%b
    else if (is_variable(n)) then          ! a place in memory
      mk_part = mk(N_COMP, TY_REAL, nd(n)%kd)
      nd(mk_part)%a = n
      nd(mk_part)%ival = k * nd(n)%kd
      nd(mk_part)%sym = nd(n)%sym
    else
      mk_part = mk(N_INTR, TY_REAL, nd(n)%kd)
      nd(mk_part)%a = n
      nd(mk_part)%ival = merge(I_AIMAG, I_REAL, k == 1)
    end if
    if (is_const(n)) return
    nd(mk_part)%rank = nd(n)%rank
    nd(mk_part)%call = nd(n)%call
  end function mk_part

  logical function is_whole_array(n)
    integer, intent(in) :: n
    is_whole_array = .false.
    if (nd(n)%op == N_VAR) is_whole_array = sy(nd(n)%sym)%rank > 0
  end function is_whole_array

  recursive logical function is_variable(n) result(r)
    integer, intent(in) :: n
    select case (nd(n)%op)
    case (N_VAR, N_ELEM, N_SECT)
      r = .true.
      if (nd(n)%bind /= 0) then
        r = is_variable(nd(n)%bind)
      else if (sy(nd(n)%sym)%cls /= C_VAR .or. (sy(nd(n)%sym)%name(1:1) == '(' .and. inline_depth == 0 .and. &
               .not. in_creator())) then
        r = .false.
      end if
    case (N_COMP, N_SUBSTR)
      r = is_variable(nd(n)%a)
    case default
      r = .false.
    end select
  end function is_variable

  logical function has_desc(s)
    integer, intent(in) :: s
    has_desc = sy(s)%alloc .or. sy(s)%ashape .or. sy(s)%automatic .or. sy(s)%pointer
  end function has_desc

  logical function grows(s)                ! allocatable in the sense of the language
    integer, intent(in) :: s
    grows = sy(s)%alloc .and. .not. sy(s)%sized
  end function grows

  integer function desc_bytes(s)           ! size of the descriptor of s
    integer, intent(in) :: s
    desc_bytes = desc_size(sy(s)%rank)
    if (sy(s)%poly .and. sy(s)%rank > 0) desc_bytes = desc_bytes + WORD
  end function desc_bytes

  logical function strided(s)              ! may the elements lie apart?
    integer, intent(in) :: s
    strided = sy(s)%ashape .or. sy(s)%pointer .or. (sy(s)%poly .and. sy(s)%rank > 0) .or. own_length(s)
  end function strided

  ! an array of strings whose length is decided when it is allocated. Its elements lie one after the other, so
  ! that the distance in the first dimension is the length
  logical function own_length(s)
    integer, intent(in) :: s
    own_length = sy(s)%ty == TY_CHR .and. sy(s)%rank > 0 .and. sy(s)%clen < 0 .and. (sy(s)%alloc .or. sy(s)%automatic)
  end function own_length

  function no_status(message, status) result(r)            ! the same rule for all statements
    character(len=*), intent(in) :: message, status
    character(len=80) :: r
    r = "'" // message // "=' needs '" // status // "='; without it an error ends the program"
  end function no_status

  subroutine need_scalar(n)
    integer, intent(in) :: n
    if (nd(n)%rank > 0) call fail('a scalar is required here, not an array')
  end subroutine need_scalar

  ! extent of dimension d of an array expression if known at compile time, else -1
  recursive integer function const_ext(n, d) result(e)
    integer, intent(in) :: n, d
    integer :: k, i, q
    integer(i8) :: lo, hi, st
    e = -1
    if (n == 0) return
    if (nd(n)%rank == 0) return
    select case (nd(n)%op)
    case (N_VAR)
      if (sy(nd(n)%sym)%constshape .and. .not. sy(nd(n)%sym)%assumed_size) e = sy(nd(n)%sym)%ext(d)
    case (N_ARRC)
      e = nd(n)%ival
    case (N_SECT)
      k = 0
      i = nd(n)%a
      do q = 1, sy(nd(n)%sym)%rank
        if (nd(i)%op == N_TRIP .or. nd(i)%rank > 0) k = k + 1
        if (k == d) exit
        i = nd(i)%next
      end do
      if (nd(i)%op /= N_TRIP) then
        e = const_ext(i, 1)
        return
      end if
      if (.not. sy(nd(n)%sym)%constshape .and. (nd(i)%a == 0 .or. nd(i)%b == 0)) return
      k = q
      lo = sy(nd(n)%sym)%lb(k)
      hi = lo + sy(nd(n)%sym)%ext(k) - 1
      st = 1
      if (nd(i)%a /= 0) then
        if (nd(nd(i)%a)%op /= N_ICON) return
        lo = nd(nd(i)%a)%lval
      end if
      if (nd(i)%b /= 0) then
        if (nd(nd(i)%b)%op /= N_ICON) return
        hi = nd(nd(i)%b)%lval
      end if
      if (nd(i)%c /= 0) then
        if (nd(nd(i)%c)%op /= N_ICON) return
        st = nd(nd(i)%c)%lval
      end if
      hi = max(0_i8, (hi - lo + st) / st)
      if (hi < 2147483647_i8) e = int(hi)
    case (N_CALL)
      k = nd(n)%sym
      if (pr(sy(k)%proc)%elemental) then
        i = nd(n)%a
        do while (i /= 0 .and. e < 0)
          if (nd(i)%op /= N_ABSENT) e = const_ext(i, d)
          i = nd(i)%next
        end do
      else
        k = pr(sy(k)%proc)%result
        if (sy(k)%constshape .and. .not. (sy(k)%alloc .or. sy(k)%pointer)) e = sy(k)%ext(d)
      end if
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0 .and. e < 0)
        e = const_ext(i, d)
        i = nd(i)%next
      end do
    case (N_XFORM)
      k = nd(n)%c
      select case (nd(n)%ival)
      case (I_TRANSPOSE)
        e = const_ext(nd(n)%a, 3 - d)
      case (I_MATMUL)
        if (d == 1 .and. nd(nd(n)%a)%rank == 2) then
          e = const_ext(nd(n)%a, 1)
        else
          e = const_ext(nd(n)%b, nd(nd(n)%b)%rank)
        end if
      case (I_SPREAD)
        if (k < 0 .or. d == k) then
          if (nd(nd(n)%b)%op == N_ICON) e = max(0, nd(nd(n)%b)%ival)
        else
          e = const_ext(nd(n)%a, merge(d, d - 1, d < k))
        end if
      case (I_RESHAPE)
        i = nd(n)%b
        if (nd(i)%op == N_VAR .and. nd(i)%bind == 0) then
          if (sy(nd(i)%sym)%cls == C_PARAM) e = max(0, nd(narrow(constant_at(nd(i)%sym, d - 1)))%ival)
        end if
      case (I_PACK, I_TRANSFER)
        return
      case default                         ! reduction along dimension k
        e = const_ext(nd(n)%a, merge(d, d + 1, d < k))
      end select
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_CMP, N_AND, N_OR, N_EQV, N_NEQV, N_NEG, N_NOT, N_CVT, N_PAREN, &
          N_CAT, N_SUBSTR, N_CPX, N_COMP)
      e = const_ext(nd(n)%a, d)
      if (e < 0) e = const_ext(nd(n)%b, d)
    end select
  end function const_ext

  ! rank of an elementwise operation on a and b (b may be 0)
  integer function common_rank(a, b)
    integer, intent(in) :: a, b
    integer :: d, x, y
    common_rank = nd(a)%rank
    if (b == 0) return
    common_rank = max(nd(a)%rank, nd(b)%rank)
    if (nd(a)%rank == 0 .or. nd(b)%rank == 0) return
    if (nd(a)%rank /= nd(b)%rank) call fail('arrays of different rank cannot be combined')
    do d = 1, common_rank
      x = const_ext(a, d)
      y = const_ext(b, d)
      if (x >= 0 .and. y >= 0 .and. x /= y) call fail('array shapes differ')
    end do
  end function common_rank

  integer(i8) function int_check(v, kd)    ! range check of a folded integer
    real(dp), intent(in) :: v
    integer, intent(in) :: kd
    if (kd == 8) then
      if (v >= 9223372036854775808.0_dp .or. v < -9223372036854775808.0_dp) call too_big()
    else
      if (v > 2147483647.0_dp .or. v < -2147483648.0_dp) call too_big()
    end if
    int_check = int(v, kind=i8)
  end function int_check

  subroutine too_big()
    call fail('integer overflow in constant expression')
  end subroutine too_big

  recursive integer function convert(n, ty, kd) result(r)
    integer, intent(in) :: n, ty, kd
    r = n
    if (nd(n)%ty == ty .and. nd(n)%kd == kd) return
    if (.not. (numeric(nd(n)%ty) .and. numeric(ty))) call fail('type mismatch: cannot convert ' // &
      trim(tyname(nd(n)%ty, nd(n)%kd)) // ' to ' // trim(tyname(ty, kd)))
    if (nd(n)%ty == TY_CPX .and. ty /= TY_CPX) then
      r = convert(mk_part(n, 0), ty, kd)
      return
    else if (ty == TY_CPX .and. nd(n)%op == N_CPX) then
      r = mk_cpx(convert(nd(n)%a, TY_REAL, kd), convert(nd(n)%b, TY_REAL, kd))
      return
    else if (ty == TY_CPX .and. is_const(n)) then
      r = mk_cpx(convert(n, TY_REAL, kd), mk_real(0.0_dp, kd))
      return
    end if
    if (is_const(n)) then
      if (ty == TY_INT) then
        if (nd(n)%ty == TY_INT) then
          r = mk_integer(nd(n)%lval, kd)
        else
          r = mk_integer(int_check(aint(nd(n)%rval), kd), kd)
        end if
      else if (nd(n)%ty == TY_INT) then
        r = mk_real(real(nd(n)%lval, kind=dp), kd)
        if (kd == 4) r = mk_real(real(real(nd(n)%lval), kind=dp), kd)
      else
        r = mk_real(nd(n)%rval, kd)
      end if
      return
    end if
    r = mk(N_CVT, ty, kd)
    nd(r)%a = n
    nd(r)%rank = nd(n)%rank
    nd(r)%call = nd(n)%call
  end function convert

  function declared_type(s) result(r)
    integer, intent(in) :: s
    character(len=NAMELEN+7) :: r
    r = tyname(sy(s)%ty, sy(s)%kd)
    if (sy(s)%poly) r = 'class(' // trim(td(sy(s)%kd)%name) // ')'
  end function declared_type

  function tyname(ty, kd) result(r)
    integer, intent(in) :: ty, kd
    character(len=NAMELEN+6) :: r
    select case (ty)
    case (TY_DER);  r = 'type(' // trim(td(kd)%name) // ')'
      if (kd == ANY_TYPE) r = 'class(*)'
    case (TY_INT);  r = 'integer'
      if (kd == 8) r = 'integer(8)'
    case (TY_CPX);  r = 'complex(4)'
      if (kd == 8) r = 'complex(8)'
    case (TY_REAL); r = 'real(4)'
      if (kd == 8) r = 'real(8)'
    case (TY_LOG);  r = 'logical'
    case (TY_CHR);  r = 'character'
    case default;   r = 'no type'
    end select
  end function tyname

  integer function common_kind(a, b) result(kd)
    integer, intent(in) :: a, b
    kd = max(nd(a)%kd, nd(b)%kd)
    if (nd(a)%ty == TY_INT .and. nd(b)%ty /= TY_INT) kd = nd(b)%kd
    if (nd(b)%ty == TY_INT .and. nd(a)%ty /= TY_INT) kd = nd(a)%kd
  end function common_kind

  subroutine common_type(a, b)            ! numeric promotion
    integer, intent(inout) :: a, b
    integer :: ty, kd
    if (.not. (numeric(nd(a)%ty) .and. numeric(nd(b)%ty))) call fail('numeric operands expected')
    ty = max(nd(a)%ty, nd(b)%ty)
    kd = common_kind(a, b)
    a = convert(a, ty, kd)
    b = convert(b, ty, kd)
  end subroutine common_type

  recursive integer function mk_bin(op, a0, b0) result(m)
    use r_math, only: rt_powr
    integer, intent(in) :: op, a0, b0
    integer :: a, b
    real(dp) :: x, y, r
    real :: s
    a = a0
    b = b0
    if (op == N_POW .and. (nd(a)%ty == TY_REAL .or. nd(a)%ty == TY_CPX) .and. nd(b)%ty == TY_INT) then
      continue                            ! x**integer keeps the integer exponent
    else
      call common_type(a, b)
    end if
    if (nd(a)%ty == TY_CPX .and. is_const(a) .and. is_const(b)) then
      m = fold_cpx(op, a, b)
      if (m /= 0) return
    else if (is_const(a) .and. is_const(b)) then
      if (nd(a)%ty == TY_INT) then
        m = mk_integer(fold_long(op, nd(a)%lval, nd(b)%lval), nd(a)%kd)
        return
      end if
      x = nd(a)%rval
      y = nd(b)%rval
      select case (op)
      case (N_ADD); r = x + y
      case (N_SUB); r = x - y
      case (N_MUL); r = x * y
      case (N_DIV); r = x / y
      case default
        if (nd(b)%ty == TY_INT) then
          if (nd(a)%kd == 4) then
            s = real(x)
            r = s ** nd(b)%ival
          else
            r = x ** nd(b)%ival
          end if
        else
          r = rt_powr(x, y)
        end if
      end select
      m = mk_real(r, nd(a)%kd)
      return
    end if
    m = mk(op, nd(a)%ty, nd(a)%kd)
    nd(m)%a = a
    nd(m)%b = b
    nd(m)%rank = common_rank(a, b)
    nd(m)%call = nd(a)%call .or. nd(b)%call
  end function mk_bin

  ! constant complex numbers; division like in the generated code. 0: not done
  recursive integer function fold_cpx(op, x, y) result(r)
    integer, intent(in) :: op, x, y
    integer :: a, b, c, d, q, t
    integer(i8) :: n
    r = 0
    a = nd(x)%a
    b = nd(x)%b
    if (nd(y)%ty == TY_CPX) then
      c = nd(y)%a
      d = nd(y)%b
    end if
    select case (op)
    case (N_ADD, N_SUB)
      r = mk_cpx(mk_bin(op, a, c), mk_bin(op, b, d))
    case (N_MUL)
      r = mk_cpx(mk_bin(N_SUB, mk_bin(N_MUL, a, c), mk_bin(N_MUL, b, d)), &
                 mk_bin(N_ADD, mk_bin(N_MUL, a, d), mk_bin(N_MUL, b, c)))
    case (N_DIV)
      if (abs(nd(c)%rval) < abs(nd(d)%rval)) then
        q = mk_bin(N_DIV, c, d)
        t = mk_bin(N_ADD, mk_bin(N_MUL, c, q), d)
        r = mk_cpx(mk_bin(N_DIV, mk_bin(N_ADD, mk_bin(N_MUL, a, q), b), t), &
                   mk_bin(N_DIV, mk_bin(N_SUB, mk_bin(N_MUL, b, q), a), t))
      else
        q = mk_bin(N_DIV, d, c)
        t = mk_bin(N_ADD, mk_bin(N_MUL, d, q), c)
        r = mk_cpx(mk_bin(N_DIV, mk_bin(N_ADD, mk_bin(N_MUL, b, q), a), t), &
                   mk_bin(N_DIV, mk_bin(N_SUB, b, mk_bin(N_MUL, a, q)), t))
      end if
    case (N_POW)
      if (nd(y)%ty /= TY_INT) return
      n = nd(y)%lval
      if (abs(n) > 100) return
      t = x
      r = convert(mk_int(1), TY_CPX, nd(x)%kd)
      if (n < 0) t = fold_cpx(N_DIV, r, x)
      n = abs(n)
      do while (n > 0)
        if (iand(n, 1_i8) == 1) r = fold_cpx(N_MUL, r, t)
        n = n / 2
        if (n > 0) t = fold_cpx(N_MUL, t, t)
      end do
    end select
  end function fold_cpx

  recursive integer(i8) function fold_long(op, x, y) result(r)
    integer, intent(in) :: op
    integer(i8), intent(in) :: x, y
    integer(i8), parameter :: big = huge(1_i8)
    real(dp) :: p
    integer(i8) :: k
    r = 0
    select case (op)
    case (N_ADD)
      if (y > 0) then
        if (x > big - y) call too_big()
      else
        if (x < -big - 1 - y) call too_big()
      end if
      r = x + y
    case (N_SUB)
      if (y < 0) then
        if (x > big + y) call too_big()
      else
        if (x < -big - 1 + y) call too_big()
      end if
      r = x - y
    case (N_MUL)
      p = real(x, kind=dp) * real(y, kind=dp)
      if (abs(p) > 9223372036854775808.0_dp) call too_big()
      r = x * y
      if ((p > 0 .and. r < 0) .or. (p < 0 .and. r > 0)) call too_big()
    case (N_DIV)
      if (y == 0) call fail('division by zero')
      if (y == -1) then
        r = fold_long(N_SUB, 0_i8, x)
      else
        r = x / y
      end if
    case default
      if (y < 0 .and. x == 0) call fail('division by zero')
      if (x == 1) then
        r = 1
      else if (x == -1) then
        r = 1 - 2 * iand(y, 1_i8)
      else if (y >= 0) then
        r = 1
        do k = 1, y
          r = fold_long(N_MUL, r, x)
          if (r == 0) exit
        end do
      end if
    end select
  end function fold_long

  recursive integer function mk_neg(a) result(r)
    integer, intent(in) :: a
    if (.not. numeric(nd(a)%ty)) call fail('numeric operand expected')
    if (nd(a)%op == N_ICON) then
      r = mk_integer(fold_long(N_SUB, 0_i8, nd(a)%lval), nd(a)%kd)
    else if (nd(a)%op == N_RCON) then
      r = mk_real(-nd(a)%rval, nd(a)%kd)
    else if (is_const(a) .and. nd(a)%ty == TY_CPX) then
      r = mk_cpx(mk_neg(nd(a)%a), mk_neg(nd(a)%b))
    else
      r = mk(N_NEG, nd(a)%ty, nd(a)%kd)
      nd(r)%a = a
      nd(r)%rank = nd(a)%rank
      nd(r)%call = nd(a)%call
    end if
  end function mk_neg

  integer function mk_cmp(k, a0, b0)
    integer, intent(in) :: k, a0, b0
    integer :: a, b
    logical :: r
    a = a0
    b = b0
    if (nd(a)%ty == TY_LOG .or. nd(b)%ty == TY_LOG) call fail('use .eqv. or .neqv. to compare logicals')
    if (nd(a)%ty /= TY_CHR .or. nd(b)%ty /= TY_CHR) then
      call common_type(a, b)
      if (nd(a)%ty == TY_CPX .and. k /= K_EQ .and. k /= K_NE) &
        call fail('complex numbers have no order; only == and /= are possible')
      if (is_const(a) .and. is_const(b)) then
        if (nd(a)%ty == TY_CPX) then
          r = nd(nd(a)%a)%rval == nd(nd(b)%a)%rval .and. nd(nd(a)%b)%rval == nd(nd(b)%b)%rval
          if (k == K_NE) r = .not. r
        else if (nd(a)%ty == TY_INT) then
          r = cmp_int(k, nd(a)%lval, nd(b)%lval)
        else
          r = cmp_real(k, nd(a)%rval, nd(b)%rval)
        end if
        mk_cmp = mk_log(r)
        return
      end if
    end if
    mk_cmp = mk(N_CMP, TY_LOG, 4)
    nd(mk_cmp)%ival = k
    nd(mk_cmp)%a = a
    nd(mk_cmp)%b = b
    nd(mk_cmp)%rank = common_rank(a, b)
    nd(mk_cmp)%call = nd(a)%call .or. nd(b)%call
  end function mk_cmp

  logical function cmp_int(k, i, j)
    integer, intent(in) :: k
    integer(i8), intent(in) :: i, j
    select case (k)
    case (K_EQ); cmp_int = i == j
    case (K_NE); cmp_int = i /= j
    case (K_LT); cmp_int = i < j
    case (K_LE); cmp_int = i <= j
    case (K_GT); cmp_int = i > j
    case default; cmp_int = i >= j
    end select
  end function cmp_int

  logical function cmp_real(k, x, y)
    integer, intent(in) :: k
    real(dp), intent(in) :: x, y
    select case (k)
    case (K_EQ); cmp_real = x == y
    case (K_NE); cmp_real = x /= y
    case (K_LT); cmp_real = x < y
    case (K_LE); cmp_real = x <= y
    case (K_GT); cmp_real = x > y
    case default; cmp_real = x >= y
    end select
  end function cmp_real

  integer function mk_logic(op, a, b)
    integer, intent(in) :: op, a, b
    logical :: x, y
    if (nd(a)%ty /= TY_LOG) call fail('logical operand expected')
    if (b /= 0) then
      if (nd(b)%ty /= TY_LOG) call fail('logical operand expected')
    end if
    if (is_const(a)) then
      x = nd(a)%ival /= 0
      if (op == N_NOT) then
        mk_logic = mk_log(.not. x)
        return
      else if (is_const(b)) then
        y = nd(b)%ival /= 0
        select case (op)
        case (N_AND); mk_logic = mk_log(x .and. y)
        case (N_OR);  mk_logic = mk_log(x .or. y)
        case (N_EQV); mk_logic = mk_log(x .eqv. y)
        case default; mk_logic = mk_log(x .neqv. y)
        end select
        return
      end if
    end if
    mk_logic = mk(op, TY_LOG, 4)
    nd(mk_logic)%a = a
    nd(mk_logic)%b = b
    nd(mk_logic)%rank = common_rank(a, b)
    nd(mk_logic)%call = nd(a)%call
    if (b /= 0) nd(mk_logic)%call = nd(a)%call .or. nd(b)%call
  end function mk_logic

  ! ---------------------------------------------------------------- parser
  recursive integer function expr() result(n)
    integer :: b
    character(len=NAMELEN) :: op
    n = equiv_expr()
    do while (is_defined_op())             ! defined binary operators have the lowest precedence
      op = tk_text(ip)
      ip = ip + 1
      b = equiv_expr()
      n = apply(op, 0, n, b)
    end do
  end function expr

  logical function is_defined_op()         ! .name. other than the intrinsic operators
    character(len=NAMELEN) :: t
    is_defined_op = .false.
    if (tk_type(ip) /= T_OP) return
    t = tk_text(ip)
    if (t(1:1) /= '.') return
    select case (t)
    case ('.and.', '.or.', '.not.', '.eqv.', '.neqv.', '.true.', '.false.')
    case default
      is_defined_op = .true.
    end select
  end function is_defined_op

  ! intrinsic operation op or, if the operand types do not allow it, the function that an
  ! interface operator(text) supplies. b = 0 for unary operators; op = 0 for defined operators
  recursive integer function apply(text, op, a, b) result(n)
    character(len=*), intent(in) :: text
    integer, intent(in) :: op, a, b
    integer :: args(MAXARG), s, na, first
    character(len=NAMELEN) :: kws(MAXARG)
    if (have_ops .or. op == 0) then
      if (.not. intrinsic_operation(op, a, b)) then
        args(1) = a
        args(2) = b
        na = merge(1, 2, b == 0)
        kws(1:2) = ' '
        s = resolve('operator(' // trim(text) // ')', args, kws, na)
        if (s == 0) call bound_operator('operator(' // trim(text) // ')', args, na, s)
        if (s /= 0) then
          call bind_args(sy(s)%proc, args, kws, na, first)
          n = call_node(s, first)
          return
        end if
      end if
    end if
    if (.not. intrinsic_operation(op, a, b)) then
      args(1) = a
      args(2) = b
      na = merge(1, 2, b == 0)
      s = nd(a)%rank
      if (b /= 0) s = s * nd(b)%rank
      if (op == 0 .or. s == 0) then
        if (op < 0 .and. nd(a)%ty == TY_LOG) call fail('use .eqv. or .neqv. to compare logicals')
        call fail("operator '" // trim(text) // "' is not defined for " // type_list(args, na))
      end if
    end if
    select case (op)
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW)
      if (b /= 0) then
        n = mk_bin(op, a, b)
      else
        n = a
        if (op == N_SUB) n = mk_neg(a)
        if (.not. numeric(nd(a)%ty)) call fail('numeric operand expected')
      end if
    case (N_AND, N_OR, N_EQV, N_NEQV, N_NOT)
      n = mk_logic(op, a, b)
    case (N_CAT)
      n = mk_cat(a, b)
    case default                           ! comparison: -1, -2, ...
      n = mk_cmp(-op, a, b)
    end select
  end function apply

  logical function intrinsic_operation(op, a, b) result(r)
    integer, intent(in) :: op, a, b
    integer :: ta, tb
    r = .false.
    if (op == 0) return
    ta = nd(a)%ty
    tb = ta
    if (b /= 0) then
      tb = nd(b)%ty
      if (nd(a)%rank > 0 .and. nd(b)%rank > 0 .and. nd(a)%rank /= nd(b)%rank) return
    end if
    select case (op)
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW)
      r = numeric(ta) .and. numeric(tb)
    case (N_AND, N_OR, N_EQV, N_NEQV, N_NOT)
      r = ta == TY_LOG .and. tb == TY_LOG
    case (N_CAT)
      r = ta == TY_CHR .and. tb == TY_CHR
    case default
      r = (numeric(ta) .and. numeric(tb)) .or. (ta == TY_CHR .and. tb == TY_CHR)
      if ((ta == TY_CPX .or. tb == TY_CPX) .and. -op /= K_EQ .and. -op /= K_NE) r = .false.
    end select
  end function intrinsic_operation

  recursive integer function equiv_expr() result(n)
    integer :: b
    n = equiv_operand()
    do
      if (accept('.eqv.')) then
        b = equiv_operand()
        n = apply('.eqv.', N_EQV, n, b)
      else if (accept('.neqv.')) then
        b = equiv_operand()
        n = apply('.neqv.', N_NEQV, n, b)
      else
        exit
      end if
    end do
  end function equiv_expr

  recursive integer function equiv_operand() result(n)
    integer :: b
    n = or_operand()
    do while (accept('.or.'))
      b = or_operand()
      n = apply('.or.', N_OR, n, b)
    end do
  end function equiv_operand

  recursive integer function or_operand() result(n)
    integer :: b
    n = and_operand()
    do while (accept('.and.'))
      b = and_operand()
      n = apply('.and.', N_AND, n, b)
    end do
  end function or_operand

  recursive integer function and_operand() result(n)
    if (accept('.not.')) then
      n = and_operand()
      n = apply('.not.', N_NOT, n, 0)
    else
      n = relation()
    end if
  end function and_operand

  recursive integer function relation() result(n)
    integer :: k, b
    character(len=NAMELEN) :: op
    n = concat_expr()
    k = 0
    if (tk_type(ip) == T_OP) then
      op = tk_text(ip)
      select case (op)
      case ('=='); k = K_EQ
      case ('/='); k = K_NE
      case ('<');  k = K_LT
      case ('<='); k = K_LE
      case ('>');  k = K_GT
      case ('>='); k = K_GE
      end select
    end if
    if (k == 0) return
    ip = ip + 1
    b = concat_expr()
    n = apply(op, -k, n, b)
  end function relation

  recursive integer function concat_expr() result(n)
    integer :: b
    n = add_expr()
    do while (accept('//'))
      b = add_expr()
      n = apply('//', N_CAT, n, b)
    end do
  end function concat_expr

  integer function mk_cat(a, b)
    integer, intent(in) :: a, b
    integer :: n, i
    if (nd(a)%ty /= TY_CHR .or. nd(b)%ty /= TY_CHR) call fail('// needs character operands')
    if (nd(a)%op == N_SCON .and. nd(b)%op == N_SCON) then
      n = mk(N_SCON, TY_CHR, 1)
      nd(n)%ival = ndata
      nd(n)%clen = nd(a)%clen + nd(b)%clen
      do i = 1, nd(a)%clen
        call data_byte(data_char(nd(a)%ival + i))
      end do
      do i = 1, nd(b)%clen
        call data_byte(data_char(nd(b)%ival + i))
      end do
    else
      n = mk(N_CAT, TY_CHR, 1)
      nd(n)%a = a
      nd(n)%b = b
      nd(n)%rank = common_rank(a, b)
      nd(n)%call = nd(a)%call .or. nd(b)%call
      nd(n)%clen = -1
      if (nd(a)%clen >= 0 .and. nd(b)%clen >= 0) nd(n)%clen = nd(a)%clen + nd(b)%clen
    end if
    mk_cat = n
  end function mk_cat

  recursive logical function same_tree(a, b) result(r)
    integer, intent(in) :: a, b
    r = a == 0 .and. b == 0
    if (a == 0 .or. b == 0) return
    r = same_item(a, b)
    if (r) r = same_tree(nd(a)%next, nd(b)%next)
  end function same_tree

  recursive logical function same_item(a, b) result(r)     ! the same without what follows in a list
    integer, intent(in) :: a, b
    r = nd(a)%op == nd(b)%op .and. same_object(a, b) .and. nd(a)%ival == nd(b)%ival .and. nd(a)%lval == nd(b)%lval .and. &
        .not. nd(a)%call .and. .not. nd(b)%call .and. .not. nd(a)%rval > nd(b)%rval .and. &
        .not. nd(a)%rval < nd(b)%rval
    if (nd(a)%op == N_TMP .and. nd(a)%cur /= nd(b)%cur) r = .false.          ! another word of the frame
    if (r) r = same_tree(nd(a)%a, nd(b)%a)
    if (r) r = same_tree(nd(a)%b, nd(b)%b)
    if (r) r = same_tree(nd(a)%c, nd(b)%c)
  end function same_item

  ! do both nodes refer to the same variable or component of the same object?
  recursive logical function same_object(a, b) result(r)
    integer, intent(in) :: a, b
    r = nd(a)%sym == nd(b)%sym .and. nd(a)%bind == 0 .and. nd(b)%bind == 0
    if (r) return
    if (nd(a)%bind == 0 .or. nd(b)%bind == 0) return
    r = sy(nd(a)%sym)%comp == sy(nd(b)%sym)%comp
    if (r) r = same_tree(nd(a)%bind, nd(b)%bind)
  end function same_object

  ! substring n(lo:hi); ip is at (
  recursive integer function substring(n) result(r)
    integer, intent(in) :: n
    integer :: t, lo, hi, a, b
    ip = ip + 1
    t = subscript()
    call expect(')')
    if (nd(t)%op /= N_TRIP) call fail('a substring needs a range (first:last)')
    if (nd(t)%c /= 0) call fail('a substring has no step')
    lo = nd(t)%a
    hi = nd(t)%b
    if (lo == 0) lo = mk_int(1)
    a = 0
    b = -1
    if (nd(lo)%op == N_ICON) a = nd(lo)%ival
    if (hi /= 0) then
      if (nd(hi)%op == N_ICON) b = nd(hi)%ival
    else if (nd(n)%clen >= 0) then
      b = nd(n)%clen
    end if
    if (a > 0 .and. b >= a .and. nd(n)%clen >= 0 .and. b > nd(n)%clen) call fail('substring out of bounds')
    if (nd(lo)%op == N_ICON .and. a < 1 .and. b >= a) call fail('substring out of bounds')
    if (nd(n)%op == N_SCON .and. a > 0 .and. b >= 0) then
      r = mk(N_SCON, TY_CHR, 1)
      nd(r)%ival = nd(n)%ival + a - 1
      nd(r)%clen = max(0, b - a + 1)
      return
    end if
    r = mk(N_SUBSTR, TY_CHR, 1)
    nd(r)%a = n
    nd(r)%b = lo
    nd(r)%c = hi
    nd(r)%sym = nd(n)%sym
    nd(r)%rank = nd(n)%rank
    nd(r)%clen = -1
    if (a > 0 .and. b >= 0) nd(r)%clen = max(0, b - a + 1)
    if (hi /= 0) then
      if (same_item(lo, hi)) nd(r)%clen = 1
      if (nd(hi)%call) nd(r)%call = .true.
    end if
    nd(r)%call = nd(r)%call .or. nd(n)%call .or. nd(lo)%call
  end function substring

  recursive integer function add_expr() result(n)
    integer :: b
    if (accept('-')) then
      n = mul_expr()
      n = apply('-', N_SUB, n, 0)
    else if (accept('+')) then
      n = mul_expr()
      n = value_of(apply('+', N_ADD, n, 0))
    else
      n = mul_expr()
    end if
    do
      if (accept('+')) then
        b = mul_expr()
        n = apply('+', N_ADD, n, b)
      else if (accept('-')) then
        b = mul_expr()
        n = apply('-', N_SUB, n, b)
      else
        exit
      end if
    end do
  end function add_expr

  recursive integer function mul_expr() result(n)
    integer :: b
    n = pow_expr()
    do
      if (accept('*')) then
        b = pow_expr()
        n = apply('*', N_MUL, n, b)
      else if (is_op('/') .and. .not. (tk_type(ip+1) == T_OP .and. tk_text(ip+1) == ')')) then
        ip = ip + 1
        b = pow_expr()
        n = apply('/', N_DIV, n, b)
      else
        exit
      end if
    end do
  end function mul_expr

  recursive integer function pow_expr() result(n)
    integer :: b
    character(len=NAMELEN) :: op
    if (is_defined_op()) then              ! defined unary operator: the highest precedence
      op = tk_text(ip)
      ip = ip + 1
      n = primary()
      n = apply(op, 0, n, 0)
    else
      n = primary()
    end if
    if (accept('**')) then
      b = pow_expr()
      n = apply('**', N_POW, n, b)
    end if
  end function pow_expr

  integer function kind_suffix(default)
    integer, intent(in) :: default
    integer :: s
    character(len=NAMELEN) :: text
    kind_suffix = default
    text = tk_kind(ip)
    if (text == ' ') return
    if (text(1:1) >= '0' .and. text(1:1) <= '9') then
      if (verify(trim(text), '0123456789') /= 0 .or. len_trim(text) > 9) call fail("'" // trim(text) // "' is not a kind")
      read(text, *) kind_suffix
    else
      s = lookup(text)
      if (s == 0) call fail("kind parameter '" // trim(text) // "' is not declared")
      if (sy(s)%cls /= C_PARAM .or. sy(s)%ty /= TY_INT) call fail('kind must be an integer constant')
      kind_suffix = sy(s)%ival
    end if
  end function kind_suffix

  integer(i8) function digits_value(text, kd) result(v)   ! integer constant
    character(len=*), intent(in) :: text
    integer, intent(in) :: kd
    integer(i8) :: most
    integer :: k, d
    most = huge(1)
    if (kd == 8) most = huge(1_i8)
    v = 0
    do k = 1, len_trim(text)
      d = iachar(text(k:k)) - iachar('0')
      if (v > (most - d) / 10) then
        if (kd == 4) call fail('integer constant out of range (the largest is 2147483647; add _8 for integer(8))')
        call fail('integer constant out of range')
      end if
      v = 10 * v + d
    end do
  end function digits_value

  subroutine check_kind(ty, kd)
    integer, intent(in) :: ty, kd
    if (kd == 4) return
    if (numeric(ty) .and. kd == 8) return
    if (ty == TY_CHR .and. kd == 1) return
    if (kd == -1) call fail('this kind is not available: integers have kind 4 or 8, logicals kind 4')
    call fail('unsupported kind')
  end subroutine check_kind

  integer function string_const(pos, length)
    integer, intent(in) :: pos, length
    integer :: i
    string_const = mk(N_SCON, TY_CHR, 1)
    nd(string_const)%ival = ndata
    nd(string_const)%clen = length
    do i = 1, length
      call data_byte(pool(pos+i))
    end do
  end function string_const

  recursive integer function primary() result(n)
    integer :: k, ios, s
    real(dp) :: x
    real :: x4
    character(len=NAMELEN) :: nm
    select case (tk_type(ip))
    case (T_INT)
      k = kind_suffix(4)
      call check_kind(TY_INT, k)
      n = mk_integer(digits_value(tk_text(ip), k), k)
      ip = ip + 1
    case (T_REAL)
      k = kind_suffix(4)
      if (index(tk_text(ip), 'd') > 0) then
        if (tk_kind(ip) /= ' ') call fail('d exponent and kind cannot be combined')
        k = 8
      end if
      call check_kind(TY_REAL, k)
      nm = tk_text(ip)
      if (k == 4) then
        read(nm, *, iostat=ios) x4
        x = x4
      else
        read(nm, *, iostat=ios) x
      end if
      if (ios /= 0) call fail('real constant out of range')
      n = mk_real(x, k)
      ip = ip + 1
    case (T_STR)
      n = string_const(tk_pos(ip), tk_len(ip))
      ip = ip + 1
      if (is_op('(')) n = substring(n)
    case (T_NAME)
      if (is_boz()) call fail('binary, octal and hexadecimal constants are only allowed inside int()')
      nm = tk_text(ip)
      if (tk_type(ip+1) == T_STR .and. nm(max(1, len_trim(nm)):) == '_') then      ! c_char_'...'
        s = lookup(nm(:len_trim(nm)-1))
        if (s /= 0) then
          if (sy(s)%cls /= C_PARAM .or. sy(s)%ty /= TY_INT) s = 0
        end if
        if (s == 0) call fail("kind parameter '" // nm(:len_trim(nm)-1) // "' is not declared")
        call check_kind(TY_CHR, sy(s)%ival)
        ip = ip + 1
        n = string_const(tk_pos(ip), tk_len(ip))
        ip = ip + 1
        if (is_op('(')) n = substring(n)
        return
      end if
      s = lookup(nm)
      ip = ip + 1
      if (s == 0) then
        if (nm == 'null' .and. is_op('(')) call fail('null() can only be the target of a pointer')
        do k = 1, size(iname)
          if (iname(k) == nm) exit
        end do
        if (k > size(iname) .and. is_op('(')) then
          n = derived_ref(nm)
          if (n /= 0) return
        end if
        if (k > size(iname) .or. .not. is_op('(')) then
          ip = ip - 1
          call fail("'" // trim(nm) // "' is not declared")
        end if
        ip = ip + 1
        n = intrinsic_ref(k)
        return
      end if
      n = designator(s)
    case (T_OP)
      if (is_op('[') .or. (is_op('(') .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '/')) then
        n = array_constructor()
      else if (accept('(')) then
        paren_depth = paren_depth + 1
        if (paren_depth > 200) call fail('too many nested parentheses')
        k = expr()
        paren_depth = paren_depth - 1
        if (is_op(',')) then
          n = complex_constant(k)
          return
        end if
        call expect(')')
        n = k
        if (is_class(k)) call fail('a polymorphic object cannot stand in parentheses yet')
        n = value_of(k)
      else if (accept('.true.')) then
        n = mk_log(.true.)
      else if (accept('.false.')) then
        n = mk_log(.false.)
      else
        call fail('expression expected' // found())
        n = 0
      end if
    case default
      call fail('expression expected' // found())
      n = 0
    end select
  end function primary

  integer function value_of(k) result(n)   ! an expression, even if k is a variable
    integer, intent(in) :: k
    n = k
    if (.not. any(nd(k)%op == [N_VAR, N_ELEM, N_SECT, N_COMP, N_SUBSTR])) return
    n = mk(N_PAREN, nd(k)%ty, nd(k)%kd)
    nd(n)%a = k
    nd(n)%clen = nd(k)%clen
    nd(n)%sym = nd(k)%sym
    nd(n)%rank = nd(k)%rank
    nd(n)%call = nd(k)%call
  end function value_of

  ! a constant string with another length
  integer function resized(n, length) result(r)
    integer, intent(in) :: n, length
    integer :: k
    r = n
    if (nd(n)%clen == length) return
    r = mk(N_SCON, TY_CHR, 1)
    nd(r)%clen = length
    nd(r)%ival = ndata
    do k = 1, length
      if (k <= nd(n)%clen) call data_byte(data_char(nd(n)%ival + k))
      if (k > nd(n)%clen) call data_byte(' ')
    end do
  end function resized

  recursive integer function complex_constant(re) result(n)       ! ( re , im )
    integer, intent(in) :: re
    integer :: a, b, k
    ip = ip + 1
    a = re
    b = expr()
    call expect(')')
    if (nd(a)%op /= N_ICON .and. nd(a)%op /= N_RCON .or. nd(b)%op /= N_ICON .and. nd(b)%op /= N_RCON) &
      call fail('the parts of a complex constant must be real or integer constants; use cmplx(x, y, kind=8)')
    k = 4
    if (nd(a)%ty == TY_REAL) k = nd(a)%kd
    if (nd(b)%ty == TY_REAL) k = max(k, nd(b)%kd)
    n = mk_cpx(convert(a, TY_REAL, k), convert(b, TY_REAL, k))
  end function complex_constant

  ! variable, array element, named constant or function reference; ip is behind the name
  recursive integer function designator(s) result(n)
    integer, intent(in) :: s
    integer :: a, p, start, obj
    start = ip - 1
    if (generic_of(s) /= 0) then
      n = generic_reference(s, tk_text(ip-1))
      return
    end if
    if (sy(s)%cls == C_TYPE) then
      p = constructed_type((sy(s)%kd))
      n = structure_constructor(p)
      return
    end if
    if (sy(s)%cls == C_CFUN) then
      p = sy(s)%ival                       ! not by reference, the table may move
      n = c_function(p, tk_text(start))
      return
    end if
    if (sy(s)%cls == C_PARAM .and. sy(s)%rank == 0 .and. sy(s)%ty /= TY_DER) then
      select case (sy(s)%ty)
      case (TY_INT);  n = mk_integer(sy(s)%lval, sy(s)%kd)
      case (TY_REAL); n = mk_real(sy(s)%rval, sy(s)%kd)
      case (TY_LOG);  n = mk_log(sy(s)%ival /= 0)
      case (TY_CPX)
        n = constant_at(s, 0)
        if (accept('%')) n = component(n)
      case default
        n = mk(N_SCON, TY_CHR, 1)
        nd(n)%ival = sy(s)%ival
        nd(n)%clen = sy(s)%clen
        if (is_op('(')) n = substring(n)
      end select
      return
    end if
    if (sy(s)%cls == C_PROC) then
      if (pr(sy(s)%proc)%result == 0) call fail("'" // trim(sy(s)%name) // "' is a subroutine; use call")
      if (.not. is_op('(')) call fail("function '" // trim(sy(s)%name) // "' needs an argument list")
      call check_simple_use(s)
      p = sy(s)%proc
      a = actual_args(p)
      n = call_node(s, a)
      return
    end if
    if (sy(s)%ty == TY_NONE) call fail("'" // trim(sy(s)%name) // "' has no declared type")
    if (sy(s)%cls == C_VAR) call check_simple_use(s)
    if (sy(s)%cls == C_VAR .and. none_scope /= 0) call check_locality(s)
    if (coindexed(s)) then
      n = subscripted(whole_node(sy(s)%co))
    else
      n = whole_node(s)
    end if
    if (check_sizes) then                  ! see note_element in m_gen
      if (nd(n)%rank == 0 .and. sy(s)%co /= 0) nd(n)%call = .true.
      if (nd(n)%bind /= 0) nd(n)%call = nd(n)%call .or. nd(nd(n)%bind)%call
    end if
    do
      if (is_op('(')) then
        if (nd(n)%ty == TY_CHR .and. .not. is_whole_array(n)) then
          n = substring(n)
          exit
        end if
        n = subscripted(n)
      else if (accept('%')) then
        if (at_binding(n)) then
          if (tk_type(ip+1) /= T_OP .or. tk_text(ip+1) /= '(') &
            call fail("the type-bound function '" // trim(tk_text(ip)) // "' needs an argument list")
          call bound_reference(n, p, a)
          if (pr(sy(p)%proc)%result == 0) call fail("'" // trim(sy(p)%name) // "' is a subroutine; use call")
          n = call_node(p, a)
          exit
        end if
        obj = n
        n = component(n)
        if (.not. is_proc_pointer(n)) cycle
        if (.not. is_op('(')) then         ! the pointer itself
          if (start /= value_start .or. .not. (is_op(',') .or. is_op(')') .or. is_op('='))) &
            call fail("the procedure pointer '" // trim(sy(nd(n)%sym)%name) // "' needs an argument list here")
          exit
        end if
        p = sy(nd(n)%sym)%proc
        if (pr(p)%result == 0) call fail("'" // trim(sy(nd(n)%sym)%name) // "' is a subroutine; use call")
        call component_args(obj, nd(n)%sym, a)
        sy(nd(n)%sym)%selector = n         ! where the pointer is
        n = call_node(nd(n)%sym, a)
        exit
      else
        exit
      end if
    end do
  end function designator

  ! ---------------------------------------------------------------- C
  ! the functions c_loc, c_funloc and c_sizeof; ip is behind the name
  recursive integer function c_function(id, name) result(n)
    integer, intent(in) :: id
    character(len=*), intent(in) :: name
    integer :: args(MAXARG), na, x, t, k, i
    character(len=NAMELEN) :: kws(MAXARG), nm
    nm = name
    if (id > CF_SIZEOF) call fail("'" // trim(nm) // "' is a subroutine; use call")
    call parse_args(args, kws, na)
    if (na /= 1) call fail("'" // trim(nm) // "' has one argument")
    if (.not. (kws(1) == ' ' .or. kws(1) == 'x')) &
      call fail("'" // trim(kws(1)) // "' is not an argument of '" // trim(nm) // "'")
    x = args(1)
    select case (id)
    case (CF_FUNLOC)
      if (nd(x)%op /= N_PROC) call fail("the argument of 'c_funloc' must be a procedure or procedure pointer")
      if (.not. pr(sy(nd(x)%sym)%proc)%bindc) &
        call fail("'" // trim(sy(nd(x)%sym)%name) // "' cannot be called from C, it needs bind(c)")
    case (CF_LOC)
      if (nd(x)%op == N_PROC) call fail("use 'c_funloc' for procedures")
      if (nd(x)%op == N_NULL) call fail("use 'c_null_ptr' instead of null()")
      if (.not. is_target(x)) call fail("the argument of 'c_loc' must have the attribute target or pointer")
      if (is_class(x)) call fail("the argument of 'c_loc' cannot be polymorphic")
      if (nd(x)%op == N_SECT) call fail("the argument of 'c_loc' cannot be an array section; use its first element")
    case default
      if (nd(x)%op == N_PROC .or. nd(x)%op == N_NULL) call fail("wrong argument of 'c_sizeof'")
      call check_c_type(nd(x)%ty, nd(x)%kd, nd(x)%clen, "the argument of 'c_sizeof'", tk_line(ip))
      n = mk_long(int(type_size(nd(x)%ty, nd(x)%kd, nd(x)%clen), kind=i8))
      if (nd(x)%rank > 0) n = mk_bin(N_MUL, n, size_node(args, 1))
      if (WORD == 4) n = convert(n, TY_INT, 4)
      return
    end select
    t = mk(N_INTR, TY_INT, WORD)           ! the object with this address
    nd(t)%ival = merge(I_LOC, I_FUNLOC, id == CF_LOC)
    nd(t)%a = x
    k = c_ptr_type
    if (id == CF_FUNLOC) k = c_funptr_type
    i = mk(N_ITEM, TY_NONE, 4)
    nd(i)%sym = td(k)%first
    nd(i)%a = t
    n = finish_object(k, i, 0)
  end function c_function

  ! is there a C type for this one? what: the thing that needs it
  subroutine check_c_type(ty, kd, clen, what, line)
    integer, intent(in) :: ty, kd, clen, line
    character(len=*), intent(in) :: what
    select case (ty)
    case (TY_LOG)
      call fail_at(line, what // ' cannot be a logical, which C does not know; use integer(c_int)')
    case (TY_CHR)
      if (clen /= 1) call fail_at(line, what // ' must have character length 1; strings are arrays: ' // &
                                  'character(kind=c_char) :: text(*)')
    case (TY_DER)
      if (kd == ANY_TYPE) call fail_at(line, what // ' cannot be polymorphic')
      if (.not. td(kd)%bindc) call fail_at(line, what // ' has the type ' // trim(td(kd)%name) // ', which lacks bind(c)')
    case (TY_NONE)
      call fail_at(line, what // ' has no type')
    end select
  end subroutine check_c_type

  integer function import_of(p)            ! number of the function in a DLL that the interface p describes
    integer, intent(in) :: p
    character(len=128) :: name
    integer :: i
    name = pr(p)%name
    if (pr(p)%cname_len > 0) name = ' '
    do i = 1, pr(p)%cname_len
      name(i:i) = pool(pr(p)%cname_at + i)
    end do
    import_of = import_number(trim(name), pr(p)%line)
  end function import_of

  recursive subroutine component_args(obj, c, first)      ! call of the procedure pointer c in obj
    integer, intent(in) :: obj, c
    integer, intent(out) :: first
    integer :: args(MAXARG), a2(MAXARG), na, n2, p
    character(len=NAMELEN) :: kws(MAXARG), k2(MAXARG)
    p = sy(c)%proc
    na = 0
    args = 0
    kws = ' '
    if (is_op('(')) call parse_args(args, kws, na)
    call insert_object(obj, pass_index(c, p), p, args, kws, na, a2, k2, n2)
    call bind_args(p, a2, k2, n2, first)
  end subroutine component_args

  subroutine check_simple_use(s)
    integer, intent(in) :: s
    if (.not. in_simple()) return
    if (sy(s)%cls == C_PROC .and. .not. sy(s)%pointer) return
    if (owner(sy(s)%scope) /= owner(curscope)) &
      call fail("a simple procedure cannot use '" // trim(sy(s)%name) // "', which is not its own variable")
  end subroutine check_simple_use

  integer function whole_node(s)
    integer, intent(in) :: s
    whole_node = mk(N_VAR, sy(s)%ty, sy(s)%kd)
    nd(whole_node)%sym = s
    nd(whole_node)%clen = sy(s)%clen
    nd(whole_node)%rank = sy(s)%rank
  end function whole_node

  logical function is_indirect(s)          ! dummy procedure or procedure pointer
    integer, intent(in) :: s
    is_indirect = sy(s)%isdummy .or. sy(s)%pointer
  end function is_indirect

  logical function is_proc_pointer(n)
    integer, intent(in) :: n
    is_proc_pointer = .false.
    if (nd(n)%op /= N_VAR .and. nd(n)%op /= N_PROC) return
    is_proc_pointer = sy(nd(n)%sym)%pointer .and. sy(nd(n)%sym)%proc /= 0
  end function is_proc_pointer

  integer function call_node(s, first) result(n)      ! reference to function s
    integer, intent(in) :: s, first
    integer :: r, a, last, k
    if (pr(sy(s)%proc)%abstract .and. .not. is_indirect(s) .and. sy(s)%vslot < 0) &
      call fail("'" // trim(sy(s)%name) // "' is only an interface")
    r = pr(sy(s)%proc)%result
    n = mk(N_CALL, sy(r)%ty, sy(r)%kd)
    nd(n)%sym = s
    nd(n)%call = .true.
    nd(n)%a = first
    nd(n)%rank = sy(r)%rank
    nd(n)%clen = sy(r)%clen
    if (sy(r)%rank == 0 .and. (sy(r)%pointer .or. (sy(r)%alloc .and. sy(r)%ty == TY_DER))) then    ! the target
      k = n
      n = mk(N_PTR, sy(r)%ty, sy(r)%kd)
      nd(n)%a = k
      nd(n)%clen = sy(r)%clen
      nd(n)%call = .true.
      return
    end if
    if (.not. pr(sy(s)%proc)%elemental) return
    last = 0
    a = first
    do while (a /= 0)
      if (nd(a)%rank > 0) then
        if (last /= 0) k = common_rank(last, a)
        last = a
        nd(n)%rank = nd(a)%rank
      end if
      a = nd(a)%next
    end do
  end function call_node

  ! function reference by a generic name, which may also be a type or an intrinsic function
  recursive integer function generic_reference(s, name) result(n)
    integer, intent(in) :: s
    character(len=*), intent(in) :: name
    integer :: args(MAXARG), na, q, first, start, k, t
    character(len=NAMELEN) :: kws(MAXARG), nm
    nm = name                              ! copies: the tables may move
    t = s
    if (.not. is_op('(')) call fail("function '" // trim(nm) // "' needs an argument list")
    start = ip
    call parse_args(args, kws, na)
    if (s == library_symbol(nm)) then
      if (na > 0 .and. any(nm == [character(len=11) :: 'this_image', 'image_index', 'lcobound', 'ucobound'])) then
        n = image_inquiry(nm, args, kws, na)
        return
      end if
      select case (nm)
      case ('iall', 'iany', 'iparity', 'parity'); k = 2
      case ('cshift', 'reduce');                  k = 3
      case ('eoshift');                           k = 4
      case default;                               k = MAXARG + 1
      end select
      if (k <= na) then
        if (kws(k) == ' ' .and. nd(args(k))%ty == TY_INT .and. nd(args(k))%rank == 0) call dim_missing(nm)
      end if
      if (nm == 'iall' .or. nm == 'iany' .or. nm == 'iparity' .or. nm == 'reduce') then
        do k = merge(3, 2, nm == 'reduce'), na
          if (kws(k) == ' ' .and. nd(args(k))%ty == TY_LOG) call mask_missing(nm)
        end do
      end if
    end if
    q = resolve(nm, args, kws, na)
    if (q == 0 .and. (nm == 'cshift' .or. nm == 'eoshift')) then             ! the library has one kind for the shift
      do k = 1, na
        if ((k == 2 .and. kws(k) == ' ') .or. kws(k) == 'shift') then
          if (nd(args(k))%ty == TY_INT) args(k) = convert(args(k), TY_INT, merge(8, 4, x64))
        end if
      end do
      q = resolve(nm, args, kws, na)
    end if
    if (q /= 0) then
      if (pr(sy(q)%proc)%result == 0) call fail("'" // trim(nm) // "' is a subroutine; use call")
      call bind_args(sy(q)%proc, args, kws, na, first)
      n = 0
      if (nlibrary > 0) n = fold_library(q, first)
      if (n == 0) n = call_node(q, first)
      return
    end if
    if (sy(t)%cls == C_TYPE) then
      ip = start
      k = constructed_type((sy(t)%kd))
      n = structure_constructor(k)
      return
    end if
    do k = 1, size(iname)
      if (iname(k) /= nm) cycle
      ip = start + 1
      n = intrinsic_ref(k)
      return
    end do
    ip = start
    n = derived_ref(nm)
    if (n /= 0) return
    call fail("no specific function of '" // trim(nm) // "' fits " // type_list(args, na))
    n = 0
  end function generic_reference

  ! value of an intrinsic procedure of the library for constant arguments, or 0
  integer function fold_library(s, first) result(n)
    use fold_inverse, only: asinh8, acosh8, atanh8
    use fold_erf, only: erf8, erfc8, erfc_scaled8
    use fold_degrees
    use fold_gamma, only: gamma8, log_gamma8
    use fold_bessel
    use fold_bits
    use fold_model
    integer, intent(in) :: s, first
    integer :: a, k, i(3)
    integer(i8) :: l(3)
    real(dp) :: x, y
    real(4) :: x4
    character(len=NAMELEN) :: nm
    n = 0
    do k = 1, nlibrary
      if (sy(s)%scope == lib_scope(k)) exit
    end do
    if (k > nlibrary) return
    l = 0
    if (sy(pr(sy(s)%proc)%result)%rank > 0) return
    a = first
    k = 0
    do while (a /= 0)
      if (k == 3 .or. nd(a)%rank > 0) return
      if (nd(a)%op == N_ABSENT) exit
      if (.not. is_const(a) .or. nd(a)%ty == TY_LOG .or. nd(a)%ty == TY_CPX) return
      k = k + 1
      l(k) = nd(a)%lval
      a = nd(a)%next
    end do
    i = int(iand(l, 4294967295_i8) - ishft(iand(l, 2147483648_i8), 1))
    x = nd(first)%rval
    x4 = real(x, kind=4)
    nm = sy(s)%name
    y = 0
    select case (nm(:len_trim(nm)-1))
    case ('asinh');     y = asinh8(x)
    case ('acosh');     y = acosh8(x)
    case ('atanh');     y = atanh8(x)
    case ('erf');       y = erf8(x)
    case ('erfc');      y = erfc8(x)
    case ('erfc_scaled'); y = erfc_scaled8(x)
    case ('sind'); y = sind8(x)
    case ('cosd'); y = cosd8(x)
    case ('tand'); y = tand8(x)
    case ('asind'); y = asind8(x)
    case ('acosd'); y = acosd8(x)
    case ('atand'); y = atand8(x)
    case ('atan2d'); y = atan2d8(x, nd(nd(first)%next)%rval)
    case ('sinpi'); y = sinpi8(x)
    case ('cospi'); y = cospi8(x)
    case ('tanpi'); y = tanpi8(x)
    case ('asinpi'); y = asinpi8(x)
    case ('acospi'); y = acospi8(x)
    case ('atanpi'); y = atanpi8(x)
    case ('atan2pi'); y = atan2pi8(x, nd(nd(first)%next)%rval)
    case ('gamma');     y = gamma8(x)
    case ('log_gamma'); y = log_gamma8(x)
    case ('bessel_j0_'); y = bessel_j0_2(x)
    case ('bessel_j1_'); y = bessel_j1_2(x)
    case ('bessel_y0_'); y = bessel_y0_2(x)
    case ('bessel_y1_'); y = bessel_y1_2(x)
    case ('bessel_jn_'); if (k == 2) y = bessel_jn_2(i(1), nd(nd(first)%next)%rval)
    case ('bessel_yn_'); if (k == 2) y = bessel_yn_2(i(1), nd(nd(first)%next)%rval)
    case default
      select case (nm)
      case ('leadz1');  n = mk_int(leadz(i(1)))
      case ('leadz2');  n = mk_int(leadz(l(1)))
      case ('trailz1'); n = mk_int(trailz(i(1)))
      case ('trailz2'); n = mk_int(trailz(l(1)))
      case ('popcnt1'); n = mk_int(popcnt(i(1)))
      case ('popcnt2'); n = mk_int(popcnt(l(1)))
      case ('poppar1'); n = mk_int(poppar(i(1)))
      case ('poppar2'); n = mk_int(poppar(l(1)))
      case ('shifta1'); n = mk_int(shifta(i(1), i(2)))
      case ('shifta2'); n = mk_long(shifta(l(1), i(2)))
      case ('ishftc1'); n = mk_int(ishftc(i(1), i(2), merge(i(3), 32, k == 3)))
      case ('ishftc2'); n = mk_long(ishftc(l(1), i(2), merge(i(3), 64, k == 3)))
      case ('dshiftl1'); n = mk_int(dshiftl(i(1), i(2), i(3)))
      case ('dshiftl2'); n = mk_long(dshiftl(l(1), l(2), i(3)))
      case ('dshiftr1'); n = mk_int(dshiftr(i(1), i(2), i(3)))
      case ('dshiftr2'); n = mk_long(dshiftr(l(1), l(2), i(3)))
      case ('exponent1', 'exponent2'); n = mk_int(exponent(x))
      case ('fraction1', 'fraction2'); y = fraction(x)
      case ('scale1');  y = scale(x4, i(2))
      case ('scale2');  y = scale(x, i(2))
      case ('set_exponent1'); y = set_exponent(x4, i(2))
      case ('set_exponent2'); y = set_exponent(x, i(2))
      case ('spacing1'); y = spacing(x4)
      case ('spacing2'); y = spacing(x)
      case ('rrspacing1'); y = rrspacing(x4)
      case ('rrspacing2'); y = rrspacing(x)
      case ('nearest11', 'nearest12', 'nearest21', 'nearest22')
        y = nd(nd(first)%next)%rval
        if (nd(first)%kd == 4) then
          y = nearest(x4, y)
        else
          y = nearest(x, y)
        end if
      case default
        return
      end select
      if (n /= 0) return
    end select
    if (.not. abs(y) <= huge(y)) call fail("the value of '" // nm(:len_trim(nm)-1) // "' is not a finite number")
    n = mk_real(y, sy(pr(sy(s)%proc)%result)%kd)
  end function fold_library

  function type_list(args, na) result(r)   ! (real(8), integer array)
    integer, intent(in) :: args(MAXARG), na
    character(len=:), allocatable :: r
    integer :: k
    r = '('
    do k = 1, na
      if (k > 1) r = r // ', '
      if (nd(args(k))%op == N_PROC) then
        r = r // 'procedure'
        cycle
      end if
      r = r // trim(tyname(nd(args(k))%ty, nd(args(k))%kd))
      if (nd(args(k))%rank > 0) r = r // ' array of rank ' // achar(48 + nd(args(k))%rank)
    end do
    r = r // ')'
  end function type_list

  ! the specific procedure of generic interface name for these arguments, or 0. The scopes are
  ! searched from the inside out; within a scope elemental procedures come second
  integer function resolve(name, args, kws, na) result(best)
    character(len=*), intent(in) :: name
    integer, intent(in) :: args(MAXARG), na
    character(len=NAMELEN), intent(in) :: kws(MAXARG)
    integer :: s, i, q
    best = 0
    s = curscope
    do while (s /= 0)
      q = find_in(name, s)
      if (q /= 0) then
        if (generic_of(q) == 0) return     ! hides the interfaces of the host
        call try(generic_of(q))
      end if
      do i = 1, nuse
        if (us(i)%scope /= s) cycle
        if (us(i)%name /= name) cycle
        if (generic_of(us(i)%sym) /= 0) call try(generic_of(us(i)%sym))
      end do
      if (best /= 0) return
      if (.not. passes_import(name, s)) exit
      s = sc(s)%parent
    end do
    q = library_symbol(name)
    if (q /= 0) call try(generic_of(q))
  contains
    subroutine try(g)
      integer, intent(in) :: g
      integer :: k, f, p
      do k = 1, nge
        if (ge(k)%gen /= g) cycle
        call find_specific(k)
        if (ge(k)%sym == best) cycle
        p = sy(ge(k)%sym)%proc
        f = fits(p, args, kws, na)
        if (f == 0) cycle
        if (best /= 0) then
          if (pr(p)%elemental .and. .not. pr(sy(best)%proc)%elemental) cycle
          if (pr(p)%elemental .eqv. pr(sy(best)%proc)%elemental) &
            call fail("'" // trim(name) // "' is ambiguous: both '" // trim(pr(p)%name) // "' and '" // &
                      trim(pr(sy(best)%proc)%name) // "' fit")
        end if
        best = ge(k)%sym
      end do
    end subroutine try
  end function resolve

  subroutine find_specific(k)              ! the symbol for entry k of ge
    integer, intent(in) :: k
    integer :: s
    if (ge(k)%sym /= 0) return
    s = search(ge(k)%name, ge(k)%scope, .false.)
    if (s /= 0) then
      if (sy(s)%cls /= C_PROC) s = 0
    end if
    if (s == 0) call fail_at(ge(k)%line, "'" // trim(ge(k)%name) // "' is not a procedure known here")
    ge(k)%sym = s
  end subroutine find_specific

  integer function fits(p, args, kws, na)  ! can procedure p be called with these arguments? 0 or 1
    integer, intent(in) :: p, args(MAXARG), na
    character(len=NAMELEN), intent(in) :: kws(MAXARG)
    logical :: given(MAXARG)
    integer :: k, i, d, a
    fits = 0
    given = .false.
    do k = 1, na
      i = k
      if (kws(k) /= ' ') then
        do i = 1, pr(p)%nargs
          if (sy(pr(p)%arg(i))%name == kws(k)) exit
        end do
      end if
      if (i > pr(p)%nargs) return
      if (given(i)) return
      given(i) = .true.
      d = pr(p)%arg(i)
      a = args(k)
      if ((sy(d)%cls == C_PROC) .neqv. (nd(a)%op == N_PROC)) return
      if (sy(d)%cls == C_PROC) cycle
      if (.not. accepts(d, nd(a)%ty, nd(a)%kd)) return
      if (sy(d)%poly .and. (sy(d)%alloc .or. (sy(d)%pointer .and. sy(d)%intent /= 1))) then
        if (.not. is_class(a) .or. nd(a)%kd /= sy(d)%kd) return
      end if
      if (nd(a)%rank /= sy(d)%rank .and. .not. (pr(p)%elemental .and. sy(d)%rank == 0)) return
      if (sy(d)%pointer) then
        if (.not. is_target(a)) return
        if (sy(d)%intent /= 1 .and. .not. is_pointer(a)) return
      end if
      if (sy(d)%alloc) then
        if (nd(a)%op /= N_VAR) return
        if (.not. grows(nd(a)%sym) .or. (sy(nd(a)%sym)%poly .neqv. sy(d)%poly)) return
      end if
    end do
    do i = 1, pr(p)%nargs
      if (.not. given(i) .and. .not. sy(pr(p)%arg(i))%optional) return
    end do
    fits = 1
  end function fits

  logical function extends(k, base)        ! is type k the type base or an extension of it?
    integer, intent(in) :: k, base
    integer :: t
    extends = base == ANY_TYPE
    if (extends) return
    t = k
    do while (t /= 0 .and. t /= base)
      t = td(t)%parent
    end do
    extends = t /= 0
  end function extends

  ! the procedure that all calls object%name(...) of the declared type base reach, or 0. The whole program
  ! is known, so there are no other extensions
  integer function only_version(base, name) result(p)
    integer, intent(in) :: base
    character(len=*), intent(in) :: name
    integer :: t, b, q
    p = 0
    if (base == ANY_TYPE) return
    do t = 1, ntype
      if (.not. extends(t, base) .or. td(t)%abstract) cycle
      b = member_of(t, name)
      if (b == 0) cycle
      q = sy(b)%proc
      if (q > 0) then
        if (pr(q)%impl > 0) q = pr(q)%impl
      end if
      if (q <= 0 .or. (p /= 0 .and. q /= p)) then
        p = 0
        return
      end if
      p = q
    end do
    if (p > 0) then
      if (pr(p)%abstract .or. pr(p)%separate) p = 0
    end if
  end function only_version

  ! only numbers and logicals, few: such objects can live in registers and are copied one by one
  recursive logical function only_scalars(t) result(r)
    integer, intent(in) :: t
    integer :: c, k
    r = .false.
    if (t == ANY_TYPE .or. td(t)%size > 64 .or. td(t)%has_alloc .or. td(t)%has_ptr) return
    c = td(t)%first
    k = 0
    do while (c /= 0)
      if (sy(c)%rank > 0 .or. sy(c)%pointer .or. sy(c)%alloc) return
      if (sy(c)%ty == TY_DER) then
        if (.not. only_scalars(sy(c)%kd)) return
      else if (sy(c)%ty /= TY_INT .and. sy(c)%ty /= TY_REAL .and. sy(c)%ty /= TY_LOG) then
        return
      end if
      k = k + 1
      c = sy(c)%nextcomp
    end do
    r = k > 0 .and. k <= 8
  end function only_scalars

  logical function is_class(n)             ! object whose type is only known at run time
    integer, intent(in) :: n
    is_class = .false.
    select case (nd(n)%op)
    case (N_VAR, N_ELEM, N_SECT)
      is_class = sy(nd(n)%sym)%poly
    case (N_PTR)
      is_class = sy(pr(sy(nd(nd(n)%a)%sym)%proc)%result)%poly
    case (N_CUR)                           ! c: frame word with the type
      is_class = nd(n)%c /= 0
    end select
  end function is_class

  logical function accepts(s, ty, kd)      ! can argument or pointer s stand for this type?
    integer, intent(in) :: s, ty, kd
    if (sy(s)%poly .and. sy(s)%kd == ANY_TYPE) then
      accepts = .true.
    else if (sy(s)%poly .and. ty == TY_DER) then
      accepts = extends(kd, sy(s)%kd)
    else
      accepts = same_type(ty, kd, sy(s)%ty, sy(s)%kd)
    end if
  end function accepts

  logical function two_words(s)            ! argument passed as address and length or type
    integer, intent(in) :: s
    two_words = sy(s)%ty == TY_CHR .or. (sy(s)%poly .and. .not. (sy(s)%alloc .or. sy(s)%pointer))
  end function two_words

  integer function member_of(t, name) result(c)   ! component or binding, also inherited
    integer, intent(in) :: t
    character(len=*), intent(in) :: name
    integer :: k
    c = 0
    k = t
    do while (k /= 0)
      if (td(k)%scope /= 0) c = find_in(name, td(k)%scope)
      if (c /= 0) return
      k = td(k)%parent
    end do
  end function member_of

  integer function type_of_member(t, c) result(k)  ! the type among t and its ancestors that has c
    integer, intent(in) :: t, c
    k = t
    do while (k /= 0)
      if (sy(c)%scope == td(k)%scope) return
      k = td(k)%parent
    end do
  end function type_of_member

  logical function same_type(ta, ka, tb, kb)
    integer, intent(in) :: ta, ka, tb, kb
    same_type = ta == tb
    if (numeric(ta) .or. ta == TY_DER) same_type = same_type .and. ka == kb
  end function same_type

  ! object of allocate, deallocate, nullify, =>: a parenthesis at the end belongs to the statement
  integer function object_ref() result(n)
    integer :: s, p
    s = lookup(tk_text(ip))
    if (tk_type(ip) /= T_NAME) call fail('name expected' // found())
    if (s == 0) call fail("'" // trim(tk_text(ip)) // "' is not declared")
    if (sy(s)%cls /= C_VAR .and. .not. (sy(s)%cls == C_PROC .and. sy(s)%pointer)) &
      call fail("'" // trim(tk_text(ip)) // "' is not a variable")
    ip = ip + 1
    n = whole_node(s)
    do
      if (is_op('(')) then
        p = match_paren(ip) + 1
        if (.not. (tk_type(p) == T_OP .and. tk_text(p) == '%')) exit
        n = subscripted(n)
      else if (accept('%')) then
        n = component(n)
      else
        exit
      end if
    end do
    if (nd(n)%op /= N_VAR) call fail('an allocatable variable or a pointer is expected here')
    s = nd(n)%sym
    if (.not. (sy(s)%alloc .or. sy(s)%pointer) .or. (sy(s)%co /= 0 .and. .not. sy(s)%coalloc)) &
      call fail("'" // trim(sy(s)%name) // "' is neither allocatable nor a pointer")
    if (sy(s)%sized .and. .not. in_creator()) &
      call fail("'" // trim(sy(s)%name) // "' is not allocatable; its shape is given by the length parameters")
  end function object_ref

  ! ---------------------------------------------------------------- components
  recursive integer function component(n) result(r)      ! ip is behind %
    integer, intent(in) :: n
    integer :: t, c
    character(len=NAMELEN) :: nm
    nm = get_name()
    if (nd(n)%ty == TY_CPX) then
      if (nm /= 're' .and. nm /= 'im') call fail("a complex number has only the parts %re and %im")
      r = mk_part(n, merge(0, 1, nm == 're'))
      return
    end if
    if (nd(n)%ty /= TY_DER) call fail('% needs an object of derived type')
    r = n
    t = nd(n)%kd
    do
      c = 0
      if (td(t)%scope /= 0) c = find_in(nm, td(t)%scope)
      if (c /= 0) exit
      if (td(t)%pscope /= 0) then          ! object%parameter
        c = find_in(nm, td(t)%pscope)
        if (c /= 0) then
          if (sy(c)%cls /= C_PARAM) c = 0
        end if
        if (c /= 0) then
          r = mk_integer(sy(c)%lval, sy(c)%kd)
          return
        end if
      end if
      if (td(t)%parent == 0 .and. member_of(nd(n)%kd, '(' // nm) /= 0) &
        call fail("the procedure bound as '" // trim(nm) // "' has an argument of another kind than type(" // &
                  trim(td(nd(n)%kd)%name) // ')')
      if (td(t)%parent == 0) &
        call fail("'" // trim(nm) // "' is not a component of type(" // trim(td(nd(n)%kd)%name) // ')')
      r = comp_of(r, td(t)%parentcomp)     ! inherited
      t = td(t)%parent
    end do
    if (sy(c)%cls /= C_COMP) call fail("the type-bound procedure '" // trim(nm) // "' can only be called")
    if (sy(c)%lenpar) then
      r = comp_of(r, c)
      if (in_creator()) return
      c = r
      r = mk(N_PAREN, nd(c)%ty, nd(c)%kd)  ! a value, no variable
      nd(r)%a = c
      nd(r)%rank = nd(c)%rank
      nd(r)%call = nd(c)%call
      return
    end if
    call check_member_access(t, c)
    r = comp_of(r, c)
    if (sy(c)%ty == TY_DER .and. .not. sy(c)%poly .and. .not. is_op('%')) then
      if (td(sy(c)%kd)%abstract .and. .not. in_creator()) &
        call fail("the part '" // trim(nm) // "' has an abstract type and is no object by itself")
    end if
  end function component

  logical function in_creator()            ! is this a procedure made by the compiler?
    in_creator = .false.
    if (curscope == 0) return
    if (sc(owner(curscope))%kind == SC_PROC) in_creator = pr(sc(owner(curscope))%proc)%creator
  end function in_creator

  ! the length parameters of the object n: a list of nodes
  integer function lens_of(n) result(first)
    integer, intent(in) :: n
    integer :: k, c, i, q, t, last, f
    character(len=NAMELEN) :: nm
    first = 0
    last = 0
    f = td(nd(n)%kd)%family
    if (f == 0) return
    do i = 1, td(f)%nparam
      if (.not. td(f)%islen(i)) cycle
      nm = td(f)%pname(i)
      k = n
      t = nd(n)%kd
      do
        c = find_in(nm, td(t)%scope)
        if (c /= 0) exit
        k = comp_of(k, td(t)%parentcomp)
        t = td(t)%parent
      end do
      q = comp_of(k, c)
      if (last == 0) first = q
      if (last /= 0) nd(last)%next = q
      last = q
    end do
  end function lens_of

  subroutine check_member_access(t, c)
    integer, intent(in) :: t, c
    if (sy(c)%access == 1 .or. inside(td(t)%home)) return
    if (sy(c)%access == 2 .or. (td(t)%private .and. sy(c)%cls == C_COMP)) &
      call fail("'" // trim(sy(c)%name) // "' is private in type(" // trim(td(t)%name) // ')')
  end subroutine check_member_access

  logical function at_binding(n)           ! ip is behind %: does a type-bound procedure follow?
    integer, intent(in) :: n
    integer :: c
    at_binding = .false.
    if (nd(n)%ty /= TY_DER .or. tk_type(ip) /= T_NAME) return
    c = member_of(nd(n)%kd, tk_text(ip))
    if (c /= 0) at_binding = sy(c)%cls == C_BIND .or. sy(c)%cls == C_GENERIC
  end function at_binding

  ! ---------------------------------------------------------------- type-bound procedures
  integer function pass_index(b, p)        ! position of the object among the arguments of p, 0 = nopass
    integer, intent(in) :: b, p
    pass_index = 0
    if (sy(b)%nopass) return
    if (sy(b)%passtok == 0) then
      pass_index = min(1, pr(p)%nargs)
    else
      do pass_index = pr(p)%nargs, 1, -1
        if (sy(pr(p)%arg(pass_index))%name == tk_text(sy(b)%passtok)) exit
      end do
    end if
  end function pass_index

  ! argument list with the object obj at position k
  subroutine insert_object(obj, k, p, args, kws, na, a2, k2, n2)
    integer, intent(in) :: obj, k, p, args(MAXARG), na
    character(len=NAMELEN), intent(in) :: kws(MAXARG)
    integer, intent(out) :: a2(MAXARG), n2
    character(len=NAMELEN), intent(out) :: k2(MAXARG)
    integer :: i, plain
    a2 = 0
    k2 = ' '
    n2 = na
    a2(1:na) = args(1:na)
    k2(1:na) = kws(1:na)
    if (k == 0) return
    if (na == MAXARG) call fail('too many arguments')
    n2 = na + 1
    plain = 0
    do i = 1, na
      if (kws(i) == ' ') plain = i
    end do
    if (plain < k - 1) then
      a2(n2) = obj
      k2(n2) = sy(pr(p)%arg(k))%name
    else
      do i = na, k, -1
        a2(i+1) = args(i)
        k2(i+1) = kws(i)
      end do
      a2(k) = obj
      k2(k) = ' '
    end if
  end subroutine insert_object

  ! a symbol for calling binding b of the object obj
  integer function bound_symbol(b, obj) result(s)
    integer, intent(in) :: b, obj
    call more_symbols()
    nsym = nsym + 1
    s = nsym
    sy(s)%name = sy(b)%name
    sy(s)%scope = curscope
    sy(s)%cls = C_PROC
    sy(s)%proc = sy(b)%proc
    if (sy(b)%proc <= 0) call fail("internal error: binding '" // trim(sy(b)%name) // "' is not resolved")
    if (is_class(obj) .and. .not. sy(b)%fixed) then
      sy(s)%vslot = sy(b)%vslot            ! the type decides at run time
      sy(s)%vpass = pass_index(b, sy(b)%proc)
      sy(s)%selector = obj
    else if (sy(b)%isdeferred) then
      call fail("the binding '" // trim(sy(b)%name) // "' is deferred and cannot be called for this object")
    end if
  end function bound_symbol

  ! call or function reference object%name(...); ip is at the name. s: procedure, first: arguments
  recursive subroutine bound_reference(obj, s, first)
    integer, intent(in) :: obj
    integer, intent(out) :: s, first
    integer :: args(MAXARG), a2(MAXARG), na, n2, b, t, p
    character(len=NAMELEN) :: kws(MAXARG), k2(MAXARG), nm
    nm = get_name()
    na = 0
    args = 0
    kws = ' '
    if (is_op('(')) call parse_args(args, kws, na)
    t = nd(obj)%kd
    b = member_of(t, nm)
    call check_member_access(type_of_member(t, b), b)
    if (sy(b)%cls == C_GENERIC) then
      b = specific_binding(obj, nm, args, kws, na)
      if (b == 0) call fail("no specific procedure of '" // trim(nm) // "' fits " // type_list(args, na))
    end if
    p = sy(b)%proc
    if (nd(obj)%rank > 0 .and. sy(b)%nopass) call fail('a scalar object is needed here')
    call insert_object(obj, pass_index(b, p), p, args, kws, na, a2, k2, n2)
    call bind_args(p, a2, k2, n2, first)
    s = bound_symbol(b, obj)
  end subroutine bound_reference

  integer function specific_binding(obj, name, args, kws, na) result(best)
    integer, intent(in) :: obj, args(MAXARG), na
    character(len=*), intent(in) :: name
    character(len=NAMELEN), intent(in) :: kws(MAXARG)
    integer :: k, b, p, a2(MAXARG), n2
    character(len=NAMELEN) :: k2(MAXARG)
    best = 0
    do k = 1, nbound
      if (gb_name(k) /= name) cycle
      if (.not. extends(nd(obj)%kd, gb_type(k))) cycle
      b = member_of(nd(obj)%kd, tk_text(gb_tok(k)))
      if (b == best) cycle
      p = sy(b)%proc
      call insert_object(obj, pass_index(b, p), p, args, kws, na, a2, k2, n2)
      if (fits(p, a2, k2, n2) == 0) cycle
      if (best /= 0) then
        if (pr(p)%elemental) cycle
      end if
      best = b
    end do
  end function specific_binding

  ! operator or assignment bound to the type of one of the operands: s = 0 if there is none
  subroutine bound_operator(name, args, na, s)
    character(len=*), intent(in) :: name
    integer, intent(in) :: args(MAXARG), na
    integer, intent(out) :: s
    integer :: k, i, b, p
    character(len=NAMELEN) :: kws(MAXARG)
    s = 0
    if (nbound == 0) return
    kws = ' '
    do i = 1, na
      if (nd(args(i))%ty /= TY_DER) cycle
      do k = 1, nbound
        if (gb_name(k) /= name) cycle
        if (.not. extends(nd(args(i))%kd, gb_type(k))) cycle
        b = member_of(nd(args(i))%kd, tk_text(gb_tok(k)))
        p = sy(b)%proc
        if (pass_index(b, p) /= i) cycle
        if (fits(p, args, kws, na) == 0) cycle
        s = bound_symbol(b, args(i))
        return
      end do
    end do
  end subroutine bound_operator

  ! reference to component c of the object n
  recursive integer function comp_of(n, c) result(r)
    integer, intent(in) :: n, c
    integer :: s
    logical :: simple
    if (nd(n)%rank > 0 .and. sy(c)%sized) call fail("the size of '" // trim(sy(c)%name) // &
      "' depends on length parameters; use a loop for the array of objects")
    if (nd(n)%rank > 0 .and. sy(c)%rank > 0) &
      call fail("'" // trim(sy(c)%name) // "' is an array component of an array; use a loop")
    simple = nd(n)%op == N_VAR .and. nd(n)%rank == 0 .and. nd(n)%bind == 0
    if (simple) simple = .not. (sy(nd(n)%sym)%alloc .or. sy(nd(n)%sym)%pointer)
    if (nd(n)%rank > 0 .and. (sy(c)%alloc .or. sy(c)%pointer)) &
      call fail("'" // trim(sy(c)%name) // "' is an allocatable or pointer component of an array; use a loop")
    if (simple) then
      s = clone_component(nd(n)%sym, c)
      if (sy(s)%cls == C_PARAM .and. sy(s)%rank == 0 .and. sy(s)%ty /= TY_DER) then
        r = constant_at(s, 0)
      else
        r = whole_node(s)
      end if
    else if (sy(c)%rank == 0 .and. .not. (sy(c)%alloc .or. sy(c)%pointer)) then    ! same place, other offset
      r = mk(N_COMP, sy(c)%ty, sy(c)%kd)
      nd(r)%a = n
      nd(r)%ival = sy(c)%addr
      nd(r)%clen = sy(c)%clen
      nd(r)%sym = nd(n)%sym
      nd(r)%rank = nd(n)%rank
      nd(r)%call = nd(n)%call
    else                                   ! array or allocatable inside an array element
      call more_symbols()
      nsym = nsym + 1
      s = nsym
      sy(s) = sy(c)
      sy(s)%cls = C_VAR
      sy(s)%scope = curscope
      sy(s)%store = S_BASED
      sy(s)%isclone = .true.
      sy(s)%comp = c
      sy(s)%root = root_of(nd(n)%sym)
      r = whole_node(s)
      nd(r)%bind = n
      nd(r)%call = nd(n)%call
    end if
  end function comp_of

  integer function clone_component(p, c)   ! component c of the scalar variable p
    integer, intent(in) :: p, c
    integer :: s
    s = sy(p)%firstclone
    do while (s /= 0)
      if (sy(s)%comp == c) exit
      s = sy(s)%nextclone
    end do
    if (s == 0) then
      call more_symbols()
      nsym = nsym + 1
      s = nsym
      sy(s) = sy(c)
      sy(s)%name = trim(sy(p)%name) // '%' // sy(c)%name
      sy(s)%cls = sy(p)%cls
      sy(s)%scope = sy(p)%scope
      sy(s)%intent = sy(p)%intent
      sy(s)%protected = sy(p)%protected
      sy(s)%isclone = .true.
      sy(s)%comp = c
      sy(s)%root = root_of(p)
      sy(s)%parent = p
      call place_clone(s)
      sy(s)%nextclone = sy(p)%firstclone
      sy(p)%firstclone = s
    end if
    clone_component = s
  end function clone_component

  subroutine place_clone(s)                ! where the component s of sy(s)%parent is
    integer, intent(in) :: s
    integer :: p, c
    p = sy(s)%parent
    c = sy(s)%comp
    sy(s)%store = sy(p)%store
    sy(s)%bslot = sy(p)%bslot
    sy(s)%addr = sy(p)%addr + sy(c)%addr
    if (sy(p)%store == S_DUMMY) then
      sy(s)%store = S_BASED
      sy(s)%bslot = sy(p)%addr
      sy(s)%addr = sy(c)%addr
    end if
  end subroutine place_clone

  integer function root_of(s)
    integer, intent(in) :: s
    root_of = s
    if (s == 0) return
    if (sy(s)%root /= 0) root_of = sy(s)%root
  end function root_of

  ! type(values, name=value, ...); ip is behind the type name. Inherited components come first
  recursive integer function structure_constructor(t) result(n)
    integer, intent(in) :: t
    integer :: c, v, last, k, first, home
    logical :: keyword
    integer :: lens
    character(len=NAMELEN) :: nm
    lens = ts_lens
    if (.not. td(t)%complete) call fail('the type is not completely defined yet')
    if (td(t)%abstract) call fail('there are no objects of the abstract type(' // trim(td(t)%name) // ')')
    if (.not. is_op('(')) call fail("'(' expected" // found())
    ip = ip + 1
    first = 0
    last = 0
    c = next_component(t, 0)
    keyword = .false.
    if (.not. accept(')')) then
      do
        if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=') then
          nm = get_name()
          ip = ip + 1
          keyword = .true.
          c = member_of(t, nm)
          if (c /= 0) then
            if (sy(c)%cls /= C_COMP .or. sy(c)%lenpar) c = 0
          end if
          if (c == 0) call fail("'" // trim(nm) // "' is not a component of type(" // trim(td(t)%name) // ')')
        else if (keyword) then
          call fail('values without a name must come first')
        end if
        if (c == 0) call fail('too many values for type(' // trim(td(t)%name) // ')')
        home = type_of_member(t, c)
        call check_member_access(home, c)
        v = first
        do while (v /= 0)
          if (nd(v)%sym == c) call fail("component '" // trim(sy(c)%name) // "' has two values")
          v = nd(v)%next
        end do
        if (sy(c)%pointer .and. sy(c)%proc /= 0) then
          v = procedure_target()
          call check_procedure_target(c, v)
        else if (sy(c)%pointer) then
          v = target_expr()
          call check_target(c, v)
        else if (grows(c) .and. at_null()) then         ! as if it were not mentioned
          ip = ip + 3
          if (.not. keyword) c = next_component(t, c)
          if (accept(')')) exit
          call expect(',')
          cycle
        else
          v = expr()
          v = component_value(c, v)
        end if
        k = mk(N_ITEM, TY_NONE, 4)
        nd(k)%sym = c
        nd(k)%a = v
        if (last == 0) then
          first = k
        else
          nd(last)%next = k
        end if
        last = k
        if (.not. keyword) c = next_component(t, c)
        if (accept(')')) exit
        call expect(',')
      end do
    end if
    n = finish_object(t, first, lens)
  end function structure_constructor

  ! the components in the order of a constructor: those of the oldest type first
  recursive integer function next_component(t, c) result(r)
    integer, intent(in) :: t, c
    integer :: k, up
    if (c == 0) then
      k = t
      do while (td(k)%parent /= 0)
        k = td(k)%parent
      end do
      r = td(k)%first
    else
      k = type_of_member(t, c)
      r = sy(c)%nextcomp
    end if
    do while (r == 0 .and. k /= t)         ! go on with the type that extends type k
      up = t
      do while (td(up)%parent /= k)
        up = td(up)%parent
      end do
      k = up
      r = sy(td(k)%parentcomp)%nextcomp
    end do
    if (r == 0) return
    if (sy(r)%lenpar) r = next_component(t, r)
  end function next_component

  ! list: values (N_ITEM) of components of t and its ancestors; the latter become an object
  ! lens: the length parameters
  recursive integer function finish_object(t, list, lens) result(n)
    integer, intent(in) :: t, list, lens
    integer :: i, k, c, own, up, last_own, last_up, v
    logical :: constant, given
    n = mk(N_STRUCT, TY_DER, t)
    own = 0
    up = 0
    last_own = 0
    last_up = 0
    given = .false.
    i = list
    do while (i /= 0)
      k = nd(i)%next
      nd(i)%next = 0
      if (sy(nd(i)%sym)%scope == td(t)%scope) then
        if (last_own == 0) own = i
        if (last_own /= 0) nd(last_own)%next = i
        last_own = i
        if (nd(i)%sym == td(t)%parentcomp) given = .true.
      else
        if (last_up == 0) up = i
        if (last_up /= 0) nd(last_up)%next = i
        last_up = i
      end if
      i = k
    end do
    if (td(t)%parent /= 0) then
      if (given .and. up /= 0) call fail('inherited components have two values')
      if (.not. given) then
        k = mk(N_ITEM, TY_NONE, 4)
        nd(k)%sym = td(t)%parentcomp
        v = finish_object(td(t)%parent, up, lens)
        nd(k)%a = v
        nd(k)%next = own
        own = k
      end if
    end if
    nd(n)%a = own
    nd(n)%b = lens
    constant = .not. td(t)%creates
    i = own
    do while (i /= 0)
      constant = constant .and. is_constant(nd(i)%a)
      i = nd(i)%next
    end do
    c = td(t)%first
    do while (c /= 0)                      ! everything else needs a default value
      i = own
      do while (i /= 0)
        if (nd(i)%sym == c) exit
        i = nd(i)%next
      end do
      if (i == 0 .and. sy(c)%initial == 0 .and. .not. (grows(c) .or. sy(c)%pointer .or. sy(c)%lenpar .or. sy(c)%preset)) then
        v = 0
        if (sy(c)%ty == TY_DER) then
          if (td(sy(c)%kd)%has_init .or. td(sy(c)%kd)%has_alloc) v = 1
        end if
        if (v == 0) call fail("component '" // trim(sy(c)%name) // "' has no value")
      end if
      c = sy(c)%nextcomp
    end do
    nd(n)%ival = 0
    if (constant) nd(n)%ival = 1
    nd(n)%call = .true.
  end function finish_object

  ! constant array of rank 1 that is short enough to be converted at compile time
  logical function constant_list(n)
    integer, intent(in) :: n
    constant_list = .false.
    if (nd(n)%op /= N_VAR .or. nd(n)%rank /= 1 .or. nd(n)%bind /= 0) return
    constant_list = sy(nd(n)%sym)%cls == C_PARAM .and. numeric(nd(n)%ty) .and. sy(nd(n)%sym)%ext(1) <= 500
  end function constant_list

  integer function converted_list(n, ty, kd) result(r)
    integer, intent(in) :: n, ty, kd
    integer :: first, last, e, i, s
    r = n
    s = nd(n)%sym
    if ((nd(n)%ty == ty .and. nd(n)%kd == kd) .or. .not. numeric(ty) .or. sy(s)%ext(1) < 1) return
    last = 0
    first = 0
    do i = 0, sy(s)%ext(1) - 1
      e = convert(constant_at(s, i), ty, kd)
      if (last == 0) first = e
      if (last /= 0) nd(last)%next = e
      last = e
    end do
    r = mk_arrc(first, sy(s)%ext(1), ty, kd, 0)
  end function converted_list

  integer function component_value(c, v0)  ! checks and converts a value for component c
    integer, intent(in) :: c, v0
    integer :: v, d, e
    v = v0
    if (sy(c)%poly) then
      if (.not. accepts(c, nd(v)%ty, nd(v)%kd) .or. nd(v)%rank > 0) &
        call fail("component '" // trim(sy(c)%name) // "' needs a scalar value of " // trim(declared_type(c)))
      component_value = v
      return
    end if
    if (sy(c)%ty == TY_CHR .or. nd(v)%ty == TY_CHR) then
      if (sy(c)%ty /= nd(v)%ty) call fail("wrong type for component '" // trim(sy(c)%name) // "'")
    else
      if (constant_list(v)) then
        v = converted_list(v, sy(c)%ty, sy(c)%kd)
      else
        v = convert(v, sy(c)%ty, sy(c)%kd)
      end if
    end if
    if (nd(v)%rank /= sy(c)%rank .and. (nd(v)%rank /= 0 .or. grows(c))) &
      call fail("wrong rank for component '" // trim(sy(c)%name) // "'")
    if (nd(v)%rank > 0 .and. .not. sy(c)%alloc) then
      do d = 1, sy(c)%rank
        e = const_ext(v, d)
        if (e >= 0 .and. e /= sy(c)%ext(d)) call fail('array shapes differ')
      end do
    end if
    component_value = v
  end function component_value

  ! constant, including constant objects of derived type and constant arrays
  integer function folded(n)               ! the value of the tree n, if it is a constant expression
    integer, intent(in) :: n
    folded = n
    if (n /= 0) folded = folding(n)
  end function folded

  ! element number e (from 0) of a constant array, which may have a derived type
  integer function value_at(s, e) result(n)
    integer, intent(in) :: s, e
    integer :: m
    if (sy(s)%ty /= TY_DER) then
      n = constant_at(s, e)
      return
    end if
    call more_symbols()
    nsym = nsym + 1
    m = nsym
    sy(m)%name = '(constant)'
    sy(m)%scope = curscope
    sy(m)%cls = C_PARAM
    sy(m)%ty = TY_DER
    sy(m)%kd = sy(s)%kd
    sy(m)%store = S_DATA
    sy(m)%addr = sy(s)%addr + e * type_size(TY_DER, sy(s)%kd, 0)
    n = mk(N_VAR, TY_DER, sy(s)%kd)
    nd(n)%sym = m
  end function value_at

  ! is this "name ::" or "name(parameters) ::" with the name of a type? Then ip goes behind it, and t is the type
  recursive logical function derived_prefix(t)
    integer, intent(out) :: t
    integer :: k, s
    t = 0
    derived_prefix = .false.
    if (tk_type(ip) /= T_NAME) return
    k = ip + 1
    if (tk_type(k) == T_OP .and. tk_text(k) == '(') k = match_paren(k) + 1
    if (.not. (tk_type(k) == T_OP .and. tk_text(k) == '::')) return
    derived_prefix = .true.
    s = lookup(tk_text(ip))
    if (s == 0) call fail("type '" // trim(tk_text(ip)) // "' is not defined")
    if (sy(s)%cls /= C_TYPE) call fail("'" // trim(tk_text(ip)) // "' is not a type")
    ip = ip + 1
    t = with_parameters((sy(s)%kd))
    call expect('::')
    if (td(t)%abstract) call fail("there are no objects of the abstract type '" // trim(td(t)%name) // "'")
  end function derived_prefix

  ! ---------------------------------------------------------------- types with parameters
  ! type t0, whose name is in front of ip, with the parameters that may follow; ts_lens: the length parameters
  recursive integer function with_parameters(t0) result(t)
    integer, intent(in) :: t0
    integer :: values(MAXPARAM), nodes(MAXPARAM)
    logical :: given(MAXPARAM)
    integer :: lens
    t = t0
    ts_lens = 0
    if (td(t0)%nparam == 0) then
      if (is_op('(')) call fail("type '" // trim(td(t0)%name) // "' has no parameters")
      return
    end if
    values = td(t0)%pval
    given = td(t0)%pgiven
    if (is_op('(')) then
      call parameter_values(t0, values, given, .false., nodes)
    else
      call default_lengths(t0)
    end if
    lens = ts_lens
    t = instance(t0, values, given)
    ts_lens = lens
  end function with_parameters

  subroutine default_lengths(t0)           ! nothing is given: ts_lens gets the default values
    integer, intent(in) :: t0
    integer :: nodes(MAXPARAM)
    nodes = 0
    pv_from = 0
    call list_lengths(t0, nodes)
  end subroutine default_lengths

  subroutine list_lengths(t0, nodes)       ! ts_lens: those in nodes, or the default value
    integer, intent(in) :: t0, nodes(MAXPARAM)
    integer :: k, n, last
    ts_lens = 0
    last = 0
    do k = 1, td(t0)%nparam
      if (.not. td(t0)%islen(k)) cycle
      n = nodes(k)
      if (n == 0) n = mk_integer(int(td(t0)%pval(k), kind=i8), td(t0)%pkd(k))
      if (last == 0) ts_lens = n
      if (last /= 0) nd(last)%next = n
      last = n
    end do
  end subroutine list_lengths

  ! ( value, name = value ...). lists: a value may be an array; its node is returned as nodes(number of the parameter)
  recursive subroutine parameter_values(t0, values, given, lists, nodes)
    integer, intent(in) :: t0
    integer, intent(inout) :: values(MAXPARAM)
    logical, intent(inout) :: given(MAXPARAM)
    logical, intent(in) :: lists
    integer, intent(out) :: nodes(*)
    integer :: k, place, n, from(MAXPARAM), to(MAXPARAM), lengths(MAXPARAM)
    logical :: words, seen(MAXPARAM)
    from = 0
    to = 0
    lengths = 0
    if (lists) nodes(1:MAXPARAM) = 0
    words = .false.
    seen = .false.
    place = 0
    call expect('(')
    do
      if (is_op(')')) call fail('the value of a type parameter expected' // found())
      place = place + 1
      k = place
      if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=') then
        do k = 1, td(t0)%nparam
          if (td(t0)%pname(k) == tk_text(ip)) exit
        end do
        if (k > td(t0)%nparam) call fail("type '" // trim(td(t0)%name) // "' has no parameter '" // trim(tk_text(ip)) // "'")
        ip = ip + 2
        words = .true.
      else if (words) then
        call fail('values without a name must come first')
      end if
      if (k > td(t0)%nparam) call fail("too many parameters for type '" // trim(td(t0)%name) // "'")
      if (seen(k)) call fail("the parameter '" // trim(td(t0)%pname(k)) // "' has two values")
      seen(k) = .true.
      if (td(t0)%islen(k)) then
        from(k) = ip
        lengths(k) = length_value(t0, k)
        to(k) = ip - 1
        given(k) = .true.
        if (.not. accept(',')) exit
        cycle
      end if
      if (is_op('*') .or. is_op(':')) &
        call fail("'" // trim(td(t0)%pname(k)) // "' is a kind parameter; it needs a constant value")
      n = folded(expr())
      if (nd(n)%ty /= TY_INT) call fail("the value of the parameter '" // trim(td(t0)%pname(k)) // "' must be an integer")
      if (lists .and. nd(n)%rank == 1) then
        nodes(k) = n
      else
        n = narrow(n)
        if (nd(n)%op /= N_ICON) call fail("the value of the kind parameter '" // trim(td(t0)%pname(k)) // &
                                          "' must be an integer constant expression")
        values(k) = nd(n)%ival
      end if
      given(k) = .true.
      if (.not. accept(',')) exit
    end do
    call expect(')')
    pv_from = from
    pv_to = to
    call list_lengths(t0, lengths)
  end subroutine parameter_values

  recursive integer function length_value(t0, k) result(n)       ! of the parameter k: *, : or a number
    integer, intent(in) :: t0, k
    if (is_op('*') .or. is_op(':')) then
      n = mk(merge(N_ABSENT, N_NULL, is_op('*')), TY_NONE, 4)
      ip = ip + 1
      return
    end if
    n = folded(expr())
    if (nd(n)%ty /= TY_INT .or. nd(n)%rank > 0) call fail("the value of the parameter '" // trim(td(t0)%pname(k)) // &
                                                          "' must be an integer")
    n = convert(n, TY_INT, td(t0)%pkd(k))
    if (nd(n)%next /= 0) call fail('internal error: length_value')
  end function length_value

  logical function known_lengths(lens)     ! no * or : in the list
    integer, intent(in) :: lens
    integer :: n
    n = lens
    known_lengths = .true.
    do while (n /= 0)
      if (nd(n)%op == N_ABSENT .or. nd(n)%op == N_NULL) known_lengths = .false.
      n = nd(n)%next
    end do
  end function known_lengths

  recursive integer function instance(t0, values, given) result(t)   ! the type made from the pattern t0
    integer, intent(in) :: t0, values(MAXPARAM)
    logical, intent(in) :: given(MAXPARAM)
    integer :: k, n, v(MAXPARAM)
    n = td(t0)%nparam
    do k = 1, n
      if (.not. given(k)) call fail("the parameter '" // trim(td(t0)%pname(k)) // "' of type '" // trim(td(t0)%name) // &
                                    "' has no value and no default")
    end do
    v = values
    do k = 1, n
      if (td(t0)%islen(k)) v(k) = 0        ! no part of the identity
    end do
    do t = 1, ntype
      if (td(t)%family /= t0) cycle
      if (all(td(t)%pval(1:n) == v(1:n))) return
    end do
    call make_type(t0, v, t)
  end function instance

  ! ip is behind the name of a type that starts a constructor: type(values) or type(parameters)(values)
  recursive integer function constructed_type(t0) result(t)
    integer, intent(in) :: t0
    integer :: k
    integer :: lens
    logical :: given(MAXPARAM)
    t = t0
    ts_lens = 0
    if (td(t0)%nparam == 0) return
    if (is_op('(')) then
      k = match_paren(ip) + 1
      if (tk_type(k) == T_OP .and. tk_text(k) == '(') then
        t = with_parameters(t0)
        if (.not. known_lengths(ts_lens)) call fail("a constructor of type '" // trim(td(t0)%name) // "' needs values for * and :")
        return
      end if
    end if
    given = td(t0)%pgiven
    if (.not. all(given(1:td(t0)%nparam))) call fail("type '" // trim(td(t0)%name) // "' needs its parameters: " // &
      trim(td(t0)%name) // '(parameters)(components)')
    call default_lengths(t0)
    lens = ts_lens
    t = instance(t0, (td(t0)%pval), given)
    ts_lens = lens
  end function constructed_type

  logical function is_constant(n)
    integer, intent(in) :: n
    is_constant = is_const(n)
    if (nd(n)%op == N_STRUCT) is_constant = nd(n)%ival == 1
    if (nd(n)%op == N_NULL) is_constant = .true.
    if (nd(n)%op == N_VAR) is_constant = sy(nd(n)%sym)%cls == C_PARAM .and. nd(n)%bind == 0
  end function is_constant

  ! ---- constant values in the data section
  subroutine patch_word(pos, w)
    integer, intent(in) :: pos, w
    integer :: k
    do k = 0, 3
      call data_patch(pos + k, achar(iand(ishft(w, -8*k), 255)))
    end do
  end subroutine patch_word

  subroutine patch_real(pos, x, kd)
    integer, intent(in) :: pos, kd
    real(dp), intent(in) :: x
    integer :: w(2)
    w(2) = 0
    if (kd == 8) then
      w = transfer(x, w)
      call patch_word(pos + 4, w(2))
    else
      w(1) = transfer(real(x), w(1))
    end if
    call patch_word(pos, w(1))
  end subroutine patch_real

  subroutine data_real(x, kd)
    real(dp), intent(in) :: x
    integer, intent(in) :: kd
    integer :: w(2)
    if (kd == 8) then
      w = transfer(x, w)
      call data_int(w(1))
      call data_int(w(2))
    else
      call data_int(transfer(real(x), w(1)))
    end if
  end subroutine data_real

  integer function real_at(p, kd)          ! constant in the data section
    integer, intent(in) :: p, kd
    integer :: w(2)
    real(dp) :: x
    w(1) = data_word(p)
    if (kd == 8) then
      w(2) = data_word(p + 4)
      x = transfer(w, x)
    else
      x = transfer(w(1), 1.0)
    end if
    real_at = mk_real(x, kd)
  end function real_at

  integer function type_size(ty, kd, clen)
    integer, intent(in) :: ty, kd, clen
    type_size = 4
    if (ty == TY_REAL .or. ty == TY_INT) type_size = kd
    if (ty == TY_CPX) type_size = 2 * kd
    if (ty == TY_CHR) type_size = clen
    if (ty == TY_DER) type_size = td(kd)%size
  end function type_size

  ! writes the constant n into component (or variable) c located at pos
  recursive subroutine put_constant(pos, c, n0)
    integer, intent(in) :: pos, c, n0
    integer :: n, k, i, es, total, item, m, from
    es = type_size(sy(c)%ty, sy(c)%kd, sy(c)%clen)
    total = 1
    do k = 1, sy(c)%rank
      total = total * sy(c)%ext(k)
    end do
    if (nd(n0)%op == N_NULL) then
      do k = 0, 2 * WORD - 4, 4            ! address and virtual origin or type
        call patch_word(pos + k, 0)
      end do
      return
    end if
    n = n0
    if (sy(c)%ty /= TY_CHR) n = convert(n0, sy(c)%ty, sy(c)%kd)
    if (sy(c)%alloc .or. .not. is_constant(n)) call fail('initial value must be a constant expression')
    if (nd(n)%op == N_VAR) then            ! constant array or object
      m = nd(n)%sym
      from = es
      if (sy(m)%ty == TY_CHR) from = sy(m)%clen
      do k = 0, total - 1
        i = k
        if (sy(m)%rank == 0) i = 0
        do item = 1, es
          if (item <= from) then
            call data_patch(pos + k * es + item - 1, data_char(sy(m)%addr + i * from + item))
          else
            call data_patch(pos + k * es + item - 1, ' ')
          end if
        end do
      end do
      return
    end if
    do k = 0, total - 1
      i = pos + k * es
      select case (sy(c)%ty)
      case (TY_DER)
        do m = 1, merge(es, 0, td(sy(c)%kd)%template >= 0)  ! the components without a value
          call data_patch(i + m - 1, data_char(td(sy(c)%kd)%template + m))
        end do
        item = nd(n)%a
        do while (item /= 0)
          call put_constant(i + sy(nd(item)%sym)%addr, nd(item)%sym, nd(item)%a)
          item = nd(item)%next
        end do
      case (TY_REAL)
        call patch_real(i, nd(n)%rval, sy(c)%kd)
      case (TY_CPX)
        call patch_real(i, nd(nd(n)%a)%rval, sy(c)%kd)
        call patch_real(i + sy(c)%kd, nd(nd(n)%b)%rval, sy(c)%kd)
      case (TY_CHR)
        do m = 1, es
          if (m <= nd(n)%clen) then
            call data_patch(i + m - 1, data_char(nd(n)%ival + m))
          else
            call data_patch(i + m - 1, ' ')
          end if
        end do
      case default
        call patch_word(i, nd(n)%ival)
        if (es == 8) call patch_word(i + 4, high_word(nd(n)%lval))
      end select
    end do
  end subroutine put_constant

  ! ---------------------------------------------------------------- pointers
  logical function at_null()               ! null()
    integer :: p
    p = ip
    at_null = is_name('null')
    if (at_null) at_null = tk_type(p+1) == T_OP .and. tk_text(p+1) == '(' .and. tk_type(p+2) == T_OP .and. &
                           tk_text(p+2) == ')'
    if (at_null) at_null = lookup('null') == 0
  end function at_null

  recursive integer function target_expr() result(n)       ! what follows =>
    if (at_null()) then
      n = mk(N_NULL, TY_NONE, 0)
      ip = ip + 3
    else
      n = expr()
    end if
  end function target_expr

  ! target of a procedure pointer: a procedure, another procedure pointer or null()
  integer function procedure_target() result(n)
    integer :: s
    if (at_null()) then
      n = target_expr()
      return
    end if
    if (tk_type(ip) /= T_NAME) call fail('the name of a procedure is expected' // found())
    s = lookup(tk_text(ip))
    if (s == 0) then
      if (is_intrinsic(tk_text(ip))) call fail("the intrinsic '" // trim(tk_text(ip)) // "' cannot be a target yet")
      call fail("'" // trim(tk_text(ip)) // "' is not declared")
    end if
    if (sy(s)%cls == C_PROC .and. .not. (tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '%')) then
      if (pr(sy(s)%proc)%abstract .and. .not. is_indirect(s)) &
        call fail("'" // trim(sy(s)%name) // "' is only an interface")
      call check_simple_use(s)
      n = mk(N_PROC, TY_NONE, 0)
      nd(n)%sym = s
      ip = ip + 1
      if (is_op('(')) call fail('functions returning procedure pointers are not supported yet')
    else
      n = object_ref()
      if (.not. is_proc_pointer(n)) call fail('a procedure or a procedure pointer is expected here')
    end if
  end function procedure_target

  subroutine check_procedure_target(c, n)
    integer, intent(in) :: c, n
    integer :: f
    if (nd(n)%op == N_NULL) return
    f = nd(n)%sym
    call match_interface(sy(c)%proc, sy(f)%proc, sy(f)%name, "pointer '" // trim(sy(c)%name) // "'")
  end subroutine check_procedure_target

  logical function is_pointer(n)           ! a pointer itself or a reference to a function returning one
    integer, intent(in) :: n
    is_pointer = .false.
    if (nd(n)%op == N_PTR) is_pointer = pointer_result(nd(n)%a)
    if (nd(n)%op == N_VAR) is_pointer = sy(nd(n)%sym)%pointer
    if (nd(n)%op == N_CALL) is_pointer = pointer_result(n)
  end function is_pointer

  logical function owned_result(n)         ! object returned by an allocatable function: to be freed
    integer, intent(in) :: n
    owned_result = .false.
    if (nd(n)%op == N_PTR) owned_result = .not. pointer_result(nd(n)%a)
  end function owned_result

  logical function pointer_result(n)       ! n: N_CALL
    integer, intent(in) :: n
    pointer_result = sy(pr(sy(nd(n)%sym)%proc)%result)%pointer
  end function pointer_result

  ! is object n reached through a pointer?
  recursive logical function behind_pointer(n) result(r)
    integer, intent(in) :: n
    integer :: s
    r = .false.
    select case (nd(n)%op)
    case (N_VAR, N_ELEM, N_SECT)
      s = nd(n)%sym
      r = sy(s)%pointer
      if (r) return
      if (nd(n)%bind /= 0) then
        r = behind_pointer(nd(n)%bind)
      else if (sy(s)%selector /= 0) then
        r = behind_pointer(sy(s)%selector)
      end if
    case (N_COMP, N_SUBSTR)
      r = behind_pointer(nd(n)%a)
    case (N_PTR)
      r = pointer_result(nd(n)%a)
    case (N_CALL)
      if (nd(n)%rank > 0) r = pointer_result(n)
    end select
  end function behind_pointer

  recursive logical function is_target(n) result(r)        ! may a pointer point to n?
    integer, intent(in) :: n
    integer :: s
    if (nd(n)%op == N_VAR .or. nd(n)%op == N_ELEM .or. nd(n)%op == N_SECT) then
      s = nd(n)%sym
      r = sy(s)%target
      if (sy(s)%co /= 0) r = sy(sy(s)%co)%target
      if (sy(s)%co /= 0 .or. sy(s)%images) return
    end if
    r = behind_pointer(n)
    if (r) return
    select case (nd(n)%op)
    case (N_VAR, N_ELEM, N_SECT)
      s = nd(n)%sym
      if (nd(n)%bind /= 0) then
        r = is_target(nd(n)%bind)
      else if (sy(s)%assoc) then
        if (sy(s)%selector /= 0) r = is_target(sy(s)%selector)
      else
        r = sy(root_of(s))%target .and. sy(s)%cls == C_VAR
      end if
    case (N_COMP, N_SUBSTR)
      r = is_target(nd(n)%a)
    end select
  end function is_target

  ! can the pointer declared like symbol c point to n? (its rank is checked elsewhere)
  subroutine check_target(c, n)
    integer, intent(in) :: c, n
    integer :: i
    if (nd(n)%op == N_NULL) return
    if (.not. is_target(n)) call fail("pointer '" // trim(sy(c)%name) // &
      "' can only point to another pointer's target or to a variable with the target attribute")
    if (nd(n)%op == N_SECT) then
      i = nd(n)%a
      do while (i /= 0)
        if (nd(i)%rank > 0) call fail('a section with a vector subscript cannot be a target')
        i = nd(i)%next
      end do
    end if
    if (.not. accepts(c, nd(n)%ty, nd(n)%kd)) &
      call fail("pointer '" // trim(sy(c)%name) // "' is " // trim(tyname(sy(c)%ty, sy(c)%kd)) // &
                ', its target ' // trim(tyname(nd(n)%ty, nd(n)%kd)))
    if (sy(c)%ty == TY_CHR .and. .not. sy(c)%deflen) then
      if (nd(n)%clen /= sy(c)%clen) call fail("character lengths of '" // trim(sy(c)%name) // "' and its target differ")
    end if
    call check_pure_target(n)
  end subroutine check_target

  ! a pure procedure must not let pointers escape its control
  recursive subroutine check_pure_target(n)
    integer, intent(in) :: n
    integer :: s
    if (.not. in_pure()) return
    select case (nd(n)%op)
    case (N_COMP, N_SUBSTR)
      call check_pure_target(nd(n)%a)
    case (N_VAR, N_ELEM, N_SECT)
      s = nd(n)%sym
      if (nd(n)%bind /= 0) then
        call check_pure_target(nd(n)%bind)
      else if (sy(s)%selector /= 0) then
        call check_pure_target(sy(s)%selector)
      else if (sy(s)%intent == 1) then
        call fail("a pure procedure cannot let a pointer point to the intent(in) argument '" // trim(sy(s)%name) // "'")
      else if (owner(sy(s)%scope) /= owner(curscope)) then
        call fail("a pure procedure cannot let a pointer point to '" // trim(sy(s)%name) // &
                  "', which is not its own variable")
      end if
    end select
  end subroutine check_pure_target

  ! n is a pointer that gets a new target
  subroutine check_associable(n)
    integer, intent(in) :: n
    if (nd(n)%op /= N_VAR) call fail('a pointer is required here')
    if (.not. sy(nd(n)%sym)%pointer .or. sy(nd(n)%sym)%co /= 0) call fail("'" // trim(sy(nd(n)%sym)%name) // "' is not a pointer")
    if (nd(n)%bind /= 0) then
      call check_definable(nd(n)%bind)
    else
      call check_symbol(nd(n)%sym)
    end if
  end subroutine check_associable

  subroutine emit_default(t)               ! one object with default values
    integer, intent(in) :: t
    integer :: i
    do i = 1, td(t)%size
      if (td(t)%template >= 0) then
        call data_byte(data_char(td(t)%template + i))
      else
        call data_byte(achar(0))
      end if
    end do
  end subroutine emit_default

  ! type information of the intrinsic types for class(*); clen < 0: the parent of all string types
  integer function intrinsic_info(ty, kd, clen) result(p)
    integer, intent(in) :: ty, kd, clen
    integer :: k, parent, length
    length = 0
    if (ty == TY_CHR) length = clen
    do k = 1, ninfo
      p = info_pos(k)
      if (info_key(1, k) == ty .and. info_key(2, k) == kd .and. info_key(3, k) == length) return
    end do
    parent = 0
    if (ty == TY_CHR .and. clen >= 0) parent = string_info()
    if (ninfo == MAXINFO) call fail('too many different types are passed to class(*)')
    call data_align(4)
    do k = 1, 7
      call data_int(0)
    end do
    p = ndata - 12
    if (parent /= 0) call patch_word(p - 4, parent - p)
    call patch_word(p, type_size(ty, kd, max(length, 0)))
    call patch_word(p + 4, -huge(1) - 1)
    ninfo = ninfo + 1
    infos_made = infos_made + 1
    info_key(:, ninfo) = [ty, kd, length]
    info_pos(ninfo) = p
  end function intrinsic_info

  integer function string_info()
    integer :: k
    do k = 1, ninfo
      string_info = info_pos(k)
      if (info_key(1, k) == TY_CHR .and. info_key(3, k) == -1) return
    end do
    string_info = new_string_info()
  end function string_info

  integer function new_string_info() result(p)
    integer :: k
    call data_align(4)
    do k = 1, 7
      call data_int(0)
    end do
    p = ndata - 12
    call patch_word(p + 4, -huge(1) - 1)
    ninfo = ninfo + 1
    infos_made = infos_made + 1
    info_key(:, ninfo) = [TY_CHR, 1, -1]
    info_pos(ninfo) = p
  end function new_string_info

  ! type information for the runtime library (see rt32.asm); data address
  recursive integer function type_info(t) result(p)
    integer, intent(in) :: t
    integer, parameter :: TNONE = -2147483647 - 1
    integer :: c, n, k, q, total, sub, s, m
    logical :: filled(0:td(t)%nslot)
    if (td(t)%info < 0) then
      n = 0
      c = td(t)%first
      do while (c /= 0)
        if (needs_free(c)) n = n + 1
        c = sy(c)%nextcomp
      end do
      call data_align(4)
      p = ndata + 16 + 4 * td(t)%nslot
      td(t)%info = p
      infos_made = infos_made + 1
      do k = 1, 4 + td(t)%nslot + 3 + 5 * n
        call data_int(0)
      end do
      if (td(t)%parent /= 0) call patch_word(p - 4, type_info(td(t)%parent) - p)
      if (td(t)%has_final) call patch_word(p - 16, 1)
      if (td(t)%final /= 0) then
        call data_label(p - 8, pr(td(t)%final)%label)
        if (pr(td(t)%final)%elemental) call data_label(p - 12, pr(td(t)%final)%label)
      end if
      filled = .false.
      k = t
      do while (k /= 0)                    ! the bindings of the type itself first
        do s = 1, nsym
          if (sy(s)%scope /= td(k)%scope .or. sy(s)%cls /= C_BIND) cycle
          m = sy(s)%vslot
          if (filled(m)) cycle
          filled(m) = .true.
          if (.not. sy(s)%isdeferred) call data_label(p - 20 - 4 * m, pr(sy(s)%proc)%label)
        end do
        k = td(k)%parent
      end do
      call patch_word(p, td(t)%size)
      call patch_word(p + 4, TNONE)
      if (td(t)%template >= 0) call patch_word(p + 4, td(t)%template - p)
      call patch_word(p + 8, n)
      q = p + 12
      c = td(t)%first
      if (c == td(t)%parentcomp .and. c /= 0) then       ! the parent comes last
        if (sy(c)%nextcomp /= 0) c = sy(c)%nextcomp
      end if
      do while (c /= 0)
        if (needs_free(c)) then
          sub = TNONE
          if (sy(c)%ty == TY_DER) then
            if (td(sy(c)%kd)%has_alloc) sub = type_info(sy(c)%kd) - p
          end if
          total = 1
          do k = 1, sy(c)%rank
            total = total * sy(c)%ext(k)
          end do
          k = 2
          if (sy(c)%alloc) then
            k = 1
            total = sy(c)%rank
            if (sy(c)%deflen .and. sy(c)%rank == 0) k = 3
            if (sy(c)%poly) then
              k = 4
              if (sy(c)%rank > 0) k = 5
              sub = TNONE
            end if
          end if
          call patch_word(q, k)
          call patch_word(q + 4, sy(c)%addr)
          call patch_word(q + 8, total)
          call patch_word(q + 12, max(0, type_size(sy(c)%ty, sy(c)%kd, sy(c)%clen)))    ! 0: see own_length
          if (k == 2) then                 ! how it is finalized
            call patch_word(q + 12, 0)
            if (sy(c)%rank > 0) call patch_word(q + 12, 1073741824)
            if (c == td(t)%parentcomp) call patch_word(q + 12, 1)
          end if
          call patch_word(q + 16, sub)
          q = q + 20
        end if
        if (c == td(t)%parentcomp) exit
        c = sy(c)%nextcomp
        if (c == 0) c = td(t)%parentcomp
      end do
    end if
    p = td(t)%info
  end function type_info

  logical function needs_free(c)           ! does component c hold allocatable components?
    integer, intent(in) :: c
    needs_free = sy(c)%alloc
    if (sy(c)%pointer) return
    if (sy(c)%ty == TY_DER .and. .not. needs_free) needs_free = td(sy(c)%kd)%has_alloc
  end function needs_free

  logical function has_alloc_comp(ty, kd)
    integer, intent(in) :: ty, kd
    has_alloc_comp = .false.
    if (ty == TY_DER) has_alloc_comp = td(kd)%has_alloc
  end function has_alloc_comp

  logical function needs_init(ty, kd)
    integer, intent(in) :: ty, kd
    needs_init = .false.
    if (ty == TY_DER) needs_init = td(kd)%has_alloc .or. td(kd)%has_init
  end function needs_init

  ! ---------------------------------------------------------------- subscripts
  recursive integer function subscripted(whole) result(n)       ! ip is at (
    integer, intent(in) :: whole
    integer :: a, last, k, r, e, s
    logical :: section, all
    s = nd(whole)%sym
    if (nd(whole)%op /= N_VAR) then
      call fail('this is not an array')
    end if
    if (sy(s)%rank == 0) then
      call fail("'" // trim(sy(s)%name) // "' is not an array or function")
    end if
    all = sy(s)%images .and. is_op('[')    ! t[k]: the whole part of image k
    if (.not. all) ip = ip + 1
    n = mk(N_ELEM, sy(s)%ty, sy(s)%kd)
    nd(n)%sym = s
    nd(n)%clen = sy(s)%clen
    nd(n)%bind = nd(whole)%bind
    nd(n)%call = nd(whole)%call
    last = 0
    r = 0
    section = .false.
    do k = 1, sy(s)%rank
      if (sy(s)%images .and. k == sy(s)%rank) then
        a = image_subscript(s, all .or. k == 1)
      else if (all) then
        a = mk(N_TRIP, TY_INT, 4)
      else
        a = subscript()
      end if
      if (nd(a)%op == N_TRIP) then
        section = .true.
        r = r + 1
        if (nd(a)%b == 0 .and. sy(s)%assumed_size .and. k == sy(s)%rank) &
          call fail('the last dimension of an assumed-size array needs an upper bound')
        if (has_elements(s, k, a) .and. sy(s)%constshape) then
          call check_subscript(s, k, nd(a)%a)
          if (nd(a)%c == 0) call check_subscript(s, k, nd(a)%b)
        end if
      else
        if (nd(a)%ty /= TY_INT) call fail('subscript must be an integer')
        if (nd(a)%rank > 1) call fail('a vector subscript must have rank 1')
        if (nd(a)%rank == 1) then
          section = .true.
          r = r + 1
        end if
        call check_subscript(s, k, a)
      end if
      if (last == 0) then
        nd(n)%a = a
      else
        nd(last)%next = a
      end if
      last = a
      if (nd(a)%call) nd(n)%call = .true.
      if (k < sy(s)%rank .and. .not. all .and. .not. (sy(s)%images .and. k == sy(s)%rank - 1)) then
        if (.not. accept(',')) call fail("wrong number of subscripts for '" // trim(sy(s)%name) // "'")
      end if
    end do
    if (.not. sy(s)%images) then
      if (.not. accept(')')) call fail("wrong number of subscripts for '" // trim(sy(s)%name) // "'")
    end if
    if (check_sizes .and. sy(s)%co /= 0 .and. .not. section) nd(n)%call = .true.           ! see note_element in m_gen
    if (section) then
      nd(n)%op = N_SECT
      nd(n)%rank = r
    else if (sy(s)%cls == C_PARAM .and. sy(s)%ty /= TY_DER) then    ! element of a constant array
      e = 0
      r = 1
      a = nd(n)%a
      do k = 1, sy(s)%rank
        if (nd(a)%op /= N_ICON) return
        e = e + (nd(a)%ival - sy(s)%lb(k)) * r
        r = r * sy(s)%ext(k)
        a = nd(a)%next
      end do
      n = constant_at(s, e)
    end if
  end function subscripted

  ! ---------------------------------------------------------------- coarrays
  ! t[k], t(i)[k]: a part of the array of all images (see declare_coarray in m_stmt), with the image as the last subscript
  logical function coindexed(s)            ! ip is behind the name
    integer, intent(in) :: s
    integer :: p
    coindexed = .false.
    p = ip
    if (is_op('(')) p = match_paren(ip) + 1
    if (tk_type(p) /= T_OP) return
    if (tk_text(p) /= '[') return
    if (sy(s)%co == 0) then
      if (p == ip) return                  ! may have another meaning
      call fail("'" // trim(sy(s)%name) // "' is not a coarray")
    end if
    coindexed = .true.
  end function coindexed

  recursive integer function image_subscript(s, whole) result(n)
    integer, intent(in) :: s
    logical, intent(in) :: whole           ! there are no other subscripts
    integer :: args(MAXARG), first, f, k, c
    character(len=NAMELEN) :: kws(MAXARG)
    if (.not. whole) then
      if (.not. accept(')')) call fail("wrong number of subscripts for '" // trim(sy(s)%name) // "'")
    end if
    call expect('[')
    f = co_image
    c = sy(s)%cob
    k = 1
    do
      args(k) = expr()
      if (nd(args(k))%ty /= TY_INT .or. nd(args(k))%rank > 0) call fail('the number of an image must be a scalar integer')
      if (nd(args(k))%kd /= 4) args(k) = convert(args(k), TY_INT, 4)
      if (k > 1) nd(args(k-1))%next = args(k)
      if (.not. accept(',')) exit
      k = k + 1
      if (k > MAXCO) exit
    end do
    if (k /= max(1, cobs(max(1, c))%n) .and. c > 0 .or. (c == 0 .and. k > 1)) &
      call fail("wrong number of image subscripts for '" // trim(sy(s)%name) // "'")
    call expect(']')
    n = 2
    if (c > 0) then
      args(3) = mk_arrc(args(1), k, TY_INT, 4, 0)
      args(1) = cobound_array(c, .false.)
      args(2) = cobound_array(c, .true.)
      n = 4
      f = find_in('co_from', co_scope)
    end if
    if (in_pure()) call fail('a pure procedure cannot use the variables of other images')
    if (conc_depth > 0) call fail('the variables of other images cannot be used inside do concurrent or forall')
    args(n) = mk_int(merge(-1, 1, in_transfer) * tk_line(ip-1))
    kws(1:n) = ' '
    call bind_args(sy(f)%proc, args, kws, n, first)
    n = call_node(f, first)
  end function image_subscript

  integer function cobound_array(c, upper) result(n)       ! all lower or upper bounds
    integer, intent(in) :: c
    logical, intent(in) :: upper
    integer :: k, e, first, last, v
    first = 0
    last = 0
    do k = 1, cobs(c)%n
      v = merge(cobs(c)%highs(k), cobs(c)%lows(k), upper)
      if (v /= 0) then
        e = whole_node(v)
      else
        e = mk_int(merge(cobs(c)%high(k), cobs(c)%low(k), upper))
      end if
      if (last == 0) then
        first = e
      else
        nd(last)%next = e
      end if
      last = e
    end do
    n = mk_arrc(first, cobs(c)%n, TY_INT, 4, 0)
  end function cobound_array

  ! this_image(t [, dim=d]), image_index(t, [i, j]), lcobound(t [, dim=d]), ucobound(t [, dim=d])
  integer function image_inquiry(nm, args, kws, na) result(n)
    character(len=*), intent(in) :: nm
    integer, intent(inout) :: args(MAXARG), na
    character(len=NAMELEN), intent(inout) :: kws(MAXARG)
    integer :: c, d, s, low, high, f, first
    if (kws(1) /= ' ' .or. .not. any(nd(args(1))%op == [N_VAR, N_ELEM, N_SECT])) &
      call fail("the first argument of '" // trim(nm) // "' must be a coarray")
    s = nd(args(1))%sym
    if (sy(s)%co == 0) call fail("the first argument of '" // trim(nm) // "' must be a coarray")
    if (na > 2) call fail("wrong number of arguments for '" // trim(nm) // "'")
    c = sy(s)%cob
    if (c == 0) then                       ! [*]
      low = mk_arrc(mk_int(1), 1, TY_INT, 4, 0)
      high = mk_arrc(mk_int(0), 1, TY_INT, 4, 0)
    else
      low = cobound_array(c, .false.)
      high = cobound_array(c, .true.)
    end if
    d = 0
    if (na == 2) then
      d = args(2)
      if (nm /= 'image_index') then
        if (kws(2) == ' ') call dim_missing(nm)
        if (kws(2) /= 'dim') call fail("'" // trim(nm) // "' has no argument '" // trim(kws(2)) // "'")
      end if
      if (nd(d)%ty /= TY_INT .or. nd(d)%rank /= merge(1, 0, nm == 'image_index')) &
        call fail("wrong second argument of '" // trim(nm) // "'")
      if (nd(d)%kd /= 4) d = convert(d, TY_INT, 4)
    end if
    args(1) = low
    args(2) = high
    args(3) = d
    kws = ' '
    na = 2
    select case (nm)
    case ('this_image');  f = find_in('co_subs', co_scope)
    case ('ucobound');    f = find_in('co_upper', co_scope)
    case ('image_index')
      if (d == 0) call fail("'image_index' needs the image subscripts")
      f = find_in('co_index', co_scope)
      na = 3
    case default;         f = 0
    end select
    n = low
    if (f /= 0) then
      call bind_args(sy(f)%proc, args, kws, na, first)
      n = call_node(f, first)
    end if
    if (d == 0 .or. nm == 'image_index') return
    f = find_in('co_pick', co_scope)
    args(1) = n
    args(2) = d
    call bind_args(sy(f)%proc, args, kws, 2, first)
    n = call_node(f, first)
  end function image_inquiry

  integer function constant_at(s, e)       ! element number e (from 0) of a constant array
    integer, intent(in) :: s, e
    integer :: w(2), p
    select case (sy(s)%ty)
    case (TY_CHR)
      constant_at = mk(N_SCON, TY_CHR, 1)
      nd(constant_at)%ival = sy(s)%addr + e * sy(s)%clen
      nd(constant_at)%clen = sy(s)%clen
    case (TY_REAL)
      constant_at = real_at(sy(s)%addr + e * sy(s)%kd, sy(s)%kd)
    case (TY_CPX)
      p = sy(s)%addr + 2 * e * sy(s)%kd
      constant_at = mk_cpx(real_at(p, sy(s)%kd), real_at(p + sy(s)%kd, sy(s)%kd))
    case (TY_LOG)
      constant_at = mk_log(data_word(sy(s)%addr + 4 * e) /= 0)
    case default
      p = sy(s)%addr + e * sy(s)%kd
      if (sy(s)%kd == 8) then
        w = [data_word(p), data_word(p + 4)]
        constant_at = mk_long(transfer(w, 0_i8))
      else
        constant_at = mk_int(data_word(p))
      end if
    end select
  end function constant_at

  logical function has_elements(s, k, t)   ! constant bounds; a(7:6) and a(size(a)+1:) are empty, not wrong
    integer, intent(in) :: s, k, t         ! t: triplet
    integer :: a, b, c
    integer(i8) :: lo, hi
    a = nd(t)%a
    b = nd(t)%b
    c = nd(t)%c
    has_elements = .false.
    if (.not. sy(s)%constshape) return
    lo = sy(s)%lb(k)
    hi = lo + sy(s)%ext(k) - 1
    if (c /= 0) then
      if (nd(c)%op /= N_ICON) return
      if (nd(c)%lval < 0) then
        lo = hi
        hi = sy(s)%lb(k)
      end if
    end if
    if (a /= 0) then
      if (nd(a)%op /= N_ICON) return
      lo = nd(a)%lval
    end if
    if (b /= 0) then
      if (nd(b)%op /= N_ICON) return
      hi = nd(b)%lval
    end if
    has_elements = lo <= hi
    if (c /= 0) then
      if (nd(c)%lval < 0) has_elements = lo >= hi
    end if
  end function has_elements

  subroutine check_subscript(s, k, a)      ! compile-time check of a constant subscript
    integer, intent(in) :: s, k, a
    integer :: lb, ext, info
    if (a == 0) return
    if (nd(a)%op /= N_ICON) return
    info = -1
    if (sy(s)%co /= 0 .or. (sy(s)%images .and. k < sy(s)%rank)) info = sy(merge(sy(s)%co, s, sy(s)%co /= 0))%ival
    if (info >= 0) then                    ! a coarray is a pointer; see declare_coarray
      info = info + 40 + 16 * (k - 1)
      lb = data_word(info)
      ext = data_word(info + 8)
      if (ext == 0) return
      if (nd(a)%lval < lb .or. nd(a)%lval > int(lb, kind=i8) + ext - 1) call fail('subscript out of bounds')
      return
    end if
    if (.not. sy(s)%constshape) return
    if (sy(s)%assumed_size .and. k == sy(s)%rank) return
    if (sy(s)%ext(k) == 0) return
    if (nd(a)%lval < sy(s)%lb(k) .or. nd(a)%lval > int(sy(s)%lb(k), kind=i8) + sy(s)%ext(k) - 1) &
      call fail('subscript out of bounds')
  end subroutine check_subscript

  ! subscript or triplet lo:hi:step (0 for a missing part)
  recursive integer function subscript() result(n)
    integer :: a, b, c
    a = 0
    b = 0
    c = 0
    if (.not. (is_op(':') .or. is_op('::'))) a = expr()
    if (.not. (is_op(':') .or. is_op('::'))) then
      n = shorten(a)
      return
    end if
    if (accept('::')) then
      c = expr()
    else
      ip = ip + 1
      if (.not. (is_op(',') .or. is_op(')') .or. is_op(':'))) b = expr()
      if (accept(':')) c = expr()
    end if
    call triplet_part(a)
    call triplet_part(b)
    call triplet_part(c)
    a = shorten(a)
    b = shorten(b)
    c = shorten(c)
    if (c /= 0) then
      if (nd(c)%op == N_ICON) then
        if (nd(c)%lval == 0) call fail('the step of an array section is zero')
      end if
    end if
    n = mk(N_TRIP, TY_INT, 4)
    nd(n)%a = a
    nd(n)%b = b
    nd(n)%c = c
  end function subscript

  subroutine triplet_part(n)
    integer, intent(in) :: n
    if (n == 0) return
    call need_scalar(n)
    if (nd(n)%ty /= TY_INT) call fail('subscript must be an integer')
  end subroutine triplet_part

  ! ---------------------------------------------------------------- array constructors
  recursive integer function array_constructor() result(n)
    integer :: ty, kd, clen, k, first, count, length
    logical :: old, typed
    old = is_op('(')
    ip = ip + 1
    if (old) ip = ip + 1
    ty = TY_NONE
    kd = 4
    clen = 0
    length = 0
    typed = .false.
    if (is_type_name()) then               ! [real(dp) :: ...]
      k = ip + 1
      if (tk_type(k) == T_OP .and. tk_text(k) == '(') k = match_paren(k) + 1
      if (tk_type(k) == T_OP .and. tk_text(k) == '::') then
        call type_spec(ty, kd, clen)
        if (ty == TY_CHR .and. (clen == -1 .or. clen == -2)) call fail('the length must be given in an array constructor')
        if (clen == -3) length = ts_len
        clen = max(clen, -1)
        call expect('::')
        typed = .true.
      end if
    else if (derived_prefix(k)) then       ! [t :: ...]
      ty = TY_DER
      kd = k
      typed = .true.
    end if
    first = 0
    count = 0
    if (.not. (typed .and. cons_end(old))) then
      call cons_items(ty, kd, clen, typed, 0, first, count)
    end if
    if (.not. cons_end(old)) call fail("',' or end of array constructor expected" // found())
    ip = ip + 1
    if (old) ip = ip + 1
    n = mk_arrc(first, count, ty, kd, clen)
    nd(n)%b = length
  end function array_constructor

  logical function cons_end(old)
    logical, intent(in) :: old
    if (old) then
      cons_end = is_op('/') .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == ')'
    else
      cons_end = is_op(']')
    end if
  end function cons_end

  ! list of values; count becomes -1 if the number of elements is not a constant
  recursive subroutine cons_items(ty, kd, clen, typed, stopat, first, count)
    integer, intent(inout) :: ty, kd, clen, count
    logical, intent(in) :: typed
    integer, intent(in) :: stopat
    integer, intent(out) :: first
    integer :: n, last, close, comma, start, s, a, b, c, sub
    first = 0
    last = 0
    do
      call reserve()
      comma = 0
      if (is_op('(')) then
        close = match_paren(ip)
        comma = implied_do(ip, close)
      end if
      if (comma /= 0) then                 ! (items, i = a, b [, c])
        start = ip + 1
        ip = comma + 1
        s = lookup(tk_text(ip))
        if (s == 0) call fail("'" // trim(tk_text(ip)) // "' is not declared")
        if (sy(s)%ty /= TY_INT) call fail('implied-do variable must be an integer')
        call check_nested(tk_text(ip))
        call more_symbols()
        if (nalias == MAXALIAS) call fail('implied-do loops nested too deeply')
        nsym = nsym + 1
        s = nsym
        sy(s)%name = '(implied do)'
        sy(s)%scope = curscope
        sy(s)%ty = TY_INT
        sy(s)%kd = sy(lookup(tk_text(ip)))%kd
        nalias = nalias + 1
        al_name(nalias) = tk_text(ip)
        al_sym(nalias) = 0
        n = nalias
        ip = ip + 2
        nalias = nalias - 1                ! the bounds do not see the new variable
        a = expr()
        call expect(',')
        b = expr()
        c = 0
        if (accept(',')) c = expr()
        nalias = nalias + 1
        al_name(nalias) = tk_text(comma + 1)
        al_sym(nalias) = s
        call triplet_part(a)
        call triplet_part(b)
        call triplet_part(c)
        if (ip /= close) call fail(') expected' // found())
        ip = start
        call cons_items(ty, kd, clen, typed, comma, sub, count)
        nalias = nalias - 1
        ip = close + 1
        count = -1
        n = mk(N_IDO, TY_INT, 4)
        nd(n)%sym = s
        nd(n)%a = sub
        nd(n)%b = a
        nd(a)%next = b
        nd(b)%next = c
      else
        n = expr()
        if (is_class(n)) call fail('a polymorphic object in an array constructor is not supported; use select type')
        if (ty == TY_NONE) then
          ty = nd(n)%ty
          kd = nd(n)%kd
          clen = nd(n)%clen
        end if
        if (ty == TY_CHR) then
          if (nd(n)%ty /= TY_CHR) call fail('elements of an array constructor differ in type')
          if (.not. typed .and. clen < 0) &
            call fail('the length of these strings is only known at run time; use [character(len=n) :: ...]')
          if (.not. typed .and. nd(n)%clen /= clen) &
            call fail('strings of an array constructor differ in length; use [character(len=n) :: ...]')
        else if (typed) then
          n = convert(n, ty, kd)
        else if (nd(n)%ty /= ty .or. nd(n)%kd /= kd) then
          call fail('elements of an array constructor differ in type; use [type :: ...]')
        end if
        if (nd(n)%rank > 0) count = -1
        if (count >= 0) count = count + 1
      end if
      if (last == 0) then
        first = n
      else
        nd(last)%next = n
      end if
      last = n
      if (ip == stopat) exit
      if (.not. accept(',')) exit
    end do
    if (stopat /= 0 .and. ip /= stopat) call fail("',' expected" // found())
  end subroutine cons_items

  ! the name of an implied-do variable must differ from those of the loops around it
  subroutine check_nested(name)
    character(len=*), intent(in) :: name
    integer :: k
    do k = 1, nalias
      if (al_name(k) /= name .or. al_sym(k) == 0) cycle
      if (sy(al_sym(k))%name == '(implied do)') &
        call fail("'" // trim(name) // "' is already the do variable of an outer loop")
    end do
  end subroutine check_nested

  subroutine check_bit(n, kd, extra)       ! a constant bit number must be >= 0 and <= 8 * kd - extra
    integer, intent(in) :: n, kd, extra
    if (nd(n)%op /= N_ICON) return
    if (nd(n)%lval < 0 .or. nd(n)%lval > 8 * kd - extra) call fail('the bit number is out of range')
  end subroutine check_bit

  ! position of the comma in front of "i = a, b" at depth 1, or 0
  integer function implied_do(open, close)
    integer, intent(in) :: open, close
    integer :: d, p
    d = 0
    implied_do = 0
    do p = open, close
      if (tk_type(p) /= T_OP) cycle
      if (tk_text(p) == '(' .or. tk_text(p) == '[') d = d + 1
      if (tk_text(p) == ')' .or. tk_text(p) == ']') d = d - 1
      if (d == 1 .and. tk_text(p) == ',' .and. tk_type(p+1) == T_NAME .and. &
          tk_type(p+2) == T_OP .and. tk_text(p+2) == '=') then
        implied_do = p
        return
      end if
    end do
  end function implied_do

  ! node for a list of values; constant lists become hidden constant arrays
  integer function mk_arrc(first, count, ty, kd, clen)
    integer, intent(in) :: first, count, ty, kd, clen
    integer :: n, s
    logical :: allconst
    allconst = count > 0 .and. clen >= 0
    n = first
    do while (n /= 0 .and. allconst)
      allconst = is_const(n) .and. ty /= TY_DER
      n = nd(n)%next
    end do
    if (allconst) then
      call more_symbols()
      nsym = nsym + 1
      s = nsym
      sy(s)%name = '(constant)'
      sy(s)%scope = curscope
      sy(s)%cls = C_PARAM
      sy(s)%ty = ty
      sy(s)%kd = kd
      sy(s)%clen = clen
      sy(s)%rank = 1
      sy(s)%ext(1) = count
      call data_align(8)
      sy(s)%store = S_DATA
      sy(s)%addr = ndata
      n = first
      do while (n /= 0)
        call emit_value(s, n)
        n = nd(n)%next
      end do
      mk_arrc = mk(N_VAR, ty, kd)
      nd(mk_arrc)%sym = s
    else
      mk_arrc = mk(N_ARRC, ty, kd)
      nd(mk_arrc)%a = first
      nd(mk_arrc)%ival = count
      nd(mk_arrc)%call = .true.
    end if
    nd(mk_arrc)%clen = clen
    nd(mk_arrc)%rank = 1
  end function mk_arrc

  pure function two_places(a, b) result(r)     ! a, b and zeros for the other dimensions
    integer, intent(in) :: a, b
    integer :: r(MAXRANK)
    r = 0
    r(1) = a
    r(2) = b
  end function two_places

  logical function is_type_name()
    is_type_name = ((is_name('type') .or. is_name('class')) .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '(') .or. &
                   is_name('integer') .or. is_name('real') .or. is_name('logical') .or. &
                   is_name('character') .or. is_name('complex') .or. is_name('double') .or. is_name('doubleprecision')
  end function is_type_name

  logical function is_typeof()             ! typeof (or classof (
    is_typeof = (is_name('typeof') .or. is_name('classof')) .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '('
  end function is_typeof

  recursive subroutine type_spec(ty, kd, clen)
    integer, intent(out) :: ty, kd, clen
    ts_lens = 0
    if (is_typeof()) then
      call type_of_object(ty, kd, clen)
    else if (is_name('type') .and. tk_text(ip+1) == '(' .and. tk_type(ip+2) == T_NAME .and. &
             any(tk_text(ip+2) == [character(len=15) :: 'integer', 'real', 'complex', 'logical', 'character', 'double', &
                                   'doubleprecision'])) then
      ip = ip + 2                          ! type(integer) is the same as integer
      call plain_type_spec(ty, kd, clen)
      if (is_op(',')) call fail('a list of types is only possible for an argument of a generic procedure')
      call expect(')')
    else
      call plain_type_spec(ty, kd, clen)
    end if
  end subroutine type_spec

  ! typeof(variable): its type and parameters; classof(variable): the same with class
  recursive subroutine type_of_object(ty, kd, clen)
    integer, intent(out) :: ty, kd, clen
    integer :: n, s
    logical :: poly
    poly = is_name('classof')
    if (poly .and. .not. class_ok) call fail('class is not allowed here')
    ip = ip + 2
    if (tk_type(ip) /= T_NAME) call fail('variable expected' // found())
    s = lookup(tk_text(ip))
    if (s == 0) call fail("'" // trim(tk_text(ip)) // "' is not declared before this")
    if (sy(s)%cls /= C_VAR .and. sy(s)%cls /= C_PARAM) call fail("'" // trim(tk_text(ip)) // "' is not a variable")
    if (sy(s)%ty == TY_NONE) call fail("the type of '" // trim(tk_text(ip)) // "' must be declared before this")
    if (tk_text(ip+1) == ')') then
      n = mk(N_VAR, sy(s)%ty, sy(s)%kd)    ! not a use of its value
      nd(n)%sym = s
      nd(n)%clen = sy(s)%clen
      ip = ip + 1
    else
      n = expr()
    end if
    call expect(')')
    ty = nd(n)%ty
    kd = nd(n)%kd
    clen = nd(n)%clen
    ts_class = poly
    if (poly .and. ty /= TY_DER) call fail('classof needs an object with a derived type')
    if (ty == TY_DER .and. .not. poly) then
      if (kd == ANY_TYPE) call fail('typeof is not possible for class(*); use classof')
      if (td(kd)%abstract) call fail("type '" // trim(td(kd)%name) // "' is abstract; use classof")
    end if
    if (ty == TY_DER) then
      if (td(kd)%nlen > 0) ts_lens = lens_of(n)
    end if
    if (ty /= TY_CHR) clen = 1
    if (ty /= TY_CHR .or. clen >= 0) return
    if (nd(n)%sym /= 0) then
      if (sy(nd(n)%sym)%optional) call fail('the length of an optional argument may be unknown')
    end if
    if (nd(n)%op == N_VAR) then
      if (sy(nd(n)%sym)%deflen) then
        clen = -2
        return
      end if
    end if
    ts_len = mk(N_INTR, TY_INT, 4)
    nd(ts_len)%ival = I_LEN
    nd(ts_len)%a = n
    clen = -3
  end subroutine type_of_object

  recursive subroutine plain_type_spec(ty, kd, clen)
    integer, intent(out) :: ty, kd, clen
    character(len=NAMELEN) :: nm
    integer :: k, given
    logical :: words, done(2)
    kd = 4
    clen = 1
    nm = get_name()
    ts_class = nm == 'class'
    if (ts_class .and. .not. class_ok) call fail('class is not allowed here')
    select case (nm)
    case ('integer'); ty = TY_INT
    case ('real');    ty = TY_REAL
    case ('complex'); ty = TY_CPX
    case ('logical'); ty = TY_LOG
    case ('type', 'class')
      call expect('(')
      if (is_op('*')) then
        if (.not. ts_class) call fail('type(*) is not supported; use class(*)')
        ip = ip + 1
        call expect(')')
        ty = TY_DER
        kd = ANY_TYPE
        return
      end if
      nm = get_name()
      k = lookup(nm)
      if (k == 0) then
        if (.not. forward_ok) call fail("type '" // trim(nm) // "' is not defined")
        call more_types()
        ntype = ntype + 1
        k = new_symbol(nm, C_TYPE)
        sy(k)%kd = ntype
        td(ntype)%name = nm
        td(ntype)%home = curscope
        td(ntype)%forward = .true.
      end if
      if (sy(k)%cls /= C_TYPE) call fail("'" // trim(nm) // "' is not a type")
      given = merge(1, 0, ts_class)        ! the definition may be read now, which changes it
      kd = with_parameters((sy(k)%kd))
      ts_class = given == 1
      if (is_op(',')) call fail('a list of types is only possible for an argument of a generic procedure')
      call expect(')')
      ty = TY_DER
      if (td(kd)%abstract .and. .not. ts_class) &
        call fail("type '" // trim(nm) // "' is abstract; only class(" // trim(nm) // ') can be used')
      return
    case ('double', 'doubleprecision')
      if (nm == 'double') then
        if (.not. accept_name('precision')) call fail("'double precision' expected")
      end if
      ty = TY_REAL
      kd = 8
      return
    case default
      ty = TY_CHR
      kd = 1
      if (is_op('*')) call fail('use character(len=...)')
      if (.not. accept('(')) return
      given = 0
      words = .false.
      done = .false.
      do
        given = given + 1
        k = given                          ! first the length, then the kind
        if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=') then
          k = 1
          if (is_name('kind')) k = 2
          if (k == 1 .and. .not. is_name('len')) call fail("'len=' or 'kind=' expected" // found())
          ip = ip + 2
          words = .true.
        else if (words) then
          call fail("'len=' or 'kind=' expected" // found())
        end if
        if (k > 2) call fail(') expected' // found())
        if (done(k)) call fail("the " // trim(merge('length', 'kind  ', k == 1)) // ' is given twice')
        done(k) = .true.
        if (k == 2) then
          call check_kind(TY_CHR, const_int('kind'))
        else if (accept('*')) then
          clen = -1
        else if (is_op(':')) then
          ip = ip + 1
          clen = -2                        ! len=:
        else
          ts_len = narrow(folded(expr()))
          call need_scalar(ts_len)
          if (nd(ts_len)%ty /= TY_INT) call fail('the length must be an integer')
          clen = -3                        ! variable length, see ts_len
          if (nd(ts_len)%op == N_ICON) clen = max(0, nd(ts_len)%ival)
        end if
        if (.not. accept(',')) exit
      end do
      call expect(')')
      return
    end select
    if (is_op('*')) call fail('use type(kind) instead of type*n')
    if (accept('(')) then
      if (is_name('kind') .and. tk_text(ip+1) == '=') ip = ip + 2
      kd = const_int('kind')
      call check_kind(ty, kd)
      call expect(')')
    end if
  end subroutine plain_type_spec

  subroutine emit_value(s, n0)             ! one initial value into the data section
    integer, intent(in) :: s, n0
    integer :: n, p, r
    if (.not. is_constant(n0)) call fail('initial value must be a constant expression')
    if (sy(s)%ty == TY_DER) then
      if (nd(n0)%ty /= TY_DER .or. nd(n0)%kd /= sy(s)%kd) call fail('wrong type of initial value')
      p = ndata
      call emit_default(sy(s)%kd)
      r = sy(s)%rank
      sy(s)%rank = 0                       ! a single element
      call put_constant(p, s, n0)
      sy(s)%rank = r
      return
    end if
    n = convert(n0, sy(s)%ty, sy(s)%kd)
    select case (sy(s)%ty)
    case (TY_REAL)
      call data_real(nd(n)%rval, sy(s)%kd)
    case (TY_CPX)
      call data_real(nd(nd(n)%a)%rval, sy(s)%kd)
      call data_real(nd(nd(n)%b)%rval, sy(s)%kd)
    case (TY_CHR)
      call copy_string(nd(n)%ival, nd(n)%clen, sy(s)%clen)
    case default
      call data_int(nd(n)%ival)
      if (is_long(n)) call data_int(high_word(nd(n)%lval))
    end select
  end subroutine emit_value

  subroutine copy_string(from, n, length)
    integer, intent(in) :: from, n, length
    integer :: i
    do i = 1, length
      if (i <= n) then
        call data_byte(data_char(from + i))
      else
        call data_byte(' ')
      end if
    end do
  end subroutine copy_string

  ! argument list including parentheses; returns the first argument node
  recursive integer function actual_args(p) result(first)
    integer, intent(in) :: p
    integer :: args(MAXARG), na
    character(len=NAMELEN) :: kws(MAXARG)
    call parse_args(args, kws, na)
    call bind_args(p, args, kws, na, first)
  end function actual_args

  ! ( [keyword =] expression or procedure name, ... )
  recursive subroutine parse_args(args, kws, na)
    integer, intent(out) :: args(MAXARG), na
    character(len=NAMELEN), intent(out) :: kws(MAXARG)
    logical :: keyword
    args = 0
    kws = ' '
    na = 0
    keyword = .false.
    call expect('(')
    if (accept(')')) return
    do
      if (na == MAXARG) call fail('too many arguments')
      na = na + 1
      if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=') then
        keyword = .true.
        kws(na) = get_name()
        ip = ip + 1
      else if (keyword) then
        call fail('arguments without a keyword must come first')
      end if
      args(na) = 0
      if (at_null()) args(na) = target_expr()
      if (args(na) == 0) args(na) = procedure_name()
      if (args(na) == 0) then
        value_start = ip
        args(na) = expr()
        if (is_proc_pointer(args(na))) nd(args(na))%op = N_PROC
      end if
      if (accept(')')) exit
      call expect(',')
    end do
  end subroutine parse_args

  integer function procedure_name() result(n)          ! a procedure as actual argument, or 0
    integer :: s
    n = 0
    if (tk_type(ip) /= T_NAME .or. tk_type(ip+1) /= T_OP) return
    if (tk_text(ip+1) /= ',' .and. tk_text(ip+1) /= ')') return
    s = lookup(tk_text(ip))
    if (s == 0) then
      if (is_intrinsic(tk_text(ip))) call fail("the intrinsic '" // trim(tk_text(ip)) // &
        "' cannot be an argument yet; pass a function of your own that calls it")
      return
    end if
    if (sy(s)%cls == C_GENERIC) then       ! one of its procedures may have the same name
      s = procedure_called(tk_text(ip))
      if (s == 0) call fail("the generic name '" // trim(tk_text(ip)) // "' cannot be an argument; a single procedure is needed")
    end if
    if (sy(s)%cls /= C_PROC) return
    if (pr(sy(s)%proc)%abstract .and. .not. is_indirect(s)) &
      call fail("'" // trim(sy(s)%name) // "' is only an interface")
    call check_simple_use(s)
    n = mk(N_PROC, TY_NONE, 0)
    nd(n)%sym = s
    ip = ip + 1
  end function procedure_name

  integer function procedure_called(name) result(s)        ! from a module; other modules may have added to its interface
    character(len=*), intent(in) :: name
    integer :: scope, i
    scope = curscope
    do while (scope /= 0)
      do i = 1, nuse
        if (us(i)%scope /= scope) cycle
        if (us(i)%name /= name) cycle
        s = us(i)%sym
        if (sy(s)%cls == C_PROC) return
      end do
      scope = sc(scope)%parent
    end do
    s = 0
  end function procedure_called

  ! associates actual with dummy arguments; first: linked list in the order of the dummies
  subroutine bind_args(p, given, kws, na, first)
    integer, intent(in) :: p, given(MAXARG), na
    character(len=NAMELEN), intent(in) :: kws(MAXARG)
    integer, intent(out) :: first
    integer :: args(MAXARG), k, i
    if (pr(p)%once) then
      k = curscope
      do while (k /= 0)
        if (sc(k)%kind == SC_PROC) then    ! the versions of a generic procedure are at the same place
          if (pr(sc(k)%proc)%line == pr(p)%line) call fail("'" // trim(pr(p)%name) // "' is non_recursive and cannot call itself")
        end if
        k = sc(k)%parent
      end do
    end if
    args = 0
    do k = 1, na
      i = k
      if (kws(k) /= ' ') then
        do i = 1, pr(p)%nargs
          if (sy(pr(p)%arg(i))%name == kws(k)) exit
        end do
        if (i > pr(p)%nargs) &
          call fail("'" // trim(kws(k)) // "' is not an argument of '" // trim(pr(p)%name) // "'")
      end if
      if (i > pr(p)%nargs) call fail("too many arguments for '" // trim(pr(p)%name) // "'")
      if (args(i) /= 0) call fail("argument '" // trim(sy(pr(p)%arg(i))%name) // "' is given twice")
      args(i) = given(k)
      call check_argument(p, pr(p)%arg(i), given(k))
    end do
    call link_arguments(p, args, first)
  end subroutine bind_args

  subroutine link_arguments(p, args, first)
    integer, intent(in) :: p
    integer, intent(inout) :: args(MAXARG)
    integer, intent(out) :: first
    integer :: k, d
    if (in_pure() .and. .not. pr(p)%pure) &
      call fail("a pure procedure cannot call '" // trim(pr(p)%name) // "', which is not pure")
    if (conc_depth > 0 .and. .not. pr(p)%pure) &
      call fail("'" // trim(pr(p)%name) // "' is not pure and cannot be called inside do concurrent or forall")
    if (in_simple() .and. .not. (pr(p)%simple .or. (pr(p)%pure .and. from_library(p)))) &
      call fail("a simple procedure cannot call '" // trim(pr(p)%name) // "', which is not simple")
    first = 0
    do k = pr(p)%nargs, 1, -1
      d = pr(p)%arg(k)
      if (args(k) == 0) then
        if (.not. sy(d)%optional) &
          call fail("argument '" // trim(sy(d)%name) // "' of '" // trim(pr(p)%name) // "' is missing")
        args(k) = mk(N_ABSENT, sy(d)%ty, sy(d)%kd)
      end if
      nd(args(k))%next = first
      first = args(k)
    end do
  end subroutine link_arguments

  ! number of elements that a dummy array can use if a is the actual argument, or -1
  real(dp) function known_elements(a) result(r)
    integer, intent(in) :: a
    integer :: d, s, i, step, offset
    r = -1
    if (nd(a)%rank > 0) then
      do d = 1, nd(a)%rank
        if (const_ext(a, d) < 0) return
      end do
      r = 1
      do d = 1, nd(a)%rank
        r = r * const_ext(a, d)
      end do
      return
    end if
    s = nd(a)%sym                          ! an element: the rest of its array
    if (.not. sy(s)%constshape .or. sy(s)%assumed_size .or. sy(s)%alloc .or. sy(s)%pointer .or. sy(s)%ashape) return
    i = nd(a)%a
    step = 1
    offset = 0
    do d = 1, sy(s)%rank
      if (nd(i)%op /= N_ICON) return
      offset = offset + (nd(i)%ival - sy(s)%lb(d)) * step
      step = step * sy(s)%ext(d)
      i = nd(i)%next
    end do
    r = step - offset
  end function known_elements

  recursive subroutine check_argument(p, d, a)       ! actual argument a for dummy argument d
    integer, intent(in) :: p, d, a
    real(dp) :: need, have
    if (sy(d)%cls == C_PROC .or. nd(a)%op == N_PROC) then
      call check_procedure(p, d, a)
      return
    end if
    if (sy(d)%pointer) then
      call check_pointer_argument(p, d, a)
      return
    end if
    if (nd(a)%op == N_NULL) call fail("argument '" // trim(sy(d)%name) // "' of '" // trim(pr(p)%name) // "' is not a pointer")
    if (.not. accepts(d, nd(a)%ty, nd(a)%kd)) &
      call fail("argument '" // trim(sy(d)%name) // "' of '" // trim(pr(p)%name) // "' must be " // &
                trim(declared_type(d)) // ', not ' // trim(tyname(nd(a)%ty, nd(a)%kd)))
    if (sy(d)%co /= 0) then                ! a part of this image, at its place
      if (.not. any(nd(a)%op == [N_VAR, N_ELEM, N_SECT])) &
        call fail("argument '" // trim(sy(d)%name) // "' must be a coarray")
      if (sy(nd(a)%sym)%co == 0) call fail("argument '" // trim(sy(d)%name) // "' must be a coarray of this image")
      if (nd(a)%op == N_SECT .and. .not. sy(d)%ashape) &
        call fail("argument '" // trim(sy(d)%name) // "' must be a whole coarray or its first element")
    end if
    if (sy(d)%alloc) then
      if (nd(a)%op /= N_VAR) call fail("argument '" // trim(sy(d)%name) // "' must be allocatable")
      if (.not. grows(nd(a)%sym)) call fail("argument '" // trim(sy(d)%name) // "' must be allocatable")
      if (sy(nd(a)%sym)%rank /= sy(d)%rank) call fail("rank of argument '" // trim(sy(d)%name) // "' differs")
      call check_same_class(d, a)
      if (sy(d)%ty == TY_CHR .and. (sy(nd(a)%sym)%clen /= sy(d)%clen .or. &
          (sy(nd(a)%sym)%deflen .neqv. sy(d)%deflen))) &
        call fail("character length of argument '" // trim(sy(d)%name) // "' differs")
    else if (sy(d)%ashape) then
      if (nd(a)%rank == 0) call fail("argument '" // trim(sy(d)%name) // "' must be an array")
      if (nd(a)%rank /= sy(d)%rank) call fail("rank of argument '" // trim(sy(d)%name) // "' differs")
      if (is_whole_array(a)) then
        if (sy(nd(a)%sym)%assumed_size) call fail('an assumed-size array has no shape to pass')
      end if
      if (sy(d)%ty == TY_CHR .and. sy(d)%clen >= 0 .and. nd(a)%clen /= sy(d)%clen) &
        call fail("character length of argument '" // trim(sy(d)%name) // "' differs")
    else if (sy(d)%rank > 0) then
      have = -1
      if (nd(a)%rank == 0 .and. nd(a)%op /= N_ELEM) then
        if (sy(d)%ty /= TY_CHR .or. (nd(a)%op == N_SUBSTR .and. sy(d)%intent > 1 .and. .not. is_variable(a))) &
          call fail("argument '" // trim(sy(d)%name) // "' must be an array")
        have = -2                          ! the characters of a string are the elements
      end if
      if (sy(d)%constshape .and. .not. sy(d)%assumed_size) then
        if (have < -1) then
          have = 1
        else
          have = known_elements(a)
        end if
        need = product(real(sy(d)%ext(1:sy(d)%rank), kind=dp))
        if (sy(d)%ty == TY_CHR) then
          if (sy(d)%clen < 0 .or. nd(a)%clen < 0) have = -1
          have = have * nd(a)%clen
          need = need * sy(d)%clen
        end if
        if (have >= 0 .and. have < need) &
          call fail("the array for argument '" // trim(sy(d)%name) // "' of '" // trim(pr(p)%name) // "' is too small")
      end if
    else if (.not. pr(p)%elemental) then
      if (nd(a)%rank > 0) call fail("argument '" // trim(sy(d)%name) // "' of '" // trim(pr(p)%name) // &
        "' must be a scalar")
    end if
    if (sy(d)%ty == TY_CHR .and. sy(d)%clen > 0 .and. nd(a)%clen >= 0 .and. nd(a)%clen < sy(d)%clen .and. &
        sy(d)%rank == 0) call fail("the string for argument '" // trim(sy(d)%name) // "' is too short")
    if (sy(d)%intent >= 2) then
      call check_definable(a)
      if (sy(d)%rank > 0 .and. nd(a)%rank > 0) call check_stored_back(a, d)
    end if
  end subroutine check_argument

  ! allocatable and pointer variables may be changed through the argument
  subroutine check_same_class(d, a)
    integer, intent(in) :: d, a
    if (sy(d)%ty /= TY_DER) return
    if ((sy(d)%poly .neqv. is_class(a)) .or. sy(d)%kd /= nd(a)%kd) &
      call fail("argument '" // trim(sy(d)%name) // "' needs a variable declared as " // trim(declared_type(d)))
  end subroutine check_same_class

  subroutine check_pointer_argument(p, d, a)
    integer, intent(in) :: p, d, a
    character(len=2*NAMELEN) :: what
    what = "argument '" // trim(sy(d)%name) // "' of '" // trim(pr(p)%name) // "'"
    if (sy(d)%intent /= 1) then
      if (.not. is_pointer(a) .or. nd(a)%op /= N_VAR) call fail(trim(what) // ' must be a pointer variable')
      call check_associable(a)
      call check_same_class(d, a)
      if (sy(d)%ty == TY_CHR .and. (sy(d)%deflen .neqv. sy(nd(a)%sym)%deflen)) &
        call fail('the character length of ' // trim(what) // ' differs')
    else if (nd(a)%op == N_NULL) then
      nd(a)%ty = sy(d)%ty
      nd(a)%kd = sy(d)%kd
      nd(a)%clen = max(sy(d)%clen, 0)
      nd(a)%rank = sy(d)%rank
    end if
    call check_target(d, a)
    if (nd(a)%rank /= sy(d)%rank) call fail('the rank of ' // trim(what) // ' differs')
  end subroutine check_pointer_argument

  subroutine check_procedure(p, d, a)      ! procedure as actual argument
    integer, intent(in) :: p, d, a
    character(len=NAMELEN) :: an, fn
    an = sy(d)%name
    if (nd(a)%op /= N_PROC) call fail("argument '" // trim(an) // "' of '" // trim(pr(p)%name) // "' must be a procedure")
    fn = sy(nd(a)%sym)%name
    if (sy(d)%cls /= C_PROC) &
      call fail("argument '" // trim(an) // "' of '" // trim(pr(p)%name) // "' cannot be the procedure '" // trim(fn) // "'")
    call match_interface(sy(d)%proc, sy(nd(a)%sym)%proc, fn, "argument '" // trim(an) // "'")
  end subroutine check_procedure

  ! can procedure f named fn stand for something with interface q, described by an?
  subroutine match_interface(q, f, fn, an)
    integer, intent(in) :: q, f
    character(len=*), intent(in) :: fn, an
    integer :: k, x, y
    if (pr(q)%bindc .neqv. pr(f)%bindc) call fail("'" // trim(fn) // "' and the interface of " // an // &
      ' must both have bind(c) or both be without it')
    if (pr(f)%elemental) call fail("the elemental procedure '" // trim(fn) // "' cannot be used here")
    if ((pr(q)%result == 0) .neqv. (pr(f)%result == 0)) then
      if (pr(q)%result == 0) call fail(an // " must be a subroutine")
      call fail(an // " must be a function")
    end if
    if (pr(q)%pure .and. .not. pr(f)%pure) call fail(an // " must be a pure procedure")
    if (pr(q)%simple .and. .not. pr(f)%simple) call fail(an // " must be a simple procedure")
    if (pr(q)%nargs /= pr(f)%nargs) &
      call fail("'" // trim(fn) // "' has a different number of arguments than the interface of " // an)
    do k = 1, pr(q)%nargs
      x = pr(q)%arg(k)
      y = pr(f)%arg(k)
      if (.not. same_shape(x, y) .or. sy(x)%intent /= sy(y)%intent .or. (sy(x)%optional .neqv. sy(y)%optional)) &
        call fail("argument '" // trim(sy(y)%name) // "' of '" // trim(fn) // &
                  "' differs from the interface of " // an)
    end do
    if (pr(q)%result == 0) return
    if (.not. same_shape(pr(q)%result, pr(f)%result)) &
      call fail("the result of '" // trim(fn) // "' differs from the interface of " // an)
  end subroutine match_interface

  logical function same_shape(x, y)        ! type, rank and way of passing
    integer, intent(in) :: x, y
    same_shape = sy(x)%cls == sy(y)%cls .and. sy(x)%value == sy(y)%value .and. &
      sy(x)%rank == sy(y)%rank .and. (sy(x)%alloc .eqv. sy(y)%alloc) .and. &
      (sy(x)%pointer .eqv. sy(y)%pointer) .and. (sy(x)%poly .eqv. sy(y)%poly) .and. (sy(x)%target .eqv. sy(y)%target) .and. &
      (sy(x)%ashape .eqv. sy(y)%ashape) .and. sy(x)%clen == sy(y)%clen .and. (sy(x)%deflen .eqv. sy(y)%deflen)
    if (sy(x)%cls == C_VAR) same_shape = same_shape .and. same_type(sy(x)%ty, sy(x)%kd, sy(y)%ty, sy(y)%kd)
  end function same_shape

  subroutine check_stored_back(a, d)       ! array a for the argument d that is changed
    integer, intent(in) :: a, d
    integer :: i
    if (nd(a)%op == N_SUBSTR) call fail("substrings of an array can only be passed to an intent(in) argument, not to '" // &
      trim(sy(d)%name) // "'")
    if (nd(a)%op /= N_SECT) return
    i = nd(a)%a
    do while (i /= 0)
      if (nd(i)%rank > 0) call fail("a section with a vector subscript cannot be changed by the argument '" // &
        trim(sy(d)%name) // "'")
      i = nd(i)%next
    end do
  end subroutine check_stored_back

  logical function is_event(ty, kd)        ! event_type of iso_fortran_env, see lib/f_coarray.f90
    integer, intent(in) :: ty, kd
    is_event = .false.
    if (ty /= TY_DER .or. co_scope == 0) return
    is_event = td(kd)%name == 'event_type' .and. td(kd)%home == co_scope
  end function is_event

  recursive subroutine check_definable(n)
    integer, intent(in) :: n
    integer :: s, i
    if (is_event(nd(n)%ty, nd(n)%kd) .and. .not. in_event) &
      call fail("an event can only be changed by 'event post' and 'event wait'")
    if (nd(n)%op == N_COMP) then
      if (nd(n)%rank > 0 .and. nd(nd(n)%a)%op == N_SECT) then
        i = nd(nd(n)%a)%a
        do while (i /= 0)
          if (nd(i)%rank > 0) call fail('assigning to components with a vector subscript is not supported yet')
          i = nd(i)%next
        end do
      end if
      call check_definable(nd(n)%a)
      return
    end if
    if (nd(n)%op == N_SUBSTR) then
      call check_definable(nd(n)%a)
      return
    end if
    if (nd(n)%op /= N_VAR .and. nd(n)%op /= N_ELEM .and. nd(n)%op /= N_SECT) call fail('a variable is required here')
    s = nd(n)%sym
    nd(n)%changed = .true.
    if (sy(s)%pointer .and. .not. in_pure()) return          ! its target changes, not the pointer
    if (nd(n)%bind /= 0) then
      call check_definable(nd(n)%bind)
      return
    end if
    call check_symbol(s)
  end subroutine check_definable

  recursive subroutine check_symbol(s)
    integer, intent(in) :: s
    if (sy(s)%assoc) then
      if (sy(s)%selector == 0) &
        call fail("'" // trim(sy(s)%name) // "' is associated with an expression and cannot be changed")
      call check_definable(sy(s)%selector)
      return
    end if
    if (sy(s)%name(1:1) == '(' .and. inline_depth == 0 .and. .not. in_creator()) call fail('a variable is required here')     ! see alias
    if (sy(s)%cls == C_PARAM) call fail("constant '" // trim(sy(s)%name) // "' cannot be changed")
    if (sy(s)%protected .and. .not. inside(sy(s)%scope)) &
      call fail("protected variable '" // trim(sy(s)%name) // "' can only be changed in its module")
    if (sy(s)%intent == 1) call fail("intent(in) argument '" // trim(sy(s)%name) // "' cannot be changed")
    if (sy(s)%loopvar) call fail("do variable '" // trim(sy(s)%name) // "' cannot be changed inside its loop")
    call define(s)
  end subroutine check_symbol

  subroutine define(s)                     ! variable s gets a value here
    integer, intent(in) :: s
    integer :: p
    sy(s)%defined = .true.
    p = sy(s)%parent
    do while (p /= 0)                      ! a component: the object, too
      sy(p)%defined = .true.
      p = sy(p)%parent
    end do
    call note_define(s)
    if (.not. in_pure()) return
    if (owner(sy(s)%scope) /= owner(curscope)) &
      call fail("a pure procedure cannot change '" // trim(sy(s)%name) // "', which is not its own variable")
  end subroutine define

  logical function in_pure()
    integer :: p
    in_pure = .false.
    if (curscope == 0) return
    p = sc(owner(curscope))%proc
    if (p /= 0) in_pure = pr(p)%pure
  end function in_pure

  ! default(none) of do concurrent: outer variables need a locality specifier
  subroutine check_locality(s)
    integer, intent(in) :: s
    integer :: k
    k = curscope
    do while (k /= 0)
      if (sy(s)%scope == k) return
      if (k == none_scope) exit
      k = sc(k)%parent
    end do
    do k = none_first, nshared
      if (shared(k) == s) return
    end do
    call fail("default(none): the locality of '" // trim(sy(s)%name) // "' is not specified")
  end subroutine check_locality

  logical function in_simple()
    integer :: p
    in_simple = .false.
    if (curscope == 0) return
    p = sc(owner(curscope))%proc
    if (p /= 0) in_simple = pr(p)%simple
  end function in_simple

  logical function inside(scope)          ! is the current scope part of scope?
    integer, intent(in) :: scope
    integer :: s
    s = curscope
    do while (s /= 0 .and. s /= scope)
      s = sc(s)%parent
    end do
    inside = s == scope
  end function inside

  recursive integer function const_int(what)        ! parses an integer constant expression
    character(len=*), intent(in) :: what
    integer :: n
    n = narrow(folded(expr()))
    if (nd(n)%op /= N_ICON) call fail(what // ' must be an integer constant expression')
    const_int = nd(n)%ival
  end function const_int

  logical function is_boz()                ! z'1F', o'17', b'101'
    is_boz = tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_STR .and. &
             (tk_text(ip) == 'z' .or. tk_text(ip) == 'o' .or. tk_text(ip) == 'b')
  end function is_boz

  integer function boz_const()             ! bits; the kind is given by the use, see boz_kind
    integer :: base, i, d
    integer(i8) :: v
    character(len=1) :: c
    base = 4
    if (tk_text(ip) == 'o') base = 3
    if (tk_text(ip) == 'b') base = 1
    ip = ip + 1
    v = 0
    do i = tk_pos(ip) + 1, tk_pos(ip) + tk_len(ip)
      c = pool(i)
      d = index('0123456789abcdef', c) - 1
      if (d < 0) d = index('0123456789ABCDEF', c) - 1
      if (d < 0 .or. d >= ishft(1, base)) call fail('wrong digit in a binary, octal or hexadecimal constant')
      if (ishft(v, base - 64) /= 0) call fail('constant has more than 64 bits')
      v = ior(ishft(v, base), int(d, kind=i8))
    end do
    if (tk_len(ip) == 0) call fail('digits expected')
    ip = ip + 1
    boz_const = mk_long(v)
    nd(boz_const)%b = 1                    ! no kind yet
  end function boz_const

  subroutine boz_kind(n, kd)
    integer, intent(inout) :: n
    integer, intent(in) :: kd
    if (nd(n)%op /= N_ICON .or. nd(n)%b == 0) return
    nd(n)%b = 0
    if (kd == 8) return
    if (high_word(nd(n)%lval) /= 0) call fail('constant has more than 32 bits')
    n = mk_int(nd(n)%ival)
  end subroutine boz_kind

  ! intrinsic function reference; ip is behind '('
  recursive integer function intrinsic_ref(id) result(n)
    integer, intent(in) :: id
    integer :: a(MAXARG), na, k, kd, i, amin, amax, dim, mask, back, size_arg
    real(dp) :: x
    logical :: allconst
    na = 0
    kd = 0
    dim = 0
    mask = 0
    back = 0
    size_arg = 0
    if (.not. is_op(')')) then
      do
        if (tk_type(ip) == T_NAME .and. tk_type(ip+1) == T_OP .and. tk_text(ip+1) == '=') then
          ip = ip + 2
          select case (tk_text(ip-2))
          case ('kind'); kd = const_int('kind')
          case ('dim');  dim = expr()
          case ('mask'); mask = expr()
          case ('back'); back = expr()
          case ('size'); size_arg = expr()
          case default
            k = argument_number(idummy(id), tk_text(ip-2))
            if (k == 0) then
              ip = ip - 2
              call fail("'" // trim(tk_text(ip)) // "' is not an argument of '" // trim(iname(id)) // "'")
            end if
            do i = na + 1, k
              a(i) = 0
            end do
            na = max(na, k)
            if (a(k) /= 0) call fail("argument '" // trim(tk_text(ip-2)) // "' is given twice")
            a(k) = expr()
          end select
        else
          if (na == MAXARG) call fail('too many arguments')
          if (is_boz() .and. (id == I_INT .or. id == I_IAND .or. id == I_IOR .or. id == I_IEOR)) then
            k = boz_const()
          else if (id == I_ASSOCIATED) then
            k = procedure_name()
            value_start = ip
            if (k == 0) k = expr()
          else
            k = expr()
          end if
          na = na + 1
          a(na) = k
        end if
        if (.not. accept(',')) exit
      end do
    end if
    call expect(')')
    if (id == I_MERGE .and. mask /= 0) then
      if (na == 2) a(3) = 0
      na = 3
      if (a(3) /= 0) call wrong_args(id)
      a(3) = mask
      mask = 0
    end if
    if (id == I_SRK) then
      if (na == 0) call wrong_args(id)
      if (a(1) == 0) a(1) = mk_int(0)
      if (na == 3) then
        if (a(2) == 0) a(2) = mk_int(0)
      end if
    end if
    do i = 1, na
      if (a(i) == 0 .and. .not. (id == I_RESHAPE .and. i == 3)) call wrong_args(id)
    end do
    if (na >= kind_place(id)) call fail("the kind of the result of '" // trim(iname(id)) // "' needs a keyword: kind=")
    if (na > 1 .and. (id == I_SIZE .or. id == I_LBOUND .or. id == I_UBOUND)) call dim_missing(iname(id))
    select case (id)
    case (I_INDEX, I_SCAN, I_VERIFY)
      if (na > 2) call fail("back of '" // trim(iname(id)) // "' needs a keyword: back=")
    case (I_SUM, I_PRODUCT, I_MAXVAL, I_MINVAL, I_MAXLOC, I_MINLOC, I_FINDLOC)
      do i = merge(3, 2, id == I_FINDLOC), na
        if (nd(a(i))%ty == TY_INT .and. nd(a(i))%rank == 0) call dim_missing(iname(id))
        if (nd(a(i))%ty == TY_LOG) call mask_missing(iname(id))
      end do
    end select
    if (nlibrary > 0 .and. size_arg == 0 .and. na > 0) then
      k = library_form(id, a, na, dim, mask, back)
      if (k /= 0) then
        if (kd == 0 .and. x64 .and. (id == I_SIZE .or. id == I_LBOUND .or. id == I_UBOUND)) then
          n = convert(k, TY_INT, 4)
          if (check_sizes) nd(n)%ival = MUST_FIT
          return
        end if
        n = with_kind(k, id, kd)
        return
      end if
    end if
    if (id == I_TRANSFER .and. na == 3 .and. size_arg == 0) then
      size_arg = a(3)
      na = 2
    end if
    if (size_arg /= 0 .and. id /= I_TRANSFER) call wrong_args(id)
    if (id == I_TRANSFER) then
      if (na /= 2 .or. dim /= 0 .or. mask /= 0 .or. back /= 0) call wrong_args(id)
      n = transfer_node(a(1), a(2), size_arg)
      return
    end if
    if (id == I_FINDLOC) then
      n = with_kind(findloc_node(a, na, dim, mask, back), id, kd)
      return
    end if
    if (id == I_ARGC) then
      if (na /= 0) call wrong_args(id)
      n = mk(N_INTR, TY_INT, 4)
      nd(n)%ival = id
      nd(n)%call = .true.
      return
    end if
    if (id >= I_TRIM .and. id <= I_NEW_LINE) then
      if (dim /= 0 .or. mask /= 0) call wrong_args(id)
      n = with_kind(string_intrinsic(id, a, na, back), id, kd)
      return
    end if
    if (back /= 0) call wrong_args(id)
    if (id >= I_SUM .and. id < I_TRIM) then
      n = with_kind(array_intrinsic(id, a, na, dim, mask), id, kd)
      return
    end if
    if (mask /= 0) call fail("wrong arguments for '" // trim(iname(id)) // "'")
    if (dim /= 0) then
      if (id /= I_SIZE .and. id /= I_LBOUND .and. id /= I_UBOUND) &
        call fail("wrong arguments for '" // trim(iname(id)) // "'")
      na = na + 1
      a(na) = dim
    end if
    select case (id)
    case (I_MIN, I_MAX);                                      amin = 2; amax = MAXARG
    case (I_MOD, I_MODULO, I_ATAN2, I_SIGN, I_IAND, I_IOR, I_IEOR, I_ISHFT, I_BTEST); amin = 2; amax = 2
    case (I_REAL, I_INT, I_NINT, I_FLOOR, I_CEIL, I_SIZE, I_ATAN); amin = 1; amax = 2
    case (I_LBOUND, I_UBOUND, I_ASSOCIATED);                  amin = 1; amax = 2
    case (I_CMPLX, I_SRK);                                    amin = 1; amax = 3
    case (I_MERGE);                                           amin = 3; amax = 3
    case (I_SAME_TYPE, I_EXTENDS);                            amin = 2; amax = 2
    case default;                                             amin = 1; amax = 1
    end select
    if (na < amin .or. na > amax) call fail("wrong number of arguments for '" // trim(iname(id)) // "'")
    allconst = .true.
    do i = 1, na
      if (id == I_SRK .or. id == I_SIK) call need_scalar(a(i))
      if (.not. is_const(a(i))) allconst = .false.
    end do
    if (kd == 0 .and. id == I_REAL .and. nd(a(1))%ty == TY_CPX) kd = nd(a(1))%kd
    if (kd == 0 .and. id == I_CMPLX .and. na == 2) then
      if (nd(a(1))%ty == TY_REAL .and. nd(a(2))%op == N_ICON .and. (nd(a(2))%ival == 4 .or. nd(a(2))%ival == 8)) &
        call warn_at(tk_line(ip - 1), 'the second argument of cmplx is the imaginary part; the kind needs a keyword: kind=')
    end if
    if (kd == 0 .and. id == I_CMPLX) then
      do i = 1, na
        if (nd(a(i))%ty /= TY_INT .and. nd(a(i))%kd == 8) then
          call warn_at(tk_line(ip - 1), 'cmplx without kind= gives single precision; write cmplx(..., kind=8)')
          exit
        end if
      end do
    end if
    if (kd == 0) kd = 4
    if (id == I_INT) call boz_kind(a(1), kd)
    if ((id == I_IAND .or. id == I_IOR .or. id == I_IEOR) .and. na == 2) then
      call boz_kind(a(1), nd(a(2))%kd)
      call boz_kind(a(2), nd(a(1))%kd)
    end if

    select case (id)
    case (I_KIND)
      n = mk_int(nd(a(1))%kd)
    case (I_SRK)
      if (.not. allconst) call fail('constant arguments expected')
      i = 0
      if (na >= 2) i = nd(a(2))%ival
      if (nd(a(1))%ival <= 6 .and. i <= 37) then
        n = mk_int(4)
      else if (nd(a(1))%ival <= 15 .and. i <= 307) then
        n = mk_int(8)
      else
        n = mk_int(-1)
      end if
      if (na == 3) then
        if (nd(a(3))%ival /= 2) n = mk_int(-5)
      end if
    case (I_SIK)
      if (.not. allconst) call fail('constant arguments expected')
      n = mk_int(4)
      if (nd(a(1))%ival > 9) n = mk_int(8)
      if (nd(a(1))%ival > 18) n = mk_int(-1)
    case (I_LEN)
      if (nd(a(1))%ty /= TY_CHR) call fail('character argument expected')
      if (nd(a(1))%clen >= 0) then
        n = mk_int(nd(a(1))%clen)
      else
        n = mk(N_INTR, TY_INT, 4)
        nd(n)%ival = id
        nd(n)%a = a(1)
      end if
      n = with_kind(n, id, kd)
    case (I_HUGE)
      if (nd(a(1))%ty == TY_INT) then
        n = mk_int(huge(1))
        if (nd(a(1))%kd == 8) n = mk_long(huge(1_i8))
      else if (nd(a(1))%ty /= TY_REAL) then
        call fail('numeric argument expected')
      else if (nd(a(1))%kd == 8) then
        n = mk_real(huge(1.0_dp), 8)
      else
        n = mk_real(real(huge(1.0), kind=dp), 4)
      end if
    case (I_TINY)
      if (nd(a(1))%ty /= TY_REAL) call fail('real argument expected')
      n = mk_real(real(tiny(1.0), kind=dp), 4)
      if (nd(a(1))%kd == 8) n = mk_real(tiny(1.0_dp), 8)
    case (I_EPS)
      if (nd(a(1))%ty /= TY_REAL) call fail('real argument expected')
      n = mk_real(real(epsilon(1.0), kind=dp), 4)
      if (nd(a(1))%kd == 8) n = mk_real(epsilon(1.0_dp), 8)
    case (I_REAL)
      call check_kind(TY_REAL, kd)
      n = value_of(convert(a(1), TY_REAL, kd))
    case (I_DBLE)
      n = value_of(convert(a(1), TY_REAL, 8))
    case (I_INT)
      call check_kind(TY_INT, kd)
      n = value_of(convert(a(1), TY_INT, kd))
    case (I_NINT, I_FLOOR, I_CEIL)
      call check_kind(TY_INT, kd)
      if (nd(a(1))%ty /= TY_REAL) call fail('real argument expected')
      if (allconst) then
        x = nd(a(1))%rval
        select case (id)
        case (I_NINT);  x = anint(x)
        case (I_FLOOR)
          if (aint(x) > x) x = x - 1
          x = aint(x)
        case default
          if (aint(x) < x) x = x + 1
          x = aint(x)
        end select
        n = mk_integer(int_check(x, kd), kd)
      else
        n = mk_intr(id, TY_INT, kd, a, 1)
      end if
    case (I_SIZE)
      n = with_kind(size_node(a, na), id, kd)
    case (I_ALLOCATED)
      if (nd(a(1))%op /= N_VAR) call fail("'allocated' needs an allocatable variable")
      if (.not. (grows(nd(a(1))%sym) .or. sy(nd(a(1))%sym)%coalloc)) call fail("'allocated' needs an allocatable variable")
      n = mk_intr(id, TY_LOG, 4, a, na)
      nd(n)%rank = 0
    case (I_SAME_TYPE, I_EXTENDS)
      do k = 1, 2
        if (nd(a(k))%ty /= TY_DER) call fail("the arguments of '" // trim(iname(id)) // "' must be of derived type")
        if (nd(a(k))%rank > 0 .and. .not. (is_variable(a(k)))) &
          call fail("array arguments of '" // trim(iname(id)) // "' must be variables")
      end do
      n = mk_intr(id, TY_LOG, 4, a, na)
      nd(n)%rank = 0
    case (I_ASSOCIATED)
      if (na < 1 .or. na > 2) call wrong_args(id)
      if (is_proc_pointer(a(1))) then
        if (na == 2) then
          if (nd(a(2))%op /= N_PROC .and. .not. is_proc_pointer(a(2))) &
            call fail("the second argument of 'associated' must be a procedure")
        end if
        n = mk_intr(id, TY_LOG, 4, a, na)
        nd(n)%rank = 0
        return
      end if
      if (.not. is_pointer(a(1))) call fail("the first argument of 'associated' must be a pointer")
      if (na == 2) then
        if (.not. is_target(a(2))) call fail("the second argument of 'associated' must be a pointer or a target")
        if (.not. may_share(a(1), a(2)) .or. nd(a(1))%rank /= nd(a(2))%rank) &
          call fail("the arguments of 'associated' differ in type or rank")
      end if
      n = mk_intr(id, TY_LOG, 4, a, na)
      nd(n)%rank = 0
    case (I_LBOUND, I_UBOUND)
      if (na == 2) then
        n = bound_node(id, a)
      else
        if (nd(a(1))%rank == 0) call fail("'" // trim(iname(id)) // "' needs an array")
        n = 0
        k = 0
        do i = 1, nd(a(1))%rank
          a(2) = mk_int(i)
          if (is_whole_array(a(1))) then
            amin = bound_node(id, a)
          else if (id == I_UBOUND) then
            amin = extent_node(a(1), i)
          else
            amin = mk_int(1)
          end if
          if (k == 0) then
            n = amin
          else
            nd(k)%next = amin
          end if
          k = amin
        end do
        n = mk_arrc(n, nd(a(1))%rank, TY_INT, 4, 0)
      end if
      n = with_kind(n, id, kd)
    case (I_AIMAG, I_CONJG)
      if (nd(a(1))%ty /= TY_CPX) call fail("argument of '" // trim(iname(id)) // "' must be complex")
      if (id == I_AIMAG) then
        n = mk_part(a(1), 1)
      else if (allconst) then
        n = mk_cpx(nd(a(1))%a, mk_neg(nd(a(1))%b))
      else
        n = mk_intr(id, TY_CPX, nd(a(1))%kd, a, na)
      end if
    case (I_CMPLX)
      call check_kind(TY_CPX, kd)
      if (nd(a(1))%ty == TY_CPX) then
        if (na == 2) call fail("'cmplx' of a complex number has no second argument; use kind=")
        n = convert(a(1), TY_CPX, kd)
      else
        k = mk_real(0.0_dp, kd)
        if (na >= 2) then
          if (nd(a(2))%ty /= TY_REAL .and. nd(a(2))%ty /= TY_INT) call fail('numeric argument expected')
          k = convert(a(2), TY_REAL, kd)
        end if
        n = mk_cpx(convert(a(1), TY_REAL, kd), k)
      end if
    case (I_ABS, I_MOD, I_MODULO, I_MIN, I_MAX, I_SIGN)
      if (id == I_ABS .and. nd(a(1))%ty == TY_CPX) then
        if (allconst) then
          x = max(abs(nd(nd(a(1))%a)%rval), abs(nd(nd(a(1))%b)%rval))
          if (x > 0) x = x * sqrt((nd(nd(a(1))%a)%rval / x)**2 + (nd(nd(a(1))%b)%rval / x)**2)
          n = mk_real(x, nd(a(1))%kd)
        else
          n = mk_intr(id, TY_REAL, nd(a(1))%kd, a, na)
        end if
        return
      end if
      do i = 1, na
        if (nd(a(i))%ty /= TY_INT .and. nd(a(i))%ty /= TY_REAL) call fail('numeric argument expected')
        if (nd(a(i))%ty /= nd(a(1))%ty .or. nd(a(i))%kd /= nd(a(1))%kd) &
          call fail("arguments of '" // trim(iname(id)) // "' must have the same type and kind")
      end do
      if (allconst) then
        if (nd(a(1))%ty == TY_INT) then
          n = mk_integer(fold_int(id, a, na), nd(a(1))%kd)
        else
          n = mk_real(fold_real(id, a, na), nd(a(1))%kd)
        end if
      else
        n = mk_intr(id, nd(a(1))%ty, nd(a(1))%kd, a, na)
      end if
    case (I_IAND, I_IOR, I_IEOR, I_NOT, I_ISHFT, I_BTEST)
      do i = 1, na
        if (nd(a(i))%ty /= TY_INT) call fail('integer argument expected')
        if (id <= I_IEOR .and. nd(a(i))%kd /= nd(a(1))%kd) &
          call fail("arguments of '" // trim(iname(id)) // "' must have the same kind")
      end do
      if (allconst .and. id /= I_BTEST) then
        n = mk_integer(fold_int(id, a, na), nd(a(1))%kd)
      else if (id == I_BTEST) then
        call check_bit(a(2), nd(a(1))%kd, 1)
        n = mk_intr(id, TY_LOG, 4, a, na)
      else
        n = mk_intr(id, TY_INT, nd(a(1))%kd, a, na)
      end if
    case (I_IS_END, I_IS_EOR)
      if (nd(a(1))%ty /= TY_INT) call fail('integer argument expected')
      n = mk_cmp(K_EQ, a(1), mk_int(I_IS_END - 1 - id))
    case (I_MERGE)
      if (nd(a(1))%ty /= nd(a(2))%ty .or. nd(a(1))%kd /= nd(a(2))%kd) &
        call fail("arguments of 'merge' must have the same type and kind")
      if (nd(a(1))%ty == TY_DER) call fail("'merge' of " // trim(tyname(nd(a(1))%ty, nd(a(1))%kd)) // ' is not supported yet')
      if (nd(a(3))%ty /= TY_LOG) call fail('logical argument expected')
      n = mk_intr(id, nd(a(1))%ty, nd(a(1))%kd, a, na)
      if (nd(a(1))%ty == TY_CHR) then
        nd(n)%clen = nd(a(1))%clen
        if (nd(a(1))%clen >= 0 .and. nd(a(2))%clen >= 0 .and. nd(a(1))%clen /= nd(a(2))%clen) &
          call fail("the strings for 'merge' differ in length")
        if (nd(a(1))%clen /= nd(a(2))%clen) nd(n)%clen = -1
      end if
    case default                          ! elementary real functions
      if (nd(a(1))%ty == TY_CPX) then
        select case (id)
        case (I_SQRT, I_EXP, I_LOG, I_SIN, I_COS, I_TAN, I_SINH, I_COSH, I_TANH)
          n = mk_intr(id, TY_CPX, nd(a(1))%kd, a, na)
        case default
          call fail("'" // trim(iname(id)) // "' of complex numbers is not supported yet")
          n = 0
        end select
        return
      end if
      do i = 1, na
        if (nd(a(i))%ty /= TY_REAL) call fail("argument of '" // trim(iname(id)) // "' must be real")
        if (nd(a(i))%kd /= nd(a(1))%kd) call fail('arguments must have the same kind')
      end do
      k = id
      if (id == I_ATAN .and. na == 2) k = I_ATAN2
      if (allconst) then
        n = mk_real(fold_real(k, a, na), nd(a(1))%kd)
      else
        n = mk_intr(k, TY_REAL, nd(a(1))%kd, a, na)
      end if
    end select
  end function intrinsic_ref

  ! Place of the argument kind, which is only allowed as a keyword: a plain number at the end of the arguments is easily
  ! taken for something else
  pure integer function kind_place(id)
    integer, intent(in) :: id
    select case (id)
    case (I_LEN, I_LEN_TRIM, I_ICHAR, I_IACHAR, I_CHAR, I_ACHAR, I_SHAPE, I_AINT, I_ANINT, &
          I_INT, I_NINT, I_FLOOR, I_CEIL, I_REAL);                                          kind_place = 2
    case (I_SIZE, I_LBOUND, I_UBOUND, I_COUNT, I_CMPLX);                                    kind_place = 3
    case (I_INDEX, I_SCAN, I_VERIFY, I_MAXLOC, I_MINLOC);                                   kind_place = 4
    case (I_FINDLOC);                                                                       kind_place = 5
    case default;                                                                           kind_place = MAXARG + 1
    end select
  end function kind_place

  integer function argument_number(list, name) result(k)   ! position of name in a list of words, or 0
    character(len=*), intent(in) :: list, name
    integer :: i
    k = index(' ' // list // ' ', ' ' // trim(name) // ' ')
    if (k == 0) return
    i = k
    k = 1
    do i = 1, i - 1
      if (list(i:i) == ' ') k = k + 1
    end do
  end function argument_number

  integer function derived_number(name) result(k)
    character(len=*), intent(in) :: name
    do k = 1, size(derived)
      if (derived(k)(1:index(derived(k), ' ')-1) == name) return
    end do
    k = 0
  end function derived_number

  ! reference to an intrinsic function that is expressed by others or is a constant; ip is at '('. 0: unknown
  recursive integer function derived_ref(name) result(n)
    character(len=*), intent(in) :: name
    integer :: args(MAXARG), na, a(MAXARG), k, i, kd, ty, op, na0
    character(len=NAMELEN) :: kws(MAXARG), nm
    character(len=32) :: list
    n = 0
    k = derived_number(name)
    if (k == 0) return
    nm = name
    call parse_args(args, kws, na)
    list = adjustl(derived(k)(index(derived(k), ' '):))
    na0 = 0                                ! number of possible arguments
    if (list /= ' ') na0 = argument_number(trim(list) // ' $', '$') - 1
    if (na > na0) call fail("too many arguments for '" // trim(nm) // "'")
    a = 0
    do k = 1, na
      i = k
      if (kws(k) /= ' ') then
        i = argument_number(list, kws(k))
      else if (k == argument_number(list, 'kind')) then
        call fail("the kind of the result of '" // trim(nm) // "' needs a keyword: kind=")
      end if
      if (i == 0) call fail("'" // trim(kws(k)) // "' is not an argument of '" // trim(nm) // "'")
      if (a(i) /= 0) call fail("argument '" // trim(kws(k)) // "' is given twice")
      if (nd(args(k))%op == N_PROC) call bad_argument('procedure')
      a(i) = args(k)
    end do
    if (index(list, ' kind') > 0) na0 = na0 - 1
    if (nm == 'max_rank') na0 = 0
    do k = 1, na0
      if (a(k) == 0) call fail("too few arguments for '" // trim(nm) // "'")
    end do
    kd = 0
    if (index(list, ' kind') > 0 .and. a(2) /= 0) then
      if (nd(a(2))%op /= N_ICON) call fail('kind must be an integer constant')
      kd = nd(a(2))%ival
    end if
    ty = TY_NONE
    if (na0 > 0) ty = nd(a(1))%ty
    select case (nm)
    case ('hypot')
      call both(TY_REAL, 'real')
      if (is_const(a(1)) .and. is_const(a(2))) then
        n = mk_real(fold_real(I_HYPOT, a, 2), nd(a(1))%kd)
      else
        a(1) = mk_cpx(a(1), a(2))
        n = mk_intr(I_ABS, TY_REAL, nd(a(1))%kd, a, 1)
      end if
    case ('shiftl', 'shiftr', 'ibset', 'ibclr', 'ibits')
      do k = 1, na0
        if (nd(a(k))%ty /= TY_INT) call bad_argument('integer')
      end do
      i = nd(a(1))%kd
      call check_bit(a(2), i, merge(1, 0, nm == 'ibset' .or. nm == 'ibclr'))
      if (nm == 'ibits') call check_bit(a(3), i, 0)
      select case (nm)
      case ('shiftl'); n = bit_node(I_ISHFT, a(1), a(2))
      case ('shiftr'); n = bit_node(I_ISHFT, a(1), mk_neg(a(2)))
      case ('ibset');  n = bit_node(I_IOR, a(1), bit_node(I_ISHFT, mk_integer(1_i8, i), a(2)))
      case ('ibclr');  n = bit_node(I_IAND, a(1), bit_node(I_NOT, bit_node(I_ISHFT, mk_integer(1_i8, i), a(2)), 0))
      case default
        n = bit_node(I_IAND, bit_node(I_ISHFT, a(1), mk_neg(a(2))), &
                     bit_node(I_NOT, bit_node(I_ISHFT, mk_integer(-1_i8, i), a(3)), 0))
      end select
    case ('maskl', 'maskr')
      if (ty /= TY_INT) call bad_argument('integer')
      if (kd == 0) kd = 4
      call check_kind(TY_INT, kd)
      if (nm == 'maskl') then
        n = bit_node(I_ISHFT, mk_integer(-1_i8, kd), mk_bin(N_SUB, mk_int(8 * kd), convert(a(1), TY_INT, 4)))
      else
        n = bit_node(I_NOT, bit_node(I_ISHFT, mk_integer(-1_i8, kd), a(1)), 0)
      end if
    case ('bge', 'bgt', 'ble', 'blt')      ! the sign bit is changed
      if (ty /= TY_INT .or. nd(a(2))%ty /= TY_INT) call bad_argument('integer')
      if (nd(a(1))%kd /= nd(a(2))%kd) then
        do k = 1, 2
          if (nd(a(k))%kd /= 8) a(k) = bit_node(I_IAND, convert(a(k), TY_INT, 8), mk_long(4294967295_i8))
        end do
      end if
      do k = 1, 2
        if (nd(a(k))%kd == 8) then
          a(k) = bit_node(I_IEOR, a(k), mk_long(-huge(1_i8) - 1))
        else
          a(k) = bit_node(I_IEOR, a(k), mk_int(-huge(1) - 1))
        end if
      end do
      n = mk_cmp(comparison(nm(2:3)), a(1), a(2))
    case ('lge', 'lgt', 'lle', 'llt')
      call both(TY_CHR, 'character')
      n = mk_cmp(comparison(nm(2:3)), a(1), a(2))
    case ('dim')
      if (ty /= TY_INT) then
        call both(TY_REAL, 'integer or real')
        op = mk_real(0.0_dp, nd(a(1))%kd)
      else
        call both(TY_INT, 'integer or real')
        op = mk_integer(0_i8, nd(a(1))%kd)
      end if
      a(1) = mk_bin(N_SUB, a(1), a(2))
      a(2) = op
      if (.not. is_const(a(1))) then
        n = mk_intr(I_MAX, ty, nd(a(1))%kd, a, 2)
      else if (ty == TY_INT) then
        n = mk_integer(max(nd(a(1))%lval, 0_i8), nd(a(1))%kd)
      else
        n = mk_real(max(nd(a(1))%rval, 0.0_dp), nd(a(1))%kd)
      end if
    case ('dprod')
      call both(TY_REAL, 'real(4)')
      if (nd(a(1))%kd /= 4) call bad_argument('real(4)')
      n = mk_bin(N_MUL, convert(a(1), TY_REAL, 8), convert(a(2), TY_REAL, 8))
    case ('logical')
      if (ty /= TY_LOG) call bad_argument('logical')
      if (kd == 0) kd = 4
      call check_kind(TY_LOG, kd)
      n = a(1)
    case ('digits')
      if (ty == TY_INT) then
        n = mk_int(8 * nd(a(1))%kd - 1)
      else
        n = mk_int(by_kind(TY_REAL, 24, 53))
      end if
    case ('precision'); n = mk_int(by_kind(TY_REAL, 6, 15))
    case ('range')
      if (ty == TY_INT) then
        n = mk_int(by_kind(TY_INT, 9, 18))
      else
        n = mk_int(by_kind(TY_REAL, 37, 307))
      end if
    case ('maxexponent'); n = mk_int(by_kind(TY_REAL, 128, 1024))
    case ('minexponent'); n = mk_int(by_kind(TY_REAL, -125, -1021))
    case ('radix')
      if (.not. numeric(ty)) call bad_argument('integer or real')
      n = mk_int(2)
    case ('bit_size'); n = mk_integer(int(by_kind(TY_INT, 32, 64), kind=i8), nd(a(1))%kd)
    case ('storage_size')
      if (is_class(a(1))) call fail("'storage_size' of a polymorphic object is not supported yet")
      if (ty == TY_CHR .and. nd(a(1))%clen < 0) then
        n = mk(N_INTR, TY_INT, 4)
        nd(n)%ival = I_LEN
        nd(n)%a = a(1)
        n = mk_bin(N_MUL, n, mk_int(8))
      else
        n = mk_int(8 * type_size(ty, nd(a(1))%kd, nd(a(1))%clen))
      end if
      if (kd /= 0) then
        call check_kind(TY_INT, kd)
        n = convert(n, TY_INT, kd)
      end if
    case ('selected_char_kind')
      if (ty /= TY_CHR .or. nd(a(1))%op /= N_SCON) call bad_argument('constant character')
      list = ' '
      do i = 1, min(len(list), nd(a(1))%clen)
        list(i:i) = data_char(nd(a(1))%ival + i)
        if (list(i:i) >= 'a' .and. list(i:i) <= 'z') list(i:i) = achar(iachar(list(i:i)) - 32)
      end do
      n = mk_int(merge(1, -1, list == 'ASCII' .or. list == 'DEFAULT'))
    case ('rank'); n = mk_int(nd(a(1))%rank)
    case ('max_rank')                      ! of iso_fortran_env
      k = 0
      if (a(1) /= 0) then
        if (nd(a(1))%op /= N_ICON) call fail('the corank must be an integer constant')
        k = nd(a(1))%ival
      end if
      n = mk_int(MAXRANK)
      if (k > 0) n = mk_int(-huge(1))      ! no coarrays here
      if (k < 0) call fail('the corank cannot be negative')
    case ('is_contiguous')
      if (nd(a(1))%rank == 0) call bad_argument('array')
      if (.not. is_whole_array(a(1))) call fail("'is_contiguous' is only supported for whole arrays")
      if (strided(nd(a(1))%sym)) call fail("'is_contiguous' of a pointer or assumed-shape array is not supported yet")
      n = mk_log(.true.)
    case ('compiler_version', 'compiler_options')
      if (nm == 'compiler_version') then
        n = string_node('enfor 1.4.0')
      else
        n = string_node(trim(option_text))
      end if
    end select
  contains
    subroutine bad_argument(what)
      character(len=*), intent(in) :: what
      call fail("wrong argument for '" // trim(nm) // "': " // trim(what) // ' expected')
    end subroutine bad_argument
    subroutine both(t, what)               ! two arguments of type t and of the same kind
      integer, intent(in) :: t
      character(len=*), intent(in) :: what
      if (nd(a(1))%ty /= t .or. nd(a(2))%ty /= t) call bad_argument(what)
      if (nd(a(1))%kd /= nd(a(2))%kd) call fail("arguments of '" // trim(nm) // "' must have the same type and kind")
    end subroutine both
    integer function by_kind(t, single, double)
      integer, intent(in) :: t, single, double
      if (ty /= t .and. .not. (ty == TY_CPX .and. t == TY_REAL .and. (nm == 'precision' .or. nm == 'range'))) &
        call bad_argument(merge('integer', 'real   ', t == TY_INT))
      by_kind = merge(double, single, nd(a(1))%kd == 8)
    end function by_kind
  end function derived_ref

  integer function comparison(s)
    character(len=2), intent(in) :: s
    integer, parameter :: codes(4) = [K_GE, K_GT, K_LE, K_LT]
    comparison = codes((index('gegtlelt', s) + 1) / 2)
  end function comparison

  integer function bit_node(id, x, y)      ! iand, ior, ieor, ishft, not; y is of the same kind or a shift
    integer, intent(in) :: id, x, y
    integer :: a(MAXARG), na
    a = 0
    a(1) = x
    a(2) = y
    na = merge(1, 2, y == 0)
    if (y /= 0 .and. id /= I_ISHFT) then
      if (nd(x)%kd /= nd(y)%kd) call fail('the arguments must have the same kind')
    end if
    if (is_const(x) .and. (y == 0 .or. is_const(max(y, 1)))) then
      bit_node = mk_integer(fold_int(id, a, na), nd(x)%kd)
    else
      bit_node = mk_intr(id, TY_INT, nd(x)%kd, a, na)
    end if
  end function bit_node

  integer function string_node(s) result(n)
    character(len=*), intent(in) :: s
    integer :: i
    n = mk(N_SCON, TY_CHR, 1)
    nd(n)%ival = ndata
    nd(n)%clen = len_trim(s)
    do i = 1, len_trim(s)
      call data_byte(s(i:i))
    end do
  end function string_node

  ! intrinsic functions that the compiler can only translate for the usual arguments: the others are left to
  ! the library. 0: nothing to do
  recursive integer function library_form(id, a, na, dim, mask, back) result(n)
    integer, intent(in) :: id, a(MAXARG), na, dim, mask, back
    integer :: args(MAXARG), m, q, first, k, b(MAXARG)
    character(len=NAMELEN) :: kws(MAXARG), nm
    logical :: wanted
    n = 0
    kws = ' '
    nm = trim(iname(id)) // '_'
    args = a
    m = na
    if (dim /= 0) then
      m = m + 1
      args(m) = dim
      kws(m) = 'dim'
    end if
    select case (id)
    case (I_MAXLOC, I_MINLOC, I_FINDLOC)
      do k = merge(3, 2, id == I_FINDLOC), na
        if (nd(a(k))%ty == TY_INT .and. nd(a(k))%rank == 0) call dim_missing(iname(id))
      end do
      wanted = nd(a(1))%rank > 1
      if (id /= I_FINDLOC .and. back /= 0) wanted = .true.
      if (id == I_FINDLOC .and. back /= 0) wanted = wanted .or. nd(max(back, 1))%op /= N_LCON
    case (I_NORM2)
      if (na == 2) call dim_missing(iname(id))
      wanted = m == 2
    case (I_SUM, I_PRODUCT, I_MAXVAL, I_MINVAL, I_COUNT, I_ANY, I_ALL)       ! a variable dim
      wanted = .false.
      if (dim /= 0) wanted = nd(dim)%op /= N_ICON .and. nd(dim)%rank == 0 .and. nd(a(1))%rank > 1
    case (I_PACK)
      wanted = m == 3 .or. (m == 2 .and. mask /= 0)
    case (I_RESHAPE)                       ! with pad or order; the source as a vector
      wanted = na > 2
      if (wanted) then
        k = const_ext(a(2), 1)
        if (nd(a(1))%rank == 0 .or. dim /= 0 .or. mask /= 0 .or. back /= 0 .or. na > 4) call wrong_args(id)
        if (k < 1 .or. k > 3) call fail("'reshape' with pad or order is only supported for a shape of 1 to 3 elements")
        if (nd(a(1))%rank > 1) args(1) = mk_xform(I_PACK, nd(a(1))%ty, nd(a(1))%kd, 1, a(1), mk_log(.true.))
        nm = 'reshape_' // achar(48 + k)
        args(2) = convert(a(2), TY_INT, merge(8, 4, x64))
        m = 2
        do k = 3, na
          if (a(k) == 0) cycle
          m = m + 1
          args(m) = a(k)
          kws(m) = merge('pad  ', 'order', k == 3)
        end do
      end if
    case (I_SIZE, I_LBOUND, I_UBOUND)
      wanted = .false.
      if (m == 2) wanted = nd(args(2))%op /= N_ICON .and. nd(args(2))%rank == 0 .and. &
                           nd(args(2))%ty == TY_INT .and. nd(a(1))%rank > 0
      if (wanted) then                     ! element dim of all sizes or bounds
        b = 0
        b(1) = a(1)
        first = 0
        q = 0
        do k = 1, nd(a(1))%rank
          b(2) = mk_int(k)
          if (id == I_SIZE) then
            n = extent_node(a(1), k)
          else
            n = bound_node(id, b)
          end if
          if (q == 0) then
            first = n
          else
            nd(q)%next = n
          end if
          q = n
        end do
        n = 0
        args(1) = mk_arrc(first, nd(a(1))%rank, TY_INT, 4, 0)
        if (x64) args(1) = convert(widened(args(1)), TY_INT, 8)
        kws(2) = ' '
        nm = 'pick_dimension'
      end if
    case default
      wanted = .false.
    end select
    if (.not. wanted) return
    if (mask /= 0) then
      m = m + 1
      args(m) = mask
      kws(m) = 'mask'
    end if
    if (back /= 0) then
      m = m + 1
      args(m) = back
      kws(m) = 'back'
    end if
    q = library_symbol(nm)
    if (q == 0) return
    q = resolve(nm, args, kws, m)
    if (q == 0) call fail("no specific function of '" // trim(iname(id)) // "' fits " // type_list(args, m))
    call bind_args(sy(q)%proc, args, kws, m, first)
    n = call_node(q, first)
  end function library_form

  integer function with_kind(n, id, kd)    ! the kind= argument of functions with an integer result
    integer, intent(in) :: n, id, kd
    integer :: wide
    with_kind = n
    if ((kd == 0 .or. kd == 4) .and. check_sizes .and. x64) then
      if (nd(n)%rank == 0 .and. any(nd(n)%op == [N_ADD, N_SUB, N_MUL, N_EXT, N_LBD, N_SIZE, N_RED]) .and. &
          (id == I_SIZE .or. id == I_UBOUND .or. id == I_LBOUND .or. id == I_COUNT)) then
        wide = widened(n)
        with_kind = mk(N_CVT, TY_INT, 4)
        nd(with_kind)%call = nd(n)%call
        nd(with_kind)%a = wide
        nd(with_kind)%ival = MUST_FIT
      end if
    end if
    if (kd == 0 .or. ((id == I_ACHAR .or. id == I_CHAR) .and. kd == 1) .or. with_kind /= n) return
    select case (id)
    case (I_LEN, I_SIZE, I_LBOUND, I_UBOUND, I_COUNT, I_SHAPE, I_MAXLOC, I_MINLOC, I_FINDLOC, I_INDEX, I_SCAN, &
          I_VERIFY, I_LEN_TRIM, I_IACHAR, I_ICHAR)
      call check_kind(TY_INT, kd)
      if (x64 .and. kd == 8) with_kind = widened(n)
      with_kind = convert(with_kind, TY_INT, kd)
    case default
      call wrong_args(id)
    end select
  end function with_kind

  ! sizes, bounds and positions are calculated with 64 bits, so that arrays can have more than 2**31 - 1 elements
  recursive integer function widened(n) result(r)
    integer, intent(in) :: n
    integer :: k, last, next
    r = n
    if (nd(n)%ty /= TY_INT .or. nd(n)%kd /= 4) return
    select case (nd(n)%op)
    case (N_ADD, N_SUB, N_MUL)
      if (nd(n)%rank == 0) r = mk_bin(nd(n)%op, widened(nd(n)%a), widened(nd(n)%b))
    case (N_EXT, N_LBD, N_SIZE)
      nd(n)%kd = 8
    case (N_RED)
      if (any(nd(n)%ival == [I_COUNT, I_MAXLOC, I_MINLOC, I_FINDLOC])) nd(n)%kd = 8
    case (N_ARRC)
      last = 0
      k = nd(n)%a
      do while (k /= 0)
        if (nd(k)%op == N_IDO .or. nd(k)%rank > 0) return
        k = nd(k)%next
      end do
      k = nd(n)%a
      do while (k /= 0)
        next = nd(k)%next
        k = convert(widened(k), TY_INT, 8)
        nd(k)%next = next
        if (last == 0) then
          nd(n)%a = k
        else
          nd(last)%next = k
        end if
        last = k
        k = next
      end do
      nd(n)%kd = 8
    end select
  end function widened

  logical function may_share(a, b)         ! could pointer a have the target b?
    integer, intent(in) :: a, b
    may_share = same_type(nd(a)%ty, nd(a)%kd, nd(b)%ty, nd(b)%kd)
    if (may_share) return
    if (nd(a)%ty == TY_DER .and. nd(b)%ty == TY_DER) may_share = extends(nd(a)%kd, nd(b)%kd) .or. extends(nd(b)%kd, nd(a)%kd)
    if (nd(a)%ty == TY_DER .and. nd(a)%kd == ANY_TYPE) may_share = .true.
  end function may_share

  integer function mk_intr(id, ty, kd, a, na)
    integer, intent(in) :: id, ty, kd, na, a(MAXARG)
    integer :: i, k
    mk_intr = mk(N_INTR, ty, kd)
    nd(mk_intr)%ival = id
    nd(mk_intr)%a = a(1)
    nd(mk_intr)%rank = nd(a(1))%rank
    do i = 2, na
      if (nd(a(i))%rank > 0) nd(mk_intr)%rank = nd(a(i))%rank
      k = common_rank(a(i-1), a(i))
      if (nd(a(1))%rank > 0) k = common_rank(a(1), a(i))
    end do
    do i = 1, na
      if (i < na) nd(a(i))%next = a(i+1)
      if (nd(a(i))%call) nd(mk_intr)%call = .true.
    end do
  end function mk_intr

  integer function size_node(a, na)
    integer, intent(in) :: a(MAXARG), na
    integer :: s, d, d1, d2, m
    if (nd(a(1))%rank == 0) call fail("'size' needs an array")
    if (.not. is_whole_array(a(1))) then
      size_node = mk(N_SIZE, TY_INT, 4)
      nd(size_node)%a = a(1)
      nd(size_node)%call = .true.
      if (na == 2) then
        if (nd(a(2))%op /= N_ICON) call fail("dim of 'size' must be constant")
        nd(size_node)%ival = nd(a(2))%ival
        if (nd(a(2))%ival < 1 .or. nd(a(2))%ival > nd(a(1))%rank) call fail("dim of 'size' is out of range")
      end if
      return
    end if
    s = nd(a(1))%sym
    d1 = 1
    d2 = sy(s)%rank
    if (na == 2) then
      if (nd(a(2))%op /= N_ICON) call fail("dim of 'size' must be constant")
      d1 = nd(a(2))%ival
      if (d1 < 1 .or. d1 > d2) call fail("dim of 'size' is out of range")
      d2 = d1
    end if
    if (sy(s)%assumed_size .and. d2 == sy(s)%rank) call fail('the size of an assumed-size array is unknown')
    size_node = mk_int(1)
    do d = d1, d2
      if (sy(s)%constshape) then
        m = mk_int(sy(s)%ext(d))
      else
        m = mk(N_EXT, TY_INT, 4)
        nd(m)%sym = s
        nd(m)%bind = nd(a(1))%bind
        nd(m)%ival = d
      end if
      size_node = mk_bin(N_MUL, size_node, m)
    end do
  end function size_node

  ! size of an array expression in dimension d, which may be asked for several times: without evaluating n
  recursive integer function extent_node(n, d) result(e)
    integer, intent(in) :: n, d
    integer :: a(MAXARG), i
    e = 0
    if (is_whole_array(n)) then
      a = 0
      a(1) = n
      a(2) = mk_int(d)
      e = size_node(a, 2)
      return
    end if
    if (const_ext(n, d) >= 0) then
      e = mk_int(const_ext(n, d))
      return
    end if
    select case (nd(n)%op)
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_POW, N_CMP, N_AND, N_OR, N_EQV, N_NEQV, N_CPX)
      i = nd(n)%a
      if (nd(i)%rank == 0) i = nd(n)%b
      e = extent_node(i, d)
    case (N_NEG, N_NOT, N_CVT, N_PAREN)
      e = extent_node(nd(n)%a, d)
    case (N_INTR)
      i = nd(n)%a
      do while (nd(i)%rank == 0)
        i = nd(i)%next
      end do
      e = extent_node(i, d)
    case default
      if (nd(n)%call .and. nd(n)%rank > 1) &
        call fail("'shape', 'ubound', and 'size' with a variable dim, would call the function more than once here; " // &
                  "use 'associate' to give the expression a name")
      a = 0
      a(1) = n
      a(2) = mk_int(d)
      e = size_node(a, 2)
    end select
  end function extent_node

  ! character functions and present
  integer function string_intrinsic(id, a, na0, back0)
    integer, intent(in) :: id, na0, back0
    integer, intent(inout) :: a(MAXARG)
    integer :: n, na, i, k, t
    logical :: ok
    na = na0
    select case (id)
    case (I_PRESENT)
      if (na /= 1) call wrong_args(id)
      if (inline_depth > 0 .and. is_constant(a(1))) then   ! the argument is a constant in this call, see inline_body
        string_intrinsic = mk_log(.true.)
        return
      end if
      ok = nd(a(1))%op == N_VAR .and. nd(a(1))%bind == 0
      if (ok) then
        i = sy(nd(a(1))%sym)%given
        if (i == 0 .and. inline_depth > 0 .and. .not. sy(nd(a(1))%sym)%optional) i = 1       ! see alias
        if (i > 0) then
          string_intrinsic = mk_log(i == 1)
          return
        end if
      end if
      if (ok) ok = sy(nd(a(1))%sym)%optional
      if (.not. ok) call fail("'present' needs an optional argument")
      n = mk(N_INTR, TY_LOG, 4)
      nd(n)%ival = id
      nd(n)%a = a(1)
    case (I_ACHAR, I_CHAR)
      if (na /= 1) call wrong_args(id)
      if (nd(a(1))%ty /= TY_INT) call fail("'" // trim(iname(id)) // "' needs an integer")
      if (nd(a(1))%op == N_ICON) then
        if (nd(a(1))%ival < 0 .or. nd(a(1))%ival > 255) call fail('character code out of range')
        n = mk(N_SCON, TY_CHR, 1)
        nd(n)%ival = ndata
        nd(n)%clen = 1
        call data_byte(achar(nd(a(1))%ival))
      else
        n = mk_intr(I_ACHAR, TY_CHR, 1, a, 1)
        nd(n)%clen = 1
      end if
    case default
      if (na < 1) call wrong_args(id)
      if (nd(a(1))%ty /= TY_CHR) call fail("'" // trim(iname(id)) // "' needs a character argument")
      select case (id)
      case (I_NEW_LINE)
        n = mk(N_SCON, TY_CHR, 1)
        nd(n)%ival = ndata
        nd(n)%clen = 1
        call data_byte(achar(10))
      case (I_TRIM, I_ADJUSTL, I_ADJUSTR)
        if (na /= 1 .or. back0 /= 0) call wrong_args(id)
        if (id == I_TRIM) call need_scalar(a(1))
        if (id == I_TRIM .and. nd(a(1))%op == N_SCON) then
          n = mk(N_SCON, TY_CHR, 1)
          nd(n)%ival = nd(a(1))%ival
          nd(n)%clen = trimmed(a(1))
        else
          n = mk_intr(id, TY_CHR, 1, a, 1)
          nd(n)%clen = nd(a(1))%clen
          if (id == I_TRIM) nd(n)%clen = -1
        end if
      case (I_REPEAT)
        if (na /= 2) call wrong_args(id)
        call need_scalar(a(1))
        call triplet_part(a(2))
        if (nd(a(1))%op == N_SCON .and. nd(a(2))%op == N_ICON) then
          n = mk(N_SCON, TY_CHR, 1)
          nd(n)%ival = ndata
          nd(n)%clen = nd(a(1))%clen * max(0, nd(a(2))%ival)
          do k = 1, nd(a(2))%ival
            do i = 1, nd(a(1))%clen
              call data_byte(data_char(nd(a(1))%ival + i))
            end do
          end do
        else
          n = mk_intr(id, TY_CHR, 1, a, 2)
          nd(n)%clen = -1
          if (nd(a(2))%op == N_ICON .and. nd(a(1))%clen >= 0) nd(n)%clen = nd(a(1))%clen * max(0, nd(a(2))%ival)
        end if
      case (I_LEN_TRIM)
        if (na /= 1) call wrong_args(id)
        if (nd(a(1))%op == N_SCON) then
          n = mk_int(trimmed(a(1)))
        else
          n = mk_intr(id, TY_INT, 4, a, 1)
        end if
      case (I_IACHAR, I_ICHAR)
        if (na /= 1) call wrong_args(id)
        if (nd(a(1))%clen >= 0 .and. nd(a(1))%clen /= 1) call fail("'" // trim(iname(id)) // "' needs a single character")
        if (nd(a(1))%op == N_SCON) then
          n = mk_int(iachar(data_char(nd(a(1))%ival + 1)))
        else
          n = mk_intr(I_IACHAR, TY_INT, 4, a, 1)
        end if
      case default                         ! index, scan, verify
        t = back0
        if (na == 3 .and. t == 0) then
          t = a(3)
          na = 2
        end if
        if (na /= 2) call wrong_args(id)
        if (nd(a(2))%ty /= TY_CHR) call wrong_args(id)
        if (t == 0) t = mk_log(.false.)
        if (nd(t)%ty /= TY_LOG) call wrong_args(id)
        a(3) = t
        n = mk_intr(id, TY_INT, 4, a, 3)
      end select
    end select
    string_intrinsic = n
  end function string_intrinsic

  integer function trimmed(n)              ! length of a string constant without trailing blanks
    integer, intent(in) :: n
    trimmed = nd(n)%clen
    do while (trimmed > 0)
      if (data_char(nd(n)%ival + trimmed) /= ' ') exit
      trimmed = trimmed - 1
    end do
  end function trimmed

  ! sum, matmul, reshape, ... : a(1:na) positional arguments, dim and mask from keywords
  integer function array_intrinsic(id, a, na0, dim0, mask0)
    integer, intent(in) :: id, na0, dim0, mask0
    integer, intent(inout) :: a(MAXARG)
    integer :: n, na, dim, mask, ty, kd, r, d, last, k
    na = na0
    dim = dim0
    mask = mask0
    n = 0
    select case (id)
    case (I_SUM, I_PRODUCT, I_MAXVAL, I_MINVAL, I_COUNT, I_ANY, I_ALL, I_MAXLOC, I_MINLOC)
      if (na < 1 .or. na > 3) call wrong_args(id)
      do k = 2, na
        if (nd(a(k))%ty == TY_LOG .and. mask == 0 .and. .not. (id >= I_COUNT .and. id <= I_ALL)) then
          mask = a(k)
        else if (nd(a(k))%ty == TY_INT .and. nd(a(k))%rank == 0 .and. dim == 0) then
          call dim_missing(iname(id))
        else
          call wrong_args(id)
        end if
      end do
      r = nd(a(1))%rank
      if (r == 0) call fail("'" // trim(iname(id)) // "' needs an array")
      ty = nd(a(1))%ty
      kd = nd(a(1))%kd
      if (id >= I_COUNT .and. id <= I_ALL) then
        if (ty /= TY_LOG) call fail("'" // trim(iname(id)) // "' needs a logical array")
        if (mask /= 0) call wrong_args(id)
      else if (.not. numeric(ty) .or. (ty == TY_CPX .and. id /= I_SUM .and. id /= I_PRODUCT)) then
        call fail("'" // trim(iname(id)) // "' needs a numeric array")
      end if
      if (mask /= 0) then
        if (nd(mask)%ty /= TY_LOG) call fail('mask must be logical')
        k = common_rank(a(1), mask)
      end if
      d = 0
      if (dim /= 0) then
        if (nd(dim)%op /= N_ICON) call fail('dim must be constant')
        d = nd(dim)%ival
        if (d < 1 .or. d > r) call fail('dim is out of range')
      end if
      if (id == I_COUNT .or. id == I_MAXLOC .or. id == I_MINLOC) then
        ty = TY_INT
        kd = 4
      end if
      if ((id == I_MAXLOC .or. id == I_MINLOC) .and. r > 1) &
        call fail("'" // trim(iname(id)) // "' is only supported for rank-1 arrays so far")
      if (d == 0 .or. r == 1) then
        n = mk(N_RED, ty, kd)
      else
        n = mk(N_XFORM, ty, kd)
        nd(n)%rank = r - 1
        nd(n)%c = d
      end if
      nd(n)%ival = id
      nd(n)%a = a(1)
      nd(n)%b = mask
      nd(n)%call = .true.
      if ((id == I_MAXLOC .or. id == I_MINLOC) .and. d == 0) n = mk_arrc(n, 1, TY_INT, 4, 0)
    case (I_DOT)
      if (na /= 2) call wrong_args(id)
      if (nd(a(1))%rank /= 1 .or. nd(a(2))%rank /= 1) call fail("'dot_product' needs rank-1 arrays")
      if (nd(a(1))%ty == TY_CPX) a(1) = mk_intr(I_CONJG, TY_CPX, nd(a(1))%kd, a, 1)
      a(1) = mk_bin(N_MUL, a(1), a(2))
      n = array_intrinsic_sum(a(1))
    case (I_NORM2)
      if (na /= 1) call wrong_args(id)
      if (nd(a(1))%rank == 0 .or. nd(a(1))%ty /= TY_REAL) call fail("'norm2' needs a real array")
      a(1) = mk_bin(N_POW, a(1), mk_int(2))
      a(1) = array_intrinsic_sum(a(1))
      n = mk_intr(I_SQRT, TY_REAL, nd(a(1))%kd, a, 1)
    case (I_MATMUL)
      if (na /= 2) call wrong_args(id)
      if (.not. (numeric(nd(a(1))%ty) .and. numeric(nd(a(2))%ty))) call fail("'matmul' needs numeric arrays")
      r = nd(a(1))%rank + nd(a(2))%rank - 2
      if (nd(a(1))%rank == 0 .or. nd(a(2))%rank == 0 .or. nd(a(1))%rank > 2 .or. nd(a(2))%rank > 2 .or. r == 0) &
        call fail("wrong ranks for 'matmul'")
      d = const_ext(a(1), nd(a(1))%rank)
      k = const_ext(a(2), 1)
      if (d >= 0 .and. k >= 0 .and. d /= k) call fail("shapes do not fit for 'matmul'")
      ty = max(nd(a(1))%ty, nd(a(2))%ty)
      kd = common_kind(a(1), a(2))
      n = mk_xform(id, ty, kd, r, a(1), a(2))
    case (I_TRANSPOSE)
      if (na /= 1) call wrong_args(id)
      if (nd(a(1))%rank /= 2) call fail("'transpose' needs a rank-2 array")
      n = mk_xform(id, nd(a(1))%ty, nd(a(1))%kd, 2, a(1), 0)
    case (I_RESHAPE)
      if (na /= 2) call wrong_args(id)
      if (nd(a(1))%rank == 0) call fail("'reshape' needs an array")
      if (nd(a(2))%rank /= 1 .or. nd(a(2))%ty /= TY_INT) call fail("shape of 'reshape' must be a rank-1 integer array")
      r = const_ext(a(2), 1)
      if (r < 1 .or. r > MAXRANK) call fail("the size of the shape of 'reshape' must be a constant from 1 to 15")
      n = mk_xform(id, nd(a(1))%ty, nd(a(1))%kd, r, a(1), convert(a(2), TY_INT, 4))
      call enough_values(n)
    case (I_SPREAD)
      if (dim /= 0 .and. na == 2) then
        a(3) = a(2)
        a(2) = dim
        na = 3
      else if (na == 3) then
        call fail("'spread' needs keywords: spread(source, dim=, ncopies=)")
      end if
      if (na /= 3) call wrong_args(id)
      if (nd(a(1))%rank == MAXRANK) call fail('too many dimensions')
      if (nd(a(2))%op /= N_ICON) call fail('dim must be constant')
      if (nd(a(2))%ival < 1 .or. nd(a(2))%ival > nd(a(1))%rank + 1) call fail('dim is out of range')
      call triplet_part(a(3))
      r = nd(a(1))%rank + 1
      if (r == 1) a(1) = mk_arrc(a(1), 1, nd(a(1))%ty, nd(a(1))%kd, nd(a(1))%clen)
      n = mk_xform(id, nd(a(1))%ty, nd(a(1))%kd, r, a(1), a(3))
      nd(n)%c = nd(a(2))%ival
      if (r == 1) nd(n)%c = -1               ! a repeated scalar
    case (I_PACK)
      if (mask /= 0 .and. na == 1) then
        na = 2
        a(2) = mask
      end if
      if (na /= 2) call wrong_args(id)
      if (nd(a(1))%rank == 0 .or. nd(a(2))%ty /= TY_LOG) call wrong_args(id)
      k = common_rank(a(1), a(2))
      n = mk_xform(id, nd(a(1))%ty, nd(a(1))%kd, 1, a(1), a(2))
    case (I_SHAPE)
      if (na /= 1) call wrong_args(id)
      if (nd(a(1))%rank == 0) then         ! an array without elements
        n = mk_arrc(0, 0, TY_INT, 4, 0)
        array_intrinsic = n
        return
      end if
      last = 0
      r = nd(a(1))%rank
      do d = 1, r
        k = extent_node(a(1), d)
        if (last == 0) then
          n = k
        else
          nd(last)%next = k
        end if
        last = k
      end do
      n = mk_arrc(n, r, TY_INT, 4, 0)
    end select
    array_intrinsic = n
  end function array_intrinsic

  subroutine enough_values(n)              ! are there enough values?
    integer, intent(in) :: n
    integer :: d
    real(dp) :: need, have
    need = 1
    do d = 1, nd(n)%rank
      if (const_ext(n, d) < 0) return
      need = need * const_ext(n, d)
    end do
    have = 1
    do d = 1, nd(nd(n)%a)%rank
      if (const_ext(nd(n)%a, d) < 0) return
      have = have * const_ext(nd(n)%a, d)
    end do
    if (need > have) call fail('not enough values for this shape')
  end subroutine enough_values

  ! transfer(source, mold [, size]): the bits of source as a value of the type of mold
  integer function transfer_node(source, mold, nelem) result(n)
    integer, intent(in) :: source, mold, nelem
    if (nd(mold)%ty == TY_DER .and. nd(mold)%rank == 0 .and. nelem == 0) &
      call fail("'transfer' to a derived type is only supported for arrays")
    if (has_alloc_comp(nd(source)%ty, nd(source)%kd) .or. has_alloc_comp(nd(mold)%ty, nd(mold)%kd)) &
      call fail("'transfer' of types with allocatable components is not possible")
    n = mk_xform(I_TRANSFER, nd(mold)%ty, nd(mold)%kd, 0, source, mold)
    nd(n)%clen = nd(mold)%clen
    nd(n)%sym = nd(mold)%sym
    if (nd(mold)%rank == 0 .and. nelem == 0) then
      nd(n)%op = N_TRANSFER
    else
      nd(n)%rank = 1
      if (nelem /= 0) then
        call need_scalar(nelem)
        if (nd(nelem)%ty /= TY_INT) call wrong_args(I_TRANSFER)
      end if
    end if
    nd(n)%c = nelem
  end function transfer_node

  ! findloc(array, value [, dim] [, mask] [, back]) for rank 1: searches the comparison array == value
  integer function findloc_node(a, na, dim, mask0, back) result(n)
    integer, intent(in) :: a(MAXARG), na, dim, mask0, back
    integer :: k, d, mask
    if (na < 2 .or. na > 4) call wrong_args(I_FINDLOC)
    d = dim
    mask = mask0
    do k = 3, na
      if (nd(a(k))%ty == TY_LOG .and. mask == 0) then
        mask = a(k)
      else if (nd(a(k))%ty == TY_INT .and. d == 0 .and. k == 3) then
        call dim_missing(iname(I_FINDLOC))
      else
        call wrong_args(I_FINDLOC)
      end if
    end do
    if (nd(a(1))%rank /= 1) call fail("'findloc' is only supported for rank-1 arrays so far")
    call need_scalar(a(2))
    if (d /= 0) then
      if (nd(d)%op /= N_ICON) call fail('dim must be constant')
      if (nd(d)%ival /= 1) call fail('dim is out of range')
    end if
    if (mask /= 0) then
      if (nd(mask)%ty /= TY_LOG) call fail('mask must be logical')
      k = common_rank(a(1), mask)
    end if
    if (back /= 0) then
      if (nd(back)%op /= N_LCON) call fail('back must be a constant')
    end if
    n = mk(N_RED, TY_INT, 4)
    nd(n)%ival = I_FINDLOC
    if (nd(a(1))%ty == TY_LOG .and. nd(a(2))%ty == TY_LOG) then
      nd(n)%a = mk_logic(N_EQV, a(1), a(2))
    else
      nd(n)%a = mk_cmp(K_EQ, a(1), a(2))
    end if
    nd(n)%b = mask
    if (back /= 0) nd(n)%c = nd(back)%ival
    nd(n)%call = .true.
    if (d == 0) n = mk_arrc(n, 1, TY_INT, 4, 0)
  end function findloc_node

  integer function array_intrinsic_sum(a)
    integer, intent(in) :: a
    integer :: n
    n = mk(N_RED, nd(a)%ty, nd(a)%kd)
    nd(n)%ival = I_SUM
    nd(n)%a = a
    nd(n)%call = .true.
    array_intrinsic_sum = n
  end function array_intrinsic_sum

  integer function mk_xform(id, ty, kd, rank, a, b)
    integer, intent(in) :: id, ty, kd, rank, a, b
    integer :: n
    if (id /= I_MATMUL .and. id /= I_TRANSFER) then
      if (is_class(a)) call fail("'" // trim(iname(id)) // "' of a polymorphic array is not supported; use select type")
    end if
    n = mk(N_XFORM, ty, kd)
    nd(n)%ival = id
    nd(n)%rank = rank
    nd(n)%a = a
    nd(n)%b = b
    nd(n)%clen = nd(a)%clen
    nd(n)%sym = nd(a)%sym
    nd(n)%call = .true.
    mk_xform = n
  end function mk_xform

  ! dim must be given with its keyword: sum(a, 1) does not show what the number means
  subroutine dim_missing(name)
    character(len=*), intent(in) :: name
    call fail("dim of '" // trim(name) // "' needs a keyword: dim=")
  end subroutine dim_missing

  subroutine mask_missing(name)            ! the same for a mask that may be left out
    character(len=*), intent(in) :: name
    call fail("mask of '" // trim(name) // "' needs a keyword: mask=")
  end subroutine mask_missing

  subroutine wrong_args(id)
    integer, intent(in) :: id
    call fail("wrong arguments for '" // trim(iname(id)) // "'")
  end subroutine wrong_args

  integer function bound_node(id, a)      ! lbound(array, dim), ubound(array, dim)
    integer, intent(in) :: id, a(MAXARG)
    integer :: s, d, e
    if (nd(a(1))%rank == 0) call fail("'" // trim(iname(id)) // "' needs an array")
    if (nd(a(2))%op /= N_ICON) call fail("dim of '" // trim(iname(id)) // "' must be constant")
    d = nd(a(2))%ival
    if (d < 1 .or. d > nd(a(1))%rank) call fail("dim of '" // trim(iname(id)) // "' is out of range")
    if (.not. is_whole_array(a(1))) then   ! sections and other expressions begin at 1
      if (id == I_LBOUND) then
        bound_node = mk_int(1)
      else if (const_ext(a(1), d) >= 0) then
        bound_node = mk_int(const_ext(a(1), d))
      else
        bound_node = size_node(a, 2)
      end if
      return
    end if
    s = nd(a(1))%sym
    if (sy(s)%assumed_size .and. d == sy(s)%rank .and. id == I_UBOUND) &
      call fail('the upper bound of an assumed-size array is unknown')
    if (sy(s)%constshape) then
      bound_node = mk_int(sy(s)%lb(d))
      if (sy(s)%ext(d) == 0 .and. .not. sy(s)%assumed_size) bound_node = mk_int(1)
      if (id == I_UBOUND) bound_node = mk_int(nd(bound_node)%ival + sy(s)%ext(d) - 1)
      return
    end if
    bound_node = mk(N_LBD, TY_INT, 4)
    nd(bound_node)%sym = s
    nd(bound_node)%bind = nd(a(1))%bind
    nd(bound_node)%ival = d
    if (id == I_LBOUND) return
    e = mk(N_EXT, TY_INT, 4)
    nd(e)%sym = s
    nd(e)%bind = nd(a(1))%bind
    nd(e)%ival = d
    bound_node = mk_bin(N_SUB, mk_bin(N_ADD, bound_node, e), mk_int(1))
  end function bound_node

  integer(i8) function fold_int(id, a, na)
    integer, intent(in) :: id, a(MAXARG), na
    integer(i8), parameter :: ones = 4294967295_i8
    integer :: i
    integer(i8) :: x, y
    x = nd(a(1))%lval
    y = 0
    if (na > 1) y = nd(a(2))%lval
    if ((id == I_MOD .or. id == I_MODULO) .and. y == 0) call fail('division by zero')
    select case (id)
    case (I_ABS)
      if (x < 0) x = fold_long(N_SUB, 0_i8, x)
    case (I_MOD, I_MODULO)
      if (y == -1) then
        x = 0
      else if (id == I_MOD) then
        x = mod(x, y)
      else
        x = modulo(x, y)
      end if
    case (I_SIGN);   x = sign(x, y)
    case (I_IAND);   x = iand(x, y)
    case (I_IOR);    x = ior(x, y)
    case (I_IEOR);   x = ieor(x, y)
    case (I_NOT);    x = not(x)
    case (I_ISHFT)
      if (nd(a(1))%kd == 4) x = iand(x, ones)
      if (abs(y) >= 64) then
        x = 0
      else
        x = ishft(x, int(y))
      end if
      if (nd(a(1))%kd == 4) x = iand(x, ones)
      if (nd(a(1))%kd == 4 .and. x > huge(1)) x = x - ones - 1
    case (I_MIN, I_MAX)
      do i = 2, na
        if (id == I_MIN) x = min(x, nd(a(i))%lval)
        if (id == I_MAX) x = max(x, nd(a(i))%lval)
      end do
    end select
    fold_int = x
  end function fold_int

  real(dp) function fold_real(id, a, na)
    use r_math                             ! constants get the same values as at run time
    integer, intent(in) :: id, a(MAXARG), na
    integer :: i
    real(dp) :: x, y
    x = nd(a(1))%rval
    y = 0
    if (na > 1) y = nd(a(2))%rval
    if (id == I_SQRT .and. x < 0) call fail('sqrt of a negative constant')
    if ((id == I_LOG .or. id == I_LOG10) .and. x <= 0) call fail('log of a non-positive constant')
    if ((id == I_MOD .or. id == I_MODULO) .and. .not. (abs(y) > 0)) call fail('division by zero')
    select case (id)
    case (I_ABS);    x = abs(x)
    case (I_MOD);    x = rt_fmod(x, y)
    case (I_MODULO); x = rt_fmodulo(x, y)
    case (I_SIGN);   x = sign(x, y)
    case (I_SQRT);   x = sqrt(x)
    case (I_SIN);    x = rt_sin(x)
    case (I_COS);    x = rt_cos(x)
    case (I_TAN);    x = rt_tan(x)
    case (I_ASIN);   x = rt_asin(x)
    case (I_ACOS);   x = rt_acos(x)
    case (I_ATAN);   x = rt_atan(x)
    case (I_ATAN2);  x = rt_atan2(x, y)
    case (I_EXP);    x = rt_exp(x)
    case (I_LOG);    x = rt_log(x)
    case (I_LOG10);  x = rt_log10(x)
    case (I_SINH);   x = rt_sinh(x)
    case (I_COSH);   x = rt_cosh(x)
    case (I_TANH);   x = rt_tanh(x)
    case (I_HYPOT);  x = rt_hypot(x, y)
    case (I_AINT);   x = aint(x)
    case (I_ANINT);  x = anint(x)
    case (I_MIN, I_MAX)
      do i = 2, na
        if (id == I_MIN) x = min(x, nd(a(i))%rval)
        if (id == I_MAX) x = max(x, nd(a(i))%rval)
      end do
    end select
    fold_real = x
  end function fold_real
end module m_expr
