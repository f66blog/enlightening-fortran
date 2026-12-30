! m_msl - for Macs: the programs that m_gpu makes for Vulkan (SPIR-V) become text in MSL, the language of Metal. macOS
! translates the text when the program runs (see lib/f_metal.f90), so that no tools of Apple are needed here.
!
! Made like m_wgsl, which does the same for browsers: OpLoopMerge makes a loop, OpSelectionMerge an if. Values are
! constants with the numbers of SPIR-V as names; those that are used outside of the braces where they are made become
! variables at the start of the function (hoisted). For that every function is read twice.
!   buffer 0  parameters, 1 to n  the arrays (m1 to mn), n + 1  results of reduce, 30  first iteration and a zero
! MSL is C++: functions see only their arguments, so every one gets the buffers and the variables of the program (E_A),
! and passes them on (E_P). C++ has no loop with a part for continue: the body is in do{...}while(false), where
! continue becomes break and an exit sets e_bN. Additions and multiplications of integers are done without sign, because
! an overflow would be undefined in C++. Where SPIR-V forbids changes of results (NoContraction), they go through
! e_exact, which changes bits by a number that is always 0; but only the program at run time knows this.
! The first line is changed by the program at run time: the digit says whether arrays have their elements side by side.
module m_msl
  implicit none
  private
  public :: to_msl

  integer, parameter :: K_BOOL = 1, K_INT = 2, K_UINT = 3, K_REAL = 4, K_VECTOR = 5, K_ARRAY = 6, K_POINTER = 7, K_OTHER = 8
  integer, parameter :: R_PAR = 1, R_MEM = 2, R_RESULT = 3, R_SHIFT = 4
  type :: id_t
    integer :: kind = 0, base = 0, n = 0       ! of a type: kind, type of the elements (or what is pointed to), number
    integer :: ty = 0                          ! of a value
    logical :: const = .false.
    integer :: bits = 0, high = 0              ! of a constant; high: the upper word of one with 64 bits
    integer :: resource = 0                    ! of a buffer
    integer :: from = 0, i1 = 0, i2 = 0        ! of a pointer: the variable and the indices
    logical :: variable = .false., argument = .false.
    integer :: builtin = 0, binding = -1, spec = -1
    logical :: exact = .false., hoisted = .false.
    integer :: scope = 0
    integer :: at = 0                          ! of a label: its place
  end type id_t
  type(id_t), allocatable :: d(:)
  integer, allocatable :: w(:)                 ! the program
  character(len=1), allocatable :: t(:)        ! the text
  integer :: nt = 0
  logical :: writing = .false., atomics = .false.
  integer :: nscope = 0, scope = 0
  integer, allocatable :: around(:)            ! the scope around a scope
  integer, parameter :: MAXLOOP = 60
  integer :: nloop = 0, l_head(MAXLOOP) = 0, l_merge(MAXLOOP) = 0, l_next(MAXLOOP) = 0
  logical :: l_body(MAXLOOP) = .false.         ! inside of do{...}while(false)
  logical :: failed = .false.
  character(len=60) :: problem = ' '

contains

  subroutine bad(what, number)
    character(len=*), intent(in) :: what
    integer, intent(in) :: number
    character(len=12) :: s
    if (failed) return
    failed = .true.
    write(s, '(i0)') number
    problem = what // ' ' // trim(s)
  end subroutine bad

  ! ---------------------------------------------------------------- text
  subroutine say(s)
    character(len=*), intent(in) :: s
    character(len=1), allocatable :: b(:)
    integer :: i
    if (.not. writing) return
    if (nt + len(s) > size(t)) then
      allocate(b(2 * size(t) + len(s)))
      b(1:nt) = t(1:nt)
      call move_alloc(b, t)
    end if
    do i = 1, len(s)
      t(nt+i) = s(i:i)
    end do
    nt = nt + len(s)
  end subroutine say

  subroutine line(s)
    character(len=*), intent(in) :: s
    call say(s // achar(10))
  end subroutine line

  function number(i) result(r)
    integer, intent(in) :: i
    character(len=:), allocatable :: r
    character(len=12) :: s
    write(s, '(i0)') i
    r = trim(s)
  end function number

  function name(id) result(r)
    integer, intent(in) :: id
    character(len=:), allocatable :: r
    r = 'v' // number(id)
  end function name

  recursive function type_name(id) result(r)
    integer, intent(in) :: id
    character(len=:), allocatable :: r
    select case (d(id)%kind)
    case (K_BOOL)
      r = 'bool'
    case (K_INT)
      r = merge('long', 'int ', d(id)%n == 64)
      r = trim(r)
    case (K_UINT)
      r = merge('ulong', 'uint ', d(id)%n == 64)
      r = trim(r)
    case (K_REAL)
      r = 'float'
    case (K_VECTOR)
      r = type_name(d(id)%base) // number(d(id)%n)
    case (K_ARRAY)
      r = 'array<' // type_name(d(id)%base) // ',' // number(d(id)%n) // '>'
    case (K_POINTER)
      r = 'thread ' // type_name(d(id)%base) // '*'
    case default
      r = 'int'
      call bad('type', id)
    end select
  end function type_name

  logical function signed(id)                  ! integers with sign, or vectors of them
    integer, intent(in) :: id
    signed = d(id)%kind == K_INT
    if (d(id)%kind == K_VECTOR) signed = d(d(id)%base)%kind == K_INT
  end function signed

  function unsigned_name(id) result(r)         ! the same without sign
    integer, intent(in) :: id
    character(len=:), allocatable :: r
    r = 'uint'
    if (d(id)%kind /= K_VECTOR .and. d(id)%n == 64) r = 'ulong'
    if (d(id)%kind == K_VECTOR) r = 'uint' // number(d(id)%n)
  end function unsigned_name

  logical function long(id)                    ! an integer with 64 bits?
    integer, intent(in) :: id
    long = (d(id)%kind == K_INT .or. d(id)%kind == K_UINT) .and. d(id)%n == 64
  end function long

  function constant_text(id) result(r)
    integer, intent(in) :: id
    character(len=:), allocatable :: r
    integer :: v
    integer(8) :: big
    character(len=20) :: s
    v = d(id)%bits
    select case (d(d(id)%ty)%kind)
    case (K_BOOL)
      r = merge('true ', 'false', v /= 0)
      r = trim(r)
    case (K_INT, K_UINT)
      big = v
      if (big < 0) big = big + 4294967296_8
      if (long(d(id)%ty)) big = ior(shiftl(int(d(id)%high, kind=8), 32), big)
      write(s, '(i0)') big
      if (d(d(id)%ty)%kind == K_UINT) then
        if (long(d(id)%ty)) r = 'ulong(' // trim(s) // 'ul)'
        if (.not. long(d(id)%ty)) r = trim(s) // 'u'
      else if (long(d(id)%ty)) then
        r = 'long(' // trim(s) // 'l)'
        if (big == -huge(big) - 1) r = 'long(-9223372036854775807l-1)'
      else if (v == -huge(1) - 1) then
        r = 'int(-2147483647-1)'
      else
        r = '(' // number(v) // ')'
      end if
    case (K_REAL)
      ! the largest and very small numbers are rounded differently, and infinity and NaN have no names
      if (iand(ishft(v, -23), 255) >= 254 .or. (iand(ishft(v, -23), 255) == 0 .and. v /= 0)) then
        r = 'e_bits(' // number(v) // ')'
        if (v == -huge(1) - 1) r = 'e_bits(-2147483647-1)'
      else
        write(s, '(es16.8e2)') transfer(v, 1.0)
        r = '(' // trim(adjustl(s)) // 'f)'
      end if
    case default
      r = '0'
      call bad('constant', id)
    end select
  end function constant_text

  function use(id) result(r)                   ! a value
    integer, intent(in) :: id
    character(len=:), allocatable :: r
    integer :: s
    if (d(id)%const) then
      r = constant_text(id)
      return
    end if
    r = name(id)
    if (writing .or. d(id)%argument .or. d(id)%spec >= 0) return
    s = scope                                  ! is its scope around this one?
    do while (s /= 0 .and. s /= d(id)%scope)
      s = around(s)
    end do
    if (s == 0) d(id)%hoisted = .true.
  end function use

  ! the same, but nobody shall calculate with it before the program runs: errors like an overflow would be fatal
  function hidden(id) result(r)
    integer, intent(in) :: id
    character(len=:), allocatable :: r
    r = use(id)
    if (.not. d(id)%const) return
    select case (d(d(id)%ty)%kind)
    case (K_INT)
      r = 'e_hide(' // r // ')'
      if (long(d(id)%ty)) r = 'e_hide_l(' // use(id) // ')'
    case (K_UINT)
      r = 'e_hide_u(' // r // ')'
      if (long(d(id)%ty)) r = 'ulong(e_hide_l(' // use(id) // '))'
    case (K_REAL)
      r = 'e_exact(' // r // ')'
    end select
  end function hidden

  subroutine define(id, text)                  ! a value gets its name
    integer, intent(in) :: id
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: s, ty
    if (.not. writing) d(id)%scope = scope
    s = text
    if (d(id)%exact) s = 'e_exact(' // text // ')'
    if (d(id)%hoisted) then
      call line(name(id) // '=' // s // ';')
    else
      ty = 'auto'
      if (d(id)%ty > 0) then
        if (d(d(id)%ty)%kind /= 0 .and. d(d(id)%ty)%kind /= K_OTHER) ty = type_name(d(id)%ty)
      end if
      call line('const ' // ty // ' ' // name(id) // '=' // s // ';')
    end if
  end subroutine define

  subroutine open_scope()
    integer, allocatable :: a(:)
    nscope = nscope + 1
    if (nscope > size(around)) then
      allocate(a(2 * size(around)))
      a(1:nscope-1) = around
      call move_alloc(a, around)
    end if
    if (.not. writing) around(nscope) = scope
    scope = nscope
  end subroutine open_scope

  subroutine close_scope(text)
    character(len=*), intent(in) :: text
    if (text /= ' ') call line(text)
    scope = around(scope)
  end subroutine close_scope

  ! ---------------------------------------------------------------- memory
  function place(p) result(r)                  ! what a pointer points to
    integer, intent(in) :: p
    character(len=:), allocatable :: r
    integer :: v
    v = p
    if (d(p)%from /= 0) v = d(p)%from
    select case (d(v)%resource)
    case (R_PAR)
      r = 'par[' // use(d(p)%i2) // ']'
    case (R_MEM)
      r = 'm' // number(d(v)%binding) // '[' // use(d(p)%i2) // ']'
    case (R_RESULT)
      r = 'res[' // use(d(p)%i2) // ']'
    case default
      r = name(v)
      if (d(v)%builtin /= 0) r = 'b' // number(d(v)%builtin)
      if (d(v)%argument) r = '(*' // r // ')'
      if (d(p)%from /= 0) then
        r = r // '[' // use(d(p)%i1) // ']'
        if (d(p)%i2 /= 0) r = r // '[' // use(d(p)%i2) // ']'
      end if
    end select
  end function place

  logical function in_memory(p)                ! atomic?
    integer, intent(in) :: p
    in_memory = .false.
    if (d(p)%from /= 0) in_memory = atomics .and. d(d(p)%from)%resource == R_MEM
  end function in_memory

  function loaded(p, ty) result(r)
    integer, intent(in) :: p, ty
    character(len=:), allocatable :: r
    character(len=:), allocatable :: s
    integer :: v, k
    v = p
    if (d(p)%from /= 0) v = d(p)%from
    if (d(v)%resource == R_SHIFT) then
      r = 'int(u.x)'
    else if (d(v)%resource == R_MEM .and. d(ty)%kind == K_VECTOR) then             ! never executed: groups of 4 words
      r = 'int4('
      do k = 0, 3
        s = 'm' // number(d(v)%binding) // '[4*' // use(d(p)%i2) // '+' // number(k) // ']'
        if (atomics) s = 'atomic_load_explicit(&' // s // ',memory_order_relaxed)'
        r = r // s // merge(',', ')', k < 3)
      end do
    else if (in_memory(p)) then
      r = 'atomic_load_explicit(&' // place(p) // ',memory_order_relaxed)'
    else
      r = place(p)
    end if
  end function loaded

  ! ---------------------------------------------------------------- instructions
  function infix(op) result(r)
    integer, intent(in) :: op
    character(len=2) :: r
    select case (op)
    case (128, 129)
      r = '+'
    case (130, 131)
      r = '-'
    case (132, 133)
      r = '*'
    case (134, 135, 136)
      r = '/'
    case (137, 138)
      r = '%'
    case (164, 170, 180, 181)
      r = '=='
    case (165, 171, 182, 183)
      r = '!='
    case (166, 197)
      r = '|'
    case (167, 199)
      r = '&'
    case (198)
      r = '^'
    case (172, 173, 186, 187)
      r = '>'
    case (174, 175, 190, 191)
      r = '>='
    case (176, 177, 184, 185)
      r = '<'
    case (178, 179, 188, 189)
      r = '<='
    case default
      r = ' '
    end select
  end function infix

  recursive subroutine instruction(p)
    integer, intent(in) :: p
    integer :: op, n, ty, r, a, b, i
    character(len=:), allocatable :: s, x, y
    op = iand(w(p), 65535)
    n = ishft(w(p), -16)
    ty = w(p+1)
    r = 0
    if (n > 2) r = w(p+2)
    select case (op)
    case (12)                                  ! functions of GLSL
      s = ext_name(w(p+4)) // '('
      do i = 5, n - 1
        x = use(w(p+i))
        if (i == 5 .and. all(d(w(p+5:p+n-1))%const)) x = hidden(w(p+i))
        s = s // x
        if (i < n - 1) s = s // ','
      end do
      call define(r, s // ')')
    case (57)                                  ! call
      s = 'f' // number(w(p+3)) // '(E_P'
      do i = 4, n - 1
        a = w(p+i)
        s = s // ','
        if (d(d(a)%ty)%kind == K_POINTER) then
          if (d(a)%argument) then
            s = s // name(a)
          else
            s = s // '&' // place(a)
          end if
        else
          s = s // use(a)
        end if
      end do
      if (d(ty)%kind == K_OTHER) then
        call line(s // ');')
      else
        call define(r, s // ')')
      end if
    case (59, 65)                              ! variables are at the start; pointers are written where they are used
      continue
    case (61)
      call define(r, loaded(w(p+3), ty))
    case (62)
      if (in_memory(w(p+1))) then
        call line('atomic_store_explicit(&' // place(w(p+1)) // ',' // use(w(p+2)) // ',memory_order_relaxed);')
      else
        call line(place(w(p+1)) // '=' // use(w(p+2)) // ';')
      end if
    case (80)
      s = type_name(ty) // merge('{', '(', d(ty)%kind == K_ARRAY)
      do i = 3, n - 1
        s = s // use(w(p+i))
        if (i < n - 1) s = s // ','
      end do
      call define(r, s // merge('}', ')', d(ty)%kind == K_ARRAY))
    case (81)
      s = use(w(p+3))
      do i = 4, n - 1
        s = s // '[' // number(w(p+i)) // ']'
      end do
      call define(r, s)
    case (110)
      call define(r, type_name(ty) // '(' // hidden(w(p+3)) // ')')
    case (113, 114)                            ! integers of another size
      call define(r, type_name(ty) // '(' // hidden(w(p+3)) // ')')
    case (111)
      call define(r, 'float(' // hidden(w(p+3)) // ')')
    case (124)
      if (d(d(w(p+3))%ty)%kind == d(ty)%kind .and. d(ty)%kind /= K_VECTOR) then
        call define(r, use(w(p+3)))
      else
        call define(r, 'as_type<' // type_name(ty) // '>(' // hidden(w(p+3)) // ')')
      end if
    case (126)
      call define(r, 'as_type<' // type_name(ty) // '>(' // unsigned_name(ty) // '(0)-as_type<' // unsigned_name(ty) // &
        '>(' // hidden(w(p+3)) // '))')
    case (127)
      call define(r, '-' // hidden(w(p+3)))
    case (168)
      call define(r, '!' // use(w(p+3)))
    case (200)
      call define(r, '~' // hidden(w(p+3)))
    case (169)
      call define(r, 'select(' // use(w(p+5)) // ',' // use(w(p+4)) // ',' // use(w(p+3)) // ')')
    case (139)                                 ! modulo with the sign of the second one
      call define(r, 'e_modulo(' // use(w(p+3)) // ',' // use(w(p+4)) // ')')
    case (140)
      call define(r, 'fmod(' // use(w(p+3)) // ',' // use(w(p+4)) // ')')
    case (194, 195, 196)
      a = w(p+3)
      b = w(p+4)
      x = hidden(a)
      y = use(b)
      if (d(b)%const) then
        if (d(b)%bits > 31 .or. d(b)%bits < 0) y = hidden(b)
      end if
      if (op == 194) call define(r, 'as_type<' // type_name(ty) // '>(as_type<' // unsigned_name(ty) // '>(' // x // &
        ')>>uint(' // y // '))')
      if (op == 195) call define(r, '(' // x // '>>uint(' // y // '))')
      if (op == 196) call define(r, 'as_type<' // type_name(ty) // '>(as_type<' // unsigned_name(ty) // '>(' // x // &
        ')<<uint(' // y // '))')
    case (224)
      call line('threadgroup_barrier(mem_flags::mem_threadgroup);')
    case (227)
      call define(r, 'atomic_load_explicit(&' // place(w(p+3)) // ',memory_order_relaxed)')
    case (230)
      a = w(p+3)
      call define(r, 'e_exchange(m' // number(d(d(a)%from)%binding) // ',' // use(d(a)%i2) // ',' // use(w(p+8)) // ',' // &
        use(w(p+7)) // ')')
    case (234, 236, 238, 240, 241, 242)
      s = 'atomic_fetch_add_explicit'
      if (op == 236) s = 'atomic_fetch_min_explicit'
      if (op == 238) s = 'atomic_fetch_max_explicit'
      if (op == 240) s = 'atomic_fetch_and_explicit'
      if (op == 241) s = 'atomic_fetch_or_explicit'
      if (op == 242) s = 'atomic_fetch_xor_explicit'
      call define(r, s // '(&' // place(w(p+3)) // ',' // use(w(p+6)) // ',memory_order_relaxed)')
    case default
      if (infix(op) == ' ') then
        call bad('instruction', op)
        return
      end if
      a = w(p+3)
      b = w(p+4)
      x = use(a)
      if (d(a)%const .and. d(b)%const) x = hidden(a)
      y = use(b)
      if ((op == 135 .or. op == 138) .and. d(b)%const .and. d(b)%bits == 0) y = hidden(b)
      if ((op == 128 .or. op == 130 .or. op == 132) .and. signed(ty)) then
        call define(r, 'as_type<' // type_name(ty) // '>(as_type<' // unsigned_name(ty) // '>(' // x // ')' // &
          trim(infix(op)) // 'as_type<' // unsigned_name(ty) // '>(' // y // '))')
      else
        call define(r, x // trim(infix(op)) // y)
      end if
    end select
  end subroutine instruction

  function ext_name(k) result(r)
    integer, intent(in) :: k
    character(len=:), allocatable :: r
    select case (k)
    case (1, 2)
      r = 'rint'
    case (3)
      r = 'trunc'
    case (4)
      r = 'fabs'
    case (5)
      r = 'abs'
    case (6)
      r = 'sign'
    case (7)
      r = 'e_sign'
    case (8)
      r = 'floor'
    case (9)
      r = 'ceil'
    case (31)
      r = 'sqrt'
    case (32)
      r = 'rsqrt'
    case (37, 38, 39)
      r = 'min'
    case (40, 41, 42)
      r = 'max'
    case (50)
      r = 'fma'
    case default
      r = 'abs'
      call bad('function', k)
    end select
  end function ext_name

  ! ---------------------------------------------------------------- blocks
  ! is a branch to block b a jump out of the present construct?
  logical function leaves(b, stop_at) result(r)
    integer, intent(in) :: b, stop_at
    r = b == stop_at
    if (nloop > 0) r = r .or. b == l_merge(nloop) .or. b == l_next(nloop) .or. b == l_head(nloop)
  end function leaves

  subroutine jump(b, stop_at)
    integer, intent(in) :: b, stop_at
    if (b == stop_at) return
    if (nloop == 0) return
    if (b == l_merge(nloop)) then
      if (l_body(nloop)) call line('e_b' // number(nloop) // '=true;break;')
      if (.not. l_body(nloop)) call line('break;')
    end if
    if (b == l_next(nloop)) call line('break;')                ! only in the body: to the end of do{...}while(false)
  end subroutine jump

  recursive subroutine walk(first, stop_at)    ! from block first up to block stop_at
    integer, intent(in) :: first, stop_at
    integer :: b, p, op, n, selection, a, c, yes, otherwise, q
    character(len=:), allocatable :: s
    b = first
    do while (b /= 0 .and. .not. failed)
      p = d(b)%at + 2
      ! --- a loop starts here?
      q = p
      do
        op = iand(w(q), 65535)
        if (op == 246 .or. (op >= 249 .and. op <= 255)) exit
        q = q + ishft(w(q), -16)
      end do
      if (op == 246) then
        n = 0
        if (nloop > 0) n = l_head(nloop)
        if (n /= b) then
          if (nloop == MAXLOOP) call bad('loops', MAXLOOP)
          if (failed) return
          nloop = nloop + 1
          l_head(nloop) = b
          l_merge(nloop) = w(q+1)
          l_next(nloop) = w(q+2)
          l_body(nloop) = .true.
          s = 'e_b' // number(nloop)
          call line('for(;;){')
          call open_scope()
          call line('bool ' // s // '=false;do{')
          call open_scope()
          call walk(b, l_next(nloop))
          call close_scope('}while(false);')
          call line('if(' // s // '){break;}')
          call open_scope()                    ! what follows sees nothing of the body, as in C++
          a = l_next(nloop)
          l_next(nloop) = 0
          l_body(nloop) = .false.
          call walk(a, b)
          call close_scope(' ')
          call close_scope('}')
          b = l_merge(nloop)
          nloop = nloop - 1
          if (leaves(b, stop_at)) then
            call jump(b, stop_at)
            return
          end if
          cycle
        end if
      end if
      ! --- its instructions
      selection = 0
      b = 0
      do
        op = iand(w(p), 65535)
        n = ishft(w(p), -16)
        select case (op)
        case (246)
          continue
        case (247)
          selection = w(p+1)
        case (249)
          b = w(p+1)
          exit
        case (250)
          c = w(p+1)
          yes = w(p+2)
          otherwise = w(p+3)
          if (selection /= 0) then
            call line('if(' // use(c) // '){')
            call open_scope()
            if (yes /= selection) call walk_or_jump(yes, selection)
            if (otherwise /= selection) then
              call close_scope('}else{')
              call open_scope()
              call walk_or_jump(otherwise, selection)
            end if
            call close_scope('}')
            b = selection
          else if (leaves(yes, stop_at)) then
            s = use(c)
            call line('if(' // s // '){')
            call jump(yes, stop_at)
            call line('}')
            b = otherwise
          else
            s = use(c)
            call line('if(!' // s // '){')
            call jump(otherwise, stop_at)
            call line('}')
            b = yes
          end if
          exit
        case (253)
          call line('return;')
          return
        case (254)
          call line('return ' // use(w(p+1)) // ';')
          return
        case (255)
          return
        case default
          call instruction(p)
        end select
        p = p + n
      end do
      if (leaves(b, stop_at)) then
        call jump(b, stop_at)
        return
      end if
    end do
  end subroutine walk

  recursive subroutine walk_or_jump(b, stop_at)
    integer, intent(in) :: b, stop_at
    if (leaves(b, stop_at)) then
      call jump(b, stop_at)
    else
      call walk(b, stop_at)
    end if
  end subroutine walk_or_jump

  ! ---------------------------------------------------------------- functions
  function head(p0) result(s)                  ! of the function that starts at p0
    integer, intent(in) :: p0
    character(len=:), allocatable :: s
    integer :: p, ty
    ty = w(p0+1)
    s = 'void'
    if (d(ty)%kind /= K_OTHER) s = type_name(ty)
    s = s // ' f' // number(w(p0+2)) // '(E_A'
    p = p0 + ishft(w(p0), -16)
    do while (iand(w(p), 65535) == 55)
      s = s // ',' // type_name(w(p+1)) // ' ' // name(w(p+2))
      p = p + ishft(w(p), -16)
    end do
    s = s // ')'
  end function head

  ! a function that starts at p; next: what follows it
  subroutine one_function(p0, next)
    integer, intent(in) :: p0
    integer, intent(out) :: next
    integer :: p, op, n, ty, body, pass, i
    character(len=:), allocatable :: s
    ty = w(p0+1)
    p = p0 + ishft(w(p0), -16)
    body = 0
    do
      op = iand(w(p), 65535)
      n = ishft(w(p), -16)
      select case (op)
      case (55)
        d(w(p+2))%ty = w(p+1)
        d(w(p+2))%argument = .true.
      case (248)
        d(w(p+1))%at = p
        if (body == 0) body = w(p+1)
      case (56)
        exit
      case (59)
        d(w(p+2))%ty = w(p+1)
        d(w(p+2))%variable = .true.
      case (65)
        d(w(p+2))%ty = w(p+1)
        d(w(p+2))%from = w(p+3)
        d(w(p+2))%i1 = w(p+4)
        if (n > 5) d(w(p+2))%i2 = w(p+5)
        if (n > 6) call bad('indices', n)
      case (62, 224, 246, 247, 249, 250, 253, 254, 255)
        continue
      case default
        d(w(p+2))%ty = w(p+1)
      end select
      p = p + n
    end do
    next = p + 1
    s = head(p0)
    do pass = 1, 2
      writing = pass == 2
      nscope = 0
      scope = 0
      call open_scope()
      if (writing) then
        call line(s // '{')
        p = p0
        do while (p < next - 1)
          op = iand(w(p), 65535)
          if (op == 59) then
            i = d(w(p+1))%base
            call line(type_name(i) // ' ' // name(w(p+2)) // '{};')
          else if (op >= 12 .and. op /= 54 .and. op /= 55 .and. op /= 62 .and. op /= 65 .and. (op < 224 .or. &
                   (op >= 227 .and. op <= 242))) then
            if (d(w(p+2))%hoisted) call line(type_name(w(p+1)) // ' ' // name(w(p+2)) // '{};')
          end if
          p = p + ishft(w(p), -16)
        end do
      end if
      nloop = 0
      call walk(body, 0)
      if (writing) then
        if (d(ty)%kind /= K_OTHER) call line('return ' // type_name(ty) // '();')
        call line('}')
      end if
      if (failed) return
    end do
  end subroutine one_function

  ! ---------------------------------------------------------------- the whole program
  ! words: SPIR-V; at the end the text, four characters in each of them. message: ' ' or what is not possible
  ! fast: the GPU may join a multiplication and an addition (fma), except where SPIR-V forbids it (NoContraction)
  subroutine to_msl(words, message, fast)
    integer, allocatable, intent(inout) :: words(:)
    character(len=*), intent(out) :: message
    logical, intent(in) :: fast
    integer :: p, q, op, n, main, i, j, v, results, last, b
    logical :: reduces, barriers, used(30)
    character(len=:), allocatable :: args, pass, s, mem, runs
    call move_alloc(words, w)
    allocate(d(0:w(4)), t(20000), around(1000))
    around = 0
    nt = 0
    failed = .false.
    problem = ' '
    atomics = .false.
    barriers = .false.
    main = 0
    results = -1
    reduces = .false.
    ! --- types, constants, decorations
    p = 6
    do while (p <= size(w))
      op = iand(w(p), 65535)
      n = ishft(w(p), -16)
      if (op == 54) exit
      select case (op)
      case (15)
        main = w(p+2)
      case (71)
        i = w(p+1)
        if (w(p+2) == 1) d(i)%spec = w(p+3)
        if (w(p+2) == 11) d(i)%builtin = w(p+3)
        if (w(p+2) == 33) d(i)%binding = w(p+3)
        if (w(p+2) == 42) d(i)%exact = .true.
      case (20)
        d(w(p+1))%kind = K_BOOL
      case (21)
        d(w(p+1))%kind = merge(K_INT, K_UINT, w(p+3) == 1)
        d(w(p+1))%n = w(p+2)
        if (w(p+2) /= 32 .and. w(p+2) /= 64) call bad('integers with bits', w(p+2))
      case (22)
        d(w(p+1))%kind = K_REAL
      case (23)
        d(w(p+1))%kind = K_VECTOR
        d(w(p+1))%base = w(p+2)
        d(w(p+1))%n = w(p+3)
      case (28)
        d(w(p+1))%kind = K_ARRAY
        d(w(p+1))%base = w(p+2)
        d(w(p+1))%n = d(w(p+3))%bits
      case (32)
        d(w(p+1))%kind = K_POINTER
        d(w(p+1))%base = w(p+3)
        d(w(p+1))%n = w(p+2)
      case (19, 29, 30, 33)
        d(w(p+1))%kind = K_OTHER
      case (41, 42, 43)
        d(w(p+2))%ty = w(p+1)
        d(w(p+2))%const = .true.
        d(w(p+2))%bits = merge(1, 0, op == 41)
        if (op == 43) d(w(p+2))%bits = w(p+3)
        if (op == 43 .and. n > 4) d(w(p+2))%high = w(p+4)
      case (48)
        d(w(p+2))%ty = w(p+1)
        if (d(w(p+2))%spec /= 1) d(w(p+2))%const = .true.  ! false: arrays do not start at the begin of the memory
      case (59)
        d(w(p+2))%ty = w(p+1)
        d(w(p+2))%variable = .true.
        if (w(p+3) == 9) d(w(p+2))%resource = R_SHIFT
        if (w(p+3) == 4) reduces = .true.
      end select
      p = p + n
    end do
    q = p
    if (reduces) results = maxval(d%binding)
    used = .false.
    do i = 1, ubound(d, dim=1)
      if (d(i)%binding < 0) cycle
      d(i)%resource = R_MEM
      if (d(i)%binding == 0) d(i)%resource = R_PAR
      if (d(i)%binding == results) d(i)%resource = R_RESULT
      if (d(i)%resource == R_MEM) then
        if (d(i)%binding > 29) call bad('arrays', d(i)%binding)
        if (d(i)%binding <= 29) used(d(i)%binding) = .true.
      end if
    end do
    do while (p <= size(w))
      op = iand(w(p), 65535)
      if (op >= 227 .and. op <= 242) atomics = .true.
      if (op == 224) barriers = .true.
      p = p + ishft(w(p), -16)
    end do
    ! --- the start of the text; the first line is changed at run time (the fifth word of the text)
    writing = .true.
    call line('#define E_CLOSE 1   ')
    call line('#include <metal_stdlib>')
    call line('using namespace metal;')
    if (.not. fast) call line('#pragma METAL fp contract(off)')
    if (reduces) call line('#define E_REDUCES 1')
    if (atomics) call line('#define E_ATOMICS 1')
    if (barriers) call line('#define E_BARRIERS 1')
    call line('#ifndef E_SHARED')
    call line('#define E_SHARED threadgroup')
    call line('#endif')
    call line('#define e_exact(x) as_type<float>(as_type<uint>(x)^u.y)')
    call line('#define e_bits(x) as_type<float>(as_type<uint>(int(x))^u.y)')
    call line('#define e_hide(x) as_type<int>(as_type<uint>(int(x))^u.y)')
    call line('#define e_hide_u(x) (uint(x)^u.y)')
    call line('#define e_hide_l(x) as_type<long>(as_type<ulong>(long(x))^ulong(u.y))')
    call line('inline int e_modulo(int a,int b){int r=a%b;return select(r,r+b,r!=0&&((r^b)<0));}')
    call line('inline long e_modulo(long a,long b){long r=a%b;return select(r,r+b,r!=0&&((r^b)<0));}')
    call line('inline int e_sign(int x){return select(select(0,1,x>0),-1,x<0);}')
    call line('inline long e_sign(long x){return select(select(0l,1l,x>0),-1l,x<0);}')
    s = 'device int*'
    if (atomics) then
      s = 'device atomic_int*'
      call line('inline int e_exchange(device atomic_int* mem,int i,int old,int x){for(;;){int e=old;')
      call line('bool ok=atomic_compare_exchange_weak_explicit(&mem[i],&e,x,memory_order_relaxed,memory_order_relaxed);')
      call line('if(ok||e!=old){return e;}}}')
    end if
    ! --- what every function gets: buffers and the variables of the program
    args = 'device const int* par,constant uint4& u'
    pass = 'par,u'
    mem = ''                                   ! the same for the start of the program
    runs = ''                                  ! and for tests/msl_run.cpp
    do b = 1, 29
      if (.not. used(b)) cycle
      args = args // ',' // s // ' m' // number(b)
      pass = pass // ',m' // number(b)
      mem = mem // ',' // s // ' m' // number(b) // ' [[buffer(' // number(b) // ')]]'
      runs = runs // ',(' // s // ')b[' // number(b) // ']'
    end do
    if (reduces) then
      args = args // ',device int* res'
      pass = pass // ',res'
      mem = mem // ',device int* res [[buffer(' // number(results) // ')]]'
      runs = runs // ',(device int*)b[' // number(results) // ']'
    end if
    if (reduces) then
      call line('#define E_RUN(b,u,g,l,i,n) enfor_main((device const int*)b[0],u' // runs // ',g,l,i,n)')
    else
      call line('#define E_RUN(b,u,g,l,i,n) enfor_main((device const int*)b[0],u' // runs // ',g)')
    end if
    p = 6
    do while (p < q)
      op = iand(w(p), 65535)
      if (op == 48) then
        v = w(p+2)
        if (.not. d(v)%const) call line('constant bool ' // name(v) // '=E_CLOSE!=0;')
      else if (op == 59) then
        v = w(p+2)
        if (d(v)%builtin /= 0) then
          args = args // ',thread ' // type_name(d(w(p+1))%base) // '& b' // number(d(v)%builtin)
          pass = pass // ',b' // number(d(v)%builtin)
        else if (w(p+3) == 4) then
          args = args // ',threadgroup ' // type_name(d(w(p+1))%base) // '& ' // name(v)
          pass = pass // ',' // name(v)
        else if (w(p+3) == 6) then
          args = args // ',thread ' // type_name(d(w(p+1))%base) // '& ' // name(v)
          pass = pass // ',' // name(v)
        end if
      end if
      p = p + ishft(w(p), -16)
    end do
    call line('#define E_A ' // args)
    call line('#define E_P ' // pass)
    ! --- functions: first what they look like, because C++ wants to know that before a call
    p = q
    do while (p <= size(w))
      if (iand(w(p), 65535) == 54) call line(head(p) // ';')
      p = p + ishft(w(p), -16)
    end do
    p = q
    do while (p <= size(w) .and. .not. failed)
      call one_function(p, last)
      p = last
    end do
    ! --- the start of the program
    writing = .true.
    s = 'kernel void enfor_main(device const int* par [[buffer(0)]],constant uint4& u [[buffer(30)]]' // mem // &
      ',uint3 e_g [[thread_position_in_grid]]'
    if (reduces) s = s // ',uint e_l [[thread_index_in_threadgroup]],uint3 e_i [[threadgroup_position_in_grid]],' // &
      'uint3 e_n [[threadgroups_per_grid]]'
    call line(s // '){')
    p = 6
    do while (p < q)
      op = iand(w(p), 65535)
      if (op == 59) then
        v = w(p+2)
        if (d(v)%builtin /= 0) then
          call line(type_name(d(w(p+1))%base) // ' b' // number(d(v)%builtin) // '{};')
        else if (w(p+3) == 4) then
          call line('E_SHARED ' // type_name(d(w(p+1))%base) // ' ' // name(v) // ';')
        else if (w(p+3) == 6) then
          call line(type_name(d(w(p+1))%base) // ' ' // name(v) // '{};')
        end if
      end if
      p = p + ishft(w(p), -16)
    end do
    call line('b28=e_g;')
    if (reduces) call line('b29=e_l;b26=e_i;b24=e_n;')
    call line('f' // number(main) // '(E_P);}')
    do while (mod(nt, 4) /= 0)
      call line('')
    end do
    allocate(words(nt / 4))
    do i = 1, nt / 4
      v = 0
      do j = 0, 3
        v = ior(v, ishft(iachar(t(4*i-3+j)), 8 * j))
      end do
      words(i) = v
    end do
    deallocate(d, t, around, w)
    message = problem
  end subroutine to_msl
end module m_msl
