! m_wgsl - for browsers: the programs that m_gpu makes for Vulkan (SPIR-V) become text in WGSL, the language of WebGPU
!
! Both have structured control flow, so that every block finds its place: OpLoopMerge makes a loop, OpSelectionMerge an if.
! Values are constants (let) with the numbers of SPIR-V as names; those that are used outside of the braces where they
! are made become variables at the start of the function (hoisted). For that every function is read twice.
!   binding 0  parameters, 1  the memory of all arrays, 2  first iteration and a zero, 3  results of reduce
! Browsers may calculate (a + b) - a as b. Where SPIR-V forbids that (NoContraction) the result goes through exact(),
! which changes bits by a number that is always 0; but only the program at run time knows this.
module m_wgsl
  implicit none
  private
  public :: to_wgsl

  integer, parameter :: K_BOOL = 1, K_INT = 2, K_UINT = 3, K_REAL = 4, K_VECTOR = 5, K_ARRAY = 6, K_POINTER = 7, K_OTHER = 8
  integer, parameter :: R_PAR = 1, R_MEM = 2, R_RESULT = 3, R_SHIFT = 4
  type :: id_t
    integer :: kind = 0, base = 0, n = 0       ! of a type: kind, type of the elements (or what is pointed to), number
    integer :: ty = 0                          ! of a value
    logical :: const = .false.
    integer :: bits = 0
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
      r = 'i32'
    case (K_UINT)
      r = 'u32'
    case (K_REAL)
      r = 'f32'
    case (K_VECTOR)
      r = 'vec' // number(d(id)%n) // '<' // type_name(d(id)%base) // '>'
    case (K_ARRAY)
      r = 'array<' // type_name(d(id)%base) // ',' // number(d(id)%n) // '>'
    case (K_POINTER)
      r = 'ptr<function,' // type_name(d(id)%base) // '>'
    case default
      r = 'i32'
      call bad('type', id)
    end select
  end function type_name

  function constant_text(id) result(r)
    integer, intent(in) :: id
    character(len=:), allocatable :: r
    integer :: v
    character(len=20) :: s
    v = d(id)%bits
    select case (d(d(id)%ty)%kind)
    case (K_BOOL)
      r = merge('true ', 'false', v /= 0)
    case (K_INT)
      if (v == -huge(1) - 1) then
        r = 'i32(-2147483647-1)'
      else
        r = '(' // number(v) // 'i)'
      end if
    case (K_UINT)
      r = number(v) // 'u'
      if (v < 0) r = 'bitcast<u32>(' // number(v) // 'i)'
    case (K_REAL)
      ! infinity and NaN are not allowed as constants; the largest and very small numbers are rounded differently
      if (iand(ishft(v, -23), 255) >= 254 .or. (iand(ishft(v, -23), 255) == 0 .and. v /= 0)) then
        r = 'bits(' // number(v) // ')'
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
      r = 'hide(' // r // ')'
    case (K_UINT)
      r = 'hide_u(' // r // ')'
    case (K_REAL)
      r = 'exact(' // r // ')'
    end select
  end function hidden

  subroutine define(id, text)                  ! a value gets its name
    integer, intent(in) :: id
    character(len=*), intent(in) :: text
    if (.not. writing) d(id)%scope = scope
    if (d(id)%exact) then
      if (d(id)%hoisted) call line(name(id) // '=exact(' // text // ');')
      if (.not. d(id)%hoisted) call line('let ' // name(id) // '=exact(' // text // ');')
    else
      if (d(id)%hoisted) call line(name(id) // '=' // text // ';')
      if (.not. d(id)%hoisted) call line('let ' // name(id) // '=' // text // ';')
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
    call line(text)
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
      r = 'mem[' // use(d(p)%i2) // ']'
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
      r = 'i32(u.x)'
    else if (d(v)%resource == R_MEM .and. d(ty)%kind == K_VECTOR) then             ! never executed: groups of 4 words
      r = 'vec4<i32>('
      do k = 0, 3
        s = 'mem[4*' // use(d(p)%i2) // '+' // number(k) // ']'
        if (atomics) s = 'atomicLoad(&' // s // ')'
        r = r // s // merge(',', ')', k < 3)
      end do
    else if (in_memory(p)) then
      r = 'atomicLoad(&' // place(p) // ')'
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
    case (137, 138, 140)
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
      s = 'f' // number(w(p+3)) // '('
      do i = 4, n - 1
        a = w(p+i)
        if (d(d(a)%ty)%kind == K_POINTER) then
          if (d(a)%argument) then
            s = s // name(a)
          else
            s = s // '&' // place(a)
          end if
        else
          s = s // use(a)
        end if
        if (i < n - 1) s = s // ','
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
        call line('atomicStore(&' // place(w(p+1)) // ',' // use(w(p+2)) // ');')
      else
        call line(place(w(p+1)) // '=' // use(w(p+2)) // ';')
      end if
    case (80)
      s = type_name(ty) // '('
      do i = 3, n - 1
        s = s // use(w(p+i))
        if (i < n - 1) s = s // ','
      end do
      call define(r, s // ')')
    case (81)
      s = use(w(p+3))
      do i = 4, n - 1
        s = s // '[' // number(w(p+i)) // ']'
      end do
      call define(r, s)
    case (110)
      call define(r, 'i32(' // hidden(w(p+3)) // ')')
    case (111)
      call define(r, 'f32(' // hidden(w(p+3)) // ')')
    case (124)
      if (d(d(w(p+3))%ty)%kind == d(ty)%kind .and. d(ty)%kind /= K_VECTOR) then
        call define(r, use(w(p+3)))
      else
        call define(r, 'bitcast<' // type_name(ty) // '>(' // hidden(w(p+3)) // ')')
      end if
    case (126, 127)
      call define(r, '-' // hidden(w(p+3)))
    case (168)
      call define(r, '!' // use(w(p+3)))
    case (200)
      call define(r, '~' // hidden(w(p+3)))
    case (169)
      call define(r, 'select(' // use(w(p+5)) // ',' // use(w(p+4)) // ',' // use(w(p+3)) // ')')
    case (139)                                 ! modulo with the sign of the second one
      call define(r, 'modulo(' // use(w(p+3)) // ',' // use(w(p+4)) // ')')
    case (194, 195, 196)
      a = w(p+3)
      b = w(p+4)
      x = hidden(a)
      y = use(b)
      if (d(b)%const) then
        if (d(b)%bits > 31 .or. d(b)%bits < 0) y = hidden(b)
      end if
      if (op == 194) call define(r, 'bitcast<i32>(bitcast<u32>(' // x // ')>>bitcast<u32>(' // y // '))')
      if (op == 195) call define(r, x // '>>bitcast<u32>(' // y // ')')
      if (op == 196) call define(r, x // '<<bitcast<u32>(' // y // ')')
    case (224)
      call line('workgroupBarrier();')
    case (227)
      call define(r, 'atomicLoad(&' // place(w(p+3)) // ')')
    case (230)
      a = w(p+3)
      call define(r, 'exchange(' // use(d(a)%i2) // ',' // use(w(p+8)) // ',' // use(w(p+7)) // ')')
    case (234, 236, 238, 240, 241, 242)
      s = 'atomicAdd'
      if (op == 236) s = 'atomicMin'
      if (op == 238) s = 'atomicMax'
      if (op == 240) s = 'atomicAnd'
      if (op == 241) s = 'atomicOr'
      if (op == 242) s = 'atomicXor'
      call define(r, s // '(&' // place(w(p+3)) // ',' // use(w(p+6)) // ')')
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
      call define(r, x // trim(infix(op)) // y)
    end select
  end subroutine instruction

  function ext_name(k) result(r)
    integer, intent(in) :: k
    character(len=:), allocatable :: r
    select case (k)
    case (1, 2)
      r = 'round'
    case (3)
      r = 'trunc'
    case (4, 5)
      r = 'abs'
    case (6, 7)
      r = 'sign'
    case (8)
      r = 'floor'
    case (9)
      r = 'ceil'
    case (31)
      r = 'sqrt'
    case (32)
      r = 'inverseSqrt'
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
    if (b == l_merge(nloop)) call line('break;')
    if (b == l_next(nloop)) call line('continue;')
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
          call line('loop{')
          call open_scope()
          call walk(b, l_next(nloop))
          call line('continuing{')
          call open_scope()
          a = l_next(nloop)
          l_next(nloop) = 0
          call walk(a, b)
          call close_scope('}')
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

  ! ---------------------------------------------------------------- a function that starts at p; next: what follows it
  subroutine one_function(p0, next)
    integer, intent(in) :: p0
    integer, intent(out) :: next
    integer :: p, op, n, id, ty, body, first, pass, i
    character(len=:), allocatable :: s
    ty = w(p0+1)
    id = w(p0+2)
    s = 'fn f' // number(id) // '('
    p = p0 + ishft(w(p0), -16)
    first = 0
    body = 0
    do
      op = iand(w(p), 65535)
      n = ishft(w(p), -16)
      select case (op)
      case (55)
        d(w(p+2))%ty = w(p+1)
        d(w(p+2))%argument = .true.
        if (first /= 0) s = s // ','
        first = 1
        s = s // name(w(p+2)) // ':' // type_name(w(p+1))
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
    s = s // ')'
    if (d(ty)%kind /= K_OTHER) s = s // '->' // type_name(ty)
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
            call line('var ' // name(w(p+2)) // ':' // type_name(i) // ';')
          else if (op >= 12 .and. op /= 54 .and. op /= 55 .and. op /= 62 .and. op /= 65 .and. (op < 224 .or. &
                   (op >= 227 .and. op <= 242))) then
            if (d(w(p+2))%hoisted) call line('var ' // name(w(p+2)) // ':' // type_name(w(p+1)) // ';')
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
  subroutine to_wgsl(words, message)
    integer, allocatable, intent(inout) :: words(:)
    character(len=*), intent(out) :: message
    integer :: p, q, op, n, main, i, j, v, groups(3), results, last
    logical :: reduces
    call move_alloc(words, w)
    allocate(d(0:w(4)), t(20000), around(1000))
    around = 0
    nt = 0
    failed = .false.
    problem = ' '
    atomics = .false.
    main = 0
    results = -1
    reduces = .false.
    groups = 1
    ! --- types, constants, decorations
    p = 6
    do while (p <= size(w))
      op = iand(w(p), 65535)
      n = ishft(w(p), -16)
      if (op == 54) exit
      select case (op)
      case (15)
        main = w(p+2)
      case (16)
        if (w(p+2) == 17) groups = w(p+3:p+5)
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
        if (w(p+2) /= 32) call bad('integers with bits', w(p+2))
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
    do i = 1, ubound(d, dim=1)
      if (d(i)%binding < 0) cycle
      d(i)%resource = R_MEM
      if (d(i)%binding == 0) d(i)%resource = R_PAR
      if (d(i)%binding == results) d(i)%resource = R_RESULT
    end do
    do while (p <= size(w))
      op = iand(w(p), 65535)
      if (op >= 227 .and. op <= 242) atomics = .true.
      p = p + ishft(w(p), -16)
    end do
    ! --- the start of the text
    writing = .true.
    call line('@group(0) @binding(0) var<storage,read> par:array<i32>;')
    if (atomics) call line('@group(0) @binding(1) var<storage,read_write> mem:array<atomic<i32>>;')
    if (.not. atomics) call line('@group(0) @binding(1) var<storage,read_write> mem:array<i32>;')
    call line('@group(0) @binding(2) var<uniform> u:vec4<u32>;')
    if (reduces) call line('@group(0) @binding(3) var<storage,read_write> res:array<i32>;')
    call line('fn exact(x:f32)->f32{return bitcast<f32>(bitcast<u32>(x)^u.y);}')
    call line('fn bits(x:i32)->f32{return bitcast<f32>(bitcast<u32>(x)^u.y);}')
    call line('fn hide(x:i32)->i32{return bitcast<i32>(bitcast<u32>(x)^u.y);}')
    call line('fn hide_u(x:u32)->u32{return x^u.y;}')
    call line('fn modulo(a:i32,b:i32)->i32{let r=a%b;return select(r,r+b,r!=0&&((r^b)<0));}')
    if (atomics) then
      call line('fn exchange(i:i32,old:i32,x:i32)->i32{loop{let r=atomicCompareExchangeWeak(&mem[i],old,x);')
      call line('if(r.exchanged||r.old_value!=old){return r.old_value;}}return 0;}')
    end if
    p = 6
    do while (p < q)
      op = iand(w(p), 65535)
      if (op == 48) then
        v = w(p+2)
        if (.not. d(v)%const) call line('@id(' // number(d(v)%spec) // ') override ' // name(v) // ':bool=true;')
      else if (op == 59) then
        v = w(p+2)
        if (w(p+3) == 4) call line('var<workgroup> ' // name(v) // ':' // type_name(d(w(p+1))%base) // ';')
        if (w(p+3) == 6) call line('var<private> ' // name(v) // ':' // type_name(d(w(p+1))%base) // ';')
        if (d(v)%builtin /= 0) call line('var<private> b' // number(d(v)%builtin) // ':' // &
          type_name(d(w(p+1))%base) // ';')
      end if
      p = p + ishft(w(p), -16)
    end do
    p = q
    do while (p <= size(w) .and. .not. failed)
      call one_function(p, last)
      p = last
    end do
    ! --- the start of the program
    writing = .true.
    call say('@compute @workgroup_size(' // number(groups(1)) // ',' // number(groups(2)) // ',' // number(groups(3)) // &
      ') fn main(@builtin(global_invocation_id) g:vec3<u32>')
    if (reduces) call say(',@builtin(local_invocation_index) l:u32,@builtin(workgroup_id) i:vec3<u32>,' // &
      '@builtin(num_workgroups) n:vec3<u32>')
    call line('){')
    call line('b28=g;')
    if (reduces) call line('b29=l;b26=i;b24=n;')
    call line('f' // number(main) // '();}')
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
  end subroutine to_wgsl
end module m_wgsl
