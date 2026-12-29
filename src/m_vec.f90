! m_vec - several elements at once (64-bit programs)
!
! The SSE2 registers hold two numbers of real(8) or four of real(4), those of AVX2 twice as many, and
! one instruction works on all of them. A loop is translated this way if
!   - it contains only assignments of real numbers of one kind; the elements that are assigned are
!     neighbours in memory, the others neighbours or always the same one;
!   - the operations are + - * /, sqrt, abs, min, max and **2, which give the same bits as one by one;
!     sums over the loop are left alone, because the order of the additions would change;
!     also exp, sin and so on, x**y, see math_function: rt/vmath.asm does several numbers like r_math does one;
!   - no iteration needs a result of another one that would come too late.
! Functions that are translated in place of their call (see inline_body in m_stmt) may be called; their
! arguments, local variables and results hold the values of several iterations then (sy%packed).
! What is left over at the end is done one by one. The same goes for assignments of whole arrays.
! if: all branches are calculated for all iterations; where the condition is false, the assignments keep
! the old values (mask_slot). If an element is
! only used in a branch, its subscripts are checked in front of the loop (vuse%check), because it may not exist.
! note_assignment collects the uses during the first translation, finish_vectors decides, and the
! later translations use gen_vector for the expressions.
module m_vec
  use m_lex
  use m_emit
  use m_x86
  use m_expr
  use m_loop
  implicit none
  private
  public :: vectorize, vec_kind, vec_loop, plain_assignment, vuse_t, value_t, values, nvalue
  public :: start_vectors, note_statement, note_assignment, note_scalar, finish_vectors, renumber_vectors
  public :: call_check, call_vector, passing, hoist_calls, math_function
  public :: note_condition, note_return, guard_t, guard_start, guard_next, guard_end, gen_mask, load_ones
  public :: turn_copies, fusible
  public :: MAXNEED, note_uses, gen_vector, vector_store, can_vectorize, is_fixed, simple_tree, start_values, add_value, need

  logical :: vectorize = .true.
  integer :: vec_kind = 0, vec_loop = 0    ! not 0: a loop with several elements at once is translated
  logical :: plain_assignment = .false.    ! an assignment that is a statement of its own
  integer, parameter :: MAXNEED = 7        ! registers for an expression
  type :: vuse_t                           ! use of an element in a loop
    integer :: loop = 0, stmt = 0
    logical :: write = .false., guarded = .false., check = .false.
    type(form_t) :: f
  end type vuse_t
  type(vuse_t), allocatable, public :: vuses(:)
  integer, public :: nvuse = 0
  ! numbers that are the same for all elements, and scalar variables that get new values
  type :: value_t
    integer :: loop = 0                    ! 0: the present array assignment
    integer :: s = 0, node = 0             ! variable, or operand of the array assignment, or
    integer :: plan = 0, distance = 0      ! element
    logical :: assigned = .false.
    integer :: slot = 0                    ! frame place for all copies
    integer :: reduce = 0                  ! a sum and so on: R_SUM, R_PRODUCT, R_MAX, R_MIN
  end type value_t
  type(value_t), allocatable :: values(:)
  integer :: nvalue = 0
  ! first translation: the statement depends on a condition; it is never executed; the rest of the
  ! procedure translated in place after a return
  logical, public :: guarded = .false., dead = .false., returned = .false., gone_always = .false.
  logical, public :: guarded_here = .false.                ! in this procedure, not only at the call
  type :: guard_t                          ! for an if statement
    logical :: guarded = .false., here = .false., dead = .false., taken = .false.
  end type guard_t
  ! Sums over the loop (with the option -fast): every element of a vector has a sum of its own, and the vector
  ! loop does several vectors in a turn with different sums, because an addition takes several cycles
  integer, parameter, public :: R_SUM = 1, R_PRODUCT = 2, R_MAX = 3, R_MIN = 4
  integer, public :: copy_no = 0           ! number of the vector in the turn
  integer, public :: mask_slot = 0         ! later: frame place of the mask, 0 for none
  abstract interface
    recursive logical function check_i(n, kd, nest)        ! can the call n be done for several iterations?
      integer, intent(in) :: n, kd
      logical, intent(in) :: nest
    end function check_i
    recursive subroutine call_i(n)                         ! does it, nd(n)%cur: frame place of the results
      integer, intent(in) :: n
    end subroutine call_i
  end interface
  procedure(check_i), pointer :: call_check => null()
  procedure(call_i), pointer :: call_vector => null()

contains

  ! ---------------------------------------------------------------- first translation
  subroutine start_vectors()
    if (.not. allocated(vuses)) allocate(vuses(64), values(64))
    nvuse = 0
    nvalue = 0
  end subroutine start_vectors

  subroutine note_statement()
    if (planning /= PLAN_COLLECT .or. cur_loop == 0 .or. dead) return
    counted(cur_loop)%nstmt = counted(cur_loop)%nstmt + 1
    if (inline_depth == counted(cur_loop)%depth) counted(cur_loop)%stmt = counted(cur_loop)%nstmt
  end subroutine note_statement

  logical function noting()
    noting = planning == PLAN_COLLECT .and. cur_loop > 0 .and. vectorize .and. .not. dead
  end function noting

  subroutine note_condition(n)             ! of an if statement
    integer, intent(in) :: n
    integer :: old_uses, old_values
    logical :: ok
    if (.not. noting()) return
    if (counted(cur_loop)%kd == 0) counted(cur_loop)%kd = kind_of(n)
    old_uses = nvuse
    old_values = nvalue
    ok = nd(n)%op == N_LCON
    if (.not. ok) then
      ok = simple_condition(n, counted(cur_loop)%kd, .false.)
      if (ok) ok = need(n) < MAXNEED
      if (ok) call note_uses(n, ok)
    end if
    if (ok) then
      counted(cur_loop)%nvec = counted(cur_loop)%nvec + 1
    else
      nvuse = old_uses
      nvalue = old_values
    end if
  end subroutine note_condition

  recursive integer function kind_of(n) result(kd)         ! kind of the numbers in a condition
    integer, intent(in) :: n
    kd = 0
    select case (nd(n)%op)
    case (N_CMP)
      if (nd(nd(n)%a)%ty == TY_REAL) kd = nd(nd(n)%a)%kd
    case (N_AND, N_OR)
      kd = kind_of(nd(n)%a)
      if (kd == 0) kd = kind_of(nd(n)%b)
    case (N_NOT, N_PAREN)
      kd = kind_of(nd(n)%a)
    end select
  end function kind_of

  subroutine note_return()                 ! in a procedure that is translated in place
    if (.not. noting()) return
    if (inline_depth <= counted(cur_loop)%depth) return
    counted(cur_loop)%nvec = counted(cur_loop)%nvec + 1
    if (guarded_here) then
      returned = .true.
    else
      gone_always = .true.
      dead = .true.
    end if
  end subroutine note_return

  subroutine guard_start(g)
    type(guard_t), intent(out) :: g
    g%guarded = guarded
    g%here = guarded_here
    g%dead = dead
  end subroutine guard_start

  subroutine guard_next(g, n)              ! the next branch, with the condition n, or 0 for else
    type(guard_t), intent(inout) :: g
    integer, intent(in) :: n
    dead = g%dead .or. g%taken
    if (n == 0) return
    call note_condition(n)
    if (nd(n)%op /= N_LCON) then
      guarded = .true.
      guarded_here = .true.
    else if (nd(n)%ival /= 0) then
      g%taken = .true.
    else
      dead = .true.
    end if
  end subroutine guard_next

  subroutine guard_end(g)
    type(guard_t), intent(in) :: g
    guarded = g%guarded .or. returned
    guarded_here = g%here .or. returned
    dead = g%dead .or. gone_always
  end subroutine guard_end

  subroutine note_assignment(l, r, scalar) ! l = r, scalars of the same type
    integer, intent(in) :: l, r
    logical, intent(out) :: scalar         ! l has to be noted later
    integer :: old_uses, old_values, kd, red
    logical :: ok
    type(form_t) :: f
    scalar = .false.
    if (.not. noting() .or. .not. plain_assignment) return
    if (nd(l)%ty /= TY_REAL) return
    kd = nd(l)%kd
    if (counted(cur_loop)%kd == 0) counted(cur_loop)%kd = kd
    if (counted(cur_loop)%kd /= kd) return
    old_uses = nvuse
    old_values = nvalue
    ok = simple_tree(r, kd, .false.)
    if (ok) ok = need(r) <= MAXNEED
    red = 0
    if (ok .and. fast .and. nd(l)%op == N_VAR) then
      if (plain_scalar(l) .and. .not. counted(cur_loop)%nest) red = reduction_in(r, nd(l)%sym)
    end if
    if (red > 0) then
      call note_reduction(red, nd(l)%sym, ok)
      if (ok) call note_other_uses(r, nd(l)%sym, ok)
    else if (ok) then
      call note_uses(r, ok)
    end if
    if (red > 0) then
      continue
    else if (ok .and. nd(l)%op == N_ELEM) then
      if (inline_depth > counted(cur_loop)%depth) ok = .false.             ! see add_use
      if (ok) call describe(l, f, ok)
      if (ok) call add_use(f, .true., ok)
    else if (ok .and. nd(l)%op == N_VAR .and. passing(l)) then
      continue
    else if (ok) then
      ok = nd(l)%op == N_VAR
      if (ok) ok = plain_scalar(l) .and. .not. counted(cur_loop)%nest
      scalar = ok
    end if
    if (ok) then
      counted(cur_loop)%nvec = counted(cur_loop)%nvec + 1
    else
      nvuse = old_uses
      nvalue = old_values
    end if
  end subroutine note_assignment

  ! s = s + ..., s = max(s, ...) and so on: what kind of reduction is the expression n?
  recursive integer function reduction_in(n, s) result(red)
    integer, intent(in) :: n, s
    integer :: a, b, i, k
    red = 0
    a = nd(n)%a
    b = nd(n)%b
    select case (nd(n)%op)
    case (N_ADD, N_SUB)
      k = R_SUM
      if (is_name_of(a, s)) red = k
      if (nd(n)%op == N_ADD .and. is_name_of(b, s)) red = k
      if (red == 0 .and. (nd(a)%op == N_ADD .or. nd(a)%op == N_SUB)) red = reduction_in(a, s)
    case (N_MUL)
      if (is_name_of(a, s) .or. is_name_of(b, s)) red = R_PRODUCT
      if (red == 0 .and. nd(a)%op == N_MUL) red = reduction_in(a, s)
    case (N_INTR)
      if (nd(n)%ival /= I_MAX .and. nd(n)%ival /= I_MIN) return
      i = a
      do while (i /= 0)
        if (is_name_of(i, s)) red = merge(R_MAX, R_MIN, nd(n)%ival == I_MAX)
        i = nd(i)%next
      end do
    end select
  end function reduction_in

  logical function is_name_of(n, s)
    integer, intent(in) :: n, s
    is_name_of = .false.
    if (nd(n)%op == N_VAR) is_name_of = nd(n)%sym == s .and. nd(n)%bind == 0
  end function is_name_of

  ! all but the first reference to s, which is not allowed anywhere else
  recursive subroutine note_other_uses(n, s, ok)
    integer, intent(in) :: n, s
    logical, intent(inout) :: ok
    integer :: a, b, i
    logical :: found
    a = nd(n)%a
    b = nd(n)%b
    if (nd(n)%op == N_INTR) then
      found = .false.
      i = a
      do while (i /= 0)
        if (is_name_of(i, s) .and. .not. found) then
          found = .true.
        else
          call note_uses(i, ok)
        end if
        i = nd(i)%next
      end do
    else if (is_name_of(a, s)) then
      call note_uses(b, ok)
    else if (is_name_of(b, s) .and. nd(n)%op /= N_SUB) then
      call note_uses(a, ok)
    else
      call note_other_uses(a, s, ok)
      call note_uses(b, ok)
    end if
  end subroutine note_other_uses

  subroutine note_reduction(red, s, ok)
    integer, intent(in) :: red, s
    logical, intent(out) :: ok
    integer :: k
    ok = .not. (guarded .and. inline_depth > counted(cur_loop)%depth)
    k = top_of(s)
    if (sy(k)%optional .or. sy(k)%given == 2) ok = .false.
    do k = 1, nvalue
      if (values(k)%loop /= cur_loop .or. values(k)%s /= s) cycle
      if (values(k)%reduce /= red) ok = .false.
      return
    end do
    if (.not. ok) return
    call add_value(value_t(cur_loop, s))
    values(nvalue)%reduce = red
  end subroutine note_reduction

  integer function turn_copies(kd)         ! vectors per turn if there are reductions
    integer, intent(in) :: kd
    turn_copies = max(2, min(4, 128 / vector_bytes * kd / 8))
  end function turn_copies

  subroutine note_scalar(l)
    integer, intent(in) :: l
    integer :: k, s
    s = nd(l)%sym
    do k = 1, nvalue
      if (values(k)%loop == cur_loop .and. values(k)%s == s) exit
    end do
    if (guarded .and. (k > nvalue .or. inline_depth > counted(cur_loop)%depth)) then
      counted(cur_loop)%nvec = counted(cur_loop)%nvec - 1
    else if (k > nvalue) then
      call add_value(value_t(cur_loop, s, 0, 0, 0, .true.))
    else if (.not. values(k)%assigned .or. values(k)%reduce /= 0) then     ! the value of the iteration before was used
      counted(cur_loop)%nvec = counted(cur_loop)%nvec - 1
    end if
  end subroutine note_scalar

  subroutine add_value(v)
    type(value_t), intent(in) :: v
    type(value_t), allocatable :: t(:)
    if (.not. allocated(values)) allocate(values(64))
    if (nvalue == size(values)) then
      allocate(t(2 * nvalue))
      t(1:nvalue) = values
      call move_alloc(t, values)
    end if
    nvalue = nvalue + 1
    values(nvalue) = v
  end subroutine add_value

  subroutine add_use(f, write, ok)         ! the use of a function belongs to the statement with the call
    type(form_t), intent(in) :: f
    logical, intent(in) :: write
    logical, intent(out) :: ok
    type(vuse_t), allocatable :: t(:)
    logical :: check
    check = .false.
    if (guarded) check = .not. always_used(f)
    ok = .not. (check .and. sy(f%s)%assumed_size)
    if (.not. ok) return
    if (nvuse == size(vuses)) then
      allocate(t(2 * nvuse))
      t(1:nvuse) = vuses
      call move_alloc(t, vuses)
    end if
    nvuse = nvuse + 1
    vuses(nvuse) = vuse_t(cur_loop, counted(cur_loop)%stmt, write, guarded, check, f)
  end subroutine add_use

  logical function always_used(f)          ! without condition, or will it be checked for another use?
    type(form_t), intent(in) :: f
    integer :: i, n
    always_used = .true.
    n = f%n
    do i = 1, nvuse
      if (vuses(i)%loop /= cur_loop .or. vuses(i)%f%s /= f%s .or. vuses(i)%f%n /= n) cycle
      if (vuses(i)%guarded .and. .not. vuses(i)%check) cycle
      if (any(vuses(i)%f%const /= f%const) .or. any(vuses(i)%f%coef(1:n) /= f%coef(1:n)) .or. &
          any(vuses(i)%f%d(1:n) /= f%d(1:n)) .or. any(vuses(i)%f%s1(1:n) /= f%s1(1:n)) .or. &
          any(vuses(i)%f%s2(1:n) /= f%s2(1:n))) cycle
      return
    end do
    always_used = .false.
  end function always_used

  logical function plain_scalar(n)         ! a variable that only its name refers to
    integer, intent(in) :: n
    integer :: s, k
    plain_scalar = .false.
    if (nd(n)%bind /= 0 .or. nd(n)%rank /= 0) return
    s = nd(n)%sym
    if (sy(s)%cls /= C_VAR .or. sy(s)%pointer .or. sy(s)%alloc .or. sy(s)%target .or. sy(s)%poly .or. sy(s)%assoc) return
    k = top_of(s)
    if (sy(k)%target .or. sy(k)%assoc) return
    plain_scalar = exists(s)
  end function plain_scalar

  ! a variable of a procedure that is translated in place; it lives as long as the iteration
  logical function passing(n)
    integer, intent(in) :: n
    integer :: s
    passing = .false.
    if (nd(n)%bind /= 0 .or. nd(n)%rank /= 0 .or. nd(n)%ty /= TY_REAL) return
    s = nd(n)%sym
    if (sy(s)%packed) passing = .true.
    if (sy(s)%cls /= C_VAR .or. sy(s)%store /= S_FRAME .or. sy(s)%isclone .or. sy(s)%parent /= 0 .or. sy(s)%assoc) return
    if (sy(s)%pointer .or. sy(s)%alloc .or. sy(s)%target .or. sy(s)%poly .or. inline_depth == 0 .or. cur_loop == 0) return
    if (sy(s)%scope <= 0) return
    passing = s > counted(cur_loop)%nsym .and. sc(sy(s)%scope)%inline_in /= 0
  end function passing

  ! can the expression n of kind kd be calculated for several elements at once? nest: operands of an
  ! array assignment
  recursive logical function simple_tree(n, kd, nest) result(ok)
    integer, intent(in) :: n, kd
    logical, intent(in) :: nest
    integer :: a, i
    a = nd(n)%a
    ok = .false.
    if (nd(n)%ty /= TY_REAL .or. nd(n)%kd /= kd) return
    if (math_function(n) /= 0) then
      ok = simple_tree(a, kd, nest)
      if (ok) ok = need(a) <= MAXNEED
      if (nd(n)%op == N_POW) a = nd(n)%b
      if (nd(n)%op == N_INTR) a = nd(a)%next
      if (.not. ok .or. a == 0) return
      ok = simple_tree(a, kd, nest)
      if (ok) ok = need(a) < MAXNEED
      return
    end if
    select case (nd(n)%op)
    case (N_RCON)
      ok = .true.
    case (N_VAR)
      if (nest) then
        ok = nd(n)%rank == 0 .and. nd(n)%bind == 0
      else
        ok = plain_scalar(n)
        if (.not. ok) ok = passing(n)
      end if
    case (N_CALL)
      ok = call_check(n, kd, nest)
    case (N_TMP)
      ok = nest
    case (N_CUR)
      ok = nest .and. nd(n)%a == 0 .and. nd(n)%c == 0
    case (N_ELEM)
      ok = .not. nest .and. nd(n)%bind == 0
    case (N_ADD, N_SUB, N_MUL, N_DIV)
      ok = simple_tree(a, kd, nest)
      if (ok) ok = simple_tree(nd(n)%b, kd, nest)
    case (N_POW)
      i = nd(n)%b
      if (nd(i)%ty /= TY_INT .or. nd(i)%op /= N_ICON) return
      if (nd(i)%lval == 2) ok = simple_tree(a, kd, nest)
    case (N_NEG, N_PAREN)
      ok = simple_tree(a, kd, nest)
    case (N_INTR)
      select case (nd(n)%ival)
      case (I_ABS, I_SQRT)
        ok = simple_tree(a, kd, nest)
      case (I_MERGE)                       ! only one of the two is evaluated in the usual code
        ok = simple_tree(a, kd, nest) .and. .not. has_effects(a)
        a = nd(a)%next
        if (ok) ok = simple_tree(a, kd, nest) .and. .not. has_effects(a)
        if (ok) ok = simple_condition(nd(a)%next, kd, nest)
      case (I_MIN, I_MAX)
        i = a
        ok = .true.
        do while (i /= 0 .and. ok)
          ok = simple_tree(i, kd, nest)
          i = nd(i)%next
        end do
      case default
        ok = .false.
      end select
    case default
      ok = .false.
    end select
  end function simple_tree

  ! number of the function in the runtime library if it can be called for several numbers, otherwise 0
  integer function math_function(n) result(k)
    integer, intent(in) :: n
    k = 0
    if (nd(n)%op == N_POW) then
      if (nd(nd(n)%b)%ty == TY_REAL .and. nd(n)%ty == TY_REAL) k = RT_POWR
    else if (nd(n)%op == N_INTR .and. nd(n)%ty == TY_REAL) then
      select case (nd(n)%ival)
      case (I_EXP);   k = RT_EXP
      case (I_LOG);   k = RT_LOG
      case (I_LOG10); k = RT_LOG10
      case (I_SIN);   k = RT_SIN
      case (I_COS);   k = RT_COS
      case (I_TAN);   k = RT_TAN
      case (I_ASIN);  k = RT_ASIN
      case (I_ACOS);  k = RT_ACOS
      case (I_ATAN);  k = RT_ATAN
      case (I_ATAN2); k = RT_ATAN2
      case (I_SINH);  k = RT_SINH
      case (I_COSH);  k = RT_COSH
      case (I_TANH);  k = RT_TANH
      end select
    end if
  end function math_function

  ! comparisons of real numbers of kind kd, and their combinations
  recursive logical function simple_condition(n, kd, nest) result(ok)
    integer, intent(in) :: n, kd
    logical, intent(in) :: nest
    ok = .false.
    select case (nd(n)%op)
    case (N_CMP)
      if (nd(nd(n)%a)%ty /= TY_REAL) return
      ok = simple_tree(nd(n)%a, kd, nest)
      if (ok) ok = simple_tree(nd(n)%b, kd, nest)
    case (N_AND, N_OR)
      ok = simple_condition(nd(n)%a, kd, nest)
      if (ok) ok = simple_condition(nd(n)%b, kd, nest) .and. .not. has_effects(nd(n)%b)
    case (N_NOT, N_PAREN)
      ok = simple_condition(nd(n)%a, kd, nest)
    end select
  end function simple_condition

  ! is n = c + a * b, c - a * b or a * b - c, to be rounded only once? b = 0: a**2
  logical function fusible(n, a, b, c, op)
    integer, intent(in) :: n
    integer, intent(out) :: a, b, c, op
    integer :: l, r, m, k
    logical :: product
    fusible = .false.
    if (.not. fma .or. (nd(n)%op /= N_ADD .and. nd(n)%op /= N_SUB)) return
    l = nd(n)%a
    r = nd(n)%b
    do k = 1, 2                            ! the right one first
      m = merge(r, l, k == 1)
      product = nd(m)%op == N_MUL
      if (nd(m)%op == N_POW) product = nd(nd(m)%b)%op == N_ICON .and. nd(nd(m)%b)%lval == 2 .and. nd(nd(m)%b)%ty == TY_INT
      if (product) exit
    end do
    if (k > 2) return
    c = l + r - m
    a = nd(m)%a
    b = 0
    if (nd(m)%op == N_MUL) b = nd(m)%b
    op = FUSE_ADD
    if (nd(n)%op == N_SUB) op = merge(FUSE_FROM, FUSE_LESS, k == 1)
    fusible = .true.
  end function fusible

  ! does the expression n call a function that is not pure? As the second operand of .and. or .or. it is only
  ! called if its value matters
  recursive logical function has_effects(n) result(r)
    integer, intent(in) :: n
    integer :: i
    r = .false.
    if (n == 0) return
    select case (nd(n)%op)
    case (N_CALL)
      r = .not. pr(sy(nd(n)%sym)%proc)%pure
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0 .and. .not. r)
        r = has_effects(i)
        i = nd(i)%next
      end do
    case (N_CMP, N_AND, N_OR, N_NOT, N_PAREN, N_NEG, N_ADD, N_SUB, N_MUL, N_DIV, N_POW)
      r = has_effects(nd(n)%a)
      if (.not. r) r = has_effects(nd(n)%b)
    end select
  end function has_effects

  recursive integer function need(n) result(r)             ! number of registers
    integer, intent(in) :: n
    integer :: i, a, b, c
    r = 1
    if (math_function(n) /= 0) return
    select case (nd(n)%op)
    case (N_ADD, N_SUB, N_MUL, N_DIV)
      if (fusible(n, a, b, c, i)) then
        r = max(need(c), 1 + need(a), 3)
        if (b /= 0) r = max(r, 2 + need(b))
        return
      end if
      r = max(need(nd(n)%a), 1 + need(nd(n)%b), 3)
    case (N_CMP, N_AND, N_OR)
      r = max(need(nd(n)%a), need(nd(n)%b)) + 1
    case (N_POW, N_NEG, N_PAREN, N_NOT)
      r = need(nd(n)%a)
    case (N_INTR)
      i = nd(n)%a
      r = need(i)
      i = nd(i)%next
      if (nd(n)%ival == I_MERGE) then
        r = max(r, 1 + need(i), 2 + need(nd(i)%next))
        return
      end if
      do while (i /= 0)
        r = max(r, 1 + need(i), 4)
        i = nd(i)%next
      end do
    end select
  end function need

  recursive subroutine note_uses(n, ok)
    integer, intent(in) :: n
    logical, intent(inout) :: ok
    integer :: i, k
    type(form_t) :: f
    if (.not. ok) return
    select case (nd(n)%op)
    case (N_ELEM)
      call describe(n, f, ok)
      if (ok) call add_use(f, .false., ok)
    case (N_VAR)
      if (passing(n)) return
      do k = 1, nvalue
        if (values(k)%loop /= cur_loop .or. values(k)%s /= nd(n)%sym) cycle
        if (values(k)%reduce /= 0) ok = .false.
        return
      end do
      k = top_of(nd(n)%sym)
      if ((guarded .and. sy(k)%optional) .or. sy(k)%given == 2) then       ! it may be absent
        ok = .false.
        return
      end if
      call add_value(value_t(cur_loop, nd(n)%sym))
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_CMP, N_AND, N_OR)
      call note_uses(nd(n)%a, ok)
      call note_uses(nd(n)%b, ok)
    case (N_CALL)
      i = nd(n)%a
      do while (i /= 0)
        if (nd(i)%op == N_VAR) then        ! the name stands for the variable itself
          if (nd(i)%ty == TY_REAL .and. nd(i)%kd == nd(n)%kd .and. nd(i)%rank == 0) then
            if (plain_scalar(i)) call note_uses(i, ok)
          end if
        else if (nd(i)%ty == TY_REAL .and. nd(i)%op /= N_ABSENT) then
          call note_uses(i, ok)
        end if
        i = nd(i)%next
      end do
    case (N_POW, N_NEG, N_PAREN, N_NOT)
      call note_uses(nd(n)%a, ok)
      if (nd(n)%op == N_POW) call note_uses(nd(n)%b, ok)
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0)
        call note_uses(i, ok)
        i = nd(i)%next
      end do
    end select
  end subroutine note_uses

  ! ---------------------------------------------------------------- decision
  subroutine finish_vectors()              ! after finish_plans
    integer :: k, i, p, distance, n
    logical :: ok, sums
    if (planning /= PLAN_USE .or. .not. vectorize) return
    do k = 1, ncounted
      ok = counted(k)%nstmt > 0 .and. &
           counted(k)%nstmt == counted(k)%nvec .and. counted(k)%step /= 0 .and. .not. counted(k)%calls
      if (.not. ok) cycle
      n = 0
      do i = 1, nvuse
        if (vuses(i)%loop /= k .or. .not. ok) cycle
        call find_plan(vuses(i)%f, k, p, distance)
        ok = p > 0
        if (.not. ok) cycle
        if (vuses(i)%write) n = n + 1
        if (.not. is_fixed(plans(p), counted(k)%var)) cycle
        if (vuses(i)%write) ok = .false.
        call add_element(k, p, distance)
      end do
      if (ok .and. n > 0 .and. .not. counted(k)%free) ok = in_order(k, vector_bytes / counted(k)%kd)
      sums = .false.
      do i = 1, nvalue
        if (values(i)%loop == k .and. values(i)%reduce /= 0) sums = .true.
      end do
      counted(k)%vec = ok .and. (n > 0 .or. counted(k)%nest .or. sums)
      if (sums) counted(k)%copies = turn_copies(counted(k)%kd)
    end do
  end subroutine finish_vectors

  subroutine add_element(loop, p, distance)
    integer, intent(in) :: loop, p, distance
    integer :: i
    do i = 1, nvalue
      if (values(i)%loop == loop .and. values(i)%plan == p .and. values(i)%distance == distance) return
    end do
    call add_value(value_t(loop, 0, 0, p, distance))
  end subroutine add_element

  logical function is_fixed(p, var)        ! does the element not depend on the loop variable?
    type(plan_t), intent(in) :: p
    integer, intent(in) :: var
    integer :: i
    is_fixed = .true.
    do i = 1, p%f%n
      if (p%f%s1(i) == var .or. p%f%s2(i) == var) is_fixed = .false.
    end do
  end function is_fixed

  subroutine renumber_vectors()            ! symbols have other numbers in the later translations
    integer :: i
    if (.not. allocated(new_number)) return
    do i = 1, nvalue
      if (values(i)%s > 0) values(i)%s = new_number(values(i)%s)
    end do
    do i = 1, nvuse
      if (vuses(i)%check) call renumber(vuses(i)%f)
    end do
    do i = 1, ncounted
      counted(i)%var = new_number(counted(i)%var)
    end do
  end subroutine renumber_vectors

  ! may width iterations of loop k be done together, statement by statement?
  logical function in_order(k, width)
    integer, intent(in) :: k, width
    integer :: i, j, delta
    logical :: never, known
    in_order = .true.
    do i = 1, nvuse
      if (vuses(i)%loop /= k .or. .not. vuses(i)%write) cycle
      do j = 1, nvuse
        if (vuses(j)%loop /= k .or. i == j) cycle
        call compare_uses(vuses(i)%f, vuses(j)%f, k, never, known, delta)
        if (never) cycle
        if (.not. known) then
          in_order = .false.
          return
        end if
        if (delta == 0 .or. abs(delta) >= width) cycle
        if (delta > 0) then                ! j needs it (or writes again) some iterations later
          if (vuses(i)%stmt < vuses(j)%stmt) cycle
        else                               ! j was some iterations earlier
          if (vuses(j)%stmt < vuses(i)%stmt) cycle
          if (vuses(j)%stmt == vuses(i)%stmt .and. .not. vuses(j)%write) cycle
        end if
        in_order = .false.
        return
      end do
    end do
  end function in_order

  ! never: w and r are always different elements; known: r uses the element of w delta iterations later
  subroutine compare_uses(w, r, k, never, known, delta)
    type(form_t), intent(in) :: w, r
    integer, intent(in) :: k
    logical, intent(out) :: never, known
    integer, intent(out) :: delta
    integer :: d, i, var, coef, step, tw, tr
    integer(i8) :: diff
    logical :: first
    never = .false.
    known = .false.
    delta = 0
    if (w%s /= r%s) then
      tw = top_of(w%s)
      tr = top_of(r%s)
      if (sy(tw)%assoc .or. sy(tr)%assoc) then
        never = root_of(tw) /= root_of(tr) .and. .not. may_be_target(w%s) .and. .not. may_be_target(r%s)
      else
        never = .not. (may_be_target(w%s) .and. may_be_target(r%s))
      end if
      return
    end if
    if (w%n /= r%n) return
    do i = 1, w%n
      if (w%coef(i) /= r%coef(i) .or. w%d(i) /= r%d(i) .or. w%s1(i) /= r%s1(i) .or. w%s2(i) /= r%s2(i)) return
    end do
    var = counted(k)%var
    step = counted(k)%step
    first = .true.
    do d = 1, sy(w%s)%rank
      coef = 0
      do i = 1, w%n
        if (w%d(i) /= d .or. (w%s1(i) /= var .and. w%s2(i) /= var)) cycle
        if (w%s2(i) /= 0) return           ! i * n
        coef = int(w%coef(i))
      end do
      diff = w%const(d) - r%const(d)
      if (coef == 0) then
        if (diff /= 0) never = .true.
      else if (mod(diff, int(coef, kind=i8) * step) /= 0 .or. abs(diff) > 1000000000) then
        never = .true.
      else
        i = int(diff / (int(coef, kind=i8) * step))
        if (.not. first .and. i /= delta) never = .true.
        delta = i
        first = .false.
      end if
    end do
    known = .not. first
  end subroutine compare_uses

  logical function may_be_target(s)
    integer, intent(in) :: s
    integer :: k
    k = top_of(s)
    may_be_target = sy(s)%pointer .or. sy(s)%target .or. sy(k)%target .or. sy(k)%pointer
  end function may_be_target

  ! later translations: the streams are ready; are the neighbours really 8 (4) bytes apart, as far as
  ! it is known?
  logical function can_vectorize(k)
    integer, intent(in) :: k
    integer :: i
    can_vectorize = counted(k)%vec
    if (.not. can_vectorize) return
    do i = 1, nplan
      if (plans(i)%loop /= k .or. is_fixed(plans(i), counted(k)%var)) cycle
      if (plans(i)%incslot == 0 .and. plans(i)%incdim == 0 .and. plans(i)%inc /= counted(k)%kd) can_vectorize = .false.
    end do
  end function can_vectorize

  ! ---------------------------------------------------------------- expressions
  ! for an array assignment: the scalar operands of n, which will be copied
  recursive subroutine start_values(n)
    integer, intent(in) :: n
    integer :: i
    select case (nd(n)%op)
    case (N_VAR, N_TMP)
      call add_value(value_t(0, 0, n))
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_CMP, N_AND, N_OR)
      call start_values(nd(n)%a)
      call start_values(nd(n)%b)
    case (N_CALL)
      i = nd(n)%a
      do while (i /= 0)
        if (nd(i)%ty == TY_REAL .and. nd(i)%op /= N_VAR .and. nd(i)%op /= N_ABSENT) call start_values(i)
        i = nd(i)%next
      end do
    case (N_POW, N_NEG, N_PAREN, N_NOT)
      call start_values(nd(n)%a)
      if (math_function(n) /= 0) call start_values(nd(n)%b)
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0)
        call start_values(i)
        i = nd(i)%next
      end do
    end select
  end subroutine start_values

  type(opnd) function value_place(n, p, distance)
    integer, intent(in) :: n, p, distance
    integer :: k
    if (nd(n)%op == N_VAR) then
      if (sy(nd(n)%sym)%packed) then
        value_place = frame(sy(nd(n)%sym)%addr)
        return
      end if
    end if
    do k = nvalue, 1, -1
      if (values(k)%node == n) exit        ! operand of an array assignment
      if (vec_loop == 0 .or. values(k)%loop /= vec_loop) cycle
      if (p > 0) then
        if (values(k)%plan == p .and. values(k)%distance == distance) exit
      else
        if (values(k)%s == nd(n)%sym) exit
      end if
    end do
    if (k == 0) call fail_at(nd(n)%line, 'internal error: vector')
    value_place = frame(values(k)%slot)
    if (values(k)%reduce /= 0) value_place = frame(values(k)%slot + copy_no * vector_bytes)
  end function value_place

  type(opnd) function place_of_leaf(n) result(o)           ! memory; element, constant or value
    integer, intent(in) :: n
    integer :: p, distance
    select case (nd(n)%op)
    case (N_RCON)
      o = copies_of(n)
    case (N_CUR)
      do p = nvalue, 1, -1                 ! the same element all the time
        if (values(p)%node == n) exit
      end do
      if (p > 0) then
        o = frame(values(p)%slot)
      else
        o = through(frame(nd(n)%cur), copy_no * vector_bytes)
      end if
    case (N_CALL, N_INTR, N_POW)
      o = frame(nd(n)%cur)                 ! see hoist_calls
    case (N_ELEM)
      call find_stream(n, p, distance)
      if (p == 0) call fail_at(nd(n)%line, 'internal error: vector element')
      if (is_fixed(plans(p), counted(vec_loop)%var)) then
        o = value_place(n, p, distance)
      else
        o = through(frame(plans(p)%slot), distance + copy_no * vector_bytes)
      end if
    case default
      o = value_place(n, 0, 0)
    end select
  end function place_of_leaf

  type(opnd) function copies_of(n) result(o)               ! constant
    integer, intent(in) :: n
    integer :: w(2), i
    call data_align(vector_bytes)
    o%seg = SEG_DATA
    o%disp = ndata
    if (nd(n)%kd == 8) then
      w = transfer(nd(n)%rval, w)
    else
      w = transfer(real(nd(n)%rval), 0)
    end if
    do i = 1, vector_bytes / 8
      call data_int(w(1))
      call data_int(w(2))
    end do
  end function copies_of

  logical function is_operand(n)           ! may instructions refer to it directly? without AVX2 only at multiples of 16
    integer, intent(in) :: n
    is_operand = nd(n)%op == N_RCON .or. (avx2 .and. any(nd(n)%op == [N_VAR, N_TMP, N_CUR, N_ELEM, N_CALL]))
    if (math_function(n) /= 0) is_operand = avx2 .or. home_of(frame(nd(n)%cur)) >= 0
    if (is_operand) return
    if (nd(n)%op == N_VAR .or. nd(n)%op == N_TMP) is_operand = home_of(value_place(n, 0, 0)) >= 0
    if (nd(n)%op == N_CALL) is_operand = home_of(frame(nd(n)%cur)) >= 0
  end function is_operand

  recursive subroutine gen_vector(n)       ! the values of n become the last register
    integer, intent(in) :: n
    integer :: a, b, c, op
    if (math_function(n) /= 0) then
      call vload(vec_kind, place_of_leaf(n))
      return
    end if
    if (fusible(n, a, b, c, op)) then
      call gen_vector(c)
      call gen_vector(a)
      if (b == 0) then
        call fused(vec_kind, op, .true., .true.)
      else if (is_operand(b)) then
        call fused(vec_kind, op, .true., .false., place_of_leaf(b))
      else
        call gen_vector(b)
        call fused(vec_kind, op, .true., .false.)
      end if
      return
    end if
    a = nd(n)%a
    b = nd(n)%b
    select case (nd(n)%op)
    case (N_RCON, N_VAR, N_TMP, N_CUR, N_ELEM, N_CALL)
      call vload(vec_kind, place_of_leaf(n))
    case (N_PAREN)
      call gen_vector(a)
    case (N_NEG)
      call gen_vector(a)
      call vneg()
    case (N_POW)
      call gen_vector(a)
      call vsquare()
    case (N_ADD, N_SUB, N_MUL, N_DIV)
      select case (nd(n)%op)
      case (N_ADD); op = F_ADD
      case (N_MUL); op = F_MUL
      case (N_SUB); op = F_SUB
      case default; op = F_DIV
      end select
      if (is_operand(b)) then
        call gen_vector(a)
        call vop_at(op, place_of_leaf(b))
      else if (is_operand(a) .and. (op == F_ADD .or. op == F_MUL)) then
        call gen_vector(b)
        call vop_at(op, place_of_leaf(a))
      else
        call gen_vector(a)
        call gen_vector(b)
        call vop(op)
      end if
    case (N_INTR)
      call gen_vector(a)
      select case (nd(n)%ival)
      case (I_ABS)
        call vabs()
      case (I_SQRT)
        call vsqrt()
      case (I_MERGE)
        b = nd(a)%next
        call gen_vector(b)
        call gen_mask(nd(b)%next, .false.)
        call vselect()
      case default
        b = nd(a)%next
        do while (b /= 0)
          call gen_vector(b)
          call vchoose(nd(n)%ival == I_MAX)
          b = nd(b)%next
        end do
      end select
    case default
      call fail_at(nd(n)%line, 'internal error: gen_vector')
    end select
  end subroutine gen_vector

  recursive subroutine gen_mask(n, negate) ! the condition n, or .not. n
    integer, intent(in) :: n
    logical, intent(in) :: negate
    integer :: a, b, k
    a = nd(n)%a
    b = nd(n)%b
    select case (nd(n)%op)
    case (N_CMP)
      k = nd(n)%ival
      if (k == K_GT .or. k == K_GE) then   ! b < a
        a = b
        b = nd(n)%a
      end if
      call gen_vector(a)
      select case (k)
      case (K_EQ);       k = 0
      case (K_NE);       k = 4
      case (K_LT, K_GT); k = 1
      case default;      k = 2
      end select
      k = merge(ieor(k, 4), k, negate)
      if (is_operand(b) .and. nd(b)%op /= N_RCON) then
        call vcompare_at(k, place_of_leaf(b))
      else
        call gen_vector(b)
        call vcompare(k)
      end if
    case (N_AND, N_OR)
      call gen_mask(a, negate)
      call gen_mask(b, negate)
      call vmask((nd(n)%op == N_AND) .neqv. negate)
    case (N_NOT)
      call gen_mask(a, .not. negate)
    case (N_PAREN)
      call gen_mask(a, negate)
    case default
      call fail_at(nd(n)%line, 'internal error: mask')
    end select
  end subroutine gen_mask

  subroutine load_ones()                   ! the mask that is always true
    type(opnd) :: o
    integer :: i
    call data_align(vector_bytes)
    o%seg = SEG_DATA
    o%disp = ndata
    do i = 1, vector_bytes / 4
      call data_int(-1)
    end do
    call vload(vec_kind, o)
  end subroutine load_ones

  ! the functions in n are called first, before anything is in a register; also those of the runtime library
  recursive subroutine hoist_calls(n)
    integer, intent(in) :: n
    integer :: i
    if (math_function(n) /= 0) then
      call call_vector(n)
      return
    end if
    select case (nd(n)%op)
    case (N_CALL)
      call call_vector(n)
    case (N_ADD, N_SUB, N_MUL, N_DIV, N_CMP, N_AND, N_OR)
      call hoist_calls(nd(n)%a)
      call hoist_calls(nd(n)%b)
    case (N_POW, N_NEG, N_PAREN, N_NOT)
      call hoist_calls(nd(n)%a)
    case (N_INTR)
      i = nd(n)%a
      do while (i /= 0)
        call hoist_calls(i)
        i = nd(i)%next
      end do
    end select
  end subroutine hoist_calls

  recursive subroutine vector_store(l, r)
    integer, intent(in) :: l, r
    call hoist_calls(r)
    call gen_vector(r)
    if (mask_slot /= 0) then
      call vload(vec_kind, place_of_leaf(l))
      call vload(vec_kind, frame(mask_slot))
      call vselect()
    end if
    call vstore(vec_kind, place_of_leaf(l))
  end subroutine vector_store
end module m_vec
