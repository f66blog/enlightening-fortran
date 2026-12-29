! m_loop - addresses of array elements in counted loops (64-bit programs)
!
! The address of a(i+1, k) in a loop over i is a linear function of i, if k and the place and shape of
! a stay the same. Then it need not be computed again and again: a word of the frame (a stream) gets the
! address for the first iteration in front of the loop and is increased at its end.
!   1st translation: every element used in a loop is noted as a plan (collect); then finish_plans
!                    looks through the accesses noted by m_x86 and drops what can change in the loop
!   later ones:      m_gen makes the streams at the start of the loop and uses them (find_stream)
module m_loop
  use m_lex
  use m_emit
  use m_x86
  use m_expr
  implicit none
  public
  private :: add_terms, put_term, scalar_dep, array_deps, put_dep, changed

  integer, parameter :: PLAN_OFF = 0, PLAN_COLLECT = 1, PLAN_USE = 2
  integer :: planning = PLAN_OFF
  integer, parameter :: MAXTERM = 8, MAXDEP = 12, MAXSTREAM = 10
  ! element of the array s: subscript d is const(d) plus the terms of dimension d, coef * s1 [* s2]
  type :: form_t
    integer :: s = 0, n = 0
    integer(i8) :: const(MAXRANK) = 0, coef(MAXTERM) = 0
    integer :: d(MAXTERM) = 0, s1(MAXTERM) = 0, s2(MAXTERM) = 0
  end type form_t
  type :: dep_t                            ! storage that must not change; calls: nor by a procedure
    integer :: tag = 0, disp = 0, size = 0
    logical :: calls = .false.
  end type dep_t
  type :: plan_t
    integer :: loop = 0                    ! number of the loop in the procedure
    type(form_t) :: f
    integer :: ndep = 0
    type(dep_t) :: dep(MAXDEP)
    logical :: ok = .false.
    integer :: slot = 0                    ! frame word with the address
    integer :: inc = 0, incslot = 0        ! increase: a constant, or a word in the frame ...
    integer :: incdim = 0                  ! ... or the stride of this dimension
  end type plan_t
  type(plan_t), allocatable :: plans(:)
  integer :: nplan = 0
  type :: counted_t
    integer :: first = 0, last = 0         ! code
    integer :: nsym = 0, var = 0, nplan = 0
    logical :: calls = .false.
    integer :: step = 0                    ! 0: only known at run time
    integer :: kd = 0, nstmt = 0, nvec = 0 ! see m_vec: kind of the reals, statements, those that are possible
    integer :: depth = 0, stmt = 0         ! inline_depth of the loop, and its last own statement
    integer :: copies = 1                  ! the vector loop does this many vectors per turn
    logical :: vec = .false., free = .false.               ! free: do concurrent, no iteration needs another one
    logical :: nest = .false.              ! no loop, but an assignment of arrays that calls functions
  end type counted_t
  type(counted_t), allocatable :: counted(:)
  integer :: ncounted = 0, cur_loop = 0
  ! The first reference to x%n makes a symbol for it, the clone. Elements of x%a are addressed in front of
  ! the loop, so the later translations start with the clones that the first one made: clone k is the
  ! component clone_comp(k) of clone_of(k), which can be one of the clones before
  integer :: outside = 0, nclone = 0       ! outside: number of symbols before the translation
  integer, allocatable :: clone_of(:), clone_comp(:), new_number(:)

contains

  subroutine start_plans()                 ! before the first translation of a procedure
    if (.not. allocated(plans)) allocate(plans(64), counted(64))
    nplan = 0
    nclone = 0
    outside = nsym
    planning = PLAN_COLLECT
  end subroutine start_plans

  integer function next_loop(s, step) result(k)            ! s: loop variable
    integer, intent(in) :: s, step
    type(counted_t), allocatable :: t(:)
    ncounted = ncounted + 1
    k = ncounted
    if (planning == PLAN_USE) then         ! the plans know the symbols by their numbers
      if (nsym /= counted(k)%nsym) call fail('internal error: other symbols than in the first translation')
    end if
    if (planning /= PLAN_COLLECT) return
    if (k > size(counted)) then
      allocate(t(2 * k))
      t(1:k-1) = counted
      call move_alloc(t, counted)
    end if
    counted(k) = counted_t(ncode, 0, nsym, s)
    counted(k)%step = step
    counted(k)%depth = inline_depth
  end function next_loop

  integer function esize(s)
    integer, intent(in) :: s
    esize = sy(s)%kd
    if (sy(s)%ty == TY_CHR) esize = sy(s)%clen
    if (sy(s)%ty == TY_DER) esize = td(sy(s)%kd)%size
    if (sy(s)%ty == TY_CPX) esize = 2 * sy(s)%kd
  end function esize

  ! distance in bytes of neighbours in dimension d, 0 if it is only known at run time
  integer(i8) function fixed_stride(s, d) result(r)
    integer, intent(in) :: s, d
    integer :: k
    r = 0
    if (sy(s)%constshape .and. .not. has_desc(s)) then
      r = esize(s)
      do k = 1, d - 1
        r = r * sy(s)%ext(k)
      end do
    else if (d == 1 .and. .not. strided(s)) then
      r = esize(s)
    end if
  end function fixed_stride

  ! ---------------------------------------------------------------- subscripts
  subroutine describe(n, f, ok)            ! n: array element
    integer, intent(in) :: n
    type(form_t), intent(out) :: f
    logical, intent(out) :: ok
    integer :: i, d
    ok = .false.
    if (nd(n)%bind /= 0) return
    f%s = nd(n)%sym
    if (sy(f%s)%poly .or. sy(f%s)%rank == 0) return
    if (sy(f%s)%ty == TY_CHR .and. sy(f%s)%clen < 0) return
    ok = .true.
    i = nd(n)%a
    do d = 1, sy(f%s)%rank
      call add_terms(i, 1_i8, 0, d, f, ok)
      if (.not. ok) return
      i = nd(i)%next
    end do
  end subroutine describe

  recursive subroutine add_terms(n, factor, v, d, f, ok)     ! factor * v * expression n, v may be 0
    integer, intent(in) :: n, v, d
    integer(i8), intent(in) :: factor
    type(form_t), intent(inout) :: f
    logical, intent(inout) :: ok
    integer :: a, b
    a = nd(n)%a
    b = nd(n)%b
    if (nd(n)%ty /= TY_INT .or. nd(n)%rank /= 0 .or. abs(factor) > 1000000) ok = .false.
    if (.not. ok) return
    select case (nd(n)%op)
    case (N_ICON)
      if (.not. below(int_value(n), 1000000001_i8)) then
        ok = .false.
      else if (v == 0) then
        f%const(d) = f%const(d) + factor * int_value(n)
      else
        call put_term(factor * int_value(n), v, 0, d, f, ok)
      end if
    case (N_VAR)
      if (nd(n)%bind /= 0) then
        ok = .false.
      else
        call put_term(factor, nd(n)%sym, v, d, f, ok)
      end if
    case (N_PAREN, N_CVT)
      call add_terms(a, factor, v, d, f, ok)
    case (N_NEG)
      call add_terms(a, -factor, v, d, f, ok)
    case (N_ADD)
      call add_terms(a, factor, v, d, f, ok)
      call add_terms(b, factor, v, d, f, ok)
    case (N_SUB)
      call add_terms(a, factor, v, d, f, ok)
      call add_terms(b, -factor, v, d, f, ok)
    case (N_MUL)
      if (nd(a)%op == N_ICON .and. below(int_value(a), 1000000_i8)) then
        call add_terms(b, factor * int_value(a), v, d, f, ok)
      else if (nd(b)%op == N_ICON .and. below(int_value(b), 1000000_i8)) then
        call add_terms(a, factor * int_value(b), v, d, f, ok)
      else if (nd(a)%op == N_VAR .and. nd(a)%bind == 0 .and. v == 0) then
        call add_terms(b, factor, nd(a)%sym, d, f, ok)
      else if (nd(b)%op == N_VAR .and. nd(b)%bind == 0 .and. v == 0) then
        call add_terms(a, factor, nd(b)%sym, d, f, ok)
      else
        ok = .false.
      end if
    case default
      ok = .false.
    end select
  end subroutine add_terms

  integer(i8) function int_value(n)
    integer, intent(in) :: n
    int_value = nd(n)%ival
    if (nd(n)%kd == 8) int_value = nd(n)%lval
  end function int_value

  subroutine put_term(coef, a, b, d, f, ok)                  ! terms are kept in order
    integer(i8), intent(in) :: coef
    integer, intent(in) :: a, b, d
    type(form_t), intent(inout) :: f
    logical, intent(inout) :: ok
    integer :: k, s1, s2, i
    s1 = max(a, b)
    s2 = min(a, b)
    do k = 1, f%n
      if (f%d(k) > d) exit
      if (f%d(k) < d) cycle
      if (f%s1(k) > s1) exit
      if (f%s1(k) < s1) cycle
      if (f%s2(k) > s2) exit
      if (f%s2(k) < s2) cycle
      f%coef(k) = f%coef(k) + coef
      return
    end do
    if (f%n == MAXTERM) then
      ok = .false.
      return
    end if
    do i = f%n, k, -1
      f%coef(i+1) = f%coef(i)
      f%d(i+1) = f%d(i)
      f%s1(i+1) = f%s1(i)
      f%s2(i+1) = f%s2(i)
    end do
    f%n = f%n + 1
    f%coef(k) = coef
    f%d(k) = d
    f%s1(k) = s1
    f%s2(k) = s2
  end subroutine put_term

  ! is the element f always at the same distance from g?
  logical function neighbours(f, g, distance)
    type(form_t), intent(in) :: f, g
    integer, intent(out) :: distance
    integer(i8) :: total
    integer :: k
    neighbours = .false.
    distance = 0
    if (f%s /= g%s .or. f%n /= g%n) return
    do k = 1, f%n
      if (f%coef(k) /= g%coef(k) .or. f%d(k) /= g%d(k) .or. f%s1(k) /= g%s1(k) .or. f%s2(k) /= g%s2(k)) return
    end do
    total = 0
    do k = 1, sy(f%s)%rank
      if (f%const(k) == g%const(k)) cycle
      if (fixed_stride(f%s, k) == 0) return
      total = total + (f%const(k) - g%const(k)) * fixed_stride(f%s, k)
    end do
    if (abs(total) > 1000000000) return
    distance = int(total)
    neighbours = .true.
  end function neighbours

  ! ---------------------------------------------------------------- plans
  subroutine collect(n)                    ! element n is used in the loop cur_loop
    integer, intent(in) :: n
    type(form_t) :: f
    type(plan_t), allocatable :: t(:)
    integer :: k, distance
    logical :: ok
    if (counted(cur_loop)%nest) return
    call describe(n, f, ok)
    if (.not. ok) return
    do k = 1, nplan
      if (plans(k)%loop /= cur_loop) cycle
      if (neighbours(f, plans(k)%f, distance)) return
    end do
    if (counted(cur_loop)%nplan == MAXSTREAM) return
    if (nplan == size(plans)) then
      allocate(t(2 * nplan))
      t(1:nplan) = plans
      call move_alloc(t, plans)
    end if
    plans(nplan+1) = plan_t(cur_loop, f)
    if (.not. exists(f%s)) ok = .false.
    if (ok) call array_deps(f%s, plans(nplan+1), ok)
    do k = 1, f%n
      if (ok) call scalar_dep(f%s1(k), plans(nplan+1), ok)
      if (ok .and. f%s2(k) /= 0) call scalar_dep(f%s2(k), plans(nplan+1), ok)
    end do
    if (.not. ok) return
    nplan = nplan + 1
    plans(nplan)%ok = .true.
    counted(cur_loop)%nplan = counted(cur_loop)%nplan + 1
  end subroutine collect

  integer function top_of(s) result(r)     ! the variable of which s is a component
    integer, intent(in) :: s
    r = s
    do while (sy(r)%parent /= 0)
      r = sy(r)%parent
    end do
  end function top_of

  logical function exists(s)               ! will there be the symbol s in front of the loop?
    integer, intent(in) :: s
    exists = s <= counted(cur_loop)%nsym .or. (sy(s)%parent /= 0 .and. top_of(s) <= outside)
  end function exists

  subroutine put_dep(p, tag, disp, size, calls, ok)
    type(plan_t), intent(inout) :: p
    integer, intent(in) :: tag, disp, size
    logical, intent(in) :: calls
    logical, intent(inout) :: ok
    if (tag == -9 .or. p%ndep == MAXDEP) then
      ok = .false.
      return
    end if
    p%ndep = p%ndep + 1
    p%dep(p%ndep) = dep_t(tag, disp, size, calls)
  end subroutine put_dep

  subroutine scalar_dep(s, p, ok)          ! a variable in a subscript
    integer, intent(in) :: s
    type(plan_t), intent(inout) :: p
    logical, intent(inout) :: ok
    integer :: k
    logical :: here, escapes
    ok = .false.
    if (.not. exists(s) .or. sy(s)%cls /= C_VAR) return
    if (s == counted(cur_loop)%var) then
      ok = .true.
      return
    end if
    if (sy(s)%pointer .or. sy(s)%alloc .or. sy(s)%target .or. sy(s)%poly) return
    if (sy(s)%isclone .and. sy(s)%parent == 0) return
    k = top_of(s)
    if (sy(k)%target .or. sy(k)%optional) return
    here = owner(sy(s)%scope) == owner(curscope)
    ok = .true.
    ! variables that others can reach may be changed by every call
    escapes = sy(s)%intent /= 1 .and. (sy(s)%isclone .or. sy(s)%store == S_DUMMY)
    call put_dep(p, TAG_DEFINE, s, 0, escapes, ok)
    select case (sy(s)%store)
    case (S_BSS, S_DATA)
      call put_dep(p, -merge(SEG_BSS, SEG_DATA, sy(s)%store == S_BSS), sy(s)%addr, sy(s)%kd, .true., ok)
    case (S_FRAME)
      if (.not. here) ok = .false.
      if (ok) call put_dep(p, tag_of(frame(sy(s)%addr)), sy(s)%addr, sy(s)%kd, .false., ok)
    case (S_DUMMY)
      if (.not. (sy(s)%isdummy .and. here)) ok = .false.
      if (ok) call put_dep(p, tag_of(frame(sy(s)%addr)), sy(s)%addr, WORD, .false., ok)
    case (S_BASED)                         ! component of an argument
      if (.not. (sy(s)%isclone .and. here)) ok = .false.
      if (ok) call put_dep(p, tag_of(frame(sy(s)%bslot)), sy(s)%bslot, WORD, .false., ok)
    case default
      ok = .false.
    end select
  end subroutine scalar_dep

  subroutine array_deps(s, p, ok)          ! place and shape of an array
    integer, intent(in) :: s
    type(plan_t), intent(inout) :: p
    logical, intent(inout) :: ok
    logical :: here, escapes
    if (sy(top_of(s))%optional .or. (sy(s)%isclone .and. sy(s)%parent == 0)) ok = .false.
    escapes = sy(s)%isclone .and. sy(s)%intent /= 1
    here = owner(sy(s)%scope) == owner(curscope)
    if (.not. here .and. sy(s)%store /= S_BSS .and. sy(s)%store /= S_DATA) ok = .false.
    if (.not. ok) return
    if (sy(s)%ashape) then
      call put_dep(p, tag_of(frame(sy(s)%dslot)), sy(s)%dslot, desc_bytes(s), .false., ok)
      return
    end if
    select case (sy(s)%store)
    case (S_BSS, S_DATA)
      if (has_desc(s)) call put_dep(p, -merge(SEG_BSS, SEG_DATA, sy(s)%store == S_BSS), sy(s)%addr, &
                                    desc_bytes(s), .true., ok)
    case (S_FRAME)
      if (has_desc(s)) call put_dep(p, tag_of(frame(sy(s)%addr)), sy(s)%addr, desc_bytes(s), escapes, ok)
    case (S_DUMMY)
      if (sy(s)%pointer .and. sy(s)%intent /= 1) ok = .false.
      if (ok) call put_dep(p, tag_of(frame(sy(s)%addr)), sy(s)%addr, WORD, has_desc(s) .and. sy(s)%intent /= 1, ok)
    case (S_BASED)
      if (has_desc(s) .and. .not. sy(s)%isclone) ok = .false.
      if (sy(s)%pointer .and. sy(s)%intent /= 1) ok = .false.
      if (ok) call put_dep(p, tag_of(frame(sy(s)%bslot)), sy(s)%bslot, WORD, has_desc(s) .and. escapes, ok)
    case default
      ok = .false.
    end select
  end subroutine array_deps

  ! after the first translation; internal: the procedure has internal procedures
  subroutine finish_plans(internal)
    logical, intent(in) :: internal
    integer :: i, k, n
    if (planning /= PLAN_COLLECT) return
    planning = PLAN_OFF
    if (nplan == 0 .and. .not. any(counted(1:ncounted)%nest)) return
    do i = 1, nacc
      if (acc(i)%tag /= TAG_CALL) cycle
      do k = 1, ncounted
        if (acc(i)%at >= counted(k)%first .and. acc(i)%at < counted(k)%last) counted(k)%calls = .true.
      end do
    end do
    n = 0
    do k = 1, nplan
      do i = 1, plans(k)%ndep
        if (changed(plans(k)%dep(i), counted(plans(k)%loop), internal)) exit
      end do
      if (i <= plans(k)%ndep) cycle
      n = n + 1
      plans(n) = plans(k)
    end do
    nplan = n
    if (n == 0 .and. .not. any(counted(1:ncounted)%nest)) return
    planning = PLAN_USE
  end subroutine finish_plans

  subroutine list_clones()                 ! and the numbers of symbols in the plans for the next time
    integer :: s, k, i
    logical, allocatable :: early(:)
    if (allocated(new_number)) deallocate(new_number)
    allocate(early(0:nsym))
    early = .false.
    nclone = 0
    do s = outside + 1, nsym
      if (sy(s)%parent == 0) cycle
      early(s) = sy(s)%parent <= outside .or. early(sy(s)%parent)
      if (early(s)) nclone = nclone + 1
    end do
    if (nclone == 0) return
    allocate(new_number(0:nsym))
    if (allocated(clone_of)) deallocate(clone_of, clone_comp)
    allocate(clone_of(nclone), clone_comp(nclone))
    k = 0
    i = 0
    do s = 0, nsym
      if (s <= outside) then
        new_number(s) = s
      else if (early(s)) then
        k = k + 1
        new_number(s) = outside + k
        clone_of(k) = new_number(sy(s)%parent)
        clone_comp(k) = sy(s)%comp
      else
        i = i + 1
        new_number(s) = outside + nclone + i
      end if
    end do
    do k = 1, nplan
      call renumber(plans(k)%f)
    end do
    do k = 1, ncounted                     ! symbols in front of the loop
      i = counted(k)%nsym
      counted(k)%nsym = outside + nclone + count(.not. early(outside+1:i))
    end do
  end subroutine list_clones

  subroutine renumber(f)
    type(form_t), intent(inout) :: f
    type(form_t) :: g
    logical :: ok
    integer :: i
    g = form_t(new_number(f%s), 0, f%const)
    ok = .true.
    do i = 1, f%n
      call put_term(f%coef(i), new_number(f%s1(i)), new_number(f%s2(i)), f%d(i), g, ok)
    end do
    f = g
  end subroutine renumber

  subroutine make_clones()
    integer :: k, s
    do k = 1, nclone
      s = clone_component(clone_of(k), clone_comp(k))
    end do
    if (nclone > 0 .and. s /= outside + nclone) call fail("internal error: components")
  end subroutine make_clones

  logical function changed(p, l, internal)
    type(dep_t), intent(in) :: p
    type(counted_t), intent(in) :: l
    logical, intent(in) :: internal
    integer :: i
    changed = l%calls .and. (p%calls .or. (internal .and. p%tag /= 0))
    if (changed) return
    if (p%tag == TAG_DEFINE) then
      do i = 1, nacc
        if (acc(i)%tag /= TAG_DEFINE) cycle
        if (acc(i)%at < l%first .or. acc(i)%at >= l%last) cycle
        changed = may_change(p%disp, acc(i)%disp)
        if (changed) return
      end do
      return
    end if
    do i = 1, nacc
      if (acc(i)%tag /= p%tag .or. .not. acc(i)%change) cycle
      if (acc(i)%at < l%first .or. acc(i)%at >= l%last) cycle
      changed = acc(i)%disp < p%disp + p%size .and. acc(i)%disp + 8 > p%disp
      if (acc(i)%kind == K_ADDRESS .and. p%tag > 0) changed = .true.
      if (changed) return
    end do
  end function changed

  logical function may_change(s, d)      ! does s change if d does? associate names have the same root
    integer, intent(in) :: s, d
    integer :: k
    if (top_of(s) == top_of(d)) then
      k = s
      do while (k /= 0 .and. k /= d)
        k = sy(k)%parent
      end do
      may_change = k /= 0
    else
      may_change = root_of(s) == root_of(d)
    end if
  end function may_change

  subroutine find_plan(f, loop, p, distance)               ! p = 0: there is none
    type(form_t), intent(in) :: f
    integer, intent(in) :: loop
    integer, intent(out) :: p, distance
    distance = 0
    do p = nplan, 1, -1
      if (plans(p)%loop /= loop) cycle
      if (neighbours(f, plans(p)%f, distance)) exit
    end do
  end subroutine find_plan

  ! ---------------------------------------------------------------- use
  subroutine find_stream(n, p, distance)   ! p: plan, or 0
    integer, intent(in) :: n
    integer, intent(out) :: p, distance
    type(form_t) :: f
    logical :: ok
    p = 0
    distance = 0
    call describe(n, f, ok)
    if (ok) call find_plan(f, cur_loop, p, distance)
  end subroutine find_stream
end module m_loop
