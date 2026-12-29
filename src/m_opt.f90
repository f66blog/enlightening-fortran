! m_opt - chooses variables that live in registers (64-bit programs)
!
! A procedure is translated twice. The first time m_x86 notes every access to the frame and to static
! variables. Words that are never used by their address, always with the same size and often enough
! get a register; loops count more, the inner ones most. The unit is a piece of the frame, not a
! variable: counters, strides and other internal values take part.
module m_opt
  use m_lex
  use m_x86
  use m_expr
  use m_gen
  implicit none
  private
  public :: choose_homes

  integer, parameter :: MAXENTRY = 4096, MAXHASH = 8191
  type :: entry_t
    integer :: tag = 0, disp = 0, kinds = 0, weight = 0
    integer :: first = 0, last = 0         ! part of the code where the value matters
    logical :: bad = .false., load = .false.               ! load: has a value at the start
  end type entry_t
  type(entry_t) :: en(MAXENTRY)
  integer :: nen = 0, chain_of(0:MAXHASH) = 0

contains

  ! start: state before the first translation; scope, size: of the procedure and its frame;
  ! contained: token where its internal procedures begin, or 0; old_places: reservations made before
  subroutine choose_homes(start, scope, size, contained, old_places)
    type(code_state), intent(in) :: start
    integer, intent(in) :: scope, size, contained, old_places
    integer, allocatable :: depth(:), first(:), last(:), reg_of(:)
    logical, allocatable :: hidden(:)
    integer :: i, k, e, w, r, nloop, best, least
    logical :: main, changed, real_one
    call no_homes()
    save_area = (size + 7) / 8 * 8
    if (nacc == 0) return
    main = sc(scope)%kind == SC_MAIN
    call list_loops(start, first, last, nloop)
    allocate(depth(ncode - start%ncode + 10), hidden(nsym))
    depth = 0
    do i = 1, nloop
      depth(first(i) - start%ncode + 1) = depth(first(i) - start%ncode + 1) + 1
      depth(last(i) - start%ncode + 1) = depth(last(i) - start%ncode + 1) - 1
    end do
    do i = 2, ubound(depth, dim=1)
      depth(i) = depth(i) + depth(i - 1)
    end do
    nen = 0
    chain_of = 0
    do i = 1, nacc
      if (acc(i)%tag == TAG_CALL .or. acc(i)%tag == TAG_DEFINE) cycle
      e = entry(acc(i)%tag, acc(i)%disp)
      if (e == 0) return                   ! too many
      en(e)%last = acc(i)%at
      if (acc(i)%kind >= K_OTHER) then
        en(e)%bad = .true.
        cycle
      end if
      w = ishft(1, 3 * max(0, min(5, depth(acc(i)%at - start%ncode + 1))))
      en(e)%weight = min(en(e)%weight, 1000000000) + w
      en(e)%kinds = ior(en(e)%kinds, ishft(1, acc(i)%kind))
      if (en(e)%weight == w) en(e)%first = acc(i)%at
    end do
    do i = 1, nacc
      if (acc(i)%kind /= K_ADDRESS) cycle
      if (acc(i)%tag > 0) then
        call exclude(acc(i)%tag, places(acc(i)%tag)%off, places(acc(i)%tag)%size)
      else if (acc(i)%tag == 0) then
        call exclude(0, acc(i)%disp, 2 * WORD)
      end if
    end do
    call exclude_overlaps()
    hidden = .false.
    if (contained > 0) call find_hidden(scope, hidden)
    call check_symbols(scope, main, hidden)
    ! --- the values must last for whole loops, except those that are made anew in every turn
    do e = 1, nen
      if (en(e)%bad) cycle
      if (en(e)%tag == 0 .or. en(e)%load) then
        en(e)%load = .true.
        en(e)%first = start%ncode
      end if
      changed = .true.
      do while (changed)
        changed = .false.
        do i = 1, nloop
          if (en(e)%last < first(i) .or. en(e)%first > last(i)) cycle
          if (en(e)%tag > old_places) then
            if (places(en(e)%tag)%at >= first(i) .and. places(en(e)%tag)%at < last(i)) cycle
          end if
          if (en(e)%first <= first(i) .and. en(e)%last >= last(i)) cycle
          en(e)%first = min(en(e)%first, first(i))
          en(e)%last = max(en(e)%last, last(i))
          changed = .true.
        end do
      end do
    end do
    ! --- the best ones first; a register can serve several values one after the other
    allocate(reg_of(nen))
    reg_of = 0
    do k = 1, 200
      best = 0
      do e = 1, nen
        if (en(e)%bad .or. en(e)%weight < 3) cycle
        if (best > 0) then
          if (en(e)%weight <= en(best)%weight) cycle
        end if
        best = e
      end do
      if (best == 0) exit
      en(best)%bad = .true.                ! done
      real_one = is_real(best)
      do r = 10, 15
        least = 6                          ! uses that make saving the old value worthwhile
        do e = 1, nen
          if (reg_of(e) /= r) cycle
          if (is_real(e) .neqv. real_one) cycle
          least = 0
          if (en(e)%first <= en(best)%last .and. en(best)%first <= en(e)%last) exit
        end do
        if (e > nen) exit
      end do
      if (r > 15 .or. en(best)%weight < least) cycle
      reg_of(best) = r
      if (real_one) then
        w = merge(K_REAL8, K_REAL4, btest(en(best)%kinds, K_REAL8))
        if (btest(en(best)%kinds, K_VECTOR)) w = K_VECTOR
      else
        w = merge(K_WORD, K_WRITE4, btest(en(best)%kinds, K_WORD))
      end if
      call add_home(en(best)%tag, en(best)%disp, r, w, en(best)%load)
    end do
  end subroutine choose_homes

  logical function is_real(e)
    integer, intent(in) :: e
    is_real = btest(en(e)%kinds, K_REAL4) .or. btest(en(e)%kinds, K_REAL8) .or. btest(en(e)%kinds, K_VECTOR)
  end function is_real

  integer function entry(tag, disp) result(e)              ! 0: the table is full
    integer, intent(in) :: tag, disp
    integer :: h
    h = modulo(disp / 4 + 31 * tag, MAXHASH)
    e = chain_of(h)
    do while (e /= 0)
      if (en(e)%disp == disp .and. en(e)%tag == tag) return
      h = modulo(h + 1, MAXHASH)
      e = chain_of(h)
    end do
    if (nen == MAXENTRY) return
    nen = nen + 1
    e = nen
    en(e) = entry_t(tag, disp)
    chain_of(h) = e
  end function entry

  subroutine exclude(tag, disp, size)
    integer, intent(in) :: tag, disp, size
    integer :: e
    do e = 1, nen
      if (en(e)%tag /= tag) cycle
      if (en(e)%disp + size_of(e) > disp .and. en(e)%disp < disp + size) en(e)%bad = .true.
    end do
  end subroutine exclude

  integer function size_of(e)
    integer, intent(in) :: e
    size_of = 4
    if (iand(en(e)%kinds, ishft(1, K_WORD) + ishft(1, K_REAL8)) /= 0) size_of = 8
    if (btest(en(e)%kinds, K_VECTOR)) size_of = vector_bytes
  end function size_of

  subroutine exclude_overlaps()            ! and mixtures of kinds
    integer :: i, e, k, s, d
    integer :: other
    do i = 1, nen
      k = en(i)%kinds
      if (k /= ishft(1, K_VECTOR) .and. k /= ishft(1, K_REAL4) .and. k /= ishft(1, K_REAL8) .and. k /= ishft(1, K_WORD) .and. &
          k /= ishft(1, K_WORD) + ishft(1, K_READ4) .and. &
          iand(k, not(ishft(1, K_READ4) + ishft(1, K_WRITE4))) /= 0) en(i)%bad = .true.
      s = size_of(i)
      do d = 1 - vector_bytes, vector_bytes - 1
        if (d == 0) cycle
        other = find(en(i)%tag, en(i)%disp + d)
        if (other == 0) cycle
        e = other
        if ((d > 0 .and. d < s) .or. (d < 0 .and. -d < size_of(e))) then
          en(i)%bad = .true.
          en(e)%bad = .true.
        end if
      end do
    end do
  end subroutine exclude_overlaps

  integer function find(tag, disp) result(e)
    integer, intent(in) :: tag, disp
    integer :: h
    h = modulo(disp / 4 + 31 * tag, MAXHASH)
    e = chain_of(h)
    do while (e /= 0)
      if (en(e)%disp == disp .and. en(e)%tag == tag) return
      h = modulo(h + 1, MAXHASH)
      e = chain_of(h)
    end do
  end function find

  ! names in internal procedures that belong to the host
  subroutine find_hidden(scope, hidden)
    integer, intent(in) :: scope
    logical, intent(inout) :: hidden(:)
    integer :: q, t, s, k, last
    do q = 1, nproc
      if (pr(q)%abstract .or. pr(q)%separate .or. pr(q)%external) cycle
      if (sc(pr(q)%scope)%parent /= scope) cycle
      last = nproc + 1
      do k = 1, nproc                      ! up to the next procedure
        if (pr(k)%prefix <= pr(q)%prefix .or. pr(k)%abstract .or. pr(k)%external) cycle
        if (last <= nproc) then
          if (pr(k)%prefix > pr(last)%prefix) cycle
        end if
        last = k
      end do
      t = pr(q)%prefix
      do while (t <= ntok)
        if (tk_type(t) == T_EOF) exit
        if (last <= nproc) then
          if (t >= pr(last)%prefix) exit
        end if
        if (tk_type(t) == T_NAME) then
          if (find_in(tk_text(t), pr(q)%scope) == 0) then
            s = find_in(tk_text(t), scope)
            if (s > 0 .and. s <= size(hidden)) hidden(s) = .true.
          end if
        end if
        t = t + 1
      end do
    end do
  end subroutine find_hidden

  subroutine exclude_storage(disp, size, scope)            ! of a symbol
    integer, intent(in) :: disp, size, scope
    integer :: k
    if (disp > 0) then
      call exclude(0, disp, size)
      return
    end if
    do k = 1, nplace
      if (places(k)%scope == scope .and. places(k)%off < disp + size .and. disp < places(k)%off + places(k)%size) &
        call exclude(k, disp, size)
    end do
  end subroutine exclude_storage

  ! static storage is only used if it is a scalar variable of the main program; nothing that
  ! internal procedures refer to
  subroutine check_symbols(scope, main, hidden)
    integer, intent(in) :: scope
    logical, intent(in) :: main, hidden(:)
    integer :: s, e, d
    logical, allocatable :: good(:)
    logical :: few
    allocate(good(nen))
    do e = 1, nen
      good(e) = en(e)%tag >= 0
    end do
    do s = 1, nsym
      if (sy(s)%cls /= C_VAR) cycle
      if (sy(s)%scope <= 0) cycle
      if (sc(sy(s)%scope)%kind == SC_TYPE) cycle
      if (owner(sy(s)%scope) /= scope) cycle
      if (sy(s)%store == S_FRAME .and. .not. has_desc(s) .and. (sy(s)%rank > 0 .or. sy(s)%ty == TY_DER)) then
        few = sy(s)%rank == 0              ! elements are reached in other ways, but not single components
        if (few) few = only_scalars(sy(s)%kd)
        if (.not. few) call exclude_storage(sy(s)%addr, storage(s), scope)
      end if
      if (hidden(s)) then
        if (sy(s)%store == S_FRAME) call exclude_storage(sy(s)%addr, storage(s), scope)
        if (sy(s)%store == S_DUMMY) call exclude_storage(sy(s)%addr, 2 * WORD, scope)
        if (sy(s)%bslot /= 0) call exclude_storage(sy(s)%bslot, WORD, scope)
        if (sy(s)%dslot /= 0) call exclude_storage(sy(s)%dslot, desc_size(sy(s)%rank) + WORD, scope)
        do d = 1, sy(s)%rank
          if (sy(s)%slot(d) /= 0) call exclude_storage(sy(s)%slot(d), PAIR, scope)
        end do
      else if (main .and. sy(s)%rank == 0 .and. (sy(s)%store == S_BSS .or. sy(s)%store == S_DATA)) then
        if (sy(s)%isclone) cycle           ! components: the whole object may be used by its address
        if (sy(s)%pointer .or. sy(s)%target .or. sy(s)%alloc .or. sy(s)%ty == TY_DER .or. sy(s)%ty == TY_CHR .or. &
            sy(s)%ty == TY_CPX) cycle
        e = find(-merge(SEG_BSS, SEG_DATA, sy(s)%store == S_BSS), sy(s)%addr)
        if (e > 0) then
          good(e) = .true.
          en(e)%load = sy(s)%store == S_DATA
        end if
      end if
    end do
    do e = 1, nen
      if (.not. good(e)) en(e)%bad = .true.
    end do
  end subroutine check_symbols
end module m_opt
