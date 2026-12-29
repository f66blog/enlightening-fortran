! m_tidy - shorter code for processors with more registers than x64: works on the instructions of m_code, before a translator
! asks which registers are needed (so far only m_riscv32)
!
! The x64 code calculates an expression in RAX and keeps parts of it on the stack. In every block, as long as something
! changes:
! - push s ... pop d: a register that is free in between, instead of memory
! - mov r,s ... op r: the operation takes s (or the constant) itself, and the mov often disappears
! - mov c,a; mov a,t; op a,c: op a,t if the order of the operands does not matter
! - a chain of operations with register a and mov r,a at its end: it is calculated in r from the beginning
! Only registers that the function changes anyway are used: its callers know which ones.
module m_tidy
  use m_code
  implicit none
  private
  public :: tidy

  integer, parameter :: COPIED = 1, CONSTANT = 2
  integer :: kind_of(0:15) = 0, from(0:15) = 0, bytes(0:15) = 0            ! what is known about a register
  integer(i8) :: value_of(0:15) = 0
  integer(i8) :: own_changes = 0
  logical :: changed = .false.

contains

  ! liveout of the blocks must be known; use and def of the instructions, too. True: something is different now
  logical function tidy()
    integer :: k, n
    own_changes = 0
    do k = 1, nbl
      do n = bl(k)%first, bl(k)%last
        own_changes = ior(own_changes, x(n)%def)
      end do
    end do
    own_changes = without(own_changes, ior(bit(ESP), bit(EBP)))
    tidy = .false.
    do k = 1, nbl
      do n = 1, 30
        changed = .false.
        call needed_behind(k)
        call no_stack(k)
        if (changed) call needed_behind(k)
        call pass_on(k)
        call needed_behind(k)
        call turn_around(k)
        call needed_behind(k)
        call in_place(k)
        call needed_behind(k)
        call squeeze(k)
        if (.not. changed) exit
        tidy = .true.
      end do
    end do
  end function tidy

  subroutine needed_behind(b)
    integer, intent(in) :: b
    integer(i8) :: live
    integer :: k
    live = bl(b)%liveout
    do k = bl(b)%last, bl(b)%first, -1
      after(k) = live
      live = ior(without(live, x(k)%def), x(k)%use)
    end do
  end subroutine needed_behind

  subroutine drop(k)
    integer, intent(in) :: k
    x(k) = ins_t(op=O_NOP, at=x(k)%at, next=x(k)%next)
    changed = .true.
  end subroutine drop

  pure logical function is_call(i)
    type(ins_t), intent(in) :: i
    is_call = i%op == O_CALL .or. i%op == O_CALLI .or. i%op == O_SYSCALL
  end function is_call

  pure logical function fits(v)                ! 4 bytes with sign
    integer(i8), intent(in) :: v
    fits = v >= -2147483648_i8 .and. v <= 2147483647_i8
  end function fits

  pure integer(i8) function signed4(v)
    integer(i8), intent(in) :: v
    signed4 = iand(v, 4294967295_i8)
    if (signed4 > 2147483647_i8) signed4 = signed4 - 4294967296_i8
  end function signed4

  pure logical function moves_register(i)      ! a copy of all 4 or 8 bytes from register to register
    type(ins_t), intent(in) :: i
    moves_register = i%op == O_MOV .and. i%mem == 0 .and. .not. i%hasimm .and. i%s >= 0 .and. i%s < 16 .and. i%d >= 0 &
                     .and. i%d < 16 .and. (i%sz == 4 .or. i%sz == 8)
  end function moves_register

  ! operations whose registers are all in the fields d, s, base and idx
  pure logical function plain(i)
    type(ins_t), intent(in) :: i
    select case (i%op)
    case (O_MOV, O_MOVZX, O_MOVSXD, O_LEA, O_ALU, O_TEST, O_INC, O_DEC, O_NEG, O_NOT, O_IMUL, O_CMOV, O_SETCC)
      plain = .true.
    case (O_SHIFT)
      plain = i%hasimm
    case default
      plain = .false.
    end select
  end function plain

  ! ---------------------------------------------------------------- push and pop
  subroutine no_stack(b)
    integer, intent(in) :: b
    integer :: m, j, depth, t
    integer(i8) :: used, defined
    type(ins_t) :: p, q
    do m = bl(b)%first, bl(b)%last
      if (x(m)%op /= O_POP) cycle
      if (x(m)%mem /= 0 .or. x(m)%d < 0 .or. x(m)%d == ESP) cycle
      depth = 0
      used = 0                                 ! between them
      defined = 0
      do j = m - 1, bl(b)%first, -1
        if (is_call(x(j)) .or. x(j)%op == O_LEAVE) exit
        if (x(j)%op == O_PUSH) then
          if (depth == 0) exit
          depth = depth - 1
        else if (x(j)%op == O_POP) then
          depth = depth + 1
        else if (has(ior(x(j)%use, x(j)%def), ESP)) then
          exit
        end if
        used = ior(used, x(j)%use)
        defined = ior(defined, x(j)%def)
      end do
      if (j < bl(b)%first) cycle
      p = x(j)
      if (p%op /= O_PUSH .or. depth /= 0 .or. p%s < -1 .or. p%s == ESP) cycle
      if (p%mem /= 0 .and. (p%base == ESP .or. p%idx == ESP)) cycle
      if (p%s < 0 .and. p%mem == 0 .and. .not. p%hasimm) cycle
      q = p                                    ! as a mov
      q%op = O_MOV
      q%sz = 8
      t = x(m)%d
      if (p%mem == 0 .and. (p%hasimm .or. .not. has(defined, p%s))) then          ! still there at the pop
        q%d = t
        q%at = x(m)%at
        q%next = x(m)%next
        x(m) = q
        call sets(x(m))
        call drop(j)
      else if (.not. has(ior(used, defined), t)) then
        q%d = t
        x(j) = q
        call sets(x(j))
        call drop(m)
      else
        used = ior(ior(ior(used, defined), after(j)), ior(p%use, x(m)%def))
        do t = 15, 0, -1
          if (has(own_changes, t) .and. .not. has(used, t)) exit
        end do
        if (t < 0) cycle
        q%d = t
        x(j) = q
        call sets(x(j))
        x(m) = ins_t(op=O_MOV, sz=8, d=x(m)%d, s=t, at=x(m)%at, next=x(m)%next)
        call sets(x(m))
        changed = .true.
      end if
      call needed_behind(b)
    end do
  end subroutine no_stack

  ! ---------------------------------------------------------------- copies and constants
  subroutine pass_on(b)
    integer, intent(in) :: b
    integer :: k, r
    integer(i8) :: v
    kind_of = 0
    do k = bl(b)%first, bl(b)%last
      if (plain(x(k)) .or. (x(k)%op == O_SHIFT .and. x(k)%s == ECX) .or. x(k)%op == O_PUSH) call take(x(k))
      if (iand(x(k)%def, 65535_i8) /= 0 .or. is_call(x(k))) then
        do r = 0, 15
          if (is_call(x(k)) .or. has(x(k)%def, r)) kind_of(r) = 0
          if (kind_of(r) == COPIED) then
            if (has(x(k)%def, from(r))) kind_of(r) = 0
          end if
        end do
      end if
      if (x(k)%op /= O_MOV .or. x(k)%mem /= 0 .or. x(k)%d < 0 .or. x(k)%d > 15 .or. x(k)%d == ESP .or. x(k)%d == EBP) cycle
      r = x(k)%d
      if (x(k)%sz /= 4 .and. x(k)%sz /= 8) cycle
      if (x(k)%hasimm) then
        v = x(k)%imm
        if (x(k)%sz == 4) v = iand(v, 4294967295_i8)
        kind_of(r) = CONSTANT
        value_of(r) = v
      else if (moves_register(x(k)) .and. x(k)%s /= r .and. x(k)%s /= ESP) then
        kind_of(r) = COPIED
        from(r) = x(k)%s
        bytes(r) = x(k)%sz
      end if
    end do
  end subroutine pass_on

  subroutine take(i)                           ! instead of a copy its source
    type(ins_t), intent(inout) :: i
    logical :: other
    integer(i8) :: v
    integer :: s
    other = .false.
    if (i%mem /= 0 .or. i%op == O_LEA) then
      if (i%base >= 0) then
        if (kind_of(i%base) == COPIED) then
          if (bytes(i%base) == 8) then
            i%base = from(i%base)
            other = .true.
          end if
        end if
      end if
      if (i%idx >= 0) then
        if (kind_of(i%idx) == COPIED) then
          if (bytes(i%idx) == 8) then
            i%idx = from(i%idx)
            other = .true.
          end if
        end if
      end if
    end if
    s = i%s
    if (s >= 0 .and. s < 16 .and. s /= i%d .and. i%mem /= 1 .and. .not. i%hasimm .and. i%op /= O_LEA) then
      if (kind_of(s) == COPIED) then
        if (i%op /= O_SHIFT .and. (bytes(s) == 8 .or. (i%sz <= 4 .and. i%op /= O_PUSH) .or. i%op == O_MOVZX .or. &
            i%op == O_MOVSXD) .and. (from(s) /= i%d .or. moves_register(i))) then
          i%s = from(s)
          other = .true.
        end if
      else if (kind_of(s) == CONSTANT) then
        v = value_of(s)
        select case (i%op)
        case (O_ALU, O_TEST)
          if (i%op == O_ALU .and. (i%aux == 2 .or. i%aux == 3)) v = 2_i8**40     ! not possible
          if (i%sz == 4 .and. abs(v) < 2_i8**40) v = signed4(v)
          if (i%sz /= 1 .and. fits(v)) call set_constant(v)
        case (O_MOV)
          if (i%sz == 4) v = signed4(v)
          if (i%sz /= 1 .and. (i%mem == 0 .or. fits(v))) call set_constant(v)
        case (O_PUSH)
          if (fits(v)) call set_constant(v)
        case (O_SHIFT)
          v = iand(v, merge(63_i8, 31_i8, i%sz == 8))
          if (v /= 0 .and. i%sz /= 1) call set_constant(v)
        end select
      end if
    end if
    if (other) then
      call sets(i)
      changed = .true.
    end if

  contains

    subroutine set_constant(c)
      integer(i8), intent(in) :: c
      i%s = -1
      i%hasimm = .true.
      i%imm = c
      other = .true.
    end subroutine set_constant
  end subroutine take

  ! ---------------------------------------------------------------- the operands in the other order
  subroutine turn_around(b)
    integer, intent(in) :: b
    integer :: k, a, c
    type(ins_t) :: t
    do k = bl(b)%first + 2, bl(b)%last
      if (x(k)%mem /= 0 .or. x(k)%hasimm .or. x(k)%s < 0 .or. x(k)%s == x(k)%d .or. x(k)%sz == 1) cycle
      if (.not. (x(k)%op == O_IMUL .or. (x(k)%op == O_ALU .and. &
          (x(k)%aux == 0 .or. x(k)%aux == 1 .or. x(k)%aux == 4 .or. x(k)%aux == 6)))) cycle
      a = x(k)%d
      c = x(k)%s
      if (has(after(k), c)) cycle
      if (.not. moves_register(x(k-2))) cycle
      if (x(k-2)%d /= c .or. x(k-2)%s /= a .or. x(k-2)%sz < x(k)%sz) cycle
      t = x(k-1)
      if (t%op /= O_MOV .or. t%mem == 2 .or. t%d /= a .or. t%sz < x(k)%sz .or. has(t%use, c)) cycle
      if (t%hasimm .and. (x(k)%op == O_IMUL .or. .not. fits(t%imm))) cycle
      if (t%mem == 0 .and. t%s == a) cycle
      if (t%mem == 1 .and. t%sz /= x(k)%sz) cycle
      t%op = x(k)%op
      t%sz = x(k)%sz
      t%aux = x(k)%aux
      t%at = x(k)%at
      t%next = x(k)%next
      x(k) = t
      call sets(x(k))
      call drop(k - 1)
      call drop(k - 2)
      call needed_behind(b)
    end do
  end subroutine turn_around

  ! ---------------------------------------------------------------- the result where it is wanted
  subroutine in_place(b)
    integer, intent(in) :: b
    integer :: k, j, n, r, a
    logical :: found
    do k = bl(b)%first + 1, bl(b)%last
      if (.not. moves_register(x(k))) cycle
      r = x(k)%d
      a = x(k)%s
      if (r == a .or. r == ESP .or. r == EBP .or. a == ESP .or. a == EBP .or. has(after(k), a)) cycle
      found = .false.
      do j = k - 1, bl(b)%first, -1
        if (is_call(x(j))) exit
        if (.not. has(ior(x(j)%use, x(j)%def), a)) then
          if (has(ior(x(j)%use, x(j)%def), r)) exit
          cycle
        end if
        if (.not. plain(x(j))) exit
        if (x(j)%d == a .and. has(x(j)%def, a) .and. .not. has(x(j)%use, a)) then
          found = .true.
          exit
        end if
        if (has(ior(x(j)%use, x(j)%def), r)) exit
      end do
      if (.not. found) cycle
      do n = j, k - 1
        if (.not. has(ior(x(n)%use, x(n)%def), a)) cycle
        if (x(n)%d == a) x(n)%d = r
        if (x(n)%s == a) x(n)%s = r
        if (x(n)%base == a) x(n)%base = r
        if (x(n)%idx == a) x(n)%idx = r
        call sets(x(n))
      end do
      if (x(k)%sz == 8) then
        call drop(k)
      else                                     ! the upper half becomes 0
        x(k)%s = r
        call sets(x(k))
        changed = .true.
      end if
      call needed_behind(b)
    end do
  end subroutine in_place

  ! ---------------------------------------------------------------- what nobody needs
  subroutine squeeze(b)
    integer, intent(in) :: b
    integer :: k, n
    logical :: useless
    do k = bl(b)%last, bl(b)%first, -1
      useless = plain(x(k)) .and. x(k)%mem /= 2 .and. x(k)%def /= 0 .and. iand(x(k)%def, after(k)) == 0 &
                .and. iand(x(k)%def, ior(bit(ESP), bit(EBP))) == 0
      if (moves_register(x(k)) .and. x(k)%s == x(k)%d .and. x(k)%sz == 8) useless = .true.
      if (useless) then
        call drop(k)
        call needed_behind(b)
      end if
    end do
    n = bl(b)%first - 1
    do k = bl(b)%first, bl(b)%last
      if (x(k)%op == O_NOP) cycle
      n = n + 1
      if (n /= k) x(n) = x(k)
    end do
    bl(b)%last = max(n, bl(b)%first)           ! at least one, perhaps O_NOP
    if (n < bl(b)%first) x(bl(b)%first) = ins_t(op=O_NOP, at=x(bl(b)%first)%at, next=x(bl(b)%first)%next)
  end subroutine squeeze
end module m_tidy
