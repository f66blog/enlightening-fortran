! m_arm64 - AArch64 (ARM 64 bit): translates the finished x64 code of a program for Linux
!
! Like m_wasm this module starts from the code in m_code (rt/rtx64.asm with -DARM, the library, the procedures). Every
! register of x64 has a register of its own, see RG and VR, so nearly every instruction becomes one or two others:
! - rsp is x28, not sp: sp must always be a multiple of 16. The stack of the program is as in x64, so arguments, frames
!   and descriptors are, too. A function starts by saving x30, the address of return, where x64 has it. sp is left to
!   the system (signals) and to C functions; the registers are chosen so that their arguments are in the right places.
! - The flags of a comparison are the same. Others differ in the carry: see condition. Instructions that set flags which
!   nobody needs become the ones without flags.
! - Addresses of procedures are those of a table of jumps at the start of the code, because they are needed before the
!   code has its place.
! - An x64 processor lets other processors see the changes of memory in their order, this one does not. In enfor
!   threads only meet at locked instructions, so barriers around these are enough.
! - AArch64 has no divide error: a test of the divisor jumps to brk, whose signal the runtime library knows.
module m_arm64
  use m_code
  use m_blob, only: para_size
  implicit none
  private
  public :: arm_module, arm_mac

  ! for the traceback (m_emit, make_map): pairs of a place in the new code (words) and the x64 address that it comes from,
  ! in the order of the code; and with it, every test of a divisor has a brk of its own behind the procedure
  logical, public :: arm_traceback = .false.
  integer, allocatable, public :: tb_pairs(:,:)
  integer, public :: ntb_pairs = 0

  logical :: addr_used = .false.                 ! address_const was called for the instruction
  logical :: arm_mac = .false.                   ! the target is macOS

  ! macOS: what stands for a system call is behind rt/arm64.s in the pieces (rt/mac64.s), mac_at words from the start; it
  ! finds the addresses of the functions of libSystem at mac_table
  integer, public :: mac_at = 0, mac_table = 0

  ! macOS entry prologue (see rt/mac_entry.s): dyld calls the entry as main(argc=x0, argv=x1, ...); build a Linux-style
  ! [argc][argv..][NULL][envp NULL] block on the valid stack and leave sp pointing at it, so the runtime reads the
  ! command line as usual (do not just use &argc as sp: the kernel arg area has no room below it for the syscall's stp).
  integer, parameter :: MAC_ENTRY(18) = [ &
    int(z'91000c09'), int(z'd37df129'), int(z'91003d29'), int(z'927ced29'), int(z'cb2963ff'), &
    int(z'f90003e0'), int(z'd280000a'), int(z'eb00015f'), int(z'540000ca'), int(z'f86a782b'), &
    int(z'9100054c'), int(z'f82c7beb'), int(z'9100054a'), int(z'17fffffa'), int(z'9100040c'), &
    int(z'f82c7bff'), int(z'9100080c'), int(z'f82c7bff')]

  integer, parameter :: RG(0:15) = [8, 3, 2, 19, 28, 29, 1, 0, 4, 5, 9, 10, 20, 21, 22, 23]
  integer, parameter :: VR(0:15) = [0, 1, 2, 3, 4, 5, 6, 7, 16, 17, 10, 11, 12, 13, 14, 15]
  integer, parameter :: SP = 28, GSR = 27, LR = 30, ZR = 31        ! x28: stack of the program
  integer, parameter :: TA = 16, TB = 17, TC = 15, TD = 14         ! free registers: addresses, values, constants, others
  integer, parameter :: VA = 18, VB = 19, VC = 20                  ! free registers for real numbers
  integer, parameter :: BIG8 = 8, BIG4 = 9                         ! d8 = 2.0**63, d9 = 2.0**31
  integer, parameter :: SF = ishft(1, 31)                          ! instructions with 8 bytes

  integer, allocatable :: ob(:)                ! the code
  integer :: nob = 0, code_at = 0, helpers = 0
  integer, allocatable :: calls(:,:)           ! place, function
  integer :: ncalls = 0
  integer, allocatable :: start_of(:)          ! of the functions
  ! ---- the function
  integer, allocatable :: place(:)             ! of the blocks
  integer, allocatable :: jumps(:,:)           ! place, block
  integer :: njumps = 0
  logical :: far = .false.                     ! conditional jumps may be too short
  integer :: trap_jumps(2000) = 0, ntrap = 0, trap_at(2000) = 0
  integer :: cat = 0                           ! what the flags mean:
  integer, parameter :: C_SUB = 1, C_LOG = 2, C_COUNT = 3, C_INC = 4, C_SHIFT = 5, C_REAL = 6, C_CARRY = 7
  integer :: zero_reg = -1, zero_size = 0      ! the next jump depends on this register being 0
  ! conditions of AArch64
  integer, parameter :: EQ = 0, NE = 1, HS = 2, LO = 3, MI = 4, PL = 5, VS = 6, VC_ = 7, HI = 8, LS = 9, GE = 10, LT = 11, &
    GT = 12, LE = 13, AL = 14
  type :: am_t                                 ! an address: register + (off or register m, times its size or not)
    integer :: n = 0, m = -1, off = 0
    logical :: scaled = .false.
  end type am_t
  integer, parameter :: STORE = 0, LOAD = 1, LOADS = 2             ! LOADS: with the sign, to 8 bytes

contains

  ! ---------------------------------------------------------------- output
  subroutine w(v)
    integer, intent(in) :: v
    integer, allocatable :: t(:)
    if (nob == size(ob)) then
      allocate(t(2 * nob))
      t(1:nob) = ob
      call move_alloc(t, ob)
    end if
    nob = nob + 1
    ob(nob) = v
  end subroutine w

  integer function here()                      ! address of the next instruction
    here = code_at + 4 * nob
  end function here

  subroutine rrr(op, d, n, m)
    integer, intent(in) :: op, d, n, m
    call w(op + d + 32 * n + 65536 * m)
  end subroutine rrr

  subroutine rr(op, d, n)
    integer, intent(in) :: op, d, n
    call w(op + d + 32 * n)
  end subroutine rr

  pure integer function wide(sz)
    integer, intent(in) :: sz
    wide = merge(SF, 0, sz == 8)
  end function wide

  subroutine mov(d, s, sz)
    integer, intent(in) :: d, s, sz
    if (d == s .and. sz == 8) return
    call rrr(int(z'2A000000') + wide(sz), d, ZR, s)
  end subroutine mov

  subroutine load_const(d, v, sz)
    integer, intent(in) :: d, sz
    integer(i8), intent(in) :: v
    integer(i8) :: u
    integer :: k, n, nz, nf, h(0:3), f
    logical :: first
    n = merge(4, 2, sz == 8)
    u = v
    if (sz /= 8) u = iand(v, 4294967295_i8)
    nz = 0
    nf = 0
    do k = 0, n - 1
      h(k) = int(iand(ishft(u, -16 * k), 65535_i8))
      if (h(k) == 0) nz = nz + 1
      if (h(k) == 65535) nf = nf + 1
    end do
    if (n - nz > 1 .and. n - nf > 1) then
      if (logical_const(u, sz, f)) then
        call rr(int(z'32000000') + wide(sz) + f, d, ZR)
        return
      end if
    end if
    first = .true.
    if (nf > nz) then                          ! movn
      do k = 0, n - 1
        if (h(k) == 65535 .and. .not. (first .and. k == n - 1)) cycle
        if (first) call w(int(z'12800000') + wide(sz) + d + 32 * (65535 - h(k)) + ishft(k, 21))
        if (.not. first) call w(int(z'72800000') + wide(sz) + d + 32 * h(k) + ishft(k, 21))
        first = .false.
      end do
    else
      do k = 0, n - 1
        if (h(k) == 0 .and. .not. (first .and. k == n - 1)) cycle
        call w(merge(int(z'52800000'), int(z'72800000'), first) + wide(sz) + d + 32 * h(k) + ishft(k, 21))
        first = .false.
      end do
    end if
  end subroutine load_const

  ! can v be a constant of and, orr, eor, ands? f: how it is written
  logical function logical_const(v, sz, f)
    integer(i8), intent(in) :: v
    integer, intent(in) :: sz
    integer, intent(out) :: f
    integer(i8) :: u, m, ones, t
    integer :: e, n, r
    f = 0
    logical_const = .false.
    u = v
    if (sz /= 8) then
      u = iand(u, 4294967295_i8)
      u = ior(u, ishft(u, 32))
    end if
    if (u == 0 .or. u == -1) return
    e = 64
    do while (e > 2)                           ! the smallest part that is repeated
      m = ishft(1_i8, e / 2) - 1
      if (iand(u, m) /= iand(ishft(u, -e / 2), m)) exit
      e = e / 2
    end do
    m = -1
    if (e < 64) m = ishft(1_i8, e) - 1
    u = iand(u, m)
    n = popcnt(u)
    ones = ishft(1_i8, n) - 1
    do r = 0, e - 1                            ! rotated to the left by r it is n ones
      t = u
      if (r > 0) t = iand(ior(ishft(u, r), ishft(u, r - e)), m)
      if (t == ones) exit
    end do
    if (r == e) return
    logical_const = .true.
    f = ishft(r, 16) + ishft(n - 1, 10)
    if (e == 64) f = f + ishft(1, 22)
    if (e < 64) f = f + ishft(iand(not(2 * e - 1), 63), 10)
  end function logical_const

  subroutine add_const(d, n, v, sz)            ! without flags; uses TC if v is large
    integer, intent(in) :: d, n, sz
    integer(i8), intent(in) :: v
    integer :: a, op, k
    if (v == 0) then
      call mov(d, n, sz)
      return
    end if
    if (abs(v) >= 16777216_i8) then
      call load_const(TC, v, sz)
      call rrr(int(z'0B000000') + wide(sz), d, n, TC)
      return
    end if
    op = merge(int(z'11000000'), int(z'51000000'), v > 0) + wide(sz)
    a = int(abs(v))
    k = n
    if (a >= 4096) then
      call w(op + d + 32 * k + ishft(a / 4096, 10) + ishft(1, 22))
      k = d
    end if
    if (mod(a, 4096) /= 0) call w(op + d + 32 * k + ishft(mod(a, 4096), 10))
  end subroutine add_const

  ! n - v or n + v only for the flags (d = ZR), or with the result
  subroutine compare_const(d, n, v, sz, subtract)
    integer, intent(in) :: d, n, sz
    integer(i8), intent(in) :: v
    logical, intent(in) :: subtract
    integer :: a, op
    logical :: minus
    if (abs(v) >= 16777216_i8 .or. (abs(v) >= 4096 .and. mod(v, 4096_i8) /= 0)) then
      call load_const(TC, v, sz)
      call rrr(merge(int(z'6B000000'), int(z'2B000000'), subtract) + wide(sz), d, n, TC)
      return
    end if
    a = int(abs(v))
    minus = subtract .eqv. v >= 0
    op = merge(int(z'71000000'), int(z'31000000'), minus) + wide(sz)
    if (a >= 4096) op = op + ishft(1, 22)
    if (a >= 4096) a = a / 4096
    call w(op + d + 32 * n + ishft(a, 10))
  end subroutine compare_const

  subroutine shift_const(kind, d, n, sh, sz)   ! kind as in x64: 4 left, 5 right, 7 right with the sign
    integer, intent(in) :: kind, d, n, sh, sz
    integer :: b, op, r, s
    b = 8 * sz
    r = iand(sh, b - 1)
    s = b - 1
    if (kind == 4) then
      s = b - 1 - r
      r = iand(-r, b - 1)
    end if
    op = merge(int(z'13000000'), int(z'53000000'), kind == 7) + wide(sz)
    if (sz == 8) op = op + ishft(1, 22)
    call w(op + d + 32 * n + ishft(r, 16) + ishft(s, 10))
  end subroutine shift_const

  subroutine extend(d, n, from, sign)          ! 1 byte to 4, or 4 with the sign to 8
    integer, intent(in) :: d, n, from
    logical, intent(in) :: sign
    if (from == 1) then
      call w(merge(int(z'13000000'), int(z'53000000'), sign) + d + 32 * n + ishft(7, 10))
    else
      call w(SF + int(z'13400000') + d + 32 * n + ishft(31, 10))
    end if
  end subroutine extend

  subroutine add_shifted(d, n, m, sh, sz)
    integer, intent(in) :: d, n, m, sh, sz
    call w(int(z'0B000000') + wide(sz) + d + 32 * n + 65536 * m + ishft(sh, 10))
  end subroutine add_shifted

  ! ---------------------------------------------------------------- memory
  ! an address for an operand of 2**log bytes; uses TA
  type(am_t) function locate(i, log) result(a)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: log
    integer :: d
    a = am_t()
    if (i%daddr .and. i%base >= 0) call trouble('address plus register', i%at)
    if (i%gs) then
      a%n = GSR
      a%off = i%disp
      if (i%base >= 0 .or. i%idx >= 0) call trouble('unknown address', i%at)
      return
    end if
    d = i%disp
    if (i%base < 0 .and. i%idx < 0) then
      if (in_text(d)) call trouble('data in the code', i%at)
      call page(d)
      a%n = TA
      a%off = iand(d, 4095)
      if (.not. short_offset(a%off, log)) then
        call add_const(TA, TA, int(a%off, kind=i8), 8)
        a%off = 0
      end if
      return
    end if
    if (i%idx >= 0) then
      if (i%base >= 0) then
        if (d == 0 .and. (i%sc == 0 .or. i%sc == log)) then
          a%n = RG(i%base)
          a%m = RG(i%idx)
          a%scaled = i%sc > 0
          return
        end if
        call add_shifted(TA, RG(i%base), RG(i%idx), i%sc, 8)
      else if (d >= 4096) then
        if (in_text(d)) call trouble('data in the code', i%at)
        call page(d)
        call add_shifted(TA, TA, RG(i%idx), i%sc, 8)
        d = iand(d, 4095)
      else
        call shift_const(4, TA, RG(i%idx), i%sc, 8)
      end if
      a%n = TA
    else
      a%n = RG(i%base)
    end if
    if (.not. short_offset(d, log)) then
      if (d > 0 .and. short_offset(iand(d, 4095), log) .and. d < 16777216) then
        call add_const(TA, a%n, int(d - iand(d, 4095), kind=i8), 8)
        d = iand(d, 4095)
      else
        call add_const(TA, a%n, int(d, kind=i8), 8)
        d = 0
      end if
      a%n = TA
    end if
    a%off = d
  end function locate

  subroutine page(d)                           ! TA <- the address without its last 12 bits
    integer, intent(in) :: d
    integer :: k
    k = ishft(d, -12) - ishft(here(), -12)
    call w(SF + int(z'10000000') + TA + ishft(iand(k, 3), 29) + ishft(iand(shifta(k, 2), 524287), 5))
  end subroutine page

  ! load the real run-time address v into register d with adrp + add (position independent, for macOS: the program is
  ! placed above 4 GB and slides, so a 32-bit address must not be used as a constant; the distance between the
  ! instructions is fixed, so adrp is right)
  subroutine address_const(d, v)
    integer, intent(in) :: d
    integer(i8), intent(in) :: v
    integer :: k, lo
    addr_used = .true.
    k = ishft(int(v), -12) - ishft(here(), -12)
    call w(SF + int(z'10000000') + d + ishft(iand(k, 3), 29) + ishft(iand(shifta(k, 2), 524287), 5))
    lo = int(iand(v, 4095_i8))
    if (lo /= 0) call add_const(d, d, int(lo, kind=i8), 8)
  end subroutine address_const

  ! The register with the address of the procedure whose address is in r. The tables of the types hold addresses of
  ! 4 bytes; for macOS they are those before the program was moved above 4 GB, so the distance is added here. An
  ! address made by address_const is a real one (4 GB or more) and stays. The flags are not changed.
  integer function code_address(r) result(d)
    integer, intent(in) :: r
    integer :: k
    d = r
    if (.not. arm_mac) return
    call mov(TB, r, 8)
    k = -ishft(here() + 8, -12)                          ! pages from the adrp to the address 0
    call w(SF + int(z'5360FC00') + TA + 32 * TB)         ! lsr TA, TB, 32
    call w(SF + int(z'35000000') + TA + ishft(3, 5))     ! cbnz TA, behind the addition
    call w(SF + int(z'10000000') + TA + ishft(iand(k, 3), 29) + ishft(iand(shifta(k, 2), 524287), 5))      ! adrp TA, 0
    call rrr(SF + int(z'0B000000'), TB, TB, TA)          ! add TB, TB, TA
    d = TB
  end function code_address

  pure logical function short_offset(off, log)
    integer, intent(in) :: off, log
    short_offset = off >= -256 .and. off <= 255
    if (off >= 0 .and. iand(off, ishft(1, log) - 1) == 0) short_offset = short_offset .or. ishft(off, -log) < 4096
  end function short_offset

  subroutine access(what, log, t, a, real)     ! load or store register t
    integer, intent(in) :: what, log, t
    type(am_t), intent(in) :: a
    logical, intent(in), optional :: real
    integer :: op, k
    k = log
    op = what
    if (present(real)) then
      if (log == 4) then
        k = 0
        op = op + 2
      end if
      op = op + 16
    end if
    op = ishft(op, 22) + ishft(iand(k, 1), 30)
    if (btest(k, 1)) op = op + SF
    if (a%m >= 0) then
      call w(op + int(z'38206800') + merge(4096, 0, a%scaled) + 65536 * a%m + 32 * a%n + t)
    else if (a%off >= 0 .and. iand(a%off, ishft(1, log) - 1) == 0) then
      call w(op + int(z'39000000') + ishft(ishft(a%off, -log), 10) + 32 * a%n + t)
    else
      call w(op + int(z'38000000') + ishft(iand(a%off, 511), 12) + 32 * a%n + t)
    end if
  end subroutine access

  pure integer function logof(sz)
    integer, intent(in) :: sz
    logof = merge(3, merge(2, 0, sz == 4), sz == 8)
  end function logof

  subroutine load_int(t, i, sz)
    integer, intent(in) :: t, sz
    type(ins_t), intent(in) :: i
    type(am_t) :: a
    a = locate(i, logof(sz))
    call access(LOAD, logof(sz), t, a)
  end subroutine load_int

  subroutine address_of(d, i)                  ! the complete address in register d
    integer, intent(in) :: d
    type(ins_t), intent(in) :: i
    type(am_t) :: a
    a = locate(i, 0)
    if (a%m >= 0) then
      call add_shifted(d, a%n, a%m, 0, 8)
    else
      call add_const(d, a%n, int(a%off, kind=i8), 8)
    end if
  end subroutine address_of

  ! the register with the source: constant (in t), memory (loaded into t) or register
  integer function source(i, sz, t) result(r)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz, t
    if (i%hasimm) then
      r = ZR
      if (i%imm == 0) return
      if (i%addr) then
        call address_const(t, i%imm)
      else
        call load_const(t, merge(iand(i%imm, 255_i8), i%imm, sz == 1), merge(8, 4, sz == 8))
      end if
      r = t
    else if (i%mem == 1) then
      call load_int(t, i, sz)
      r = t
    else
      r = RG(i%s)
    end if
  end function source

  integer function real_source(i, log, t) result(r)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: log, t
    type(am_t) :: a
    if (i%mem == 1) then
      a = locate(i, log)
      call access(LOAD, log, t, a, .true.)
      r = t
    else
      r = VR(i%s - 16)
    end if
  end function real_source

  subroutine push_reg(r)                       ! str r,[x28,#-8]!
    integer, intent(in) :: r
    call w(SF + int(z'78000C00') + ishft(iand(-8, 511), 12) + 32 * SP + r)
  end subroutine push_reg

  subroutine pop_reg(r)                        ! ldr r,[x28],#8
    integer, intent(in) :: r
    call w(SF + int(z'78400400') + ishft(8, 12) + 32 * SP + r)
  end subroutine pop_reg

  ! ---------------------------------------------------------------- flags
  pure integer function meaning(i)             ! of the flags that an instruction sets
    type(ins_t), intent(in) :: i
    meaning = 0
    select case (i%op)
    case (O_ALU)
      select case (i%aux)
      case (7)
        meaning = C_SUB
      case (5)
        meaning = merge(C_INC, C_SUB, i%sz == 1)
      case (0)
        meaning = merge(C_INC, C_COUNT, i%sz == 1)
      case (1, 4, 6)
        meaning = C_LOG
      end select
    case (O_TEST)
      meaning = C_LOG
    case (O_INC, O_DEC)
      meaning = C_INC
    case (O_NEG)
      meaning = C_SUB
    case (O_SHIFT)
      meaning = C_SHIFT
    case (O_UCOMI)
      meaning = C_REAL
    case (O_LOCK)
      if (i%aux == 1) meaning = C_CARRY
      if (i%aux == 4) meaning = C_LOG
      if (i%aux == 5) meaning = C_INC
    end select
  end function meaning

  ! the condition cc of x64 as one of AArch64. After a real comparison, equal and not equal need two of them, see users
  integer function condition(cc, at) result(c)
    integer, intent(in) :: cc, at
    integer, parameter :: SUBS(0:15) = [VS, VC_, LO, HS, EQ, NE, LS, HI, MI, PL, -1, -1, LT, GE, LE, GT]
    integer, parameter :: REALS(0:15) = [-1, -1, LT, GE, EQ, NE, LE, GT, -1, -1, VS, VC_, -1, -1, -1, -1]
    c = -1
    select case (cat)
    case (C_SUB)
      c = SUBS(cc)
    case (C_LOG)
      c = SUBS(cc)
      if (cc < 4) c = -1
      if (cc == 3) c = AL
      if (cc == 6) c = EQ
      if (cc == 7) c = NE
    case (C_COUNT, C_INC)
      c = SUBS(cc)
      if (cc == 2 .or. cc == 3) c = merge(HS, LO, cc == 2)
      if (cc == 6 .or. cc == 7 .or. (cat == C_INC .and. cc < 4)) c = -1
    case (C_SHIFT)
      if (any(cc == [2, 3, 4, 5, 8, 9])) c = SUBS(cc)
    case (C_CARRY)
      if (cc == 2 .or. cc == 3) c = SUBS(cc)
    case (C_REAL)
      c = REALS(cc)
    end select
    if (c < 0) call trouble('unknown condition', at)
  end function condition

  ! the conditions that use the flags of instruction k in block b: a set of the numbers of x64
  integer function wanted(k, b) result(set)
    integer, intent(in) :: k, b
    integer :: s, j
    set = 0
    if (scan(k + 1, bl(b)%last)) return
    do s = 1, 2
      j = merge(bl(b)%s1, bl(b)%s2, s == 1)
      if (j == 0) cycle
      if (.not. has(bl(j)%livein, 32)) cycle
      if (.not. scan(bl(j)%first, bl(j)%last)) set = 65535
    end do

  contains

    logical function scan(from, to)            ! are the flags replaced there?
      integer, intent(in) :: from, to
      integer :: m
      scan = .true.
      do m = from, to
        if (has(x(m)%use, 32)) then
          if (x(m)%op == O_ALU) then           ! sbb: the carry
            set = ior(set, 4)
          else
            set = ior(set, ishft(1, x(m)%aux))
          end if
        end if
        if (has(x(m)%def, 32) .or. .not. has(after(m), 32)) return
      end do
      scan = .false.
    end function scan
  end function wanted

  subroutine test_result(r, sz)                ! the flags of x64 for a result, without carry
    integer, intent(in) :: r, sz
    if (sz == 1) then
      call extend(TB, r, 1, .true.)
      call rrr(int(z'6A000000'), ZR, TB, TB)
    else
      call rrr(int(z'6A000000') + wide(sz), ZR, r, r)
    end if
  end subroutine test_result

  ! ---------------------------------------------------------------- what is needed behind each instruction
  subroutine liveness(f)
    integer, intent(in) :: f
    integer :: k, m
    integer(i8) :: live, n
    logical :: changed
    if (allocated(after)) then
      if (size(after) < nx) deallocate(after)
    end if
    if (.not. allocated(after)) allocate(after(2 * nx))
    do k = 1, nbl
      live = 0
      n = 0
      do m = bl(k)%first, bl(k)%last
        call effect(m)
        live = ior(live, without(x(m)%use, n))
        n = ior(n, x(m)%def)
        if (has(x(m)%def, 32)) bl(k)%flagcat = meaning(x(m))
      end do
      bl(k)%use = live
      bl(k)%def = n
      bl(k)%livein = live
    end do
    do
      changed = .false.
      do k = nbl, 1, -1
        live = 0
        if (bl(k)%s1 > 0) live = bl(bl(k)%s1)%livein
        if (bl(k)%s2 > 0) live = ior(live, bl(bl(k)%s2)%livein)
        bl(k)%liveout = live
        n = ior(bl(k)%use, without(live, bl(k)%def))
        if (n /= bl(k)%livein) changed = .true.
        bl(k)%livein = n
      end do
      if (.not. changed) exit
    end do
    if (has(bl(1)%livein, 32)) call trouble('flags from the caller', bl(1)%at)
    do k = 1, nbl
      live = bl(k)%liveout
      do m = bl(k)%last, bl(k)%first, -1
        after(m) = live
        live = ior(without(live, x(m)%def), x(m)%use)
      end do
    end do
    ! ---- the meaning of the flags at the start of a block (rpo) and at its end (flagcat)
    do
      changed = .false.
      do k = 1, nbl
        m = bl(k)%flagcat
        if (.not. has(bl(k)%def, 32)) m = bl(k)%rpo
        call flow(bl(k)%s1)
        call flow(bl(k)%s2)
      end do
      if (.not. changed) exit
    end do

  contains

    subroutine flow(s)
      integer, intent(in) :: s
      if (s == 0 .or. m == 0) return
      if (.not. has(bl(s)%livein, 32) .or. bl(s)%rpo == m) return
      if (bl(s)%rpo /= 0) call trouble('different flags', bl(s)%at)
      bl(s)%rpo = m
      changed = .true.
    end subroutine flow

    subroutine effect(m)                       ! of calls and of the end
      integer, intent(in) :: m
      integer :: g
      select case (x(m)%op)
      case (O_CALL, O_CALLI)
        g = 1
        if (x(m)%op == O_CALL) g = function_at(follow(x(m)%target))
        call sets(x(m))
        x(m)%use = ior(x(m)%use, fu(g)%params)
        if (is_c_call(x(m))) x(m)%use = ior(x(m)%use, C_ARGS)
        x(m)%def = ior(fu(g)%results, FLAGS)
        x(m)%aux = g
      case (O_RET)
        x(m)%use = ior(ior(fu(f)%results, OWN), bit(ESP))
      end select
    end subroutine effect
  end subroutine liveness

  ! ---------------------------------------------------------------- one instruction
  subroutine one(k, b)
    integer, intent(in) :: k, b
    type(ins_t) :: i
    type(am_t) :: a
    logical :: flagged
    integer :: sz, r, c, d, want
    integer(i8) :: live
    i = x(k)
    addr_used = .false.
    live = after(k)
    flagged = has(i%def, 32) .and. has(live, 32)
    ! --- results that nobody needs
    if (i%def /= 0 .and. iand(i%def, live) == 0 .and. i%mem /= 2) then
      select case (i%op)
      case (O_CALL, O_CALLI, O_MOVS, O_STOS, O_REPSTOS, O_PUSH, O_SYSCALL, O_IDIV, O_DIV, O_LOCK)
      case default
        return
      end select
    end if
    sz = i%sz
    want = 0
    if (flagged) then
      cat = meaning(i)
      want = wanted(k, b)
      if (zero_test(k, b)) return
    end if
    d = -1
    if (i%d >= 0 .and. i%d < 16) d = RG(i%d)
    select case (i%op)
    case (O_NOP, O_LANDING, O_CENTRY)
    case (O_MOV)
      if (i%mem == 2) then
        if (i%hasimm) then
          r = source(i, sz, TB)
        else
          r = RG(i%s)
        end if
        a = locate(i, logof(sz))
        call access(STORE, logof(sz), r, a)
      else if (i%hasimm) then
        if (i%addr) then
          call address_const(d, i%imm)
        else
          call load_const(d, merge(iand(i%imm, 255_i8), i%imm, sz == 1), merge(8, 4, sz == 8))
        end if
      else if (i%mem == 1) then
        call load_int(d, i, sz)
      else if (sz == 1) then
        call extend(d, RG(i%s), 1, .false.)
      else
        call mov(d, RG(i%s), sz)
      end if
    case (O_MOVZX)
      if (i%mem == 1) call load_int(d, i, 1)
      if (i%mem == 0) call extend(d, RG(i%s), 1, .false.)
    case (O_MOVSXD)
      if (i%mem == 1) then
        a = locate(i, 2)
        call access(LOADS, 2, d, a)
      else
        call extend(d, RG(i%s), 4, .true.)
      end if
    case (O_LEA)
      call lea(i, d)
    case (O_ALU)
      call alu(i, d, flagged)
    case (O_TEST)
      if (sz == 1) then
        call test_byte(i, want)
      else
        r = d
        if (i%mem == 2) then
          call load_int(TB, i, sz)
          r = TB
        end if
        if (i%hasimm) then
          if (logical_const(i%imm, sz, c)) then
            call rr(int(z'72000000') + wide(sz) + c, ZR, r)
          else
            call load_const(TC, i%imm, sz)
            call rrr(int(z'6A000000') + wide(sz), ZR, r, TC)
          end if
        else
          call rrr(int(z'6A000000') + wide(sz), ZR, r, RG(i%s))
        end if
      end if
    case (O_INC, O_DEC, O_NEG, O_NOT)
      r = d
      if (i%mem == 2) then
        a = locate(i, logof(sz))
        call access(LOAD, logof(sz), TB, a)
        r = TB
      end if
      if (i%op == O_NOT) then
        call rrr(int(z'2A200000') + wide(sz), r, ZR, r)
      else if (i%op == O_NEG) then
        call rrr(merge(int(z'6B000000'), int(z'4B000000'), flagged) + wide(sz), r, ZR, r)
      else if (flagged .and. sz /= 1) then
        call compare_const(r, r, 1_i8, sz, i%op == O_DEC)
      else
        call add_const(r, r, merge(1_i8, -1_i8, i%op == O_INC), merge(8, 4, sz == 8))
      end if
      if (sz == 1 .and. i%mem /= 2) call extend(r, r, 1, .false.)
      if (i%mem == 2) call access(STORE, logof(sz), TB, a)
      if (flagged .and. sz == 1) call test_result(r, 1)
    case (O_IMUL)
      if (i%hasimm) then
        r = RG(max(i%s, 0))
        if (i%mem == 1) then
          call load_int(TB, i, sz)
          r = TB
        end if
        call load_const(TC, i%imm, sz)
        call rrr(int(z'1B007C00') + wide(sz), d, r, TC)
      else
        r = source(i, sz, TB)
        call rrr(int(z'1B007C00') + wide(sz), d, d, r)
      end if
    case (O_SHIFT)
      call shift(i, d, flagged, want)
    case (O_CDQ)
      call shift_const(7, RG(EDX), RG(EAX), 8 * sz - 1, sz)
    case (O_IDIV, O_DIV)
      call divide(i, live)
    case (O_PUSH)
      if (i%s == ESP) then
        call mov(TB, SP, 8)
        r = TB
      else
        r = source(i, 8, TB)
      end if
      call push_reg(r)
    case (O_POP)
      call pop_reg(d)
    case (O_LEAVE)
      call mov(SP, RG(EBP), 8)
      call pop_reg(RG(EBP))
    case (O_CALL)
      call call_function(i%aux)
    case (O_CALLI)
      r = source(i, 8, TA)
      if (is_c_call(i)) then
        call mov(TA, r, 8)
        call helper(2)
      else
        call rr(SF + int(z'563F0000'), 0, code_address(r))       ! blr
      end if
    case (O_MOVS)
      call shift_const(4, TB, RG(ECX), logof(sz), 8)
      call helper(0)
      if (has(live, ECX)) call load_const(RG(ECX), 0_i8, 4)
    case (O_STOS)
      call w(int(z'38000400') + ishft(sz, 12) + 32 * RG(EDI) + RG(EAX) + merge(SF, 0, sz >= 4) + &
             merge(ishft(1, 30), 0, sz == 8))
    case (O_REPSTOS)
      call shift_const(4, TB, RG(ECX), logof(sz), 8)
      call rr(int(z'4E000C00') + ishft(sz, 16), VA, RG(EAX))       ! dup
      call helper(1)
      if (has(live, ECX)) call load_const(RG(ECX), 0_i8, 4)
    case (O_SYSCALL)                           ! only x0 is changed
      call mov(TB, 0, 8)
      if (arm_mac) then
        call mov(13, 30, 8)                    ! not to the stack, see rt/mac64.s
        call helper(mac_at)
        call mov(30, 13, 8)
      else
        call w(SF + int(z'54000001'))          ! svc #0
      end if
      call mov(8, 0, 8)
      call mov(0, TB, 8)
    case (O_CMOV)
      r = source(i, sz, TB)
      c = condition(i%aux, i%at)
      if (cat == C_REAL .and. c == EQ) then
        call select_reg(d, r, d, EQ, sz)
        call select_reg(d, r, d, VS, sz)
      else if (cat == C_REAL .and. c == NE) then
        call select_reg(TC, r, d, NE, sz)
        call select_reg(d, TC, d, VC_, sz)
      else
        call select_reg(d, r, d, c, sz)
      end if
    case (O_SETCC)
      if (i%mem /= 0) d = TB
      c = condition(i%aux, i%at)
      if (c == AL) then
        call load_const(d, 1_i8, 4)
      else
        call rrr(int(z'1A800400') + ishft(ieor(c, 1), 12), d, ZR, ZR)
        if (cat == C_REAL .and. c == EQ) call rrr(int(z'1A800400') + ishft(VC_, 12), d, d, ZR)
        if (cat == C_REAL .and. c == NE) call select_reg(d, d, ZR, VC_, 4)
      end if
      if (i%mem /= 0) then
        a = locate(i, 0)
        call access(STORE, 0, d, a)
      end if
    case (O_BSF, O_BSR)
      if (flagged) call trouble('unknown condition', i%at)
      r = source(i, sz, TB)
      if (i%op == O_BSF) then
        call rr(int(z'5AC00000') + wide(sz), TB, r)
        r = TB
      end if
      call rr(int(z'5AC01000') + wide(sz), d, r)
      if (i%op == O_BSR) then
        if (.not. logical_const(8_i8 * sz - 1, sz, c)) return
        call rr(int(z'52000000') + wide(sz) + c, d, d)
      end if
    case (O_LOCK)
      call locked(i, flagged)
    case (O_FENCE)
      call barrier()
    case (O_GETSP)
      call rr(SF + int(z'11000000'), d, 31)
    case (O_SETSP)
      call rr(SF + int(z'11000000'), 31, RG(i%s))
    case (O_SETGS)
      call mov(GSR, RG(i%s), 8)
    case (O_LDCSR)                             ! flush to zero: bit 15 there, bit 24 here
      call load_int(TB, i, 4)
      call w(int(z'53000000') + TB + 32 * TB + ishft(15, 16) + ishft(15, 10))
      call shift_const(4, TB, TB, 24, 8)
      call w(SF + int(z'551B4400') + TB)
    case (O_JMPI)
      r = source(i, 8, TA)
      call rr(SF + int(z'561F0000'), 0, code_address(r))
    case default
      call real_one(i, has(live, 32))
    end select
    if (i%addr .and. .not. addr_used) call trouble('address used as a number', i%at)     ! only for macOS
  end subroutine one

  subroutine barrier()
    call w(SF + int(z'55033BBF'))              ! dmb ish
  end subroutine barrier

  subroutine select_reg(d, yes, no, c, sz)
    integer, intent(in) :: d, yes, no, c, sz
    call rrr(int(z'1A800000') + wide(sz) + ishft(c, 12), d, yes, no)
  end subroutine select_reg

  ! is this a comparison with 0 for the jump behind it, which can test the register itself?
  logical function zero_test(k, b)
    integer, intent(in) :: k, b
    type(ins_t) :: i
    zero_test = .false.
    if (k /= bl(b)%last - 1 .or. far) return
    if (x(k+1)%op /= O_JCC .or. (x(k+1)%aux /= 4 .and. x(k+1)%aux /= 5) .or. has(after(k+1), 32)) return
    i = x(k)
    if (i%sz == 1 .or. i%mem /= 0) return
    if (i%op == O_TEST .or. (i%op == O_ALU .and. i%aux == 1)) then
      if (i%s /= i%d) return
    else if (i%op == O_ALU .and. i%aux == 7) then
      if (.not. i%hasimm .or. i%imm /= 0) return
    else
      return
    end if
    if (i%op == O_ALU .and. i%aux == 1 .and. i%sz == 4) call mov(RG(i%d), RG(i%d), 4)
    zero_test = .true.
    zero_reg = RG(i%d)
    zero_size = i%sz
  end function zero_test

  subroutine lea(i, d)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: d
    integer :: sz
    sz = i%sz
    if (i%base < 0 .and. i%idx < 0) then
      if (in_text(i%disp)) then
        if (arm_mac) then                        ! the address of a procedure (a jump-table slot): position independent
          call address_const(d, int(slot_of(i%disp), kind=i8))
        else
          call load_const(d, int(slot_of(i%disp), kind=i8), 8)
        end if
      else if (arm_mac) then                     ! the address of static data: position independent
        call address_const(d, int(i%disp, kind=i8))
      else
        call load_const(d, int(i%disp, kind=i8), 8)
      end if
    else if (i%idx < 0) then
      if (i%daddr) call trouble('address plus register', i%at)
      call add_const(d, RG(i%base), int(i%disp, kind=i8), sz)
    else if (i%base >= 0) then
      if (i%daddr) call trouble('address plus register', i%at)
      call add_shifted(d, RG(i%base), RG(i%idx), i%sc, sz)
      if (i%disp /= 0) call add_const(d, d, int(i%disp, kind=i8), sz)
    else                                         ! index*scale, with no base register
      call shift_const(4, d, RG(i%idx), i%sc, sz)
      if (i%disp /= 0) then
        if (i%daddr) then                        ! disp is a static address: position independent (via a temporary)
          call address_const(TA, int(i%disp, kind=i8))
          call add_shifted(d, d, TA, 0, sz)
        else
          call add_const(d, d, int(i%disp, kind=i8), sz)
        end if
      end if
    end if
  end subroutine lea

  subroutine alu(i, d, flagged)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: d
    logical, intent(in) :: flagged
    integer, parameter :: REGS(0:6) = [int(z'0B000000'), int(z'2A000000'), 0, 0, int(z'0A000000'), int(z'4B000000'), &
      int(z'4A000000')]
    integer, parameter :: CONSTS(0:6) = [0, int(z'32000000'), 0, 0, int(z'12000000'), 0, int(z'52000000')]
    integer :: sz, r, s, f, t
    type(am_t) :: a
    logical :: same
    sz = i%sz
    t = merge(8, 4, sz == 8)
    same = i%mem == 0 .and. i%s == i%d .and. i%s >= 0
    if (i%aux == 2 .or. (i%aux == 3 .and. .not. same)) call trouble('unknown instruction', i%at)
    if (i%aux == 3) then                       ! sbb r,r: -1 or 0
      if (flagged) call trouble('unknown condition', i%at)
      call rrr(int(z'5A800000') + wide(sz) + ishft(ieor(condition(2, i%at), 1), 12), d, ZR, ZR)
      return
    end if
    if (i%aux == 6 .and. same) then
      call load_const(d, 0_i8, 4)
      if (flagged) call test_result(ZR, 4)
      return
    end if
    if (i%aux == 7) then
      r = d
      if (i%mem == 2) then
        call load_int(TB, i, sz)
        r = TB
      end if
      if (sz == 1) then                        ! extended with the sign: right for numbers without sign, too
        call extend(TB, r, 1, .true.)
        r = TB
      end if
      if (i%hasimm) then
        call compare_const(ZR, r, i%imm, t, .true.)
      else
        s = source(i, sz, TC)
        if (sz == 1) then
          call extend(TC, s, 1, .true.)
          s = TC
        end if
        call rrr(int(z'6B000000') + wide(sz), ZR, r, s)
      end if
      return
    end if
    if (i%aux == 1 .and. same) then            ! or r,r: only the flags
      if (sz == 4) call mov(d, d, 4)
      if (flagged) call test_result(d, sz)
      return
    end if
    r = d
    if (i%mem == 2) then
      a = locate(i, logof(sz))
      call access(LOAD, logof(sz), TB, a)
      r = TB
    end if
    if (i%hasimm .and. (i%aux == 0 .or. i%aux == 5)) then
      if (flagged .and. sz /= 1) then
        call compare_const(r, r, i%imm, t, i%aux == 5)
      else
        call add_const(r, r, merge(i%imm, -i%imm, i%aux == 0), t)
      end if
    else
      f = 0
      if (i%aux == 0 .or. i%aux == 5) f = merge(int(z'20000000'), 0, flagged .and. sz /= 1)
      if (i%aux == 4 .and. flagged .and. sz /= 1) f = int(z'60000000')
      if (i%hasimm) then
        if (logical_const(i%imm, t, s)) then
          call rr(CONSTS(i%aux) + wide(sz) + f + s, r, r)
        else
          s = source(i, t, TC)
          call rrr(REGS(i%aux) + wide(sz) + f, r, r, s)
        end if
      else
        s = TC
        if (i%mem == 1) then
          call load_int(TC, i, sz)
        else
          s = RG(i%s)
        end if
        call rrr(REGS(i%aux) + wide(sz) + f, r, r, s)
      end if
    end if
    if (i%mem == 2) then
      call access(STORE, logof(sz), TB, a)
    else if (sz == 1) then
      call extend(r, r, 1, .false.)
    end if
    if (flagged .and. (sz == 1 .or. i%aux == 1 .or. i%aux == 6)) call test_result(r, sz)
  end subroutine alu

  subroutine test_byte(i, want)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: want
    integer :: r, f, m
    if (i%mem == 2) then
      call load_int(TB, i, 1)
      r = TB
    else
      r = RG(i%d)
    end if
    m = 255
    if (i%hasimm) m = iand(int(i%imm), 255)
    if (.not. i%hasimm .and. i%s /= i%d) then
      call rrr(int(z'0A000000'), TB, r, RG(i%s))
      r = TB
    end if
    if (iand(want, not(48)) == 0 .and. m /= 0) then        ! only equal or not equal
      if (logical_const(int(m, kind=i8), 4, f)) then
        call rr(int(z'72000000') + f, ZR, r)
        return
      end if
    end if
    if (m /= 255) then
      call load_const(TC, int(m, kind=i8), 4)
      call rrr(int(z'0A000000'), TB, r, TC)
      r = TB
    end if
    call test_result(r, 1)
  end subroutine test_byte

  subroutine shift(i, d, flagged, want)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: d, want
    logical, intent(in) :: flagged
    integer :: sz, r
    type(am_t) :: a
    logical :: carry
    sz = i%sz
    if (sz == 1) call trouble('unknown instruction', i%at)
    r = d
    if (i%mem == 2) then
      a = locate(i, logof(sz))
      call access(LOAD, logof(sz), TB, a)
      r = TB
    end if
    carry = flagged .and. iand(want, 12) /= 0
    if (carry) then                            ! the last bit that is lost
      if (iand(want, not(12)) /= 0 .or. i%aux /= 5 .or. .not. i%hasimm) call trouble('unknown condition', i%at)
      call shift_const(5, TC, r, int(i%imm) - 1, 8)
      call rr(int(z'12000000'), TC, TC)        ! and 1
    end if
    if (i%hasimm) then
      call shift_const(i%aux, r, r, int(i%imm), sz)
    else
      call rrr(int(z'1AC02000') + wide(sz) + merge(0, merge(1024, 2048, i%aux == 5), i%aux == 4), r, r, RG(i%s))
    end if
    if (i%mem == 2) call access(STORE, logof(sz), TB, a)
    if (carry) then
      call rrr(int(z'6B000000'), ZR, ZR, TC)
    else if (flagged) then
      call test_result(r, sz)
    end if
  end subroutine shift

  subroutine divide(i, live)
    type(ins_t), intent(in) :: i
    integer(i8), intent(in) :: live
    integer :: sz, r, n, wd
    sz = i%sz
    r = source(i, sz, TC)
    if (ntrap == size(trap_jumps)) call trouble('too many divisions', i%at)
    ntrap = ntrap + 1                          ! cbz: divide error
    call w(int(z'34000000') + wide(sz) + r)
    trap_jumps(ntrap) = nob
    trap_at(ntrap) = i%at
    n = RG(EAX)
    wd = sz
    if (i%op == O_DIV .and. sz == 4) then      ! EDX is the upper half of the dividend
      call w(int(z'2A000000') + SF + TA + 32 * 31 + 65536 * RG(EDX) + ishft(32, 10))
      call mov(TB, RG(EAX), 4)
      call rrr(int(z'2A000000') + SF, TA, TA, TB)
      n = TA
      wd = 8
      call mov(TC, r, 4)
      r = TC
    end if
    call rrr(merge(int(z'1AC00C00'), int(z'1AC00800'), i%op == O_IDIV) + wide(wd), TB, n, r)
    if (has(live, EDX)) call w(int(z'1B008000') + wide(wd) + RG(EDX) + 32 * TB + 65536 * r + ishft(n, 10))
    call mov(RG(EAX), TB, wd)
  end subroutine divide

  subroutine locked(i, flagged)                ! ldaxr, stlxr
    type(ins_t), intent(in) :: i
    logical, intent(in) :: flagged
    integer :: ld, st, first, f
    call address_of(TA, i)
    ld = int(z'085FFC00') + SF + merge(ishft(1, 30), 0, i%sz == 8)
    st = int(z'0800FC00') + SF + merge(ishft(1, 30), 0, i%sz == 8)
    call barrier()
    first = nob
    call rr(ld, TB, TA)
    select case (i%aux)
    case (1)
      if (.not. logical_const(ishft(1_i8, int(i%imm)), i%sz, f)) return
      call rr(int(z'32000000') + wide(i%sz) + f, TD - 2, TB)
      call finish(TD - 2)
      call shift_const(5, TB, TB, int(i%imm), i%sz)
      call rr(int(z'12000000'), TB, TB)
      if (flagged) call rrr(int(z'6B000000'), ZR, ZR, TB)
    case (2)
      call rrr(int(z'0B000000') + wide(i%sz), 12, TB, RG(i%s))
      call finish(12)
      call mov(RG(i%s), TB, i%sz)
    case (3, 4)
      if (i%aux == 4) then
        call add_const(12, TB, -1_i8, i%sz)
      else if (i%hasimm) then
        call add_const(12, TB, i%imm, i%sz)
      else
        call rrr(int(z'0B000000') + wide(i%sz), 12, TB, RG(i%s))
      end if
      if (flagged .and. i%aux == 3) call trouble('unknown condition', i%at)
      call finish(12)
      if (flagged) call test_result(12, i%sz)
    case (5)
      call rrr(int(z'6B000000') + wide(i%sz), ZR, RG(EAX), TB)
      call w(int(z'54000000') + ishft(3, 5) + NE)
      call rrr(st, RG(i%s), TA, TC)
      call w(int(z'35000000') + TC + ishft(iand(first - nob, 524287), 5))
      call mov(RG(EAX), TB, i%sz)
      call barrier()
    end select

  contains

    subroutine finish(r)
      integer, intent(in) :: r
      call rrr(st, r, TA, 11)
      call w(int(z'35000000') + 11 + ishft(iand(first - nob, 524287), 5))
      call barrier()
    end subroutine finish
  end subroutine locked

  subroutine call_function(g)
    integer, intent(in) :: g
    integer, allocatable :: t(:,:)
    if (ncalls == size(calls, dim=2)) then
      allocate(t(2, 2 * ncalls))
      t(:, 1:ncalls) = calls
      call move_alloc(t, calls)
    end if
    ncalls = ncalls + 1
    call w(SF + int(z'14000000'))
    calls(1, ncalls) = nob
    calls(2, ncalls) = g
  end subroutine call_function

  subroutine helper(n)                         ! one of the pieces of rt/arm64.s
    integer, intent(in) :: n
    call w(SF + int(z'14000000') + iand(helpers + n - nob, 67108863))
  end subroutine helper

  ! ---------------------------------------------------------------- real numbers
  subroutine real_one(i, flags_live)
    type(ins_t), intent(in) :: i
    logical, intent(in) :: flags_live
    integer :: d, s, k, c, ty, log
    type(am_t) :: a
    d = -1
    if (i%d >= 16) d = VR(i%d - 16)
    select case (i%op)
    case (O_FMOV)
      log = merge(3, merge(2, 4, i%sz == K_F32), i%sz == K_F64)
      if (i%mem == 2) then
        a = locate(i, log)
        call access(STORE, log, VR(i%s - 16), a, .true.)
      else if (i%mem == 1) then
        a = locate(i, log)
        call access(LOAD, log, d, a, .true.)
      else
        call vmov(d, VR(i%s - 16))
      end if
    case (O_UCOMI)
      s = real_source(i, merge(3, 2, i%sz == K_F64), VA)
      call rrr(int(z'1E202000') + merge(int(z'400000'), 0, i%sz == K_F64), 0, d, s)
    case (O_FARITH)
      call arithmetic()
    case (O_FLOGIC)
      if (i%aux == 3 .and. i%s == i%d) then
        call w(int(z'6F00E400') + d)
        return
      end if
      if (i%mem == 1 .and. i%base < 0 .and. i%idx < 0) then          ! the sign or the other bits: see rt/rtx64.asm
        c = 0
        if (i%aux == 3 .and. i%disp == SIGN_AT) c = int(z'6EE0F800')
        if (i%aux == 3 .and. i%disp == SIGN_AT + 32) c = int(z'6EA0F800')
        if (i%aux == 0 .and. i%disp == SIGN_AT + 16) c = int(z'4EE0F800')
        if (i%aux == 0 .and. i%disp == SIGN_AT + 48) c = int(z'4EA0F800')
        if (c /= 0) then
          call rr(c, d, d)
          return
        end if
      end if
      s = real_source(i, 4, VA)
      if (i%aux == 0) call rrr(int(z'4E201C00'), d, d, s)
      if (i%aux == 1) call rrr(int(z'4E601C00'), d, s, d)
      if (i%aux == 2) call rrr(int(z'4EA01C00'), d, d, s)
      if (i%aux == 3) call rrr(int(z'6E201C00'), d, d, s)
    case (O_FCMP)
      call compare()
    case (O_I2F)
      s = source(i, i%sz, TB)
      call rr(int(z'1E220000') + merge(int(z'400000'), 0, i%aux == K_F64) + wide(i%sz), d, s)
    case (O_F2I)                               ! x64 gives the smallest number if the result does not fit
      s = real_source(i, merge(3, 2, i%aux == K_F64), VA)
      if (i%aux == K_F32) then
        call rr(int(z'1E22C000'), VA, s)
        s = VA
      end if
      k = RG(i%d)
      if (flags_live) call w(SF + int(z'553B4200') + TC)
      call rr(int(z'1E780000') + wide(i%sz), k, s)
      call w(int(z'52800000') + wide(i%sz) + TB + 32 * 32768 + ishft(merge(3, 1, i%sz == 8), 21))
      call rrr(int(z'1E602000'), 0, s, merge(BIG8, BIG4, i%sz == 8))
      call select_reg(k, k, TB, MI, i%sz)
      if (flags_live) call w(SF + int(z'551B4200') + TC)
    case (O_FCVT)
      select case (i%aux)
      case (K_F64)
        s = real_source(i, 3, VA)
        call rr(int(z'1E624000'), d, s)
      case (K_F32)
        s = real_source(i, 2, VA)
        call rr(int(z'1E22C000'), d, s)
      case (3)                                 ! 2 real(4) to real(8); only 8 bytes of the memory belong to it
        s = real_source(i, 3, VA)
        call rr(int(z'0E617800'), d, s)
      case default
        s = real_source(i, 4, VA)
        call rr(int(z'0E616800'), d, s)
      end select
    case (O_CVTDQ)
      select case (i%aux)
      case (256 + int(z'E6'))                  ! 2 integers to real(8)
        s = real_source(i, 3, VA)
        call rr(int(z'0F20A400'), d, s)
        call rr(int(z'4E61D800'), d, d)
      case (int(z'5B'))
        s = real_source(i, 4, VA)
        call rr(int(z'4E21D800'), d, s)
      case (512 + int(z'E6'))                  ! real(8) to integers
        s = real_source(i, 4, VA)
        call rr(int(z'4E080400'), VB, BIG4)                  ! dup
        call rrr(int(z'6EE0E400'), VB, VB, s)                ! less than 2.0**31?
        call rr(int(z'0EA12800'), VB, VB)                    ! xtn
        call rr(int(z'4EE1B800'), d, s)
        call rr(int(z'0EA14800'), d, d)                      ! sqxtn
        call w(int(z'0F046400') + VC)                        ! the smallest number
        call rrr(int(z'2EE01C00'), d, VC, VB)
      case (256 + int(z'5B'))
        s = real_source(i, 4, VA)
        call w(int(z'4F0265E0') + VB)                        ! 2.0**31
        call rrr(int(z'6EA0E400'), VB, VB, s)
        call rr(int(z'4EA1B800'), d, s)
        call w(int(z'4F046400') + VC)
        call rrr(int(z'6EE01C00'), d, VC, VB)
      case default
        call trouble('unknown instruction', i%at)
      end select
    case (O_SHUFFLE)
      call shuffle()
    case (O_MOVMSK)
      s = VR(i%s - 16)
      k = RG(i%d)
      if (i%aux == 2) then
        call rr(int(z'4E083C00'), TB, s)
        call rr(int(z'4E183C00'), k, s)
        call shift_const(5, TB, TB, 63, 8)
        call shift_const(5, k, k, 63, 8)
        call w(int(z'2A000000') + k + 32 * TB + 65536 * k + ishft(1, 10))
      else                                     ! a bit of each number: 0, 16, 32, 48
        call rr(int(z'6F210400'), VA, s)
        call rr(int(z'0E612800'), VA, VA)
        call rr(SF + int(z'1E660000'), TB, VA)
        call w(SF + int(z'2A400000') + TB + 32 * TB + 65536 * TB + ishft(15, 10))
        call w(SF + int(z'2A400000') + TB + 32 * TB + 65536 * TB + ishft(30, 10))
        call w(int(z'12000C00') + k + 32 * TB)
      end if
    case (O_PSHIFT)
      ty = merge(64, 32, btest(i%aux, 0))
      k = int(i%imm)
      select case (i%aux / 4)
      case (2)
        call rr(int(z'6F000400') + 65536 * (2 * ty - k), d, d)
      case (4)
        if (ty == 64) call trouble('unknown instruction', i%at)
        call rr(int(z'4F000400') + 65536 * (2 * ty - k), d, d)
      case (6)
        call rr(int(z'4F005400') + 65536 * (ty + k), d, d)
      case default
        call trouble('unknown instruction', i%at)
      end select
    case (O_PARITH)
      s = real_source(i, 4, VA)
      if (i%aux == int(z'D4')) call rrr(int(z'4EE08400'), d, d, s)
      if (i%aux == int(z'FB')) call rrr(int(z'6EE08400'), d, d, s)
      if (i%aux == int(z'FE')) call rrr(int(z'4EA08400'), d, d, s)
      if (i%aux == int(z'FA')) call rrr(int(z'6EA08400'), d, d, s)
    case (O_X2R)
      if (i%mem /= 0) then
        a = locate(i, logof(i%sz))
        call access(STORE, logof(i%sz), VR(i%s - 16), a, .true.)
      else
        call rr(int(z'1E260000') + merge(SF + int(z'400000'), 0, i%sz == 8), RG(i%d), VR(i%s - 16))
      end if
    case (O_R2X)
      if (i%mem == 1) then
        a = locate(i, logof(i%sz))
        call access(LOAD, logof(i%sz), d, a, .true.)
      else
        call rr(int(z'1E270000') + merge(SF + int(z'400000'), 0, i%sz == 8), d, RG(i%s))
      end if
    case default
      call trouble('unknown instruction', i%at)
    end select

  contains

    subroutine arithmetic()
      logical :: double
      double = i%sz == K_F64 .or. i%sz == 4
      log = 4
      if (i%sz == K_F64) log = 3
      if (i%sz == K_F32) log = 2
      s = real_source(i, log, VA)
      ty = merge(int(z'400000'), 0, double)
      if (i%aux == int(z'5D') .or. i%aux == int(z'5F')) then         ! the second one if not comparable
        if (log == 4 .or. flags_live) then
          if (i%aux == int(z'5D')) call rrr(int(z'6EA0E400') + ty, VB, s, d)
          if (i%aux == int(z'5F')) call rrr(int(z'6EA0E400') + ty, VB, d, s)
          call rrr(int(z'6EE01C00'), d, s, VB)
        else
          call rrr(int(z'1E202000') + ty, 0, d, s)
          call rrr(int(z'1E200C00') + ty + ishft(merge(MI, GT, i%aux == int(z'5D')), 12), d, d, s)
        end if
        return
      end if
      select case (i%aux)
      case (int(z'58'))
        c = merge(int(z'4E20D400'), int(z'1E202800'), log == 4)
      case (int(z'5C'))
        c = merge(int(z'4EA0D400'), int(z'1E203800'), log == 4)
      case (int(z'59'))
        c = merge(int(z'6E20DC00'), int(z'1E200800'), log == 4)
      case (int(z'5E'))
        c = merge(int(z'6E20FC00'), int(z'1E201800'), log == 4)
      case default
        c = merge(int(z'6EA1F800'), int(z'1E21C000'), log == 4)
        call rr(c + ty, d, s)
        return
      end select
      call rrr(c + ty, d, d, s)
    end subroutine arithmetic

    subroutine compare()
      integer :: p
      logical :: turned, double
      p = iand(i%aux, 7)
      turned = p >= 4
      if (turned) p = p - 4                    ! 4 not equal, 5 not less, 6 not less or equal, 7 comparable
      if (p == 3) turned = .not. turned
      double = i%sz == K_F64 .or. i%sz == 4
      log = 4
      if (i%sz == K_F64) log = 3
      if (i%sz == K_F32) log = 2
      s = real_source(i, log, VA)
      ty = merge(int(z'400000'), 0, double)
      select case (p)
      case (0)
        call rrr(int(z'4E20E400') + ty, d, d, s)
      case (1)
        call rrr(int(z'6EA0E400') + ty, d, s, d)
      case (2)
        call rrr(int(z'6E20E400') + ty, d, s, d)
      case (3)
        call rrr(int(z'4E20E400') + ty, VB, s, s)
        call rrr(int(z'4E20E400') + ty, d, d, d)
        call rrr(int(z'4E201C00'), d, d, VB)
      end select
      if (turned) call rr(int(z'6E205800'), d, d)
    end subroutine compare

    subroutine shuffle()
      integer :: j, n, from
      c = iand(i%aux, 255)
      s = real_source(i, 4, VA)
      j = int(i%imm)
      if (c == int(z'14')) then
        call rrr(merge(int(z'4EC03800'), int(z'4E803800'), i%aux > 256), d, d, s)
      else if (c == int(z'15')) then
        call rrr(merge(int(z'4EC07800'), int(z'4E807800'), i%aux > 256), d, d, s)
      else if (c == int(z'12')) then
        call rr(int(z'6E084400'), d, s)
      else if (c == int(z'16')) then
        call rr(int(z'6E180400'), d, s)
      else if (c == int(z'C6') .and. i%aux > 256) then
        select case (iand(j, 3))
        case (0)
          call rrr(int(z'4EC03800'), d, d, s)
        case (3)
          call rrr(int(z'4EC07800'), d, d, s)
        case (1)
          call rrr(int(z'6E004000'), d, d, s)
        case (2)
          call rr(int(z'6E184400'), d, s)
        end select
      else
        n = d
        if (c == int(z'70')) n = s             ! all four from the second one
        if (n == s .and. any(j == [0, 85, 170, 255])) then
          call rr(int(z'4E040400') + ishft(iand(j, 3), 19), d, s)
        else if (j == int(z'88')) then
          call rrr(int(z'4E801800'), d, n, s)
        else if (j == int(z'DD')) then
          call rrr(int(z'4E805800'), d, n, s)
        else if (j == int(z'44')) then
          call rrr(int(z'4EC03800'), d, n, s)
        else if (j == int(z'EE')) then
          call rrr(int(z'4EC07800'), d, n, s)
        else if (j == int(z'4E')) then
          call rrr(int(z'6E004000'), d, n, s)
        else
          do k = 0, 3
            from = merge(n, s, k < 2)
            call rr(int(z'6E000400') + ishft(8 * k + 4, 16) + ishft(4 * iand(ishft(j, -2 * k), 3), 11), VC, from)
          end do
          call vmov(d, VC)
        end if
      end if
    end subroutine shuffle
  end subroutine real_one

  subroutine vmov(d, s)
    integer, intent(in) :: d, s
    if (d /= s) call rrr(int(z'4EA01C00'), d, s, s)
  end subroutine vmov

  ! ---------------------------------------------------------------- one function
  subroutine translate(f)
    integer, intent(in) :: f
    logical :: done(nbl)
    integer :: b, k, n, next, first, sorted(nbl), pos(nbl), lowest
    call liveness(f)
    call sort_blocks()
    start_of(f) = nob
    if (allocated(place)) then
      if (size(place) < nbl) deallocate(place)
    end if
    if (.not. allocated(place)) allocate(place(2 * nbl))
    njumps = 0
    ntrap = 0
    zero_reg = -1
    far = nx > 60000
    first = bl(1)%first
    call note_place(x(first)%at)
    if (fu(f)%landing == 2) then
      call w(int(z'10000000') + TA + ishft(2, 5))          ! adr x16, the instruction behind the next one
      call w(int(z'14000000') + iand(helpers + 3 - nob, 67108863))
    end if
    if (fu(f)%landing /= 1 .and. x(first)%op /= O_GETSP) call push_reg(LR)
    done = .false.
    b = 1
    do n = 1, nbl
      done(b) = .true.
      place(b) = nob
      cat = bl(b)%rpo
      next = following(b)
      do k = bl(b)%first, bl(b)%last
        call note_place(x(k)%at)
        select case (x(k)%op)
        case (O_JMP)
          if (next /= bl(b)%s1) call jump(bl(b)%s1)
        case (O_JCC)
          call jump_if(x(k), bl(b)%s1)
          zero_reg = -1
        case (O_JCXZ)
          call w(int(z'34000000') + wide(x(k)%sz) + RG(ECX) + merge(ishft(1, 24), 0, far))
          if (far) call skip_and_jump(bl(b)%s1)
          if (.not. far) call mark(bl(b)%s1)
        case (O_RET)
          call pop_reg(LR)
          call w(SF + int(z'565F03C0'))
        case (O_TRAP)
          call w(0)
        case default
          call one(k, b)
        end select
      end do
      if (bl(b)%s2 > 0 .and. next /= bl(b)%s2) call jump(bl(b)%s2)
      b = next
      if (b == 0) exit
    end do
    if (ntrap > 0 .and. arm_traceback) then    ! a brk for each test, so that the traceback knows the place
      do k = 1, ntrap
        n = trap_jumps(k)
        if (nob - n + 1 > 262143) call trouble('a procedure is too long', fu(f)%at)
        ob(n) = ior(ob(n), ishft(nob - n + 1, 5))
        call note_place(trap_at(k))
        call w(SF + int(z'543BF200'))
      end do
    else if (ntrap > 0) then
      do k = 1, ntrap
        n = trap_jumps(k)
        if (nob - n + 1 > 262143) call trouble('a procedure is too long', fu(f)%at)
        ob(n) = ior(ob(n), ishft(nob - n + 1, 5))
      end do
      call w(SF + int(z'543BF200'))            ! brk DF90h, see rt/linux.asm
    end if
    do k = 1, njumps
      call resolve(jumps(1, k), place(jumps(2, k)))
    end do

  contains

    subroutine sort_blocks()                   ! sorted: by address; pos: their places there
      integer :: gap, i, j, t
      do i = 1, nbl
        sorted(i) = i
      end do
      gap = nbl / 2
      do while (gap > 0)
        do i = gap + 1, nbl
          t = sorted(i)
          j = i - gap
          do while (j > 0)
            if (bl(sorted(j))%at <= bl(t)%at) exit
            sorted(j+gap) = sorted(j)
            j = j - gap
          end do
          sorted(j+gap) = t
        end do
        gap = gap / 2
      end do
      do i = 1, nbl
        pos(sorted(i)) = i
      end do
      lowest = 1
    end subroutine sort_blocks

    integer function following(b)              ! the block to write next: as in x64, if possible
      integer, intent(in) :: b
      integer :: j
      following = bl(b)%s2
      if (following > 0) then
        if (.not. done(following)) return
      end if
      do j = pos(b) + 1, nbl
        following = sorted(j)
        if (.not. done(following)) return
      end do
      do while (lowest <= nbl)
        following = sorted(lowest)
        if (.not. done(following)) return
        lowest = lowest + 1
      end do
      following = 0
    end function following
  end subroutine translate

  subroutine note_place(at)                    ! the next instruction comes from the x64 instruction at at
    integer, intent(in) :: at
    integer, allocatable :: t(:,:)
    if (.not. arm_traceback) return
    if (ntb_pairs > 0) then
      if (tb_pairs(1, ntb_pairs) == nob) then  ! the one before has no instructions of its own
        tb_pairs(2, ntb_pairs) = at
        return
      end if
    end if
    if (.not. allocated(tb_pairs)) allocate(tb_pairs(2, 65536))
    if (ntb_pairs == size(tb_pairs, dim=2)) then
      allocate(t(2, 2 * ntb_pairs))
      t(:, 1:ntb_pairs) = tb_pairs
      call move_alloc(t, tb_pairs)
    end if
    ntb_pairs = ntb_pairs + 1
    tb_pairs(:, ntb_pairs) = [nob, at]
  end subroutine note_place

  subroutine mark(b)                           ! the last instruction jumps to block b
    integer, intent(in) :: b
    integer, allocatable :: t(:,:)
    if (njumps == size(jumps, dim=2)) then
      allocate(t(2, 2 * njumps))
      t(:, 1:njumps) = jumps
      call move_alloc(t, jumps)
    end if
    njumps = njumps + 1
    jumps(1, njumps) = nob
    jumps(2, njumps) = b
  end subroutine mark

  subroutine jump(b)
    integer, intent(in) :: b
    call w(int(z'14000000'))
    call mark(b)
  end subroutine jump

  subroutine skip_and_jump(b)                  ! the last instruction has the opposite condition
    integer, intent(in) :: b
    ob(nob) = ior(ob(nob), ishft(2, 5))
    call jump(b)
  end subroutine skip_and_jump

  subroutine jump_if(i, b)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: b
    integer :: c
    if (zero_reg >= 0) then
      call w(int(z'34000000') + wide(zero_size) + zero_reg + merge(ishft(1, 24), 0, i%aux == 5))
      call mark(b)
      return
    end if
    c = condition(i%aux, i%at)
    if (c == AL) then
      call jump(b)
    else if (cat == C_REAL .and. c == EQ) then
      call conditional(EQ, b)
      call conditional(VS, b)
    else if (cat == C_REAL .and. c == NE) then             ! not comparable: neither greater nor less
      call w(int(z'54000000') + ishft(merge(3, 2, far), 5) + VS)
      call conditional(NE, b)
    else
      call conditional(c, b)
    end if
  end subroutine jump_if

  subroutine conditional(c, b)
    integer, intent(in) :: c, b
    call w(int(z'54000000') + merge(ieor(c, 1), c, far))
    if (far) call skip_and_jump(b)
    if (.not. far) call mark(b)
  end subroutine conditional

  subroutine resolve(at, target)               ! the instruction with this number jumps to the one behind target
    integer, intent(in) :: at, target
    integer :: d
    d = target - at + 1
    if (iand(ob(at), int(z'7C000000')) == int(z'14000000')) then
      ob(at) = ior(ob(at), iand(d, 67108863))
    else
      if (abs(d) > 262143) call trouble('a procedure is too long', 0)
      ob(at) = ior(ob(at), ishft(iand(d, 524287), 5))
    end if
  end subroutine resolve

  ! ---------------------------------------------------------------- the program
  ! code, base, list, from, to, entry_list, pre, pre_at, dat, data_at: see wasm_module. places: words in pre with the
  ! addresses of procedures (at: 0 for none); lib_from, lib_to: words with the addresses of C functions; pieces: the
  ! bytes of rt/arm64.s; par: address of rt/par64.asm, or 0; arm_at: address of the new code, a multiple of 16. first: the program starts there
  subroutine arm_module(code, base, list, from, to, entry_list, places, at, pre, dat, lib_from, lib_to, pieces, par, arm_at, &
                        first, b)
    character(len=1), target, intent(inout) :: code(:)
    integer, intent(in) :: base, list(:,:), from, to, entry_list(:), places(:), at(:), lib_from, lib_to, par, arm_at
    character(len=1), intent(inout) :: pre(:), dat(:)
    character(len=1), intent(in) :: pieces(:)
    integer, intent(out) :: first
    character(len=1), allocatable, intent(out) :: b(:)
    integer :: k, f, j, s, start
    text => code
    tbase = base
    tsize = size(code)
    fortran_from = from
    fortran_to = to
    entries = entry_list
    imports_from = lib_from
    imports_to = lib_to
    table_at = arm_at
    parts_at = par
    parts_to = 0
    if (par > 0) parts_to = par + para_size
    code_at = arm_at
    native = .true.
    target_option = '-arm64'
    allocate(fu(1024), hash(0:4095), pc(65536), x(65536), bl(4096), ob(65536), calls(2, 4096), jumps(2, 4096))
    hash = 0
    nfu = 1
    fu(1)%max_p = LINK
    fu(1)%max_r = RESULT
    do k = 1, size(list, dim=2)
      s = slot_of(list(2, k))
      if (list(1, k) >= 0) call put(code, list(1, k), s)
      if (list(1, k) < 0) call put(dat, -list(1, k) - 1, s)
    end do
    do k = 1, size(places)
      if (at(k) /= 0) call put(pre, places(k), slot_of(at(k)))
    end do
    start = function_at(follow(base))
    call collect_all()
    call solve()
    ! --- the table of jumps, rt/arm64.s, the functions
    nob = 0
    do k = 0, iand(nslot + 4, not(3)) - 1
      call w(0)
    end do
    helpers = nob
    do k = 1, size(pieces), 4
      call w(ior(ior(iachar(pieces(k)), ishft(iachar(pieces(k+1)), 8)), &
                 ior(ishft(iachar(pieces(k+2)), 16), ishft(iachar(pieces(k+3)), 24))))
    end do
    if (arm_mac) ob(helpers + mac_at + 2) = mac_table - (arm_at + 4 * (helpers + mac_at + 1))
    allocate(start_of(nfu))
    first = here()
    if (arm_mac) then                          ! set up the command line the way the runtime expects (see MAC_ENTRY)
      do k = 1, size(MAC_ENTRY)
        call w(MAC_ENTRY(k))
      end do
    end if
    call helper(4)                             ! constants
    call w(int(z'14000000'))
    j = nob
    do f = 2, nfu
      call collect(fu(f)%at)
      call translate(f)
    end do
    call resolve(j, start_of(start))
    do k = 1, ncalls
      ob(calls(1, k)) = ior(ob(calls(1, k)), iand(start_of(calls(2, k)) - calls(1, k) + 1, 67108863))
    end do
    do f = 2, nfu
      if (fu(f)%slot > 0) ob(fu(f)%slot + 1) = int(z'14000000') + iand(start_of(f) - fu(f)%slot, 67108863)
    end do
    allocate(b(4 * nob))
    do k = 1, nob
      do j = 0, 3
        b(4*k-3+j) = achar(iand(ishft(ob(k), -8 * j), 255))
      end do
    end do

  contains

    subroutine put(b, pos, v)
      character(len=1), intent(inout) :: b(:)
      integer, intent(in) :: pos, v
      integer :: j
      do j = 0, 3
        b(pos+1+j) = achar(iand(ishft(v, -8 * j), 255))
      end do
    end subroutine put
  end subroutine arm_module
end module m_arm64
