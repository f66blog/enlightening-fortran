! m_riscv32 - RISC-V with 32 bits (RV32IMAFC) without an operating system: translates the finished x64 code of a program
!
! Like m_riscv64 this module starts from the code in m_code; the runtime library is the one for WebAssembly (rt/rtx64.asm with
! -DLINUX -DWASM), which needs only a few services. rt/bare32.c has them, and the start of the processor.
! - The lower half of every register of x64 has a register of its own, see RG. The upper halves are in memory at gp (that of
!   RAX in a5). They are rarely necessary: addresses have 32 bits, and what is calculated with 4 bytes has zeros there.
!   liveness finds out which upper halves are needed (high) and which are known, because the register is extended with the
!   sign (sx) or with zeros (zx). A known upper half is not stored, except where the ways of two blocks meet, for a call and
!   at the end of a function (settle).
! - rsp is sp, its memory is as in x64. A function starts by saving ra, where x64 has the address of return.
! - There are no flags: as in m_riscv64 two numbers are kept whose comparison gives them, here up to four registers.
! - real(4) is calculated by the processor, real(8) by rt/soft64.c, with the same results as everywhere else. An XMM register
!   is two registers here, its other half is in memory at gp and only used to copy 16 bytes.
! - Conditional jumps reach 4 KB. A function is translated again until all those that are too short have the long form.
! - Division by zero gives no error here: a test of the divisor jumps to ebreak, whose trap rt/bare32.c knows.
module m_riscv32
  use m_code
  use m_tidy, only: tidy
  use m_blob, only: parb_size
  implicit none
  private
  public :: riscv32_module
  logical, public :: soft = .false.            ! no registers for real(4): they are in memory, see soft_real

  integer, parameter :: RG(0:15) = [9, 18, 19, 20, 2, 8, 21, 22, 23, 24, 25, 26, 27, 16, 17, 31]
  integer, parameter :: ZR = 0, RA = 1, SP = 2, GP = 3, RAXH = 15
  integer, parameter :: TA = 5, TB = 6, TC = 7                     ! free registers: addresses, values, constants
  integer, parameter :: A0 = 10, A1 = 11, A2 = 12, A3 = 13, A4 = 14            ! arguments of rt/soft64.c; A4: settle
  integer, parameter :: FA = 28, FB = 29, FAH = 30, FBH = 4        ! the two numbers in place of the flags, their upper halves
  integer, parameter :: VA = 0, VB = 1                             ! free registers for real(4)
  integer, parameter :: AT_REST = 64, AT_SECOND = 72, AT_WIDE = 80             ! places at gp behind the upper halves
  ! major opcodes
  integer, parameter :: LOAD = 3, LOADF = 7, OPI = 19, AUIPC = 23, STORE = 35, STOREF = 39, OP = 51, LUI = 55, OPF = 83, &
    BRANCH = 99, JALR = 103, JAL = 111, AMO = 47
  integer, parameter :: BEQ = 0, BNE = 1, BLT = 4, BGE = 5, BLTU = 6, BGEU = 7
  ! ---- the pieces of rt/bare32.s, in the order of its table
  integer, parameter :: H_MOVE = 0, H_FILL = 1, H_SYSTEM = 2, H_ADD = 3, H_SUB = 4, H_MUL = 5, H_DIV = 6, H_SQRT = 7, &
    H_CMP = 8, H_MIN = 9, H_MAX = 10, H_FROM_INT = 11, H_FROM_LONG = 12, H_FROM_SINGLE = 13, H_TO_SINGLE = 14, &
    H_LONG_SINGLE = 15, H_TO_LONG = 16, H_TO_INT = 17, H_SINGLE_LONG = 18, H_SHL = 19, H_SHR = 20, H_SAR = 21, &
    H_LDIV = 22, H_LUDIV = 23, H_HIGHEST = 24, H_LOWEST = 25

  integer, parameter :: AT_SINGLE = 256, AT_ARGS = 384     ! places at gp, see struct state in rt/lin32.c

  integer, allocatable :: ob(:)                ! the code
  integer :: nob = 0, code_at = 0, helpers = 0
  integer :: barrier = 0                       ! instructions up to this one stay as they are, see fuse
  integer, allocatable :: calls(:,:)           ! place, function
  integer :: ncalls = 0
  integer :: sign_shift = 0                    ! of the constants of the runtime library
  integer, allocatable :: start_of(:)          ! of the functions
  logical :: near = .false.                    ! the program is so short that jal reaches every function
  integer :: split = 0, gap = 0                ! the words behind `split` are `gap` bytes further away than their place in ob says
  ! ---- the function
  integer, allocatable :: place(:)             ! of the blocks
  integer, allocatable :: jumps(:,:)           ! place, block
  logical, allocatable :: stretched(:)         ! this jump needs the long form
  integer :: njumps = 0
  integer :: trap_jumps(2000) = 0, ntrap = 0
  integer(i8), allocatable :: high(:)          ! behind an instruction: the upper halves of these registers are needed; for
                                               ! XMM registers the second word
  integer(i8), allocatable :: high_in(:)       ! the same at the start of a block
  integer(i8), allocatable :: sx_in(:), zx_in(:)           ! see below, at the start of the blocks
  integer(i8) :: sx = 0, zx = 0                ! registers that are extended from 4 bytes with the sign, with zeros
  integer(i8), parameter :: POINTERS = 48      ! RSP and RBP are always addresses
  integer :: cat = 0                           ! what the numbers in place of the flags mean:
  integer, parameter :: C_CMP = 1, C_CODE = 2, C_REAL = 3, C_CARRY = 4         ! C_CODE: result of d_cmp in rt/soft64.c
  integer :: mode = 0                          ! C_CMP: with 4 bytes, 8 bytes, 8 bytes with known upper halves
  integer, parameter :: M_4 = 0, M_8 = 1, M_SIGN = 2, M_ZERO = 3
  integer :: fa_now = FA, fb_now = FB, fah_now = FAH, fbh_now = FBH            ! where they are
  logical :: wide = .false.                    ! the function uses the other halves of XMM registers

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
    if (iand(v, 127) == BRANCH) barrier = nob + 1          ! what comes next is perhaps not executed
  end subroutine w

  ! mov d,s just before an instruction that reads d and changes it: this one reads s, and the mov disappears
  subroutine fuse(d, a, b)                     ! b < 0: not a register
    integer, intent(in) :: d
    integer, intent(inout) :: a, b
    integer :: v
    if (nob <= barrier .or. d == 0) return
    if (a /= d .and. b /= d) return
    v = ob(nob)
    if (iand(v, not(int(z'F8000'))) /= OPI + ishft(d, 7)) return
    v = iand(ishft(v, -15), 31)
    if (v == 0) return
    if (a == d) a = v
    if (b == d) b = v
    nob = nob - 1
  end subroutine fuse

  integer function here()                      ! address of the next instruction
    here = code_at + 4 * nob + gap
  end function here

  recursive subroutine r_type(major, f3, f7, d, a, b)
    integer, intent(in) :: major, f3, f7, d, a, b
    integer :: p, q
    if (soft .and. major == OPF) then
      call soft_real(f3, f7, d, a, b)
      return
    end if
    p = a
    q = b
    if (major == OP) call fuse(d, p, q)
    call w(ior(major + ishft(d, 7) + ishft(f3, 12) + ishft(p, 15) + ishft(q, 20), ishft(f7, 25)))
  end subroutine r_type

  recursive subroutine i_type(major, f3, d, a, v)
    integer, intent(in) :: major, f3, d, a, v
    integer :: p, q
    if (soft .and. major == LOADF) then        ! ra is free: a function saves it at its start
      call i_type(LOAD, 2, RA, a, v)
      call s_type(STORE, 2, RA, GP, AT_SINGLE + 4 * d)
      return
    end if
    p = a
    q = -1
    if (major == OPI .or. major == LOAD) call fuse(d, p, q)
    call w(ior(major + ishft(d, 7) + ishft(f3, 12) + ishft(p, 15), ishft(iand(v, 4095), 20)))
  end subroutine i_type

  recursive subroutine s_type(major, f3, s, a, v)
    integer, intent(in) :: major, f3, s, a, v
    if (soft .and. major == STOREF) then
      call i_type(LOAD, 2, RA, GP, AT_SINGLE + 4 * s)
      call s_type(STORE, 2, RA, a, v)
      return
    end if
    call w(ior(major + ishft(iand(v, 31), 7) + ishft(f3, 12) + ishft(a, 15) + ishft(s, 20), ishft(iand(ishft(v, -5), 127), 25)))
  end subroutine s_type

  subroutine u_type(major, d, v)               ! v: the upper 20 bits
    integer, intent(in) :: major, d, v
    call w(ior(major + ishft(d, 7), ishft(iand(v, 1048575), 12)))
  end subroutine u_type

  ! an instruction for real(4) without such registers: they are at gp + AT_SINGLE, and rt/lin32.c calculates
  recursive subroutine soft_real(f3, f7, d, a, b)
    integer, intent(in) :: f3, f7, d, a, b
    integer :: n
    select case (f7)
    case (112)                                 ! fmv.x.w
      call i_type(LOAD, 2, d, GP, AT_SINGLE + 4 * a)
      return
    case (120)                                 ! fmv.w.x
      call s_type(STORE, 2, a, GP, AT_SINGLE + 4 * d)
      return
    case (16)                                  ! fsgnj, fsgnjn, fsgnjx with two times the same register
      if (f3 /= 0) then
        call i_type(LOAD, 2, A0, GP, AT_SINGLE + 4 * a)
        call i_type(OPI, 1, A0, A0, 1)         ! without its sign
        call i_type(OPI, 5, A0, A0, 1)
        if (f3 == 1) then                      ! the opposite sign
          call i_type(LOAD, 2, A1, GP, AT_SINGLE + 4 * a)
          call u_type(LUI, A0, 524288)
          call r_type(OP, 4, 0, A0, A0, A1)
        end if
        call s_type(STORE, 2, A0, GP, AT_SINGLE + 4 * d)
      else
        call i_type(LOAD, 2, RA, GP, AT_SINGLE + 4 * a)
        call s_type(STORE, 2, RA, GP, AT_SINGLE + 4 * d)
      end if
      return
    case (0, 4, 8, 12)
      n = f7 / 4
    case (44)
      n = 4
    case (80)
      n = 5 + f3
    case (104)
      n = 8
    case default                               ! 96
      n = 9
    end select
    if (n == 8) then
      call s_type(STORE, 2, a, GP, AT_ARGS)
    else
      call i_type(LOAD, 2, RA, GP, AT_SINGLE + 4 * a)
      call s_type(STORE, 2, RA, GP, AT_ARGS)
    end if
    if (n <= 3 .or. (n >= 5 .and. n <= 7)) then
      call i_type(LOAD, 2, RA, GP, AT_SINGLE + 4 * b)
      call s_type(STORE, 2, RA, GP, AT_ARGS + 4)
    end if
    call helper(48 + n)                        ! the table is 192 bytes behind the start
    if (n >= 5 .and. n /= 8) then              ! the result is a number for a general register
      call i_type(LOAD, 2, d, GP, AT_ARGS + 8)
    else
      call i_type(LOAD, 2, RA, GP, AT_ARGS + 8)
      call s_type(STORE, 2, RA, GP, AT_SINGLE + 4 * d)
    end if
  end subroutine soft_real

  integer function b_type(f3, a, b, d) result(r)           ! d: distance in bytes
    integer, intent(in) :: f3, a, b, d
    r = ior(BRANCH + ishft(f3, 12) + ishft(a, 15) + ishft(b, 20), b_offset(d))
  end function b_type

  integer function b_offset(d) result(r)
    integer, intent(in) :: d
    r = ior(ior(ishft(iand(ishft(d, -1), 15), 8), ishft(iand(ishft(d, -11), 1), 7)), &
            ior(ishft(iand(ishft(d, -5), 63), 25), ishft(iand(ishft(d, -12), 1), 31)))
  end function b_offset

  integer function j_type(d, dist) result(r)
    integer, intent(in) :: d, dist
    r = JAL + ishft(d, 7)
    r = ior(r, ior(ior(ishft(iand(ishft(dist, -1), 1023), 21), ishft(iand(ishft(dist, -11), 1), 20)), &
                   ior(ishft(iand(ishft(dist, -12), 255), 12), ishft(iand(ishft(dist, -20), 1), 31))))
  end function j_type

  subroutine far_jump(d, t, from, dist)        ! auipc t; jalr d,t: the first one is the word number `from`
    integer, intent(in) :: d, t, from, dist
    ob(from) = ior(AUIPC + ishft(t, 7), ishft(ishft(dist + 2048, -12), 12))
    ob(from+1) = ior(JALR + ishft(d, 7) + ishft(t, 15), ishft(iand(dist, 4095), 20))
  end subroutine far_jump

  pure logical function short12(v)
    integer, intent(in) :: v
    short12 = v >= -2048 .and. v < 2048
  end function short12

  subroutine mov(d, s)
    integer, intent(in) :: d, s
    if (d /= s) call i_type(OPI, 0, d, s, 0)
  end subroutine mov

  subroutine load_const(d, v)
    integer, intent(in) :: d, v
    integer :: low
    low = iand(v, 4095)
    if (low > 2047) low = low - 4096
    if (short12(v)) then
      call i_type(OPI, 0, d, ZR, v)
    else
      call u_type(LUI, d, upper20(v))
      if (low /= 0) call i_type(OPI, 0, d, d, low)
    end if
  end subroutine load_const

  pure integer function upper20(v)             ! for lui, if the lower 12 bits are added with their sign
    integer, intent(in) :: v
    upper20 = iand(ishft(v, -12) + iand(ishft(v, -11), 1), 1048575)
  end function upper20

  pure integer function lower12(v)
    integer, intent(in) :: v
    lower12 = iand(v, 4095)
    if (lower12 > 2047) lower12 = lower12 - 4096
  end function lower12

  subroutine add_const(d, n, v)                ! uses TC if v is large
    integer, intent(in) :: d, n, v
    if (short12(v)) then
      if (v == 0) then
        call mov(d, n)
      else
        call i_type(OPI, 0, d, n, v)
      end if
    else if (v >= -4096 .and. v <= 4094) then
      call i_type(OPI, 0, d, n, v / 2)
      call i_type(OPI, 0, d, d, v - v / 2)
    else
      call load_const(TC, v)
      call r_type(OP, 0, 0, d, n, TC)
    end if
  end subroutine add_const

  subroutine shift_const(kind, d, n, sh)       ! kind as in x64: 4 left, 5 right, 7 right with the sign
    integer, intent(in) :: kind, d, n, sh
    integer :: v
    v = iand(sh, 31)
    if (kind == 7) v = v + 1024
    call i_type(OPI, merge(1, 5, kind == 4), d, n, v)
  end subroutine shift_const

  subroutine sext_byte(d, n)
    integer, intent(in) :: d, n
    call shift_const(4, d, n, 24)
    call shift_const(7, d, d, 24)
  end subroutine sext_byte

  pure integer function low_of(v)              ! the lower 4 bytes
    integer(i8), intent(in) :: v
    integer(i8) :: u
    u = iand(v, 4294967295_i8)
    if (u > 2147483647_i8) u = u - 4294967296_i8
    low_of = int(u)
  end function low_of

  ! ---------------------------------------------------------------- upper halves
  logical function known(r)                    ! the upper half of this register follows from the lower one
    integer, intent(in) :: r
    known = has(ior(sx, zx), r)
  end function known

  ! the register that holds the upper half of register r of x64: perhaps loaded or made in t
  integer function upper_of(r, t) result(q)
    integer, intent(in) :: r, t
    if (has(zx, r)) then
      q = ZR
    else if (has(sx, r)) then
      call shift_const(7, t, RG(r), 31)
      q = t
    else if (r == EAX) then
      q = RAXH
    else
      call i_type(LOAD, 2, t, GP, 4 * r)
      q = t
    end if
  end function upper_of

  subroutine store_upper(r, h)                 ! register h is the upper half of r
    integer, intent(in) :: r, h
    if (r == EAX) then
      call mov(RAXH, h)
    else
      call s_type(STORE, 2, h, GP, 4 * r)
    end if
  end subroutine store_upper

  subroutine settle(set)                       ! the known upper halves of these registers are stored
    integer(i8), intent(in) :: set
    integer :: r
    do r = 0, 15
      if (.not. has(set, r) .or. r == ESP .or. r == EBP) cycle
      if (known(r)) call store_upper(r, upper_of(r, merge(RAXH, A4, r == EAX)))
    end do
  end subroutine settle

  subroutine settle_for(b)                     ! what block b expects in memory
    integer, intent(in) :: b
    if (b > 0) call settle(without(high_in(b), ior(sx_in(b), zx_in(b))))
  end subroutine settle_for

  ! ---------------------------------------------------------------- memory
  ! an address: register a and offset (up to 12 more are possible); uses TA and TC
  subroutine locate(i, a, off)
    type(ins_t), intent(in) :: i
    integer, intent(out) :: a, off
    integer :: d, b
    d = i%disp
    off = d
    if (i%gs) call trouble('unknown address', i%at)
    if (i%base < 0 .and. in_text(d) .and. d >= 4096) call trouble('data in the code', i%at)
    a = ZR
    if (i%base >= 0) a = RG(i%base)
    if (i%idx >= 0) then
      b = RG(i%idx)
      if (i%sc > 0) then
        call shift_const(4, TA, b, i%sc)
        b = TA
      end if
      if (a /= ZR) then
        call r_type(OP, 0, 0, TA, a, b)
        b = TA
      end if
      a = b
    end if
    if (short12(d) .and. short12(d + 12)) return
    if (a == TA) then                          ! the upper part in TC
      call u_type(LUI, TC, upper20(d))
      call r_type(OP, 0, 0, TA, TA, TC)
    else
      call u_type(LUI, TA, upper20(d))
      if (a /= ZR) call r_type(OP, 0, 0, TA, TA, a)
    end if
    a = TA
    off = lower12(d)
    if (off > 2035) then
      call i_type(OPI, 0, TA, TA, off)
      off = 0
    end if
  end subroutine locate

  subroutine load_at(t, sz, a, off)            ! 4 bytes, or 1 byte with zeros
    integer, intent(in) :: t, sz, a, off
    call i_type(LOAD, merge(4, 2, sz == 1), t, a, off)
  end subroutine load_at

  subroutine store_at(t, sz, a, off)
    integer, intent(in) :: t, sz, a, off
    call s_type(STORE, merge(0, 2, sz == 1), t, a, off)
  end subroutine store_at

  subroutine load_int(t, i, sz)                ! the lower 4 bytes if sz is 8
    integer, intent(in) :: t, sz
    type(ins_t), intent(in) :: i
    integer :: a, off
    call locate(i, a, off)
    call load_at(t, sz, a, off)
  end subroutine load_int

  subroutine load_pair(t, h, i)                ! 8 bytes
    integer, intent(in) :: t, h
    type(ins_t), intent(in) :: i
    integer :: a, off
    call locate(i, a, off)
    call load_at(h, 4, a, off + 4)
    call load_at(t, 4, a, off)
  end subroutine load_pair

  ! the register with the source (its lower 4 bytes): constant or memory (in t), or register as it is
  integer function source(i, sz, t) result(r)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz, t
    if (i%hasimm) then
      r = ZR
      if (i%imm == 0) return
      call load_const(t, merge(iand(low_of(i%imm), 255), low_of(i%imm), sz == 1))
      r = t
    else if (i%mem == 1) then
      call load_int(t, i, sz)
      r = t
    else
      r = RG(i%s)
    end if
  end function source

  subroutine pair_source(i, t, th, r, h)       ! all 8 bytes: registers r and h
    type(ins_t), intent(in) :: i
    integer, intent(in) :: t, th
    integer, intent(out) :: r, h
    if (i%hasimm) then
      r = source(i, 8, t)
      h = ZR
      if (i%imm < 0) then
        call i_type(OPI, 0, th, ZR, -1)
        h = th
      end if
    else if (i%mem == 1) then
      call load_pair(t, th, i)
      r = t
      h = th
    else
      r = RG(i%s)
      h = upper_of(i%s, th)
    end if
  end subroutine pair_source

  ! 1 or 4 bytes; 1 byte is extended with the sign
  integer function signed_source(i, sz, t) result(r)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz, t
    integer :: v, a, off
    if (sz /= 1) then
      r = source(i, sz, t)
      return
    end if
    r = t
    if (i%hasimm) then
      v = iand(low_of(i%imm) + 128, 255) - 128
      r = ZR
      if (v == 0) return
      call load_const(t, v)
      r = t
    else if (i%mem == 1) then
      call locate(i, a, off)
      call i_type(LOAD, 0, t, a, off)
    else
      call sext_byte(t, RG(i%s))
    end if
  end function signed_source

  ! ---------------------------------------------------------------- XMM registers: numbers 0 to 15
  pure integer function VR(n)
    integer, intent(in) :: n
    VR = n + 2
  end function VR

  pure integer function VH(n)                  ! the second word, or -1: in memory
    integer, intent(in) :: n
    VH = merge(n + 18, -1, n < 14)
  end function VH

  pure integer function second_at(n)
    integer, intent(in) :: n
    second_at = AT_SECOND + 4 * (n - 14)
  end function second_at

  subroutine get_word(t, n, j)                 ! word j (0 to 3) of XMM register n to a general register
    integer, intent(in) :: t, n, j
    if (j == 0) then
      call r_type(OPF, 0, 112, t, VR(n), 0)
    else if (j == 1 .and. VH(n) >= 0) then
      call r_type(OPF, 0, 112, t, VH(n), 0)
    else
      call i_type(LOAD, 2, t, GP, merge(second_at(n), AT_WIDE + 8 * n + 4 * (j - 2), j == 1))
    end if
  end subroutine get_word

  subroutine put_word(t, n, j)
    integer, intent(in) :: t, n, j
    if (j == 0) then
      call r_type(OPF, 0, 120, VR(n), t, 0)
    else if (j == 1 .and. VH(n) >= 0) then
      call r_type(OPF, 0, 120, VH(n), t, 0)
    else
      call s_type(STORE, 2, t, GP, merge(second_at(n), AT_WIDE + 8 * n + 4 * (j - 2), j == 1))
    end if
  end subroutine put_word

  subroutine get_real8(t, n)                   ! to the registers t and t+1
    integer, intent(in) :: t, n
    call get_word(t, n, 0)
    call get_word(t + 1, n, 1)
  end subroutine get_real8

  subroutine put_real8(n)                      ! from A0 and A1
    integer, intent(in) :: n
    call put_word(A0, n, 0)
    call put_word(A1, n, 1)
  end subroutine put_real8

  subroutine real8_source(i, t)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: t
    if (i%mem == 1) then
      call load_pair(t, t + 1, i)
    else
      call get_real8(t, i%s - 16)
    end if
  end subroutine real8_source

  integer function real4_source(i, t) result(r)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: t
    integer :: a, off
    if (i%mem == 1) then
      call locate(i, a, off)
      call i_type(LOADF, 2, t, a, off)
      r = t
    else
      r = VR(i%s - 16)
    end if
  end function real4_source

  subroutine vmov(d, s, always)
    integer, intent(in) :: d, s
    logical, intent(in), optional :: always
    if (d /= s .or. present(always)) call r_type(OPF, 0, 16, d, s, s)          ! fsgnj.s
  end subroutine vmov

  subroutine push_reg(r)
    integer, intent(in) :: r
    call i_type(OPI, 0, SP, SP, -8)
    call s_type(STORE, 2, r, SP, 0)
  end subroutine push_reg

  subroutine pop_reg(r)
    integer, intent(in) :: r
    call i_type(LOAD, 2, r, SP, 0)
    call i_type(OPI, 0, SP, SP, 8)
  end subroutine pop_reg

  ! ---------------------------------------------------------------- conditions
  logical function next_uses(k, b0)            ! only the next instruction needs the flags of instruction k
    integer, intent(in) :: k, b0
    next_uses = k < bl(b0)%last
    if (next_uses) next_uses = has(x(k+1)%use, 32) .and. .not. has(after(k+1), 32)
    if (next_uses) next_uses = x(k+1)%op == O_JCC .or. (x(k+1)%op == O_SETCC .and. x(k+1)%mem == 0) .or. &
                               (x(k+1)%op == O_CMOV .and. x(k+1)%mem == 0 .and. .not. x(k+1)%hasimm)
  end function next_uses

  ! The flags are those of a comparison of a with b. If only the next instruction needs them, it finds a and b in these
  ! registers, else they are copied to FA and FB
  subroutine keep(a, b, k, b0)
    integer, intent(in) :: a, b, k, b0
    cat = C_CMP
    mode = M_4
    fa_now = a
    fb_now = b
    if (next_uses(k, b0)) return
    if (b == FA) call trouble('internal error: keep', x(k)%at)
    call mov(FA, a)
    call mov(FB, b)
    fa_now = FA
    fb_now = FB
  end subroutine keep

  subroutine keep_pair(a, ah, b, bh, k, b0)    ! the same with 8 bytes
    integer, intent(in) :: a, ah, b, bh, k, b0
    cat = C_CMP
    mode = M_8
    fa_now = a
    fb_now = b
    fah_now = ah
    fbh_now = bh
    if (next_uses(k, b0)) return
    call mov(FA, a)
    call mov(FB, b)
    call mov(FAH, ah)
    call mov(FBH, bh)
    call flags_there()
  end subroutine keep_pair

  subroutine flags_there()
    fa_now = FA
    fb_now = FB
    fah_now = FAH
    fbh_now = FBH
  end subroutine flags_there

  subroutine less(t, unsigned, al, ah, bl, bh) ! t: is the pair a less than b?
    integer, intent(in) :: t, al, ah, bl, bh
    logical, intent(in) :: unsigned
    if (ah /= bh) then
      call r_type(OP, merge(3, 2, unsigned), 0, t, ah, bh)
      call w(b_type(BNE, ah, bh, 8))
    end if
    call r_type(OP, 3, 0, t, al, bl)
  end subroutine less

  ! the condition cc of x64 as a comparison of the registers a and b with a jump instruction f; uses A2 and A3
  subroutine condition(cc0, at, f, a, b)
    integer, intent(in) :: cc0, at
    integer, intent(out) :: f, a, b
    integer :: cc, c
    a = fa_now
    b = fb_now
    f = -1
    cc = cc0
    if (cat == C_CMP .and. mode == M_SIGN) then            ! the difference cannot be too large
      if (cc == 8 .or. cc == 9) cc = cc + 4
    else if (cat == C_CMP .and. mode == M_ZERO) then
      select case (cc)
      case (8, 9)
        cc = cc - 6
      case (12, 13)
        cc = cc - 10
      case (14, 15)
        cc = cc - 8
      end select
    end if
    select case (cat)
    case (C_CMP)
      if (mode == M_8) then
        call pairs()
        return
      end if
      select case (cc)
      case (2)
        f = BLTU
      case (3)
        f = BGEU
      case (4)
        f = BEQ
      case (5)
        f = BNE
      case (6)                                 ! b >= a
        f = BGEU
        a = fb_now
        b = fa_now
      case (7)
        f = BLTU
        a = fb_now
        b = fa_now
      case (8, 9)                              ! the sign of the difference
        if (b /= ZR) then
          call r_type(OP, 0, 32, A2, a, b)
          a = A2
          b = ZR
        end if
        f = merge(BLT, BGE, cc == 8)
      case (12)
        f = BLT
      case (13)
        f = BGE
      case (14)
        f = BGE
        a = fb_now
        b = fa_now
      case (15)
        f = BLT
        a = fb_now
        b = fa_now
      end select
    case (C_CARRY)
      b = ZR
      if (cc == 0 .or. cc == 2) f = BNE        ! or overflow
      if (cc == 1 .or. cc == 3) f = BEQ
    case (C_CODE)                              ! 1 less, 2 equal, 4 greater, 8 not comparable
      c = 0
      if (cc == 2 .or. cc == 3) c = 9
      if (cc == 4 .or. cc == 5) c = 10
      if (cc == 6) c = 11
      if (cc == 7) c = 4
      if (cc == 10 .or. cc == 11) c = 8
      if (c == 0) call trouble('unknown condition', at)
      call i_type(OPI, 7, A2, a, c)
      a = A2
      b = ZR
      f = merge(BEQ, BNE, any(cc == [3, 5, 11]))
    case (C_REAL)                              ! a, b: registers for real(4)
      select case (cc)
      case (6, 7)
        call compare(1, A2, b, a)              ! b < a
      case (2, 3)
        call compare(0, A2, b, a)
      case (4, 5)                              ! not comparable counts as equal
        call compare(1, A2, a, b)
        call compare(1, A3, b, a)
        call r_type(OP, 6, 0, A2, A2, A3)
      case (10, 11)
        call compare(2, A2, a, a)
        call compare(2, A3, b, b)
        call r_type(OP, 7, 0, A2, A2, A3)
      case default
        call trouble('unknown condition', at)
      end select
      a = A2
      b = ZR
      f = merge(BNE, BEQ, any(cc == [7, 3, 5, 11]))
    end select
    if (f < 0) call trouble('unknown condition', at)

  contains

    subroutine pairs()
      integer :: ah, bh
      ah = fah_now
      bh = fbh_now
      select case (cc)
      case (4, 5)
        if (b == ZR .and. bh == ZR) then
          call r_type(OP, 6, 0, A2, a, ah)
        else
          call r_type(OP, 4, 0, A2, a, b)
          call r_type(OP, 4, 0, A3, ah, bh)
          call r_type(OP, 6, 0, A2, A2, A3)
        end if
        f = merge(BEQ, BNE, cc == 4)
      case (8, 9)
        if (b == ZR .and. bh == ZR) then
          f = merge(BLT, BGE, cc == 8)
          a = ah
          b = ZR
          return
        end if
        call r_type(OP, 3, 0, A2, a, b)
        call r_type(OP, 0, 32, A3, ah, bh)
        call r_type(OP, 0, 32, A2, A3, A2)
        f = merge(BLT, BGE, cc == 8)
      case (12, 13)
        if (b == ZR .and. bh == ZR) then
          f = merge(BLT, BGE, cc == 12)
          a = ah
          b = ZR
          return
        end if
        call less(A2, .false., a, ah, b, bh)
        f = merge(BNE, BEQ, cc == 12)
      case (2, 3)
        call less(A2, .true., a, ah, b, bh)
        f = merge(BNE, BEQ, cc == 2)
      case (14, 15)
        call less(A2, .false., b, bh, a, ah)
        f = merge(BEQ, BNE, cc == 14)
      case (6, 7)
        call less(A2, .true., b, bh, a, ah)
        f = merge(BEQ, BNE, cc == 6)
      case default
        call trouble('unknown condition', at)
      end select
      a = A2
      b = ZR
    end subroutine pairs
  end subroutine condition

  subroutine compare(f, d, a, b)               ! real(4); f: 0 less or equal, 1 less, 2 equal
    integer, intent(in) :: f, d, a, b
    call r_type(OPF, f, 80, d, a, b)
  end subroutine compare

  subroutine set_bool(cc, at, d)               ! d: 0 or 1
    integer, intent(in) :: cc, at, d
    integer :: f, a, b
    call condition(cc, at, f, a, b)
    select case (f)
    case (BEQ, BNE)
      if (b /= ZR) then
        call r_type(OP, 4, 0, d, a, b)
        a = d
      end if
      if (f == BEQ) call i_type(OPI, 3, d, a, 1)
      if (f == BNE) call r_type(OP, 3, 0, d, ZR, a)
    case (BLT, BLTU)
      call r_type(OP, merge(2, 3, f == BLT), 0, d, a, b)
    case (BGE, BGEU)
      call r_type(OP, merge(2, 3, f == BGE), 0, d, a, b)
      call i_type(OPI, 4, d, d, 1)
    end select
  end subroutine set_bool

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

  ! ---------------------------------------------------------------- what is needed behind each instruction
  subroutine liveness(f)
    integer, intent(in) :: f
    integer :: k, m
    integer(i8) :: live, n, up
    integer :: round
    logical :: changed
    if (allocated(after)) then
      if (size(after) < nx) deallocate(after)
    end if
    if (.not. allocated(after)) allocate(after(2 * nx))
    if (allocated(high)) then
      if (size(high) < nx) deallocate(high)
    end if
    if (.not. allocated(high)) allocate(high(2 * nx))
    if (allocated(high_in)) then
      if (size(high_in) < nbl) deallocate(high_in, sx_in, zx_in)
    end if
    if (.not. allocated(high_in)) allocate(high_in(2 * nbl), sx_in(2 * nbl), zx_in(2 * nbl))
    do round = 1, 2                            ! again if there are other instructions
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
      if (round == 1) then
        if (.not. tidy()) exit
      end if
    end do
    if (has(bl(1)%livein, 32)) call trouble('flags from the caller', bl(1)%at)
    do k = 1, nbl
      live = bl(k)%liveout
      do m = bl(k)%last, bl(k)%first, -1
        after(m) = live
        live = ior(without(live, x(m)%def), x(m)%use)
      end do
    end do
    ! ---- upper halves of the general registers, second words of XMM registers
    high_in(1:nbl) = 0
    do
      changed = .false.
      do k = nbl, 1, -1
        up = 0
        if (bl(k)%s1 > 0) up = high_in(bl(k)%s1)
        if (bl(k)%s2 > 0) up = ior(up, high_in(bl(k)%s2))
        do m = bl(k)%last, bl(k)%first, -1
          high(m) = up
          up = ior(without(up, x(m)%def), uses_all(x(m), up, has(after(m), 32) .and. has(x(m)%def, 32)))
        end do
        if (up /= high_in(k)) changed = .true.
        high_in(k) = up
      end do
      if (.not. changed) exit
    end do
    ! ---- which registers are extended?
    sx_in(1:nbl) = 65535
    zx_in(1:nbl) = 65535
    sx_in(1) = 0
    zx_in(1) = POINTERS
    do
      changed = .false.
      do k = 1, nbl
        sx = sx_in(k)
        zx = zx_in(k)
        do m = bl(k)%first, bl(k)%last
          call extended(x(m))
        end do
        call pass(bl(k)%s1)
        call pass(bl(k)%s2)
      end do
      if (.not. changed) exit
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

    subroutine pass(s)
      integer, intent(in) :: s
      integer(i8) :: a, b
      if (s == 0) return
      a = iand(sx_in(s), sx)
      b = iand(zx_in(s), zx)
      if (a /= sx_in(s) .or. b /= zx_in(s)) changed = .true.
      sx_in(s) = a
      zx_in(s) = b
    end subroutine pass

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
        x(m)%def = ior(fu(g)%results, FLAGS)
        x(m)%aux = g
      case (O_RET)
        x(m)%use = ior(ior(fu(f)%results, OWN), bit(ESP))
      end select
    end subroutine effect
  end subroutine liveness

  pure integer function meaning(i)             ! of the flags that an instruction sets, at the end of a block
    type(ins_t), intent(in) :: i
    meaning = C_CMP + merge(16 * M_8, 0, i%sz == 8)
    if (i%op == O_UCOMI) meaning = C_CODE
  end function meaning

  ! what the code behind a jump to an address uses: into a loop everything; from there back to rt/par64.asm only rax
  pure integer(i8) function after_jump(i)
    type(ins_t), intent(in) :: i
    after_jump = bit(EAX)
    if (i%at >= parts_at .and. i%at < parts_to) after_jump = ALLREGS
  end function after_jump

  ! the registers whose upper halves an instruction uses; up: those that are needed behind it; flagged: its flags are needed
  integer(i8) function uses_all(i, up, flagged) result(u)
    type(ins_t), intent(in) :: i
    integer(i8), intent(in) :: up
    logical, intent(in) :: flagged
    integer(i8) :: d, s
    logical :: result
    u = 0
    d = bit(i%d)
    s = bit(i%s)
    result = flagged .or. i%mem == 2
    if (i%d >= 0) result = result .or. has(up, i%d)
    select case (i%op)
    case (O_CALL)
      u = fu(i%aux)%params
    case (O_CALLI)
      u = fu(1)%params
    case (O_JMPI)
      u = after_jump(i)
    case (O_RET)
      u = i%use
    case (O_PUSH)
      u = s
    case (O_CDQ, O_STOS, O_REPSTOS)
      if (i%sz == 8) u = bit(EAX)
    case (O_IDIV, O_DIV)
      if (i%sz == 8) u = ior(bit(EAX), s)
    case (O_JCXZ)
      if (i%sz == 8) u = bit(ECX)
    case (O_BSF, O_BSR, O_I2F)
      if (i%sz == 8) u = s
    case (O_R2X)
      if (i%sz == 8 .and. result) u = s
    case (O_MOV, O_ALU, O_INC, O_DEC, O_NEG, O_NOT, O_IMUL, O_CMOV)
      if (i%sz == 8 .and. (result .or. (i%op == O_ALU .and. i%aux == 7))) then
        u = ior(d, s)
        if (i%op == O_ALU .and. i%s == i%d .and. (i%aux == 3 .or. i%aux == 6)) u = 0
        if (i%op == O_MOV .or. (i%op == O_IMUL .and. i%hasimm)) u = s
      end if
    case (O_TEST)
      if (i%sz == 8) u = ior(d, s)
    case (O_SHIFT)
      if (i%sz == 8 .and. (result .or. i%aux /= 4)) u = d
    case (O_LEA)
      if (i%sz == 8 .and. result .and. .not. simple(i)) u = ior(bit(i%base), bit(i%idx))
    case (O_FMOV)
      if (i%sz /= K_F32 .and. result) u = s
    case (O_FARITH)
      if (i%sz == K_F64) u = ior(s, d)
      if (i%sz == K_F64 .and. i%aux == int(z'51')) u = s
    case (O_UCOMI, O_FCMP)
      if (i%sz == K_F64) u = ior(s, d)
    case (O_F2I, O_FCVT)
      if (i%aux == K_F64) u = s
    case (O_X2R)
      if (i%sz == 8) u = s
    case (O_MOVMSK)
      u = s
    case (O_FLOGIC)
      if (result) u = ior(s, d)
      if (i%s == i%d .and. i%aux == 3) u = 0
    end select
    if (i%mem == 2) u = without(u, d)
    u = without(u, POINTERS)
  end function uses_all

  logical function simple(i)                   ! lea: the result is an address on the stack or a constant
    type(ins_t), intent(in) :: i
    simple = i%idx < 0 .and. (i%base < 0 .or. i%base == ESP .or. i%base == EBP)
  end function simple

  ! sx and zx behind the instruction i. If a register that it changes is in one of them, subroutine one does not calculate
  ! its upper half
  subroutine extended(i)
    type(ins_t), intent(in) :: i
    integer(i8) :: s, z
    logical :: sg, ze                          ! the result is extended with the sign, with zeros
    logical :: s1, z1, s2, z2                  ! the same for the operands
    integer :: d, n
    if (iand(i%def, 65535_i8) == 0) return
    d = i%d
    sg = .false.
    ze = .false.
    s = without(sx, i%def)
    z = without(zx, i%def)
    s1 = .false.
    z1 = .false.
    s2 = .false.
    z2 = .false.
    if (d >= 0) s1 = has(sx, d)
    if (d >= 0) z1 = has(zx, d)
    if (i%hasimm) then
      s2 = .true.
      z2 = i%imm >= 0
    else if (i%mem == 0 .and. i%s >= 0) then
      s2 = has(sx, i%s)
      z2 = has(zx, i%s)
    end if
    n = -1
    if (i%hasimm) n = iand(low_of(i%imm), merge(63, 31, i%sz == 8))
    select case (i%op)
    case (O_MOVZX, O_SETCC, O_BSF, O_BSR, O_MOVMSK)
      ze = .true.
      sg = .true.
    case (O_MOVSXD)
      sg = .true.
      ze = i%mem == 0 .and. s2 .and. z2
    case (O_IDIV, O_DIV, O_CDQ)
      if (i%sz == 4) z = ior(z, iand(i%def, 65535_i8))
      if (i%sz == 8 .and. i%op == O_CDQ) s = ior(s, bit(EDX))
    case (O_MOVS, O_STOS, O_REPSTOS)
      z = ior(z, iand(i%def, 65535_i8))
      if (has(i%def, ECX)) s = ior(s, bit(ECX))
    case (O_SYSCALL)
      s = ior(s, bit(EAX))
    case (O_MOV, O_ALU, O_SHIFT, O_LEA, O_INC, O_DEC, O_NEG, O_NOT, O_IMUL, O_CMOV, O_F2I, O_X2R)
      if (i%sz == 1) then
        ze = .true.
        sg = .true.
      else if (i%sz == 4) then
        ze = .true.
        if (i%op == O_MOV .and. i%hasimm) sg = low_of(i%imm) >= 0
        if (i%op == O_MOV .and. i%mem == 0 .and. .not. i%hasimm) sg = s2 .and. z2
        if (i%op == O_ALU .and. i%aux == 4 .and. i%hasimm) sg = i%imm >= 0
        if (i%op == O_ALU .and. i%aux == 6 .and. i%s == d) sg = .true.
        if (i%op == O_SHIFT .and. i%aux == 5) sg = n > 0
      else
        select case (i%op)
        case (O_MOV)
          if (i%hasimm) then
            sg = i%imm >= -2147483648_i8 .and. i%imm <= 2147483647_i8
            ze = i%imm >= 0 .and. i%imm <= 4294967295_i8
          else if (i%mem == 0) then
            sg = s2
            ze = z2
          end if
        case (O_ALU)
          select case (i%aux)
          case (4)
            sg = s1 .and. s2
            ze = z1 .or. z2
            if (z1 .and. s1) sg = .true.
            if (z2 .and. s2) sg = .true.
          case (1, 6)
            sg = s1 .and. s2
            ze = z1 .and. z2
            if (i%s == d .and. i%aux == 6) sg = .true.
            if (i%s == d .and. i%aux == 6) ze = .true.
          case (3)
            sg = .true.
          end select
        case (O_SHIFT)
          if (i%aux == 5) then
            ze = z1 .or. n >= 32
            sg = n >= 33 .or. (z1 .and. n > 0) .or. (n == 0 .and. s1)
          else if (i%aux == 7) then
            ze = z1
            sg = s1 .or. n >= 32 .or. (z1 .and. n > 0)
          else if (n == 0) then
            ze = z1
            sg = s1
          end if
        case (O_LEA)
          if (simple(i)) ze = .true.
          if (i%base < 0 .and. i%idx < 0) sg = .true.
        case (O_NOT)
          sg = s1
        case (O_CMOV)
          sg = s1 .and. s2
          ze = z1 .and. z2
        end select
      end if
    end select
    if (d >= 0 .and. d < 16) then
      if (sg .and. has(i%def, d)) s = ior(s, bit(d))
      if (ze .and. has(i%def, d)) z = ior(z, bit(d))
    end if
    sx = without(s, POINTERS)
    zx = ior(z, POINTERS)
  end subroutine extended

  ! change or removal of the sign: 1 -x real(8), 2 -x real(4), 3 abs real(8), 4 abs real(4), else 0; see rt/rtx64.asm
  integer function sign_change(i) result(c)
    type(ins_t), intent(in) :: i
    c = 0
    if (i%mem /= 1 .or. i%base >= 0 .or. i%idx >= 0) return
    if (i%aux == 3 .and. i%disp - sign_shift == SIGN_AT) c = 1
    if (i%aux == 3 .and. i%disp - sign_shift == SIGN_AT + 32) c = 2
    if (i%aux == 0 .and. i%disp - sign_shift == SIGN_AT + 16) c = 3
    if (i%aux == 0 .and. i%disp - sign_shift == SIGN_AT + 48) c = 4
  end function sign_change

  ! ---------------------------------------------------------------- one instruction
  subroutine one(k, b)
    integer, intent(in) :: k, b
    type(ins_t) :: i
    logical :: flagged
    integer :: sz, r, d, want, a, off, f, p, q, h, hd
    integer(i8) :: live, sx0, zx0, known_then
    i = x(k)
    live = after(k)
    flagged = has(i%def, 32) .and. has(live, 32)
    ! --- results that nobody needs
    ! (sp must be below the frame in any case, for the pieces of rt/bare32.s and for interrupts)
    if (i%def /= 0 .and. iand(i%def, live) == 0 .and. i%mem /= 2 .and. .not. has(i%def, ESP)) then
      select case (i%op)
      case (O_CALL, O_CALLI, O_MOVS, O_STOS, O_REPSTOS, O_PUSH, O_SYSCALL, O_IDIV, O_DIV, O_LOCK)
      case default
        return
      end select
    end if
    sx0 = sx                                   ! what is known behind it
    zx0 = zx
    call extended(i)
    known_then = ior(sx, zx)
    sx = sx0
    zx = zx0
    sz = i%sz
    want = 0
    if (flagged) want = wanted(k, b)
    d = -1
    if (i%d >= 0 .and. i%d < 16) d = RG(i%d)
    hd = merge(RAXH, A1, i%d == EAX)           ! where the upper half of the result is made
    select case (i%op)
    case (O_NOP, O_LANDING, O_CENTRY)
    case (O_MOV)
      if (i%mem == 2 .and. sz == 8) then
        call pair_source(i, TB, A1, r, h)
        call locate(i, a, off)
        call store_at(r, 4, a, off)
        call store_at(h, 4, a, off + 4)
      else if (i%mem == 2) then
        if (i%hasimm) then
          r = source(i, sz, TB)
        else
          r = RG(i%s)
        end if
        call locate(i, a, off)
        call store_at(r, sz, a, off)
      else if (i%hasimm) then
        if (upper(i%d)) then
          call load_const(hd, low_of(shifta(i%imm, 32)))
          call store_upper(i%d, hd)
        end if
        call load_const(d, merge(iand(low_of(i%imm), 255), low_of(i%imm), sz == 1))
      else if (i%mem == 1) then
        if (upper(i%d)) then
          call load_pair(d, hd, i)
          call store_upper(i%d, hd)
        else
          call load_int(d, i, sz)
        end if
      else if (sz == 1) then
        call i_type(OPI, 7, d, RG(i%s), 255)
      else
        if (upper(i%d)) call store_upper(i%d, upper_of(i%s, hd))
        call mov(d, RG(i%s))
      end if
    case (O_MOVZX)
      if (i%mem == 1) call load_int(d, i, 1)
      if (i%mem == 0) call i_type(OPI, 7, d, RG(i%s), 255)
    case (O_MOVSXD)
      if (i%mem == 1) then
        call load_int(d, i, 4)
      else
        call mov(d, RG(i%s))
      end if
    case (O_LEA)
      if (upper(i%d)) then
        call long_lea()
      else
        call lea(i, d)
      end if
    case (O_ALU)
      if (sz == 8) then
        call alu8()
      else
        call alu()
      end if
    case (O_TEST)
      call test()
    case (O_INC, O_DEC, O_NEG, O_NOT)
      if (sz == 8) then
        call unary8()
      else
        call unary()
      end if
    case (O_IMUL)
      if (flagged) call trouble('unknown condition', i%at)
      call multiply()
    case (O_SHIFT)
      if (sz == 8) then
        call shift8()
      else
        call shift()
      end if
    case (O_CDQ)
      if (sz == 8 .and. .not. has(sx, EAX)) then
        call shift_const(7, RG(EDX), upper_of(EAX, A1), 31)
      else
        call shift_const(7, RG(EDX), RG(EAX), 31)
      end if
    case (O_IDIV, O_DIV)
      call divide()
    case (O_PUSH)
      if (i%s == ESP) then
        call mov(TB, SP)
        r = TB
        h = ZR
      else
        call pair_source(i, TB, A1, r, h)
      end if
      call push_reg(r)
      call s_type(STORE, 2, h, SP, 4)
    case (O_POP)
      if (upper(i%d)) then
        call i_type(LOAD, 2, hd, SP, 4)
        call store_upper(i%d, hd)
      end if
      call pop_reg(d)
    case (O_LEAVE)
      call i_type(OPI, 0, SP, RG(EBP), 8)
      call i_type(LOAD, 2, RG(EBP), SP, -8)
    case (O_CALL)
      call settle(fu(i%aux)%params)
      call call_function(i%aux)
    case (O_CALLI)
      call settle(fu(1)%params)
      r = source(i, 8, TA)
      call i_type(JALR, 0, RA, r, 0)
    case (O_JMPI)
      call settle(after_jump(i))
      r = source(i, 8, TA)
      call i_type(JALR, 0, ZR, r, 0)
    case (O_LOCK)                              ! only exchange and add with 4 bytes: amoadd, in the order of all processors
      if (i%aux /= 2 .or. sz /= 4 .or. i%mem == 0 .or. flagged) call trouble('unknown instruction', i%at)
      call locate(i, a, off)
      if (off /= 0) then
        call i_type(OPI, 0, TA, a, off)
        a = TA
      end if
      call r_type(AMO, 2, 3, TB, a, RG(i%s))
      call mov(RG(i%s), TB)
      if (upper(i%s)) call store_upper(i%s, ZR)
      barrier = nob
    case (O_MOVS)
      call count_bytes()
      call helper(H_MOVE)
      if (has(live, ECX)) call mov(RG(ECX), ZR)
    case (O_STOS)
      call store_at(RG(EAX), merge(1, 4, sz == 1), RG(EDI), 0)
      if (sz == 8) call store_at(upper_of(EAX, A1), 4, RG(EDI), 4)
      call i_type(OPI, 0, RG(EDI), RG(EDI), sz)
    case (O_REPSTOS)
      if (sz == 8) then                        ! TC, A0: 8 bytes with the pattern
        call mov(A0, upper_of(EAX, A0))
        call mov(TC, RG(EAX))
      else if (sz == 4) then
        call mov(TC, RG(EAX))
        call mov(A0, TC)
      else
        call i_type(OPI, 7, TC, RG(EAX), 255)
        do p = 3, 4
          call shift_const(4, A0, TC, ishft(1, p))
          call r_type(OP, 6, 0, TC, TC, A0)
        end do
        call mov(A0, TC)
      end if
      call count_bytes()
      call helper(H_FILL)
      if (has(live, ECX)) call mov(RG(ECX), ZR)
    case (O_SYSCALL)
      call mov(A0, RG(EAX))
      call mov(A1, RG(EDI))
      call mov(A2, RG(ESI))
      call mov(A3, RG(EDX))
      call helper(H_SYSTEM)
      call mov(RG(EAX), A0)
    case (O_CMOV)
      if (sz /= 8 .and. sz /= 4) call trouble('unknown instruction', i%at)
      if (upper(i%d)) then
        call settle(bit(i%d))
        call pair_source(i, TB, A4, r, h)
      else
        r = source(i, sz, TB)
      end if
      call condition(i%aux, i%at, f, a, p)
      q = nob + 1
      call w(0)
      call mov(d, r)
      if (upper(i%d)) call store_upper(i%d, h)
      ob(q) = b_type(ieor(f, 1), a, p, 4 * (nob - q + 1))
      barrier = nob
    case (O_SETCC)
      if (i%mem /= 0) d = TB
      call set_bool(i%aux, i%at, d)
      if (i%mem /= 0) then
        call locate(i, a, off)
        call store_at(d, 1, a, off)
      end if
    case (O_BSF, O_BSR)
      if (flagged) call trouble('unknown condition', i%at)
      if (sz == 8) then
        call pair_source(i, A0, A1, r, h)
      else
        r = source(i, sz, A0)
        h = ZR
      end if
      call mov(A0, r)
      call mov(A1, h)
      call helper(merge(H_LOWEST, H_HIGHEST, i%op == O_BSF))
      call mov(d, A0)
    case default
      call real_one(k, b, flagged)
    end select

  contains

    logical function upper(r)                  ! must the upper half of this register be stored?
      integer, intent(in) :: r
      upper = .false.
      if (sz == 8 .or. i%op == O_POP) upper = has(high(k), r) .and. .not. has(known_then, r)
    end function upper

    subroutine count_bytes()                   ! of a repeated instruction, to TB
      if (sz > 1) then
        call shift_const(4, TB, RG(ECX), merge(3, 2, sz == 8))
      else
        call mov(TB, RG(ECX))
      end if
    end subroutine count_bytes

    ! ---- 1 and 4 bytes: a register with 1 byte has zeros in the others
    subroutine result_flags(r)                 ! the comparison of the result in r with 0
      integer, intent(in) :: r
      if (sz == 1) then
        call sext_byte(TB, r)
        call keep(TB, ZR, k, b)
      else
        call keep(r, ZR, k, b)
      end if
    end subroutine result_flags

    subroutine unary()
      r = d
      if (i%mem == 2) then
        call locate(i, a, off)
        call load_at(TB, sz, a, off)
        r = TB
      end if
      p = 0
      if (i%op == O_NEG .and. flagged .and. iand(want, not(816)) /= 0) then
        if (i%mem == 2 .or. sz == 1) call trouble('unknown condition', i%at)
        p = 1
        call mov(FB, d)                        ! 0 - the old value
        call mov(FA, ZR)
      end if
      if (i%op == O_NOT) then
        call i_type(OPI, 4, r, r, -1)
      else if (i%op == O_NEG) then
        call r_type(OP, 0, 32, r, ZR, r)
      else
        call i_type(OPI, 0, r, r, merge(1, -1, i%op == O_INC))
      end if
      if (i%mem == 2) then
        call store_at(TB, sz, a, off)
      else if (sz == 1) then
        call i_type(OPI, 7, r, r, 255)
      end if
      if (p == 1) then
        cat = C_CMP
        mode = M_4
        call flags_there()
      else if (flagged) then
        call result_flags(r)
      end if
    end subroutine unary

    subroutine alu()
      integer, parameter :: F3(0:6) = [0, 6, 0, 0, 7, 0, 4]
      integer :: r, s, p, q, v, over
      logical :: same, before
      same = i%mem == 0 .and. i%s == i%d .and. i%s >= 0
      if (i%aux == 2 .or. (i%aux == 3 .and. .not. same)) call trouble('unknown instruction', i%at)
      if (i%aux == 3) then                     ! sbb r,r: -1 or 0
        if (flagged) call trouble('unknown condition', i%at)
        call set_bool(2, i%at, d)
        call r_type(OP, 0, 32, d, ZR, d)
        return
      end if
      if (i%aux == 6 .and. same) then
        call mov(d, ZR)
        if (flagged) call keep(ZR, ZR, k, b)
        return
      end if
      if (i%aux == 7) then
        if (i%mem == 2) then
          call locate(i, a, off)
          call i_type(LOAD, merge(0, 2, sz == 1), TB, a, off)
          p = TB
        else
          p = d
          if (sz == 1) call sext_byte(TB, d)
          if (sz == 1) p = TB
        end if
        q = signed_source(i, sz, TC)
        call keep(p, q, k, b)
        return
      end if
      if (i%aux == 1 .and. same) then          ! or r,r: only the flags
        if (flagged) call result_flags(d)
        return
      end if
      before = flagged .and. i%aux == 5 .and. iand(want, not(816)) /= 0        ! not only 4, 5, 8, 9
      r = d
      if (i%mem == 2) then
        if (before) call trouble('unknown condition', i%at)
        call locate(i, a, off)
        call load_at(TB, sz, a, off)
        r = TB
      end if
      over = 0
      if (flagged .and. i%aux == 0 .and. iand(want, not(816)) /= 0) then
        if (i%mem == 2) call trouble('unknown condition', i%at)
        if (iand(want, not(3)) == 0) over = 1  ! overflow
        if (iand(want, not(12)) == 0) over = 2 ! carry
      end if
      if ((before .or. over > 0) .and. sz == 1) call trouble('unknown condition', i%at)
      if (before .or. over > 0) then
        call mov(FA, d)
        call mov(FB, signed_source(i, sz, FB))
      else if (flagged .and. (i%aux == 0 .or. i%aux == 5) .and. iand(want, not(816)) /= 0) then
        call trouble('unknown condition', i%at)
      end if
      v = 0
      if (i%hasimm) v = low_of(i%imm)
      if (i%hasimm .and. (i%aux == 0 .or. i%aux == 5)) then
        if (i%aux == 5) v = ineg(v)
        call add_const(r, r, v)
      else if (i%hasimm .and. short12(v)) then
        call i_type(OPI, F3(i%aux), r, r, v)
      else
        s = TC
        if (i%hasimm) then
          call load_const(TC, v)
        else if (i%mem == 1) then
          call load_int(TC, i, sz)
        else
          s = RG(i%s)
        end if
        call r_type(OP, F3(i%aux), merge(32, 0, i%aux == 5), r, r, s)
      end if
      if (i%mem == 2) then
        call store_at(TB, sz, a, off)
      else if (sz == 1) then
        call i_type(OPI, 7, r, r, 255)
      end if
      if (over > 0) then
        if (iand(bl(b)%liveout, FLAGS) /= 0) call trouble('unknown condition', i%at)
        if (over == 1) then                    ! the result has another sign than both numbers
          call r_type(OP, 4, 0, FB, FB, r)
          call r_type(OP, 4, 0, FA, FA, r)
          call r_type(OP, 7, 0, FA, FA, FB)
          call r_type(OP, 2, 0, FA, FA, ZR)
        else
          call r_type(OP, 3, 0, FA, r, FA)
        end if
        cat = C_CARRY
        fa_now = FA
      else if (before) then
        cat = C_CMP
        mode = M_4
        call flags_there()
      else if (flagged) then
        call result_flags(r)
      end if
    end subroutine alu

    subroutine shift()
      integer :: r
      logical :: carry
      if (sz == 1) call trouble('unknown instruction', i%at)
      r = d
      if (i%mem == 2) then
        call locate(i, a, off)
        call load_at(TB, sz, a, off)
        r = TB
      end if
      carry = flagged .and. iand(want, 12) /= 0
      if (carry) then                          ! the last bit that is lost
        if (iand(want, not(12)) /= 0 .or. i%aux /= 5 .or. .not. i%hasimm) call trouble('unknown condition', i%at)
        if (i%imm == 0) call trouble('unknown condition', i%at)
        call shift_const(5, FA, r, int(i%imm) - 1)
        call i_type(OPI, 7, FA, FA, 1)
      end if
      if (i%hasimm) then
        call shift_const(i%aux, r, r, int(i%imm))
      else
        call r_type(OP, merge(1, 5, i%aux == 4), merge(32, 0, i%aux == 7), r, r, RG(i%s))
      end if
      if (i%mem == 2) call store_at(TB, sz, a, off)
      if (carry) then
        cat = C_CARRY
        fa_now = FA
        if (iand(bl(b)%liveout, FLAGS) /= 0) call trouble('unknown condition', i%at)
      else if (flagged) then
        call result_flags(r)
      end if
    end subroutine shift

    subroutine test()
      integer :: r, s, rh, sh, v
      if (sz == 8) then
        if (i%mem == 2) then
          call load_pair(TB, A0, i)
          r = TB
          rh = A0
        else
          r = d
          if (i%s == i%d .and. next_uses(k, b) .and. known(i%d)) then          ! only the lower half
            call keep(r, ZR, k, b)
            mode = merge(M_ZERO, M_SIGN, has(zx, i%d))
            return
          end if
          rh = upper_of(i%d, A0)
          if (i%s == i%d .and. .not. i%hasimm) then
            call keep_pair(r, rh, ZR, ZR, k, b)
            return
          end if
        end if
        if (i%hasimm) then
          s = source(i, 8, TC)
          sh = rh
          if (i%imm >= 0) sh = ZR
        else
          s = RG(i%s)
          sh = upper_of(i%s, A1)
        end if
        call r_type(OP, 7, 0, TB, r, s)
        if (sh /= ZR) then
          call r_type(OP, 7, 0, A0, rh, sh)
          sh = A0
        end if
        call keep_pair(TB, sh, ZR, ZR, k, b)
        return
      end if
      r = d
      if (i%mem == 2) then
        call load_int(TB, i, sz)
        r = TB
      else if (.not. i%hasimm .and. i%s == i%d) then
        call result_flags(r)
        return
      end if
      if (i%hasimm) then
        v = low_of(i%imm)
        if (sz == 1) v = iand(v, 255)
        if (short12(v)) then
          call i_type(OPI, 7, TB, r, v)
        else
          call load_const(TC, v)
          call r_type(OP, 7, 0, TB, r, TC)
        end if
      else
        call r_type(OP, 7, 0, TB, r, RG(i%s))
      end if
      call result_flags(TB)
    end subroutine test

    ! ---- 8 bytes
    subroutine alu8()
      integer, parameter :: F3(0:6) = [0, 6, 0, 0, 7, 0, 4]
      integer :: r, rh, s, sh, over, dh, v
      logical :: same, before, need
      logical :: s1, s2, z1, z2
      same = i%mem == 0 .and. i%s == i%d .and. i%s >= 0
      if (i%aux == 2 .or. (i%aux == 3 .and. .not. same)) call trouble('unknown instruction', i%at)
      if (i%aux == 3) then                     ! sbb r,r: -1 or 0
        if (flagged) call trouble('unknown condition', i%at)
        call set_bool(2, i%at, d)
        call r_type(OP, 0, 32, d, ZR, d)
        return
      end if
      if (i%aux == 6 .and. same) then
        call mov(d, ZR)
        if (flagged) call keep_pair(ZR, ZR, ZR, ZR, k, b)
        return
      end if
      if (i%aux == 7) then
        if (next_uses(k, b) .and. i%mem == 0) then
          s1 = has(sx, i%d)
          z1 = has(zx, i%d)
          if (i%hasimm) then
            s2 = .true.
            z2 = i%imm >= 0
          else
            s2 = has(sx, i%s)
            z2 = has(zx, i%s)
          end if
          if ((s1 .and. s2) .or. (z1 .and. z2)) then
            call keep(d, source(i, 8, TC), k, b)
            mode = merge(M_SIGN, M_ZERO, s1 .and. s2)
            return
          end if
        end if
        if (i%mem == 2) then
          call load_pair(TB, A0, i)
          r = TB
          rh = A0
        else
          r = d
          rh = upper_of(i%d, A0)
        end if
        if (i%mem == 2 .and. .not. i%hasimm) then
          s = RG(i%s)
          sh = upper_of(i%s, A1)
        else
          call pair_source(i, TC, A1, s, sh)
        end if
        call keep_pair(r, rh, s, sh, k, b)
        return
      end if
      if (i%aux == 1 .and. same) then          ! or r,r: only the flags
        if (flagged .and. known(i%d) .and. next_uses(k, b)) then
          call keep(d, ZR, k, b)
          mode = merge(M_ZERO, M_SIGN, has(zx, i%d))
        else if (flagged) then
          call keep_pair(d, upper_of(i%d, A0), ZR, ZR, k, b)
        end if
        return
      end if
      before = flagged .and. i%aux == 5 .and. iand(want, not(816)) /= 0        ! not only 4, 5, 8, 9
      over = 0
      if (flagged .and. i%aux == 0 .and. iand(want, not(816)) /= 0) then
        if (iand(want, not(3)) == 0) over = 1  ! overflow
        if (iand(want, not(12)) == 0) over = 2 ! carry
        if (over == 0) call trouble('unknown condition', i%at)
      end if
      if ((before .or. over > 0) .and. i%mem == 2) call trouble('unknown condition', i%at)
      need = flagged .or. i%mem == 2
      if (.not. need) need = upper(i%d)
      if (.not. need) then                     ! only the lower half
        call lower()
        return
      end if
      ! --- the upper halves first, because they may depend on the lower ones
      if (i%mem == 2) then
        call locate(i, a, off)
        call load_at(TB, 4, a, off)
        call load_at(A1, 4, a, off + 4)
        r = TB
        rh = A1
        dh = A1
        if (i%hasimm) then
          s = ZR
          if (i%imm /= 0) then
            s = TC
            call load_const(TC, low_of(i%imm))
          end if
          sh = ZR
          if (i%imm < 0) then
            call i_type(OPI, 0, A2, ZR, -1)
            sh = A2
          end if
        else
          s = RG(i%s)
          sh = upper_of(i%s, A2)
        end if
      else
        r = d
        rh = upper_of(i%d, A3)
        dh = hd
        if (same) then
          s = r
          sh = rh
        else
          call pair_source(i, TC, A2, s, sh)
        end if
      end if
      if (before .or. over > 0) then
        call mov(FA, r)
        call mov(FB, s)
        call mov(FAH, rh)
        call mov(FBH, sh)
      end if
      v = 0
      if (i%hasimm) v = low_of(i%imm)
      select case (i%aux)
      case (0)
        if (same) then
          call shift_const(5, A4, r, 31)
          call r_type(OP, 0, 0, r, r, r)
        else
          call r_type(OP, 0, 0, r, r, s)
          call r_type(OP, 3, 0, A4, r, s)
        end if
        call r_type(OP, 0, 0, dh, rh, sh)
        call r_type(OP, 0, 0, dh, dh, A4)
      case (5)
        call r_type(OP, 3, 0, A4, r, s)
        call r_type(OP, 0, 32, r, r, s)
        call r_type(OP, 0, 32, dh, rh, sh)
        call r_type(OP, 0, 32, dh, dh, A4)
      case default
        call r_type(OP, F3(i%aux), 0, r, r, s)
        call r_type(OP, F3(i%aux), 0, dh, rh, sh)
      end select
      if (i%mem == 2) then
        call store_at(TB, 4, a, off)
        call store_at(A1, 4, a, off + 4)
      else if (upper(i%d)) then
        call store_upper(i%d, dh)
      end if
      if (over > 0) then
        if (iand(bl(b)%liveout, FLAGS) /= 0) call trouble('unknown condition', i%at)
        if (over == 1) then                    ! the result has another sign than both numbers
          call r_type(OP, 4, 0, FAH, FAH, dh)
          call r_type(OP, 4, 0, FBH, FBH, dh)
          call r_type(OP, 7, 0, FA, FAH, FBH)
          call r_type(OP, 2, 0, FA, FA, ZR)
        else
          call less(A2, .true., r, dh, FA, FAH)
          call mov(FA, A2)
        end if
        cat = C_CARRY
        fa_now = FA
      else if (before) then
        cat = C_CMP
        mode = M_8
        call flags_there()
      else if (flagged) then
        call keep_pair(r, dh, ZR, ZR, k, b)
      end if
    end subroutine alu8

    subroutine lower()                         ! 8 bytes in a register whose upper half nobody needs
      integer, parameter :: F3(0:6) = [0, 6, 0, 0, 7, 0, 4]
      integer :: v, s
      v = 0
      if (i%hasimm) v = low_of(i%imm)
      if (i%hasimm .and. (i%aux == 0 .or. i%aux == 5)) then
        if (i%aux == 5) v = ineg(v)
        call add_const(d, d, v)
      else if (i%hasimm .and. short12(v)) then
        call i_type(OPI, F3(i%aux), d, d, v)
      else
        s = source(i, 8, TC)
        call r_type(OP, F3(i%aux), merge(32, 0, i%aux == 5), d, d, s)
      end if
    end subroutine lower

    subroutine unary8()
      integer :: r, rh, dh
      logical :: need, before
      before = i%op == O_NEG .and. flagged .and. iand(want, not(816)) /= 0
      need = flagged .or. i%mem == 2
      if (.not. need) need = upper(i%d)
      if (i%mem == 2) then
        if (before) call trouble('unknown condition', i%at)
        call locate(i, a, off)
        call load_at(TB, 4, a, off)
        call load_at(A1, 4, a, off + 4)
        r = TB
        rh = A1
        dh = A1
      else
        r = d
        rh = ZR
        if (need) rh = upper_of(i%d, A3)
        dh = hd
      end if
      if (before) then                         ! 0 - the old value
        call mov(FB, r)
        call mov(FBH, rh)
        call mov(FA, ZR)
        call mov(FAH, ZR)
      end if
      select case (i%op)
      case (O_NOT)
        call i_type(OPI, 4, r, r, -1)
        if (need) call i_type(OPI, 4, dh, rh, -1)
      case (O_NEG)
        if (need) call r_type(OP, 3, 0, A4, ZR, r)
        call r_type(OP, 0, 32, r, ZR, r)
        if (need) then
          call r_type(OP, 0, 0, dh, rh, A4)
          call r_type(OP, 0, 32, dh, ZR, dh)
        end if
      case (O_INC)
        call i_type(OPI, 0, r, r, 1)
        if (need) then
          call i_type(OPI, 3, A4, r, 1)        ! is it 0 now?
          call r_type(OP, 0, 0, dh, rh, A4)
        end if
      case (O_DEC)
        if (need) then
          call i_type(OPI, 3, A4, r, 1)
          call r_type(OP, 0, 32, dh, rh, A4)
        end if
        call i_type(OPI, 0, r, r, -1)
      end select
      if (i%mem == 2) then
        call store_at(TB, 4, a, off)
        call store_at(A1, 4, a, off + 4)
      else if (upper(i%d)) then
        call store_upper(i%d, dh)
      end if
      if (before) then
        cat = C_CMP
        mode = M_8
        call flags_there()
      else if (flagged) then
        call keep_pair(r, dh, ZR, ZR, k, b)
      end if
    end subroutine unary8

    subroutine shift8()
      integer :: r, rh, dh, n
      logical :: carry
      r = d
      dh = hd
      n = 0
      if (i%hasimm) n = iand(int(i%imm), 63)
      if (.not. i%hasimm) then
        if (i%mem == 2 .or. flagged) call trouble('unknown instruction', i%at)
        if (i%aux == 4 .and. .not. upper(i%d)) then        ! only the lower half, 0 if the count is 32 or more
          call i_type(OPI, 7, A0, RG(i%s), 32)
          call r_type(OP, 1, 0, d, d, RG(i%s))
          call i_type(OPI, 3, A0, A0, 1)
          call r_type(OP, 0, 32, A0, ZR, A0)
          call r_type(OP, 7, 0, d, d, A0)
          return
        end if
        rh = upper_of(i%d, A1)
        call mov(A0, d)
        call mov(A1, rh)
        call mov(A2, RG(i%s))
        call helper(merge(H_SHL, merge(H_SHR, H_SAR, i%aux == 5), i%aux == 4))
        call mov(d, A0)
        if (upper(i%d)) call store_upper(i%d, A1)
        return
      end if
      if (i%mem == 2) then
        call locate(i, a, off)
        call load_at(TB, 4, a, off)
        call load_at(A1, 4, a, off + 4)
        r = TB
        rh = A1
        dh = A1
      else
        rh = ZR
        if (i%aux /= 4 .or. flagged .or. upper(i%d)) rh = upper_of(i%d, A3)
      end if
      carry = flagged .and. iand(want, 12) /= 0
      if (carry) then                          ! the last bit that is lost
        if (iand(want, not(12)) /= 0 .or. i%aux /= 5 .or. n == 0) call trouble('unknown condition', i%at)
        call shift_const(5, FA, merge(r, rh, n <= 32), n - 1)
        call i_type(OPI, 7, FA, FA, 1)
        if (iand(bl(b)%liveout, FLAGS) /= 0) call trouble('unknown condition', i%at)
      end if
      if (n == 0) then
        if (flagged) call mov(dh, rh)
      else if (i%aux == 4) then
        if (n < 32) then
          if (flagged .or. i%mem == 2 .or. upper(i%d)) then
            call shift_const(5, A4, r, 32 - n)
            call shift_const(4, dh, rh, n)
            call r_type(OP, 6, 0, dh, dh, A4)
          end if
          call shift_const(4, r, r, n)
        else
          if (flagged .or. i%mem == 2 .or. upper(i%d)) then
            if (n == 32) call mov(dh, r)
            if (n > 32) call shift_const(4, dh, r, n - 32)
          end if
          call mov(r, ZR)
        end if
      else if (n < 32) then
        call shift_const(5, r, r, n)
        if (rh /= ZR) then
          call shift_const(4, A4, rh, 32 - n)
          call r_type(OP, 6, 0, r, r, A4)
        end if
        if (flagged .or. i%mem == 2 .or. upper(i%d)) call shift_const(i%aux, dh, rh, n)
      else
        if (n == 32) call mov(r, rh)
        if (n > 32) call shift_const(i%aux, r, rh, n - 32)
        if (flagged .or. i%mem == 2 .or. upper(i%d)) then
          if (i%aux == 5) call mov(dh, ZR)
          if (i%aux == 7) call shift_const(7, dh, rh, 31)
        end if
      end if
      if (i%mem == 2) then
        call store_at(TB, 4, a, off)
        call store_at(A1, 4, a, off + 4)
      else if (upper(i%d) .and. (n > 0 .or. dh /= rh)) then
        if (n > 0) call store_upper(i%d, dh)
      end if
      if (carry) then
        cat = C_CARRY
        fa_now = FA
      else if (flagged) then
        call keep_pair(r, dh, ZR, ZR, k, b)
      end if
    end subroutine shift8

    subroutine multiply()
      integer :: r, rh, n, nh
      logical :: s1, z1, s2, z2
      r = d
      n = i%d
      if (i%hasimm .and. i%mem == 0) n = i%s
      if (i%hasimm .and. i%mem == 0) r = RG(i%s)
      if (i%hasimm .and. i%mem == 1) then
        if (upper(i%d)) then
          call load_pair(TB, A0, i)
        else
          call load_int(TB, i, 4)
        end if
        r = TB
        rh = A0
      end if
      if (.not. upper(i%d)) then
        if (i%hasimm) then
          call load_const(TC, low_of(i%imm))
          call r_type(OP, 0, 1, d, r, TC)
        else
          call r_type(OP, 0, 1, d, r, source(i, 4, TC))
        end if
        return
      end if
      s1 = .false.
      z1 = .false.
      if (r /= TB) then
        s1 = has(sx, n)
        z1 = has(zx, n)
      end if
      if (i%hasimm) then
        call load_const(TC, low_of(i%imm))
        q = TC
        s2 = .true.
        z2 = i%imm >= 0
      else if (i%mem == 1) then
        call load_pair(TC, A1, i)
        q = TC
        s2 = .false.
        z2 = .false.
      else
        q = RG(i%s)
        s2 = has(sx, i%s)
        z2 = has(zx, i%s)
      end if
      if ((s1 .and. s2) .or. (z1 .and. z2)) then
        call r_type(OP, merge(1, 3, s1 .and. s2), 1, A2, r, q)
      else
        if (r /= TB) rh = upper_of(n, A0)
        nh = A1
        if (i%hasimm) then
          nh = ZR
          if (.not. z2) call i_type(OPI, 0, A1, ZR, -1)
          if (.not. z2) nh = A1
        else if (i%mem == 0) then
          nh = upper_of(i%s, A1)
        end if
        call r_type(OP, 3, 1, A2, r, q)        ! mulhu
        if (rh /= ZR) then
          call r_type(OP, 0, 1, A3, rh, q)
          call r_type(OP, 0, 0, A2, A2, A3)
        end if
        if (nh /= ZR) then
          call r_type(OP, 0, 1, A3, r, nh)
          call r_type(OP, 0, 0, A2, A2, A3)
        end if
      end if
      call r_type(OP, 0, 1, d, r, q)
      call store_upper(i%d, A2)
    end subroutine multiply

    subroutine divide()
      integer :: r, h
      if (ntrap == size(trap_jumps)) call trouble('too many divisions', i%at)
      ntrap = ntrap + 1                        ! jump to ebreak: divide error
      if (sz == 8) then
        call pair_source(i, A2, A3, r, h)
        if (r /= A2) call mov(A2, r)
        if (h /= A3) call mov(A3, h)
        call r_type(OP, 6, 0, TB, A2, A3)
        r = TB
      else
        r = source(i, 4, A2)
      end if
      call w(b_type(BNE, r, ZR, 8))
      call w(0)
      trap_jumps(ntrap) = nob
      if (sz == 4 .and. i%op == O_IDIV) then
        call r_type(OP, 4, 1, TB, RG(EAX), r)
        if (has(live, EDX)) call r_type(OP, 6, 1, RG(EDX), RG(EAX), r)
        call mov(RG(EAX), TB)
        return
      end if
      if (sz == 4) then
        call mov(A2, r)
        call mov(A3, ZR)
        call mov(A1, RG(EDX))                  ! the upper half of the dividend
      else
        h = upper_of(EAX, A1)
        call mov(A1, h)
      end if
      call mov(A0, RG(EAX))
      call i_type(OPI, 0, A4, GP, AT_REST)
      call helper(merge(H_LDIV, H_LUDIV, i%op == O_IDIV))
      call mov(RG(EAX), A0)
      if (upper(EAX)) call store_upper(EAX, A1)
      if (has(live, EDX)) call i_type(LOAD, 2, RG(EDX), GP, AT_REST)
      if (upper(EDX)) then
        call i_type(LOAD, 2, A0, GP, AT_REST + 4)
        call store_upper(EDX, A0)
      end if
    end subroutine divide

    subroutine long_lea()                      ! with the upper half
      integer :: p, h, c
      p = ZR
      h = ZR
      if (i%idx >= 0) then
        p = RG(i%idx)
        h = upper_of(i%idx, A1)
        if (i%sc > 0) then
          call shift_const(5, A4, p, 32 - i%sc)
          call shift_const(4, A1, h, i%sc)
          call r_type(OP, 6, 0, A1, A1, A4)
          call shift_const(4, A0, p, i%sc)
          p = A0
          h = A1
        end if
      end if
      if (i%base >= 0) then
        c = upper_of(i%base, A2)
        if (p == ZR) then
          p = RG(i%base)
          h = c
        else
          call r_type(OP, 0, 0, A1, h, c)
          call r_type(OP, 0, 0, A0, p, RG(i%base))
          call r_type(OP, 3, 0, A4, A0, RG(i%base))
          call r_type(OP, 0, 0, A1, A1, A4)
          p = A0
          h = A1
        end if
      end if
      if (i%disp /= 0) then
        call load_const(TC, i%disp)
        if (p == TC) call trouble('internal error: lea', i%at)
        call r_type(OP, 0, 0, A0, p, TC)
        call r_type(OP, 3, 0, A4, A0, TC)
        call r_type(OP, 0, 0, A1, h, A4)
        if (i%disp < 0) call i_type(OPI, 0, A1, A1, -1)
        p = A0
        h = A1
      end if
      call store_upper(i%d, h)
      call mov(d, p)
    end subroutine long_lea
  end subroutine one

  pure integer function ineg(v)                ! -v without overflow
    integer, intent(in) :: v
    ineg = v
    if (v /= -huge(v) - 1) ineg = -v
  end function ineg

  subroutine lea(i, d)                         ! the lower half
    type(ins_t), intent(in) :: i
    integer, intent(in) :: d
    integer :: a
    if (i%base < 0 .and. i%idx < 0) then
      if (in_text(i%disp)) then
        call load_const(d, slot_of(i%disp))
      else
        call load_const(d, i%disp)
      end if
      return
    end if
    if (i%idx < 0) then
      call add_const(d, RG(i%base), i%disp)
      return
    end if
    a = RG(i%idx)
    if (i%sc > 0) then
      call shift_const(4, TA, a, i%sc)
      a = TA
    end if
    if (i%base >= 0) then
      call r_type(OP, 0, 0, d, RG(i%base), a)
      if (i%disp /= 0) call add_const(d, d, i%disp)
    else
      call add_const(d, a, i%disp)
    end if
  end subroutine lea

  subroutine call_function(g)
    integer, intent(in) :: g
    integer, allocatable :: t(:,:)
    if (ncalls == size(calls, dim=2)) then
      allocate(t(2, 2 * ncalls))
      t(:, 1:ncalls) = calls
      call move_alloc(t, calls)
    end if
    ncalls = ncalls + 1
    call w(0)
    calls(1, ncalls) = nob
    calls(2, ncalls) = g
    if (.not. near) call w(0)
  end subroutine call_function

  subroutine helper(n)                         ! one of the pieces of rt/bare32.s
    integer, intent(in) :: n
    integer :: d
    d = 4 * (helpers + n - nob) - gap
    if (abs(d) < 1000000) then
      call w(j_type(RA, d))
    else
      call w(0)
      call w(0)
      call far_jump(RA, RA, nob - 1, d)
    end if
  end subroutine helper

  ! ---------------------------------------------------------------- real numbers
  subroutine real_one(k, b, flagged)
    integer, intent(in) :: k, b
    logical, intent(in) :: flagged
    type(ins_t) :: i
    integer :: d, s, a, off, c, r, j, n, h, words
    logical :: second
    i = x(k)
    d = -1
    n = i%d - 16
    if (i%d >= 16) d = VR(n)
    second = .false.                           ! is the second word of the result needed?
    if (i%d >= 0) second = has(high(k), i%d)
    select case (i%op)
    case (O_FMOV)
      words = 1
      if (i%sz /= K_F32) words = 2
      if (i%sz == K_V .and. wide) words = 4
      if (i%mem == 2) then
        call locate(i, a, off)
        s = i%s - 16
        call s_type(STOREF, 2, VR(s), a, off)
        do j = 1, words - 1
          if (j == 1 .and. VH(s) >= 0) then
            call s_type(STOREF, 2, VH(s), a, off + 4)
          else
            call get_word(A0, s, j)
            call store_at(A0, 4, a, off + 4 * j)
          end if
        end do
      else if (i%mem == 1) then
        call locate(i, a, off)
        call i_type(LOADF, 2, d, a, off)
        if (words == 1 .and. second) call put_word(ZR, n, 1)
        do j = 1, words - 1
          if (j == 1 .and. .not. second) cycle
          if (j == 1 .and. VH(n) >= 0) then
            call i_type(LOADF, 2, VH(n), a, off + 4)
          else
            call load_at(A0, 4, a, off + 4 * j)
            call put_word(A0, n, j)
          end if
        end do
      else
        s = i%s - 16
        call vmov(d, VR(s))
        if (n == s) return
        do j = 1, words - 1
          if (j == 1 .and. .not. second) cycle
          if (j == 1 .and. VH(n) >= 0 .and. VH(s) >= 0) then
            call vmov(VH(n), VH(s))
          else
            call get_word(A0, s, j)
            call put_word(A0, n, j)
          end if
        end do
      end if
    case (O_UCOMI)
      if (i%sz == K_F32) then
        s = real4_source(i, VA)
        cat = C_REAL
        fa_now = d
        fb_now = s
        if (.not. flagged) return
        if (next_uses(k, b)) return
        call compare(1, FA, d, s)              ! as d_cmp
        call compare(2, A0, d, s)
        call compare(1, A1, s, d)
        call shift_const(4, A0, A0, 1)
        call shift_const(4, A1, A1, 2)
        call r_type(OP, 6, 0, FA, FA, A0)
        call r_type(OP, 6, 0, FA, FA, A1)
        call i_type(OPI, 3, A0, FA, 1)
        call shift_const(4, A0, A0, 3)
        call r_type(OP, 6, 0, FA, FA, A0)
        cat = C_CODE
        fa_now = FA
      else
        call real8_source(i, A2)
        call get_real8(A0, n)
        call helper(H_CMP)
        cat = C_CODE
        fa_now = A0
        if (.not. flagged) return
        if (next_uses(k, b)) return
        call mov(FA, A0)
        fa_now = FA
      end if
    case (O_FARITH)
      if (i%sz /= K_F64 .and. i%sz /= K_F32) call trouble('vectors are not supported', i%at)
      if (i%sz == K_F64) then
        if (i%aux == int(z'51')) then
          call real8_source(i, A0)
        else
          call real8_source(i, A2)
          call get_real8(A0, n)
        end if
        select case (i%aux)
        case (int(z'58'))
          call helper(H_ADD)
        case (int(z'5C'))
          call helper(H_SUB)
        case (int(z'59'))
          call helper(H_MUL)
        case (int(z'5E'))
          call helper(H_DIV)
        case (int(z'51'))
          call helper(H_SQRT)
        case (int(z'5D'))
          call helper(H_MIN)
        case (int(z'5F'))
          call helper(H_MAX)
        case default
          call trouble('unknown instruction', i%at)
        end select
        call put_real8(n)
        return
      end if
      s = real4_source(i, VA)
      select case (i%aux)
      case (int(z'58'))
        call r_type(OPF, 7, 0, d, d, s)
      case (int(z'5C'))
        call r_type(OPF, 7, 4, d, d, s)
      case (int(z'59'))
        call r_type(OPF, 7, 8, d, d, s)
      case (int(z'5E'))
        call r_type(OPF, 7, 12, d, d, s)
      case (int(z'51'))
        call r_type(OPF, 7, 44, d, s, 0)
      case (int(z'5D'), int(z'5F'))            ! the second one if not comparable
        if (i%aux == int(z'5D')) call compare(1, TB, d, s)
        if (i%aux == int(z'5F')) call compare(1, TB, s, d)
        call w(b_type(BNE, TB, ZR, merge(12, 8, soft)))
        call vmov(d, s, .true.)
      case default
        call trouble('unknown instruction', i%at)
      end select
    case (O_FLOGIC)
      words = merge(4, 2, wide)
      if (i%aux == 3 .and. i%s == i%d) then
        do j = 0, words - 1
          if (j == 1 .and. .not. second) cycle
          call put_word(ZR, n, j)
        end do
        return
      end if
      c = sign_change(i)
      if (c > 0) then
        if (wide) call trouble('vectors are not supported', i%at)
        if (c == 1 .or. c == 3) then           ! the sign of a real(8) is in the second word
          d = VH(n)
          if (d < 0) then
            call get_word(A0, n, 1)
            call u_type(LUI, A1, 524288)
            if (c == 3) call i_type(OPI, 4, A1, A1, -1)
            call r_type(OP, merge(4, 7, c == 1), 0, A0, A0, A1)
            call put_word(A0, n, 1)
            return
          end if
        end if
        call r_type(OPF, merge(1, 2, c <= 2), 16, d, d, d)                     ! fsgnjn, fsgnjx
        return
      end if
      if (i%mem == 1) call locate(i, a, off)
      do j = 0, words - 1
        if (j == 1 .and. .not. second) cycle
        call get_word(A0, n, j)
        if (i%mem == 1) then
          call load_at(A1, 4, a, off + 4 * j)
        else
          call get_word(A1, i%s - 16, j)
        end if
        if (i%aux == 0) call r_type(OP, 7, 0, A0, A0, A1)
        if (i%aux == 1) then                   ! not d and s
          call i_type(OPI, 4, A0, A0, -1)
          call r_type(OP, 7, 0, A0, A0, A1)
        end if
        if (i%aux == 2) call r_type(OP, 6, 0, A0, A0, A1)
        if (i%aux == 3) call r_type(OP, 4, 0, A0, A0, A1)
        call put_word(A0, n, j)
      end do
    case (O_FCMP)
      if (i%sz /= K_F64 .and. i%sz /= K_F32) call trouble('vectors are not supported', i%at)
      c = iand(i%aux, 7)                       ! 0 equal, 1 less, 2 less or equal, 3 not comparable, 4 to 7 the opposite
      if (i%sz == K_F64) then
        call real8_source(i, A2)
        call get_real8(A0, n)
        call helper(H_CMP)
        r = 2
        if (iand(c, 3) == 1) r = 1
        if (iand(c, 3) == 2) r = 3
        if (iand(c, 3) == 3) r = 8
        call i_type(OPI, 7, A0, A0, r)
        call r_type(OP, 3, 0, A0, ZR, A0)
      else
        s = real4_source(i, VA)
        if (iand(c, 3) == 3) then
          call compare(2, A0, d, d)
          call compare(2, A1, s, s)
          call r_type(OP, 7, 0, A0, A0, A1)
          c = ieor(c, 4)
        else
          call compare(2 - iand(c, 3), A0, d, s)
        end if
      end if
      if (c >= 4) then
        call i_type(OPI, 0, A0, A0, -1)
      else
        call r_type(OP, 0, 32, A0, ZR, A0)
      end if
      call put_word(A0, n, 0)
      if (second) call put_word(A0, n, 1)
    case (O_I2F)
      if (i%sz == 8) then
        call pair_source(i, A0, A1, r, h)
        if (i%mem == 0) then
          if (has(sx, i%s)) then               ! as with 4 bytes
            if (i%aux == K_F32) then
              call r_type(OPF, 7, 104, d, r, 0)
            else
              call mov(A0, r)
              call helper(H_FROM_INT)
              call put_real8(n)
            end if
            return
          end if
        end if
        call mov(A0, r)
        call mov(A1, h)
        if (i%aux == K_F32) then
          call helper(H_LONG_SINGLE)
          call put_word(A0, n, 0)
        else
          call helper(H_FROM_LONG)
          call put_real8(n)
        end if
      else if (i%aux == K_F32) then
        call r_type(OPF, 7, 104, d, source(i, 4, A0), 0)
      else
        call mov(A0, source(i, 4, A0))
        call helper(H_FROM_INT)
        call put_real8(n)
      end if
    case (O_F2I)                               ! x64 gives the smallest number if the result does not fit
      r = RG(i%d)
      if (i%aux == K_F32 .and. i%sz /= 8) then
        s = real4_source(i, VA)
        call r_type(OPF, 1, 96, r, s, 0)       ! toward zero
        call i_type(OPI, 0, TB, r, 1)          ! the largest number: one more is the smallest
        call r_type(OP, 2, 0, TB, TB, r)
        call r_type(OP, 0, 0, r, r, TB)
        return
      end if
      if (i%aux == K_F32) then
        s = real4_source(i, VA)
        call r_type(OPF, 0, 112, A0, s, 0)
        call helper(H_SINGLE_LONG)
      else
        call real8_source(i, A0)
        call helper(merge(H_TO_LONG, H_TO_INT, i%sz == 8))
      end if
      call mov(r, A0)
      if (i%sz == 8 .and. second) call store_upper(i%d, A1)
    case (O_FCVT)
      select case (i%aux)
      case (K_F64)
        call real8_source(i, A0)
        call helper(H_TO_SINGLE)
        call put_word(A0, n, 0)
      case (K_F32)
        if (i%mem == 1) then
          call load_int(A0, i, 4)
        else
          call get_word(A0, i%s - 16, 0)
        end if
        call helper(H_FROM_SINGLE)
        call put_real8(n)
      case default
        call trouble('vectors are not supported', i%at)
      end select
    case (O_MOVMSK)
      if (wide) call trouble('vectors are not supported', i%at)
      s = i%s - 16
      r = RG(i%d)
      call get_word(r, s, 1)
      call shift_const(5, r, r, 31)
      if (i%aux /= 2) then
        call get_word(A0, s, 0)
        call shift_const(5, A0, A0, 31)
        call shift_const(4, r, r, 1)
        call r_type(OP, 6, 0, r, r, A0)
      end if
    case (O_X2R)
      s = i%s - 16
      if (i%mem /= 0) then
        call locate(i, a, off)
        call s_type(STOREF, 2, VR(s), a, off)
        if (i%sz == 8) then
          call get_word(A0, s, 1)
          call store_at(A0, 4, a, off + 4)
        end if
      else
        call get_word(RG(i%d), s, 0)
        if (i%sz == 8 .and. second) then
          call get_word(A1, s, 1)
          call store_upper(i%d, A1)
        end if
      end if
    case (O_R2X)
      if (i%sz == 8 .and. second) then
        call pair_source(i, A0, A1, r, h)
        call put_word(h, n, 1)
      else
        r = source(i, 4, A0)
        if (second) call put_word(ZR, n, 1)
      end if
      call put_word(r, n, 0)
    case default
      call trouble('vectors are not supported', i%at)
    end select
  end subroutine real_one

  ! ---------------------------------------------------------------- one function
  subroutine translate(f)
    integer, intent(in) :: f
    logical :: done(nbl)
    integer :: b, k, n, next, sorted(nbl), pos(nbl), lowest, before, calls_before, d
    logical :: again
    if (sign_shift /= 0) then                  ! the library is translated for the usual base
      do k = 1, nx
        if (x(k)%mem /= 0 .and. x(k)%base < 0 .and. x(k)%disp >= 4198400 .and. x(k)%disp < 4210688) &
          x(k)%disp = x(k)%disp + sign_shift
      end do
    end if
    call liveness(f)
    call sort_blocks()
    start_of(f) = nob
    if (allocated(place)) then
      if (size(place) < nbl) deallocate(place)
    end if
    if (.not. allocated(place)) allocate(place(2 * nbl))
    if (allocated(stretched)) then
      if (size(stretched) < 3 * nx + 10) deallocate(stretched)
    end if
    if (.not. allocated(stretched)) allocate(stretched(6 * nx + 10))
    stretched = .false.
    wide = .false.
    do k = 1, nx
      if (x(k)%op == O_FMOV .and. x(k)%sz == K_V .and. x(k)%mem /= 0) wide = .true.
    end do
    before = nob
    calls_before = ncalls
    do
      nob = before
      ncalls = calls_before
      call write_function()
      again = .false.
      do k = 1, njumps
        d = 4 * (place(jumps(2, k)) - jumps(1, k) + 1)
        if (iand(ob(jumps(1, k)), 127) == JAL) then
          if (abs(d) > 1048000) call trouble('a procedure is too long', fu(f)%at)
          ob(jumps(1, k)) = j_type(ZR, d)
        else if (abs(d) > 4000) then
          stretched(k) = .true.
          again = .true.
        else
          ob(jumps(1, k)) = ior(ob(jumps(1, k)), b_offset(d))
        end if
      end do
      if (.not. again) exit
    end do

  contains

    subroutine write_function()
      logical :: jumps_last
      njumps = 0
      ntrap = 0
      if (fu(f)%landing == 0) call push_reg(RA)
      done = .false.
      lowest = 1
      b = 1
      do n = 1, nbl
        done(b) = .true.
        place(b) = nob
        barrier = nob
        cat = iand(bl(b)%rpo, 15)
        mode = bl(b)%rpo / 16
        call flags_there()
        sx = sx_in(b)
        zx = zx_in(b)
        next = following(b)
        jumps_last = .false.
        do k = bl(b)%first, bl(b)%last
          if (k == bl(b)%last) jumps_last = x(k)%op == O_JMP .or. x(k)%op == O_JCC .or. x(k)%op == O_JCXZ
          if (jumps_last) then
            call settle_for(bl(b)%s1)
            call settle_for(bl(b)%s2)
          end if
          select case (x(k)%op)
          case (O_JMP)
            if (next /= bl(b)%s1) call jump(bl(b)%s1)
          case (O_JCC)
            call jump_if(x(k), bl(b)%s1)
          case (O_JCXZ)
            d = RG(ECX)
            if (x(k)%sz == 8) then
              if (.not. known(ECX)) then
                call r_type(OP, 6, 0, TB, d, upper_of(ECX, TB))
                d = TB
              end if
            end if
            call branch_to(BEQ, d, ZR, bl(b)%s1)
          case (O_RET)
            call settle(x(k)%use)
            call pop_reg(RA)
            call i_type(JALR, 0, ZR, RA, 0)
          case (O_TRAP)
            call w(0)
          case default
            call one(k, b)
          end select
          call extended(x(k))
        end do
        if (.not. jumps_last) then
          call settle_for(bl(b)%s1)
          call settle_for(bl(b)%s2)
        end if
        if (bl(b)%s2 > 0 .and. next /= bl(b)%s2) call jump(bl(b)%s2)
        b = next
        if (b == 0) exit
      end do
      if (ntrap > 0) then
        do k = 1, ntrap
          ob(trap_jumps(k)) = j_type(ZR, 4 * (nob - trap_jumps(k) + 1))
        end do
        call w(int(z'00100073'))               ! ebreak and a mark, see rt/bare32.c
        call w(int(z'0000DF90'))
      end if
    end subroutine write_function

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
    call w(JAL)
    call mark(b)
  end subroutine jump

  subroutine branch_to(f, p, q, b)             ! to block b if the registers p and q have the relation f
    integer, intent(in) :: f, p, q, b
    if (stretched(njumps + 1)) then
      call w(b_type(ieor(f, 1), p, q, 8))
      call w(JAL)
    else
      call w(b_type(f, p, q, 0))
    end if
    call mark(b)
  end subroutine branch_to

  subroutine jump_if(i, b)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: b
    integer :: f, p, q
    call condition(i%aux, i%at, f, p, q)
    call branch_to(f, p, q, b)
  end subroutine jump_if

  ! ---------------------------------------------------------------- the program
  ! code: the x64 code from address base; list: places in it (or -place-1 in dat) with addresses of procedures; from, to:
  ! addresses of the procedures in Fortran; at_finish: address of the procedure that ends a program after an error.
  ! own: from, to of the procedures of the program without the library, from the address `from`; in b they are together at the
  ! end, from the address program_at (tasks are only switched there).
  ! par: address of rt/par64.asm, or 0. far: 0, or another address for this part, see write_bare; then program_at is still its place in b.
  ! pieces: the bytes of rt/bare32.bin; shift: see image_shift in m_emit; code_first: address of the result b; first, finish: addresses in it
  subroutine riscv32_module(code, base, list, from, to, entry_list, place_main, at_main, at_finish, pre, dat, pieces, &
                            shift, code_first, own, far, par, first, finish, program_at, b)
    character(len=1), target, intent(inout) :: code(:)
    integer, intent(in) :: base, list(:,:), from, to, entry_list(:), place_main, at_main, at_finish, shift, code_first
    character(len=1), intent(inout) :: pre(:), dat(:)
    character(len=1), intent(in) :: pieces(:)
    integer, intent(in) :: own(:,:), far, par
    integer, intent(out) :: first, finish, program_at
    character(len=1), allocatable, intent(out) :: b(:)
    integer :: k, f, j, s, start, last, part
    text => code
    tbase = base
    tsize = size(code)
    fortran_from = from
    fortran_to = to
    entries = entry_list
    imports_from = 0
    imports_to = 0
    sign_shift = shift
    table_at = code_first + size(pieces)
    slot_words = 2
    parts_at = par
    parts_to = 0
    if (par > 0) parts_to = par + parb_size
    code_at = code_first
    native = .true.
    target_option = '-riscv32'
    near = tsize < 200000 .and. far == 0
    split = huge(split)
    gap = 0
    ncalls = 0
    nslot = 0
    if (allocated(fu)) deallocate(fu, hash, pc, x, bl, ob, calls, jumps, start_of)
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
    call put(pre, place_main, slot_of(at_main))
    start = function_at(follow(base))
    last = function_at(follow(at_finish))
    fu(start)%landing = 1                      ! rsp is where the arguments are
    call collect_all()
    call solve()
    ! --- the pieces, the table of jumps, the functions
    nob = 0
    helpers = 0
    do k = 1, size(pieces), 4
      call w(ior(ior(iachar(pieces(k)), ishft(iachar(pieces(k+1)), 8)), &
                 ior(ishft(iachar(pieces(k+2)), 16), ishft(iachar(pieces(k+3)), 24))))
    end do
    j = nob
    do k = 1, 2 * (nslot + 1)
      call w(0)
    end do
    allocate(start_of(nfu))
    do part = 1, 2
      if (part == 2) then
        program_at = code_first + 4 * nob
        split = nob
        if (far /= 0) gap = far - program_at
      end if
      do f = 2, nfu
        s = fu(f)%at - from
        if (any(own(1, :) <= s .and. s < own(2, :)) .neqv. part == 2) cycle
        call collect(fu(f)%at)
        call translate(f)
      end do
    end do
    first = code_first + distance(1, start_of(start) + 1)
    finish = code_first + distance(1, start_of(last) + 1)
    do k = 1, ncalls
      s = distance(calls(1, k), start_of(calls(2, k)) + 1)
      if (near) then
        if (abs(s) > 1048000) call trouble('internal error: a call is too far', 0)
        ob(calls(1, k)) = j_type(RA, s)
      else
        call far_jump(RA, RA, calls(1, k), s)
      end if
    end do
    do f = 2, nfu
      s = j + 2 * fu(f)%slot
      if (fu(f)%slot > 0) call far_jump(ZR, TB, s + 1, distance(s + 1, start_of(f) + 1))
    end do
    allocate(b(4 * nob))
    do k = 1, nob
      do j = 0, 3
        b(4*k-3+j) = achar(iand(ishft(ob(k), -8 * j), 255))
      end do
    end do

  contains

    integer function distance(from, to)        ! in bytes, between two words of ob
      integer, intent(in) :: from, to
      distance = 4 * (to - from)
      if (to > split) distance = distance + gap
      if (from > split) distance = distance - gap
    end function distance

    subroutine put(b, pos, v)
      character(len=1), intent(inout) :: b(:)
      integer, intent(in) :: pos, v
      integer :: j
      do j = 0, 3
        b(pos+1+j) = achar(iand(ishft(v, -8 * j), 255))
      end do
    end subroutine put
  end subroutine riscv32_module
end module m_riscv32
