! m_riscv64 - RISC-V (64 bit, RV64GC): translates the finished x64 code of a program for Linux
!
! Like m_arm64 this module starts from the code in m_code (rt/rtx64.asm with -DARM -DRISCV, the library, the procedures).
! Every register of x64 has a register of its own, see RG and VR.
! - rsp is x18 (s2), not sp: sp must always be a multiple of 16. The stack of the program is as in x64, so arguments,
!   frames and descriptors are, too. A function starts by saving ra, where x64 has the address of return. sp is left to
!   the system (signals) and to C functions; the registers are chosen so that their arguments are in the right places.
! - There are no flags. An instruction whose flags are needed leaves two numbers whose comparison gives them (compare
!   m_wasm). Mostly the jump follows at once and compares the registers themselves.
! - Operations with 4 bytes give results that are extended with the sign to 8 bytes, those of x64 are extended with zeros.
!   upper_halves finds out where that matters, and which registers are known to be extended in one of the two ways.
! - The code of x64 is made without vectors for this target. So only the lower half of an XMM register is a register here;
!   for XMM0 to XMM9 there is a second one for the upper half, which is used to copy 16 bytes.
! - Conditional jumps reach 4 KB. A function is translated again until all those that are too short have the long form.
! - Division by zero gives no error here: a test of the divisor jumps to ebreak, whose signal the runtime library knows.
module m_riscv64
  use m_code
  use m_blob, only: parv_size
  implicit none
  private
  public :: riscv_module

  ! for the traceback, as in m_arm64: places in the new code (words) and the x64 addresses that they come from; with it,
  ! every test of a divisor has an ebreak of its own
  logical, public :: rv_traceback = .false.
  integer, allocatable, public :: rv_pairs(:,:)
  integer, public :: nrv_pairs = 0

  integer, parameter :: RG(0:15) = [17, 13, 12, 9, 18, 8, 11, 10, 14, 15, 16, 31, 19, 20, 21, 22]
  integer, parameter :: VR(0:15) = [10, 11, 12, 13, 14, 15, 16, 17, 28, 29, 18, 19, 20, 21, 22, 23]
  integer, parameter :: VH(0:15) = [3, 4, 5, 6, 7, 24, 25, 26, 27, 30, -1, -1, -1, -1, -1, -1]       ! upper halves
  integer, parameter :: ZR = 0, RA = 1, SP = 18, GSR = 23          ! x18: stack of the program
  integer, parameter :: TA = 5, TB = 6, TC = 7, TD = 28, TE = 24   ! free registers: addresses, values, constants, others
  integer, parameter :: FA = 29, FB = 30                           ! the two numbers in place of the flags
  integer, parameter :: VA = 0, FX = 1, FY = 2, VB = 31            ! real numbers: free, in place of the flags, free
  ! major opcodes
  integer, parameter :: LOAD = 3, LOADF = 7, OPI = 19, AUIPC = 23, OPIW = 27, STORE = 35, STOREF = 39, AMO = 47, OP = 51, &
    LUI = 55, OPW = 59, OPF = 83, BRANCH = 99, JALR = 103, JAL = 111
  integer, parameter :: BEQ = 0, BNE = 1, BLT = 4, BGE = 5, BLTU = 6, BGEU = 7

  integer, allocatable :: ob(:)                ! the code
  integer :: nob = 0, code_at = 0, helpers = 0
  integer, allocatable :: calls(:,:)           ! place, function
  integer :: ncalls = 0
  integer, allocatable :: start_of(:)          ! of the functions
  logical :: near = .false.                    ! the program is so short that jal reaches every function
  ! ---- the function
  integer, allocatable :: place(:)             ! of the blocks
  integer, allocatable :: jumps(:,:)           ! place, block
  logical, allocatable :: stretched(:)              ! this jump needs the long form
  integer :: njumps = 0
  integer :: trap_jumps(2000) = 0, ntrap = 0, trap_at(2000) = 0
  integer(i8), allocatable :: high(:)          ! behind an instruction: the upper half of these registers is needed
  integer(i8), allocatable :: high_in(:)       ! the same at the start of a block
  integer(i8), allocatable :: sx_in(:), zx_in(:), raw_in(:)        ! see below, at the start of the blocks
  integer(i8) :: sx = 0, zx = 0                ! registers that are extended from 4 bytes with the sign, with zeros
  integer(i8) :: raw = 0                       ! XMM registers whose real(4) may lack the ones in front of it
  integer :: cat = 0                           ! what the numbers in place of the flags mean:
  integer, parameter :: C_CMP = 1, C_RES = 2, C_REAL = 3, C_CARRY = 4      ! C_RES: a result, to compare with 0
  integer :: fa_now = FA, fb_now = FB          ! where they are
  logical :: wide = .false.                    ! the function uses upper halves of XMM registers
  logical :: real4 = .false.                   ! C_REAL: real(4) numbers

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

  subroutine r_type(major, f3, f7, d, a, b)
    integer, intent(in) :: major, f3, f7, d, a, b
    call w(ior(major + ishft(d, 7) + ishft(f3, 12) + ishft(a, 15) + ishft(b, 20), ishft(f7, 25)))
  end subroutine r_type

  subroutine i_type(major, f3, d, a, v)
    integer, intent(in) :: major, f3, d, a, v
    call w(ior(major + ishft(d, 7) + ishft(f3, 12) + ishft(a, 15), ishft(iand(v, 4095), 20)))
  end subroutine i_type

  subroutine s_type(major, f3, s, a, v)
    integer, intent(in) :: major, f3, s, a, v
    call w(ior(major + ishft(iand(v, 31), 7) + ishft(f3, 12) + ishft(a, 15) + ishft(s, 20), ishft(iand(ishft(v, -5), 127), 25)))
  end subroutine s_type

  subroutine u_type(major, d, v)               ! v: the upper 20 bits
    integer, intent(in) :: major, d, v
    call w(ior(major + ishft(d, 7), ishft(iand(v, 1048575), 12)))
  end subroutine u_type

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
    integer(i8), intent(in) :: v
    short12 = v >= -2048 .and. v < 2048
  end function short12

  subroutine mov(d, s)                         ! all 8 bytes
    integer, intent(in) :: d, s
    if (d /= s) call i_type(OPI, 0, d, s, 0)
  end subroutine mov

  recursive subroutine load_const(d, v)        ! 8 bytes
    integer, intent(in) :: d
    integer(i8), intent(in) :: v
    integer(i8) :: low, up
    integer :: s
    low = iand(v + 2048, 4095_i8) - 2048
    if (short12(v)) then
      call i_type(OPI, 0, d, ZR, int(v))
    else if (v >= -2147483648_i8 .and. v <= 2147483647_i8) then
      call u_type(LUI, d, int(iand(ishft(v + 2048, -12), 1048575_i8)))
      if (low /= 0 .or. v > 2147481599_i8) call i_type(OPIW, 0, d, d, int(low))
    else
      up = shifta(v - low, 12)
      s = 12
      do while (iand(up, 1_i8) == 0)
        up = shifta(up, 1)
        s = s + 1
      end do
      call load_const(d, up)
      call i_type(OPI, 1, d, d, s)
      if (low /= 0) call i_type(OPI, 0, d, d, int(low))
    end if
  end subroutine load_const

  subroutine add_const(d, n, v, sz)            ! uses TC if v is large
    integer, intent(in) :: d, n, sz
    integer(i8), intent(in) :: v
    if (short12(v)) then
      if (v == 0 .and. sz == 8) then
        call mov(d, n)
      else
        call i_type(merge(OPI, OPIW, sz == 8), 0, d, n, int(v))
      end if
    else if (v >= -4096 .and. v <= 4094) then
      call i_type(OPI, 0, d, n, int(v) / 2)
      call i_type(merge(OPI, OPIW, sz == 8), 0, d, d, int(v) - int(v) / 2)
    else
      call load_const(TC, v)
      call r_type(merge(OP, OPW, sz == 8), 0, 0, d, n, TC)
    end if
  end subroutine add_const

  subroutine shift_const(kind, d, n, sh, sz)   ! kind as in x64: 4 left, 5 right, 7 right with the sign
    integer, intent(in) :: kind, d, n, sh, sz
    integer :: v
    v = iand(sh, 8 * sz - 1)
    if (kind == 7) v = v + 1024
    call i_type(merge(OPI, OPIW, sz == 8), merge(1, 5, kind == 4), d, n, v)
  end subroutine shift_const

  subroutine sext(d, n)                        ! 4 bytes with the sign to 8
    integer, intent(in) :: d, n
    call i_type(OPIW, 0, d, n, 0)
  end subroutine sext

  subroutine zext(d, n)
    integer, intent(in) :: d, n
    call shift_const(4, d, n, 32, 8)
    call shift_const(5, d, d, 32, 8)
  end subroutine zext

  subroutine sext_byte(d, n)
    integer, intent(in) :: d, n
    call shift_const(4, d, n, 56, 8)
    call shift_const(7, d, d, 56, 8)
  end subroutine sext_byte

  ! the value of register r of x64 (number of x64) with sz bytes, extended with the sign: in its register or in t
  integer function signed(r, sz, t) result(q)
    integer, intent(in) :: r, sz, t
    q = RG(r)
    if (sz == 8) return
    if (sz == 1) then
      call sext_byte(t, q)
      q = t
    else if (.not. has(sx, r)) then
      call sext(t, q)
      q = t
    end if
  end function signed

  ! ---------------------------------------------------------------- memory
  ! an address: register a and offset; uses TA
  subroutine locate(i, a, off)
    type(ins_t), intent(in) :: i
    integer, intent(out) :: a, off
    integer :: d, b
    off = i%disp
    if (i%gs) then
      a = GSR
      if (i%base >= 0 .or. i%idx >= 0) call trouble('unknown address', i%at)
      if (.not. short12(int(off, kind=i8))) then
        call u_type(LUI, TA, ishft(off + 2048, -12))
        call r_type(OP, 0, 0, TA, TA, GSR)
        a = TA
        off = iand(off + 2048, 4095) - 2048
      end if
      return
    end if
    d = i%disp
    if (i%base < 0 .and. in_text(d) .and. d >= 4096) call trouble('data in the code', i%at)
    a = ZR
    if (i%base >= 0) a = RG(i%base)
    if (i%idx >= 0) then
      b = RG(i%idx)
      if (i%sc > 0) then
        call shift_const(4, TA, b, i%sc, 8)
        b = TA
      end if
      if (a /= ZR) then
        call r_type(OP, 0, 0, TA, a, b)
        b = TA
      end if
      a = b
    end if
    if (short12(int(d, kind=i8))) return
    if (a == TA) then                          ! the upper part in TC
      call u_type(LUI, TC, ishft(d + 2048, -12))
      call r_type(OP, 0, 0, TA, TA, TC)
    else
      call u_type(LUI, TA, ishft(d + 2048, -12))
      if (a /= ZR) call r_type(OP, 0, 0, TA, TA, a)
    end if
    a = TA
    off = iand(d + 2048, 4095) - 2048
  end subroutine locate

  subroutine load_at(t, sz, a, off, zeros)     ! zeros: 4 bytes are extended with zeros
    integer, intent(in) :: t, sz, a, off
    logical, intent(in) :: zeros
    integer :: f
    f = 3
    if (sz == 4) f = merge(6, 2, zeros)
    if (sz == 1) f = 4
    call i_type(LOAD, f, t, a, off)
  end subroutine load_at

  subroutine store_at(t, sz, a, off)
    integer, intent(in) :: t, sz, a, off
    call s_type(STORE, merge(3, merge(2, 0, sz == 4), sz == 8), t, a, off)
  end subroutine store_at

  subroutine load_int(t, i, sz, zeros)
    integer, intent(in) :: t, sz
    type(ins_t), intent(in) :: i
    logical, intent(in) :: zeros
    integer :: a, off
    call locate(i, a, off)
    call load_at(t, sz, a, off, zeros)
  end subroutine load_int

  ! the register with the source: constant (in t), memory (loaded into t, with the sign) or register as it is
  integer function source(i, sz, t) result(r)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz, t
    if (i%hasimm) then
      r = ZR
      if (i%imm == 0) return
      call load_const(t, merge(iand(i%imm, 255_i8), i%imm, sz == 1))
      r = t
    else if (i%mem == 1) then
      call load_int(t, i, sz, .false.)
      r = t
    else
      r = RG(i%s)
    end if
  end function source

  ! the same, extended with the sign
  integer function signed_source(i, sz, t) result(r)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz, t
    integer(i8) :: v
    if (i%hasimm) then
      v = i%imm
      if (sz == 1) v = iand(v + 128, 255_i8) - 128
      r = ZR
      if (v == 0) return
      call load_const(t, v)
      r = t
    else if (i%mem == 1) then
      if (sz == 1) then
        call load_signed_byte(t, i)
      else
        call load_int(t, i, sz, .false.)
      end if
      r = t
    else
      r = signed(i%s, sz, t)
    end if
  end function signed_source

  subroutine load_signed_byte(t, i)
    integer, intent(in) :: t
    type(ins_t), intent(in) :: i
    integer :: a, off
    call locate(i, a, off)
    call i_type(LOAD, 0, t, a, off)
  end subroutine load_signed_byte

  integer function real_source(i, kind, t) result(r)       ! kind: K_F64 or K_F32; the lower half of a vector is K_F64
    type(ins_t), intent(in) :: i
    integer, intent(in) :: kind, t
    integer :: a, off
    if (i%mem == 1) then
      call locate(i, a, off)
      call i_type(LOADF, merge(2, 3, kind == K_F32), t, a, off)
      r = t
    else
      r = VR(i%s - 16)
      if (kind == K_F32) call box(i%s, r)
    end if
  end function real_source

  subroutine box(x, r)                         ! a real(4) needs ones in the upper half of its register r
    integer, intent(in) :: x, r
    if (.not. has(raw, x)) return
    call r_type(OPF, 0, 112, TB, r, 0)         ! fmv.x.w
    call r_type(OPF, 0, 120, r, TB, 0)
    raw = without(raw, bit(x))
  end subroutine box

  subroutine push_reg(r)
    integer, intent(in) :: r
    call i_type(OPI, 0, SP, SP, -8)
    call s_type(STORE, 3, r, SP, 0)
  end subroutine push_reg

  subroutine pop_reg(r)
    integer, intent(in) :: r
    call i_type(LOAD, 3, r, SP, 0)
    call i_type(OPI, 0, SP, SP, 8)
  end subroutine pop_reg

  ! ---------------------------------------------------------------- conditions
  ! The flags are those of a comparison of a with b. If only the next instruction needs them, it finds a and b in these
  ! registers, else they are copied to FA and FB. k: this instruction, b0: its block
  subroutine keep(a, b, code, k, b0)
    integer, intent(in) :: a, b, code, k, b0
    logical :: next
    cat = code
    fa_now = FA
    fb_now = FB
    next = k < bl(b0)%last
    if (next) next = has(x(k+1)%use, 32) .and. .not. has(after(k+1), 32)
    if (next) next = x(k+1)%op == O_JCC .or. (x(k+1)%op == O_SETCC .and. x(k+1)%mem == 0) .or. &
                     (x(k+1)%op == O_CMOV .and. x(k+1)%mem == 0 .and. .not. x(k+1)%hasimm)
    if (next) then
      fa_now = a
      fb_now = b
    else if (b == FA) then
      call trouble('internal error: keep', x(k)%at)
    else
      call mov(FA, a)
      call mov(FB, b)
    end if
  end subroutine keep

  ! the condition cc of x64 as a comparison of the registers a and b with a jump instruction f; uses TD and TE
  subroutine condition(cc, at, f, a, b)
    integer, intent(in) :: cc, at
    integer, intent(out) :: f, a, b
    a = fa_now
    b = fb_now
    f = -1
    select case (cat)
    case (C_CMP, C_RES)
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
        if (b /= ZR .or. cat == C_CMP) then
          call r_type(OP, 0, 32, TD, a, b)
          a = TD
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
      if (cat == C_RES .and. any(cc == [12, 13, 14, 15])) continue
    case (C_CARRY)
      b = ZR
      if (cc == 0 .or. cc == 2) f = BNE        ! or overflow
      if (cc == 1 .or. cc == 3) f = BEQ
    case (C_REAL)                              ! a, b: registers for real numbers; bit 7 of cat_kind: real(4)
      select case (cc)
      case (6, 7)
        call compare(1, TD, b, a)              ! b < a
      case (2, 3)
        call compare(0, TD, b, a)
      case (4, 5)                              ! not comparable counts as equal
        call compare(1, TD, a, b)
        call compare(1, TE, b, a)
        call r_type(OP, 6, 0, TD, TD, TE)
      case (10, 11)
        call compare(2, TD, a, a)
        call compare(2, TE, b, b)
        call r_type(OP, 7, 0, TD, TD, TE)
      case default
        call trouble('unknown condition', at)
      end select
      a = TD
      b = ZR
      f = merge(BNE, BEQ, any(cc == [7, 3, 5, 11]))
    end select
    if (f < 0) call trouble('unknown condition', at)
  end subroutine condition

  subroutine compare(f, d, a, b)               ! f: 0 less or equal, 1 less, 2 equal
    integer, intent(in) :: f, d, a, b
    call r_type(OPF, f, merge(80, 81, real4), d, a, b)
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
      if (size(high_in) < nbl) deallocate(high_in, sx_in, zx_in, raw_in)
    end if
    if (.not. allocated(high_in)) allocate(high_in(2 * nbl), sx_in(2 * nbl), zx_in(2 * nbl), raw_in(2 * nbl))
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
    ! ---- upper halves of the general registers
    high_in(1:nbl) = 0
    do
      changed = .false.
      do k = nbl, 1, -1
        up = 0
        if (bl(k)%s1 > 0) up = high_in(bl(k)%s1)
        if (bl(k)%s2 > 0) up = ior(up, high_in(bl(k)%s2))
        do m = bl(k)%last, bl(k)%first, -1
          high(m) = up
          up = ior(without(up, x(m)%def), uses_all(x(m)))
        end do
        if (up /= high_in(k)) changed = .true.
        high_in(k) = up
      end do
      if (.not. changed) exit
    end do
    ! ---- which registers are extended? raw: see box
    sx_in(1:nbl) = 65535
    zx_in(1:nbl) = 65535
    raw_in(1:nbl) = 0
    sx_in(1) = 0
    zx_in(1) = 0
    do
      changed = .false.
      do k = 1, nbl
        sx = sx_in(k)
        zx = zx_in(k)
        raw = raw_in(k)
        do m = bl(k)%first, bl(k)%last
          call extended(x(m), high(m))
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
      integer(i8) :: a, b, c
      if (s == 0) return
      a = iand(sx_in(s), sx)
      b = iand(zx_in(s), zx)
      c = ior(raw_in(s), raw)
      if (a /= sx_in(s) .or. b /= zx_in(s) .or. c /= raw_in(s)) changed = .true.
      sx_in(s) = a
      zx_in(s) = b
      raw_in(s) = c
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
        if (is_c_call(x(m))) x(m)%use = ior(x(m)%use, C_ARGS)
        x(m)%def = ior(fu(g)%results, FLAGS)
        x(m)%aux = g
      case (O_RET)
        x(m)%use = ior(ior(fu(f)%results, OWN), bit(ESP))
      end select
    end subroutine effect
  end subroutine liveness

  pure integer function meaning(i)             ! of the flags that an instruction sets, at the end of a block
    type(ins_t), intent(in) :: i
    meaning = C_CMP
    if (i%op == O_UCOMI) meaning = merge(C_REAL, C_REAL + 16, i%sz == K_F64)
    if (i%op == O_LOCK .and. i%aux == 1) meaning = C_CARRY
  end function meaning

  ! the general registers whose 8 bytes an instruction uses
  integer(i8) function uses_all(i) result(u)
    type(ins_t), intent(in) :: i
    integer(i8) :: address
    address = ior(bit(i%base), bit(i%idx))
    u = iand(i%use, 65535_i8)
    select case (i%op)
    case (O_MOV, O_ALU, O_TEST, O_INC, O_DEC, O_NEG, O_NOT, O_IMUL, O_CMOV, O_SETCC, O_BSF, O_BSR, O_I2F, O_R2X, O_LOCK, &
          O_IDIV, O_DIV, O_CDQ, O_JCXZ)
      if (i%sz /= 8) u = iand(u, address)
    case (O_LEA)
      if (i%sz /= 8) u = 0
    case (O_SHIFT)
      if (i%sz /= 8) then
        u = iand(u, address)
      else if (i%s >= 0 .and. i%s /= i%d) then             ! the count
        u = without(u, without(bit(i%s), address))
      end if
    case (O_MOVSXD, O_MOVZX)
      u = iand(u, address)
    case (O_STOS, O_REPSTOS)
      if (i%sz /= 8) u = without(u, bit(EAX))
    end select
  end function uses_all

  ! sx, zx and raw behind the instruction i. up: the registers whose upper half is needed there. This must describe what
  ! subroutine one makes
  subroutine extended(i, up)
    type(ins_t), intent(in) :: i
    integer(i8), intent(in) :: up
    integer(i8) :: s, z, b
    logical :: four, both, two
    integer :: d
    d = i%d
    four = .false.                             ! a result with 4 bytes, see finish
    both = .false.                             ! small and not negative
    two = .false.                              ! extended with the sign
    s = without(sx, i%def)
    z = without(zx, i%def)
    if (iand(i%def, not(65535_i8)) /= 0) call reals()
    if (iand(i%def, 65535_i8) /= 0) then
      select case (i%op)
      case (O_MOV)
        if (i%hasimm) then
          both = i%imm >= 0 .and. i%imm <= 2147483647_i8
          two = i%imm < 0 .and. i%imm >= -2147483648_i8 .and. i%sz == 8
          four = i%sz == 4
        else if (i%mem == 1) then
          four = i%sz == 4
          both = i%sz == 1
        else if (i%sz == 8) then
          if (has(sx, i%s)) s = ior(s, bit(d))
          if (has(zx, i%s)) z = ior(z, bit(d))
        else
          four = i%sz == 4
          both = i%sz == 1
          if (four .and. has(sx, i%s) .and. has(zx, i%s)) both = .true.
        end if
      case (O_MOVZX, O_SETCC)
        both = .true.
      case (O_MOVSXD)
        two = .true.
        if (i%mem == 0) both = has(sx, i%s) .and. has(zx, i%s)
      case (O_ALU)
        four = i%sz == 4
        both = i%sz == 1
        if (i%aux == 6 .and. i%s == d) both = .true.
        if (i%aux == 4 .and. i%hasimm) both = both .or. (i%imm >= 0 .and. i%imm < 2048)
        if (i%aux == 3) two = i%sz == 8
      case (O_SHIFT)
        four = i%sz == 4
        if (i%sz == 4 .and. i%aux == 5 .and. i%hasimm) both = iand(i%imm, 31_i8) > 0
      case (O_LEA, O_INC, O_DEC, O_NEG, O_NOT, O_IMUL, O_CMOV, O_F2I)
        four = i%sz == 4
        both = i%sz == 1
      case (O_BSF, O_BSR, O_MOVMSK)
        both = .true.
      case (O_IDIV, O_DIV, O_CDQ)
        if (i%sz == 4) then
          call finish(EAX)
          call finish(EDX)
        end if
      case (O_X2R)
        four = i%sz == 4
      end select
      if (d >= 0 .and. d < 16) then
        if (both) then
          s = ior(s, bit(d))
          z = ior(z, bit(d))
        else if (two) then
          s = ior(s, bit(d))
        else if (four) then
          call finish(d)
        end if
      end if
    end if
    sx = s
    zx = z
  contains
    subroutine finish(r)
      integer, intent(in) :: r
      if (.not. has(i%def, r)) return
      if (has(up, r)) then
        z = ior(z, bit(r))
      else
        s = ior(s, bit(r))
      end if
    end subroutine finish

    subroutine reals()
      b = iand(i%def, not(ior(65535_i8, FLAGS)))
      select case (i%op)
      case (O_FMOV)
        if (i%mem == 0) then
          if (.not. has(raw, i%s)) raw = without(raw, b)
          if (has(raw, i%s)) raw = ior(raw, b)
        else if (i%mem == 1) then
          raw = without(raw, b)
          if (i%sz /= K_F32) raw = ior(raw, b)
        end if
      case (O_FLOGIC)
        if (sign_change(i) > 0) then
          raw = without(raw, b)
        else
          raw = ior(raw, b)
        end if
      case (O_FCMP, O_PARITH, O_PSHIFT, O_SHUFFLE, O_CVTDQ)
        raw = ior(raw, b)
      case default
        raw = without(raw, b)
      end select
    end subroutine reals
  end subroutine extended

  ! change or removal of the sign: 1 -x real(8), 2 -x real(4), 3 abs real(8), 4 abs real(4), else 0; see rt/rtx64.asm
  integer function sign_change(i) result(c)
    type(ins_t), intent(in) :: i
    c = 0
    if (i%mem /= 1 .or. i%base >= 0 .or. i%idx >= 0) return
    if (i%aux == 3 .and. i%disp == SIGN_AT) c = 1
    if (i%aux == 3 .and. i%disp == SIGN_AT + 32) c = 2
    if (i%aux == 0 .and. i%disp == SIGN_AT + 16) c = 3
    if (i%aux == 0 .and. i%disp == SIGN_AT + 48) c = 4
  end function sign_change

  ! ---------------------------------------------------------------- one instruction
  subroutine one(k, b)
    integer, intent(in) :: k, b
    type(ins_t) :: i
    logical :: flagged
    integer :: sz, r, d, want, a, off, f, p, q, major
    integer(i8) :: live
    i = x(k)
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
    if (flagged) want = wanted(k, b)
    d = -1
    if (i%d >= 0 .and. i%d < 16) d = RG(i%d)
    major = merge(OP, OPW, sz == 8)
    select case (i%op)
    case (O_NOP, O_LANDING, O_CENTRY)
    case (O_MOV)
      if (i%mem == 2) then
        if (i%hasimm) then
          r = source(i, sz, TB)
        else
          r = RG(i%s)
        end if
        call locate(i, a, off)
        call store_at(r, sz, a, off)
      else if (i%hasimm) then
        call set_const(i%imm)
      else if (i%mem == 1) then
        call load_int(d, i, sz, upper(i%d))
      else if (sz == 1) then
        call i_type(OPI, 7, d, RG(i%s), 255)
      else if (sz == 8) then
        call mov(d, RG(i%s))
      else
        call finish(RG(i%s), has(sx, i%s), has(zx, i%s))
      end if
    case (O_MOVZX)
      if (i%mem == 1) call load_int(d, i, 1, .true.)
      if (i%mem == 0) call i_type(OPI, 7, d, RG(i%s), 255)
    case (O_MOVSXD)
      if (i%mem == 1) then
        call load_int(d, i, 4, .false.)
      else if (has(sx, i%s)) then
        call mov(d, RG(i%s))
      else
        call sext(d, RG(i%s))
      end if
    case (O_LEA)
      call lea(i, d)
      if (sz /= 8) call finish(d, .true., .false.)
    case (O_ALU)
      call alu()
    case (O_TEST)
      call test()
    case (O_INC, O_DEC, O_NEG, O_NOT)
      r = d
      if (i%mem == 2) then
        call locate(i, a, off)
        call load_at(TB, sz, a, off, .false.)
        r = TB
      end if
      if (i%op == O_NEG .and. flagged .and. iand(want, not(816)) /= 0) then
        if (i%mem == 2) call trouble('unknown condition', i%at)
        call mov(FB, signed(i%d, sz, FB))      ! 0 - the old value
        call mov(FA, ZR)
      end if
      if (i%op == O_NOT) then
        call i_type(OPI, 4, r, r, -1)
      else if (i%op == O_NEG) then
        call r_type(major, 0, 32, r, ZR, r)
      else
        call i_type(merge(OPI, OPIW, sz == 8), 0, r, r, merge(1, -1, i%op == O_INC))
      end if
      if (i%mem == 2) then
        call store_at(TB, sz, a, off)
      else if (sz == 1) then
        call i_type(OPI, 7, r, r, 255)
      else if (sz == 4) then
        call finish(r, i%op /= O_NOT .or. has(sx, i%d), .false.)
      end if
      if (flagged .and. i%op == O_NEG .and. iand(want, not(816)) /= 0) then
        cat = C_CMP
        fa_now = FA
        fb_now = FB
      else if (flagged) then
        call result_flags(r)
      end if
    case (O_IMUL)
      if (flagged) call trouble('unknown condition', i%at)
      if (i%hasimm) then
        r = RG(max(i%s, 0))
        if (i%mem == 1) then
          call load_int(TB, i, sz, .false.)
          r = TB
        end if
        call load_const(TC, i%imm)
        call r_type(major, 0, 1, d, r, TC)
      else
        r = source(i, sz, TB)
        call r_type(major, 0, 1, d, d, r)
      end if
      if (sz == 4) call finish(d, .true., .false.)
    case (O_SHIFT)
      call shift()
    case (O_CDQ)
      call shift_const(7, RG(EDX), RG(EAX), 8 * sz - 1, sz)
      if (sz == 4) call finish(RG(EDX), .true., .false., EDX)
    case (O_IDIV, O_DIV)
      call divide()
    case (O_PUSH)
      if (i%s == ESP) then
        call mov(TB, SP)
        r = TB
      else
        r = source(i, 8, TB)
      end if
      call push_reg(r)
    case (O_POP)
      call pop_reg(d)
    case (O_LEAVE)
      call i_type(LOAD, 3, TB, RG(EBP), 0)
      call i_type(OPI, 0, SP, RG(EBP), 8)
      call mov(RG(EBP), TB)
    case (O_CALL)
      call call_function(i%aux)
    case (O_CALLI)
      r = source(i, 8, TA)
      if (is_c_call(i)) then
        call mov(TA, r)
        call helper(2)
      else
        call i_type(JALR, 0, RA, r, 0)
      end if
    case (O_MOVS)
      if (sz > 1) then
        call shift_const(4, TB, RG(ECX), merge(3, 2, sz == 8), 8)
      else
        call mov(TB, RG(ECX))
      end if
      call helper(0)
      if (has(live, ECX)) call mov(RG(ECX), ZR)
    case (O_STOS)
      call store_at(RG(EAX), sz, RG(EDI), 0)
      call i_type(OPI, 0, RG(EDI), RG(EDI), sz)
    case (O_REPSTOS)
      if (sz > 1) then
        call shift_const(4, TB, RG(ECX), merge(3, 2, sz == 8), 8)
      else
        call mov(TB, RG(ECX))
      end if
      if (sz == 8) then
        call mov(TC, RG(EAX))
      else if (sz == 4) then
        call shift_const(4, TC, RG(EAX), 32, 8)
        call shift_const(5, TD, TC, 32, 8)
        call r_type(OP, 6, 0, TC, TC, TD)
      else
        call i_type(OPI, 7, TC, RG(EAX), 255)
        do p = 3, 5
          call shift_const(4, TD, TC, ishft(1, p), 8)
          call r_type(OP, 6, 0, TC, TC, TD)
        end do
      end if
      call helper(1)
      if (has(live, ECX)) call mov(RG(ECX), ZR)
    case (O_SYSCALL)                           ! only a0 is changed
      call mov(TB, 10)
      call w(115)
      call mov(17, 10)
      call mov(10, TB)
    case (O_CMOV)
      if (sz /= 8 .and. .not. (sz == 4)) call trouble('unknown instruction', i%at)
      r = source(i, sz, TB)
      if (sz == 4 .and. cat /= C_REAL .and. (fa_now == d .or. fb_now == d)) then     ! d changes before the comparison
        if (fa_now == d) call mov(FA, d)
        if (fb_now == d) call mov(FB, d)
        if (fa_now == d) fa_now = FA
        if (fb_now == d) fb_now = FB
      end if
      if (sz == 4 .and. upper(i%d)) then       ! both values extended with zeros
        if (.not. has(zx, i%d)) call zext(d, d)
      else if (sz == 4) then
        if (.not. has(sx, i%d)) call sext(d, d)
      end if
      call condition(i%aux, i%at, f, a, p)
      q = nob + 1
      call w(0)
      if (sz == 8) then
        call mov(d, r)
      else if (upper(i%d)) then
        if (i%mem == 0 .and. .not. i%hasimm .and. has(zx, max(i%s, 0))) then
          call mov(d, r)
        else
          call zext(d, r)
        end if
      else if (i%mem == 0 .and. .not. i%hasimm .and. .not. has(sx, max(i%s, 0))) then
        call sext(d, r)
      else
        call mov(d, r)
      end if
      ob(q) = b_type(ieor(f, 1), a, p, 4 * (nob - q + 1))
    case (O_SETCC)
      if (i%mem /= 0) d = TB
      call set_bool(i%aux, i%at, d)
      if (i%mem /= 0) then
        call locate(i, a, off)
        call store_at(d, 1, a, off)
      end if
    case (O_BSF, O_BSR)
      if (flagged) call trouble('unknown condition', i%at)
      r = source(i, sz, TB)
      if (sz == 8) call mov(TB, r)
      if (sz == 4) call zext(TB, r)
      call helper(merge(4, 5, i%op == O_BSF))
      call mov(d, TB)
    case (O_LOCK)
      call locked()
    case (O_FENCE)
      call barrier()
    case (O_GETSP)
      call mov(d, 2)
    case (O_SETSP)
      call mov(2, RG(i%s))
    case (O_SETGS)
      call mov(GSR, RG(i%s))
    case (O_LDCSR)                             ! there is no flush to zero
    case (O_JMPI)
      r = source(i, 8, TA)
      call i_type(JALR, 0, ZR, r, 0)
    case default
      call real_one(k, b, flagged)
    end select

  contains

    logical function upper(r)                  ! is the upper half of this register needed behind the instruction?
      integer, intent(in) :: r
      upper = has(high(k), r)
    end function upper

    ! the 4 bytes of r are the result for d. s, z: r is already extended with the sign, with zeros. n: d as a number of x64
    subroutine finish(r, s, z, n)
      integer, intent(in) :: r
      logical, intent(in) :: s, z
      integer, intent(in), optional :: n
      integer :: m, t
      m = i%d
      if (present(n)) m = n
      t = RG(m)
      if (.not. has(live, m)) return
      if (upper(m) .and. .not. z) then
        call zext(t, r)
      else if (.not. upper(m) .and. .not. s) then
        call sext(t, r)
      else
        call mov(t, r)
      end if
    end subroutine finish

    subroutine set_const(v)
      integer(i8), intent(in) :: v
      integer(i8) :: u
      u = v
      if (sz == 1) u = iand(v, 255_i8)
      if (sz == 4) then
        u = iand(v, 4294967295_i8)
        if (.not. upper(i%d) .and. u > 2147483647_i8) u = u - 4294967296_i8
      end if
      call load_const(d, u)
    end subroutine set_const

    subroutine result_flags(r)                 ! the comparison of the result in r (4 bytes: perhaps extended) with 0
      integer, intent(in) :: r
      integer :: q
      logical :: logic
      logic = i%op == O_ALU .and. (i%aux == 1 .or. i%aux == 4 .or. i%aux == 6)      ! else only 4, 5, 8, 9
      if (.not. logic .and. iand(want, not(816)) /= 0) call trouble('unknown condition', i%at)
      q = r
      if (sz == 1) then
        call sext_byte(TB, r)
        q = TB
      else if (sz == 4) then                   ! what finish has left
        if (i%mem == 2) then
          call sext(TB, r)
          q = TB
        else if (upper(i%d)) then
          call sext(TB, r)
          q = TB
        end if
      end if
      call keep(q, ZR, C_RES, k, b)
    end subroutine result_flags

    subroutine alu()
      integer, parameter :: F3(0:6) = [0, 6, 0, 0, 7, 0, 4]
      integer :: r, s, p, q
      logical :: same, before, ext
      integer :: over
      integer(i8) :: v
      same = i%mem == 0 .and. i%s == i%d .and. i%s >= 0
      if (i%aux == 2 .or. (i%aux == 3 .and. .not. same)) call trouble('unknown instruction', i%at)
      if (i%aux == 3) then                     ! sbb r,r: -1 or 0
        if (flagged) call trouble('unknown condition', i%at)
        call set_bool(2, i%at, d)
        call r_type(OP, 0, 32, d, ZR, d)
        if (sz == 4) call finish(d, .true., .false.)
        return
      end if
      if (i%aux == 6 .and. same) then
        call mov(d, ZR)
        if (flagged) call keep(ZR, ZR, C_RES, k, b)
        return
      end if
      if (i%aux == 7) then
        if (i%mem == 2) then
          if (sz == 1) then
            call load_signed_byte(TB, i)
          else
            call load_int(TB, i, sz, .false.)
          end if
          p = TB
        else
          p = signed(i%d, sz, TB)
        end if
        if (i%mem == 1) then                   ! TA and TC may be used for the address
          q = signed_source(i, sz, TE)
        else
          q = signed_source(i, sz, TC)
        end if
        call keep(p, q, C_CMP, k, b)
        return
      end if
      if (i%aux == 1 .and. same) then          ! or r,r: only the flags
        if (sz == 4) call finish(d, has(sx, i%d), has(zx, i%d))
        if (sz == 1) call i_type(OPI, 7, d, d, 255)
        if (flagged) call result_flags(d)
        return
      end if
      before = flagged .and. i%aux == 5 .and. iand(want, not(816)) /= 0        ! not only 4, 5, 8, 9
      r = d
      if (i%mem == 2) then
        if (before) call trouble('unknown condition', i%at)
        call locate(i, a, off)
        call load_at(TB, sz, a, off, .false.)
        r = TB
      end if
      over = 0
      if (flagged .and. i%aux == 0 .and. iand(want, not(816)) /= 0) then
        if (i%mem == 2 .or. sz == 1) call trouble('unknown condition', i%at)
        if (iand(want, not(3)) == 0) over = 1  ! overflow
        if (iand(want, not(12)) == 0) over = 2 ! carry
        if (over == 0) call trouble('unknown condition', i%at)
        call mov(FA, signed(i%d, sz, FA))
        call mov(FB, signed_source(i, sz, FB))
      end if
      if (before) then
        call mov(FA, signed(i%d, sz, FA))
        call mov(FB, signed_source(i, sz, FB))
      end if
      v = i%imm
      ext = .true.
      if (i%hasimm .and. (i%aux == 0 .or. i%aux == 5)) then
        if (i%aux == 5) v = -v
        call add_const(r, r, v, merge(8, 4, sz == 8))
      else if (i%hasimm .and. short12(v)) then
        call i_type(OPI, F3(i%aux), r, r, int(v))
        ext = i%mem == 2
        if (.not. ext) ext = has(sx, i%d) .or. (i%aux == 4 .and. v >= 0)
      else
        s = TC
        if (i%hasimm) then
          call load_const(TC, v)
        else if (i%mem == 1) then
          call load_int(TC, i, sz, .false.)
        else
          s = RG(i%s)
        end if
        if (i%aux == 0) call r_type(major, 0, 0, r, r, s)
        if (i%aux == 5) call r_type(major, 0, 32, r, r, s)
        if (i%aux /= 0 .and. i%aux /= 5) then
          call r_type(OP, F3(i%aux), 0, r, r, s)
          ext = i%mem == 2
          if (.not. ext) ext = has(sx, i%d)
          if (i%mem == 0 .and. .not. i%hasimm) ext = ext .and. has(sx, max(i%s, 0))
        end if
      end if
      if (i%mem == 2) then
        call store_at(TB, sz, a, off)
      else if (sz == 1) then
        call i_type(OPI, 7, r, r, 255)
      else if (sz == 4) then
        call finish(r, ext, i%aux == 4 .and. i%hasimm .and. v >= 0 .and. short12(v))
      end if
      if (over > 0) then
        if (iand(bl(b)%liveout, FLAGS) /= 0) call trouble('unknown condition', i%at)
        call r_type(major, 0, 0, TD, FA, FB)
        if (over == 1) then                    ! the result has another sign than both numbers
          call r_type(OP, 4, 0, FA, FA, TD)
          call r_type(OP, 4, 0, FB, FB, TD)
          call r_type(OP, 7, 0, FA, FA, FB)
          call r_type(OP, 2, 0, FA, FA, ZR)
        else
          call r_type(OP, 3, 0, FA, TD, FA)
        end if
        cat = C_CARRY
        fa_now = FA
      else if (before) then
        cat = C_CMP
        fa_now = FA
        fb_now = FB
      else if (flagged) then
        call result_flags(r)
      end if
    end subroutine alu

    subroutine test()
      integer :: r, s
      logical :: ext
      integer(i8) :: v
      v = i%imm
      if (sz == 1) v = iand(v, 255_i8)
      if (i%mem == 2) then
        if (sz == 1) then
          call load_signed_byte(TB, i)
        else
          call load_int(TB, i, sz, .false.)
        end if
        r = TB
        ext = .true.
      else
        r = d
        ext = sz == 8
        if (sz == 4) ext = has(sx, i%d)
        if (.not. i%hasimm .and. i%s == i%d) then
          call keep(signed(i%d, sz, TB), ZR, C_RES, k, b)
          return
        end if
      end if
      if (i%hasimm) then
        if (short12(v)) then
          call i_type(OPI, 7, TB, r, int(v))
          ext = ext .or. v >= 0
          if (sz == 1) ext = v < 128
        else
          call load_const(TC, v)
          call r_type(OP, 7, 0, TB, r, TC)
          if (sz == 1) ext = .false.
        end if
      else
        s = RG(i%s)
        call r_type(OP, 7, 0, TB, r, s)
        if (sz == 4) ext = ext .and. has(sx, i%s)
        if (sz == 1) ext = .false.
      end if
      if (.not. ext) then
        if (sz == 1) call sext_byte(TB, TB)
        if (sz == 4) call sext(TB, TB)
      end if
      call keep(TB, ZR, C_RES, k, b)
    end subroutine test

    subroutine shift()
      integer :: r, f
      logical :: carry
      if (sz == 1) call trouble('unknown instruction', i%at)
      r = d
      if (i%mem == 2) then
        call locate(i, a, off)
        call load_at(TB, sz, a, off, .false.)
        r = TB
      end if
      carry = flagged .and. iand(want, 12) /= 0
      if (carry) then                          ! the last bit that is lost
        if (iand(want, not(12)) /= 0 .or. i%aux /= 5 .or. .not. i%hasimm) call trouble('unknown condition', i%at)
        call shift_const(5, FA, r, int(i%imm) - 1, 8)
        call i_type(OPI, 7, FA, FA, 1)
      end if
      if (i%hasimm) then
        call shift_const(i%aux, r, r, int(i%imm), sz)
      else
        f = merge(1, 5, i%aux == 4)
        call r_type(major, f, merge(32, 0, i%aux == 7), r, r, RG(i%s))
      end if
      if (i%mem == 2) then
        call store_at(TB, sz, a, off)
      else if (sz == 4) then
        call finish(r, .true., i%aux == 5 .and. i%hasimm .and. iand(i%imm, 31_i8) > 0)
      end if
      if (carry) then
        cat = C_CARRY
        fa_now = FA
        if (iand(bl(b)%liveout, FLAGS) /= 0) call trouble('unknown condition', i%at)
      else if (flagged) then
        call result_flags(r)
      end if
    end subroutine shift

    subroutine divide()
      integer :: r, n, wd, m
      r = source(i, sz, TC)
      if (ntrap == size(trap_jumps)) call trouble('too many divisions', i%at)
      ntrap = ntrap + 1                        ! jump to ebreak: divide error
      n = r
      if (sz == 4 .and. i%mem == 0) then
        if (.not. has(sx, i%s) .and. .not. has(zx, i%s)) then
          call sext(TD, r)
          n = TD
        end if
      end if
      call w(b_type(BNE, n, ZR, 8))
      call w(0)
      trap_jumps(ntrap) = nob
      trap_at(ntrap) = i%at
      n = RG(EAX)
      wd = merge(OP, OPW, sz == 8)
      if (i%op == O_DIV .and. sz == 4) then    ! EDX is the upper half of the dividend
        call shift_const(4, TA, RG(EDX), 32, 8)
        call zext(TB, RG(EAX))
        call r_type(OP, 6, 0, TA, TA, TB)
        n = TA
        wd = OP
        call zext(TC, r)
        r = TC
      end if
      call r_type(wd, merge(4, 5, i%op == O_IDIV), 1, TB, n, r)
      m = TB
      if (has(live, EDX)) then
        call r_type(wd, merge(6, 7, i%op == O_IDIV), 1, RG(EDX), n, r)
        if (sz == 4) call finish(RG(EDX), i%op == O_IDIV, .false., EDX)
      end if
      if (sz == 4) then
        call finish(TB, i%op == O_IDIV, .false., EAX)
      else
        call mov(RG(EAX), TB)
      end if
    end subroutine divide

    subroutine locked()                        ! the operations of the extension A, in the order of all processors
      integer :: f, first, r
      integer, parameter :: AQRL = 3
      if (i%mem == 0) call trouble('unknown instruction', i%at)
      call locate(i, a, off)
      if (off /= 0) then
        call i_type(OPI, 0, TA, a, off)
        a = TA
      end if
      f = merge(3, 2, sz == 8)
      select case (i%aux)
      case (1)
        call load_const(TC, ishft(1_i8, int(i%imm)))
        call r_type(AMO, f, 32 + AQRL, TB, a, TC)          ! amoor
        call shift_const(5, FA, TB, int(i%imm), 8)
        call i_type(OPI, 7, FA, FA, 1)
        cat = C_CARRY
        fa_now = FA
      case (2)
        call r_type(AMO, f, AQRL, TB, a, RG(i%s))          ! amoadd
        call mov(RG(i%s), TB)
        if (sz == 4) call zext(RG(i%s), TB)
        if (flagged) call trouble('unknown condition', i%at)
      case (3)
        r = RG(max(i%s, 0))
        if (i%hasimm) then
          call load_const(TC, i%imm)
          r = TC
        end if
        call r_type(AMO, f, AQRL, ZR, a, r)
        if (flagged) call trouble('unknown condition', i%at)
      case (4)
        call load_const(TC, -1_i8)
        call r_type(AMO, f, AQRL, TB, a, TC)
        if (flagged) then
          call i_type(merge(OPI, OPIW, sz == 8), 0, TB, TB, -1)
          call keep(TB, ZR, C_RES, k, b)
        end if
      case (5)
        r = signed(EAX, sz, TC)
        call mov(FB, r)
        first = nob
        call r_type(AMO, f, 8 + AQRL, TB, a, 0)            ! lr
        call w(b_type(BNE, TB, FB, 12))
        call r_type(AMO, f, 12 + AQRL, TD, a, RG(i%s))     ! sc
        call w(b_type(BNE, TD, ZR, 4 * (first - nob)))
        call mov(FA, TB)
        call mov(RG(EAX), TB)
        if (sz == 4) call zext(RG(EAX), TB)
        cat = C_CMP
        fa_now = FA
        fb_now = FB
      end select
    end subroutine locked
  end subroutine one

  subroutine barrier()
    call w(int(z'0330000F'))                   ! fence rw,rw
  end subroutine barrier

  subroutine lea(i, d)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: d
    integer :: sz, a
    sz = i%sz
    if (i%base < 0 .and. i%idx < 0) then
      if (in_text(i%disp)) then
        call load_const(d, int(slot_of(i%disp), kind=i8))
      else
        call load_const(d, int(i%disp, kind=i8))
      end if
      return
    end if
    if (i%idx < 0) then
      call add_const(d, RG(i%base), int(i%disp, kind=i8), sz)
      return
    end if
    a = RG(i%idx)
    if (i%sc > 0) then
      call shift_const(4, TA, a, i%sc, 8)
      a = TA
    end if
    if (i%base >= 0) then
      call r_type(merge(OP, OPW, sz == 8 .or. i%disp /= 0), 0, 0, d, RG(i%base), a)
      if (i%disp /= 0) call add_const(d, d, int(i%disp, kind=i8), sz)
    else
      call add_const(d, a, int(i%disp, kind=i8), sz)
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

  subroutine helper(n)                         ! one of the pieces of rt/riscv64.s
    integer, intent(in) :: n
    integer :: d
    d = 4 * (helpers + n - nob)
    if (d > -1000000) then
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
    integer :: d, s, a, off, f, c, r, kind
    logical :: both
    i = x(k)
    d = -1
    if (i%d >= 16) d = VR(i%d - 16)
    f = merge(0, 1, i%sz == K_F32)             ! format: real(4), real(8)
    select case (i%op)
    case (O_FMOV)
      both = i%sz == K_V
      if (i%mem == 2) then
        call locate(i, a, off)
        call s_type(STOREF, merge(2, 3, i%sz == K_F32), VR(i%s - 16), a, off)
        if (both .and. VH(i%s - 16) >= 0) then
          call second(a, off)
          call s_type(STOREF, 3, VH(i%s - 16), a, off)
        end if
      else if (i%mem == 1) then
        call locate(i, a, off)
        call i_type(LOADF, merge(2, 3, i%sz == K_F32), d, a, off)
        if (both .and. VH(i%d - 16) >= 0) then
          call second(a, off)
          call i_type(LOADF, 3, VH(i%d - 16), a, off)
        end if
      else
        call vmov(d, VR(i%s - 16))
        if (wide .and. both .and. VH(i%d - 16) >= 0 .and. VH(i%s - 16) >= 0) call vmov(VH(i%d - 16), VH(i%s - 16))
      end if
    case (O_UCOMI)
      if (i%sz == K_F32) call box(i%d, d)
      s = real_source(i, i%sz, VA)
      real4 = i%sz == K_F32
      call keep_reals(d, s)
    case (O_FARITH)
      if (i%sz /= K_F64 .and. i%sz /= K_F32) call trouble('vectors are not supported', i%at)
      if (i%sz == K_F32 .and. i%aux /= int(z'51')) call box(i%d, d)
      s = real_source(i, i%sz, VA)
      select case (i%aux)
      case (int(z'58'))
        call r_type(OPF, 7, f, d, d, s)
      case (int(z'5C'))
        call r_type(OPF, 7, 4 + f, d, d, s)
      case (int(z'59'))
        call r_type(OPF, 7, 8 + f, d, d, s)
      case (int(z'5E'))
        call r_type(OPF, 7, 12 + f, d, d, s)
      case (int(z'51'))
        call r_type(OPF, 7, 44 + f, d, s, 0)
      case (int(z'5D'), int(z'5F'))            ! the second one if not comparable
        if (i%aux == int(z'5D')) call r_type(OPF, 1, 80 + f, TB, d, s)
        if (i%aux == int(z'5F')) call r_type(OPF, 1, 80 + f, TB, s, d)
        call w(b_type(BNE, TB, ZR, 8))
        call vmov(d, s, .true.)
      case default
        call trouble('unknown instruction', i%at)
      end select
    case (O_FLOGIC)
      if (i%aux == 3 .and. i%s == i%d) then
        call r_type(OPF, 0, 121, d, ZR, 0)     ! fmv.d.x
        if (wide .and. VH(i%d - 16) >= 0) call r_type(OPF, 0, 121, VH(i%d - 16), ZR, 0)
        return
      end if
      c = sign_change(i)
      if (c > 0) then
        f = merge(1, 0, c == 1 .or. c == 3)
        if (f == 0) call box(i%d, d)
        call r_type(OPF, merge(1, 2, c <= 2), 16 + f, d, d, d)             ! fsgnjn, fsgnjx
        if (wide) call trouble('vectors are not supported', i%at)
        return
      end if
      call r_type(OPF, 0, 113, TB, d, 0)       ! fmv.x.d
      if (i%mem == 1) then
        call locate(i, a, off)
        call i_type(LOAD, 3, TD, a, off)
      else
        call r_type(OPF, 0, 113, TD, VR(i%s - 16), 0)
      end if
      call logic()
      call r_type(OPF, 0, 121, d, TB, 0)
      if (wide .and. VH(i%d - 16) >= 0) then
        call r_type(OPF, 0, 113, TB, VH(i%d - 16), 0)
        if (i%mem == 1) then
          call second(a, off)
          call i_type(LOAD, 3, TD, a, off)
        else
          if (VH(i%s - 16) < 0) call trouble('vectors are not supported', i%at)
          call r_type(OPF, 0, 113, TD, VH(i%s - 16), 0)
        end if
        call logic()
        call r_type(OPF, 0, 121, VH(i%d - 16), TB, 0)
      end if
    case (O_FCMP)
      if (i%sz /= K_F64 .and. i%sz /= K_F32) call trouble('vectors are not supported', i%at)
      if (i%sz == K_F32) call box(i%d, d)
      s = real_source(i, i%sz, VA)
      real4 = i%sz == K_F32
      c = iand(i%aux, 7)                       ! 0 equal, 1 less, 2 less or equal, 3 not comparable, 4 to 7 the opposite
      if (iand(c, 3) == 3) then
        call compare(2, TB, d, d)
        call compare(2, TD, s, s)
        call r_type(OP, 7, 0, TB, TB, TD)
        c = ieor(c, 4)
      else
        call compare(2 - iand(c, 3), TB, d, s)
      end if
      if (c >= 4) then
        call i_type(OPI, 0, TB, TB, -1)
      else
        call r_type(OP, 0, 32, TB, ZR, TB)
      end if
      call r_type(OPF, 0, 121, d, TB, 0)
    case (O_I2F)
      s = source(i, i%sz, TB)
      call r_type(OPF, 7, 104 + merge(1, 0, i%aux == K_F64), d, s, merge(2, 0, i%sz == 8))
    case (O_F2I)                               ! x64 gives the smallest number if the result does not fit
      kind = merge(K_F32, K_F64, i%aux == K_F32)
      s = real_source(i, kind, VA)
      r = RG(i%d)
      call r_type(OPF, 1, 96 + merge(0, 1, kind == K_F32), r, s, 2)        ! toward zero, to 8 bytes
      if (i%sz == 8) then
        call i_type(OPI, 0, TB, r, 1)          ! the largest number: one more is the smallest
        call r_type(OP, 2, 0, TB, TB, r)
        call r_type(OP, 0, 0, r, r, TB)
      else
        call sext(TB, r)
        call w(b_type(BEQ, TB, r, 8))
        call u_type(LUI, r, 524288)
        if (has(high(k), i%d)) call zext(r, r)
      end if
    case (O_FCVT)
      select case (i%aux)
      case (K_F64)
        s = real_source(i, K_F64, VA)
        call r_type(OPF, 7, 32, d, s, 1)
      case (K_F32)
        s = real_source(i, K_F32, VA)
        call r_type(OPF, 0, 33, d, s, 0)
      case default
        call trouble('vectors are not supported', i%at)
      end select
    case (O_MOVMSK)
      s = i%s - 16
      r = RG(i%d)
      call r_type(OPF, 0, 113, r, VR(s), 0)
      if (i%aux == 2) then
        call shift_const(5, r, r, 63, 8)
      else
        call shift_const(5, TB, r, 63, 8)
        call shift_const(5, r, r, 31, 8)
        call i_type(OPI, 7, r, r, 1)
        call shift_const(4, TB, TB, 1, 8)
        call r_type(OP, 6, 0, r, r, TB)
      end if
      if (wide .and. VH(s) >= 0) call trouble('vectors are not supported', i%at)
    case (O_X2R)
      if (i%mem /= 0) then
        call locate(i, a, off)
        call s_type(STOREF, merge(3, 2, i%sz == 8), VR(i%s - 16), a, off)
      else
        call r_type(OPF, 0, 112 + merge(1, 0, i%sz == 8), RG(i%d), VR(i%s - 16), 0)
        if (i%sz == 4 .and. has(high(k), i%d)) call zext(RG(i%d), RG(i%d))
      end if
    case (O_R2X)
      if (i%mem == 1) then
        call locate(i, a, off)
        call i_type(LOADF, merge(3, 2, i%sz == 8), d, a, off)
      else
        call r_type(OPF, 0, 120 + merge(1, 0, i%sz == 8), d, RG(i%s), 0)
      end if
    case default
      call trouble('vectors are not supported', i%at)
    end select

  contains

    subroutine logic()
      if (i%aux == 0) call r_type(OP, 7, 0, TB, TB, TD)
      if (i%aux == 1) then                     ! not d and s
        call i_type(OPI, 4, TB, TB, -1)
        call r_type(OP, 7, 0, TB, TB, TD)
      end if
      if (i%aux == 2) call r_type(OP, 6, 0, TB, TB, TD)
      if (i%aux == 3) call r_type(OP, 4, 0, TB, TB, TD)
    end subroutine logic

    subroutine second(a, off)                  ! the address 8 bytes further
      integer, intent(inout) :: a, off
      if (off > 2039) then
        call i_type(OPI, 0, TA, a, 8)
        a = TA
      else
        off = off + 8
      end if
    end subroutine second

    subroutine keep_reals(p, q)                ! as subroutine keep
      integer, intent(in) :: p, q
      logical :: next
      cat = C_REAL
      fa_now = FX
      fb_now = FY
      if (.not. flagged) return
      next = k < bl(b)%last
      if (next) next = has(x(k+1)%use, 32) .and. .not. has(after(k+1), 32)
      if (next) next = x(k+1)%op == O_JCC .or. x(k+1)%op == O_SETCC .or. x(k+1)%op == O_CMOV
      if (next) then
        fa_now = p
        fb_now = q
      else
        call vmov(FX, p)
        call vmov(FY, q)
      end if
    end subroutine keep_reals
  end subroutine real_one

  subroutine vmov(d, s, always)
    integer, intent(in) :: d, s
    logical, intent(in), optional :: always
    if (d /= s .or. present(always)) call r_type(OPF, 0, 17, d, s, s)      ! fsgnj.d
  end subroutine vmov

  ! ---------------------------------------------------------------- one function
  subroutine translate(f)
    integer, intent(in) :: f
    logical :: done(nbl)
    integer :: b, k, n, next, first, sorted(nbl), pos(nbl), lowest, before, calls_before, d, pairs_before
    logical :: again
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
      if (x(k)%op == O_FMOV .and. x(k)%sz == K_V .and. x(k)%mem /= 0) then
        if (VH(max(x(k)%d, x(k)%s) - 16) >= 0) wide = .true.
      end if
    end do
    before = nob
    calls_before = ncalls
    pairs_before = nrv_pairs
    do
      nob = before
      ncalls = calls_before
      nrv_pairs = pairs_before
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
      njumps = 0
      ntrap = 0
      first = bl(1)%first
      call note_place(x(first)%at)
      if (fu(f)%landing == 2) then
        call u_type(AUIPC, TA, 0)              ! t0: behind the next jump
        call i_type(OPI, 0, TA, TA, 16)
        call w(0)
        call w(0)
        call far_jump(ZR, TB, nob - 1, 4 * (helpers + 3 - nob + 2))
      end if
      if (fu(f)%landing /= 1 .and. x(first)%op /= O_GETSP) call push_reg(RA)
      done = .false.
      lowest = 1
      b = 1
      do n = 1, nbl
        done(b) = .true.
        place(b) = nob
        cat = iand(bl(b)%rpo, 15)
        real4 = bl(b)%rpo > 15
        fa_now = merge(FX, FA, cat == C_REAL)
        fb_now = merge(FY, FB, cat == C_REAL)
        sx = sx_in(b)
        zx = zx_in(b)
        raw = raw_in(b)
        next = following(b)
        do k = bl(b)%first, bl(b)%last
          call note_place(x(k)%at)
          select case (x(k)%op)
          case (O_JMP)
            if (next /= bl(b)%s1) call jump(bl(b)%s1)
          case (O_JCC)
            call jump_if(x(k), bl(b)%s1)
          case (O_JCXZ)
            d = RG(ECX)
            if (x(k)%sz /= 8) then
              if (.not. (has(sx, ECX) .or. has(zx, ECX))) then
                call sext(TB, d)
                d = TB
              end if
            end if
            call branch_to(BEQ, d, ZR, bl(b)%s1)
          case (O_RET)
            call pop_reg(RA)
            call i_type(JALR, 0, ZR, RA, 0)
          case (O_TRAP)
            call w(0)
          case default
            call one(k, b)
          end select
          call extended(x(k), high(k))
        end do
        if (bl(b)%s2 > 0 .and. next /= bl(b)%s2) call jump(bl(b)%s2)
        b = next
        if (b == 0) exit
      end do
      if (ntrap > 0 .and. rv_traceback) then   ! one for each test, so that the traceback knows the place
        do k = 1, ntrap
          ob(trap_jumps(k)) = j_type(ZR, 4 * (nob - trap_jumps(k) + 1))
          call note_place(trap_at(k))
          call w(int(z'00100073'))
          call w(int(z'0000DF90'))
        end do
      else if (ntrap > 0) then
        do k = 1, ntrap
          ob(trap_jumps(k)) = j_type(ZR, 4 * (nob - trap_jumps(k) + 1))
        end do
        call w(int(z'00100073'))               ! ebreak and a mark, see rt/linux.asm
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
  ! see arm_module; pieces: the bytes of rt/riscv64.s
  subroutine note_place(at)                    ! the next instruction comes from the x64 instruction at at
    integer, intent(in) :: at
    integer, allocatable :: t(:,:)
    if (.not. rv_traceback) return
    if (nrv_pairs > 0) then
      if (rv_pairs(1, nrv_pairs) == nob) then  ! the one before has no instructions of its own
        rv_pairs(2, nrv_pairs) = at
        return
      end if
    end if
    if (.not. allocated(rv_pairs)) allocate(rv_pairs(2, 65536))
    if (nrv_pairs == size(rv_pairs, dim=2)) then
      allocate(t(2, 2 * nrv_pairs))
      t(:, 1:nrv_pairs) = rv_pairs
      call move_alloc(t, rv_pairs)
    end if
    nrv_pairs = nrv_pairs + 1
    rv_pairs(:, nrv_pairs) = [nob, at]
  end subroutine note_place

  subroutine riscv_module(code, base, list, from, to, entry_list, places, at, pre, dat, lib_from, lib_to, pieces, par, &
                          code_first, first, b)
    character(len=1), target, intent(inout) :: code(:)
    integer, intent(in) :: base, list(:,:), from, to, entry_list(:), places(:), at(:), lib_from, lib_to, par, code_first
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
    table_at = code_first
    slot_words = 2
    parts_at = par
    parts_to = 0
    if (par > 0) parts_to = par + parv_size
    code_at = code_first
    native = .true.
    target_option = '-riscv64'
    near = tsize < 300000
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
    ! --- the table of jumps, rt/riscv64.s, the functions
    nob = 0
    do k = 1, 2 * (nslot + 1)
      call w(0)
    end do
    helpers = nob
    do k = 1, size(pieces), 4
      call w(ior(ior(iachar(pieces(k)), ishft(iachar(pieces(k+1)), 8)), &
                 ior(ishft(iachar(pieces(k+2)), 16), ishft(iachar(pieces(k+3)), 24))))
    end do
    allocate(start_of(nfu))
    first = here()
    call w(0)
    call w(0)
    j = nob
    do f = 2, nfu
      call collect(fu(f)%at)
      call translate(f)
    end do
    call far_jump(ZR, TB, j - 1, 4 * (start_of(start) - j + 2))
    do k = 1, ncalls
      s = 4 * (start_of(calls(2, k)) - calls(1, k) + 1)
      if (near) then
        if (abs(s) > 1048000) call trouble('internal error: a call is too far', 0)
        ob(calls(1, k)) = j_type(RA, s)
      else
        call far_jump(RA, RA, calls(1, k), s)
      end if
    end do
    do f = 2, nfu
      if (fu(f)%slot > 0) call far_jump(ZR, TB, 2 * fu(f)%slot + 1, 4 * (start_of(f) - 2 * fu(f)%slot))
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
  end subroutine riscv_module
end module m_riscv64
