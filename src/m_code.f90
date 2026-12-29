! m_code - the finished x64 code of a program as an intermediate form: instructions, blocks, functions
!
! Used by m_wasm (WebAssembly) and m_arm64 (AArch64), which translate the code of a Linux program (rt/rtx64.asm, the library,
! the procedures) to other processors. So there is only one code generator, and all processors calculate the same.
!
! 1. collect_all: functions are what is reached from the start, from calls and from addresses of procedures. For each of
!    them the registers that are used and changed are noted.
! 2. solve: which registers does a function need from its caller (parameters), which ones does it give back (results)?
!    RBP, R10 to R15 and XMM10 to XMM15 belong to every function alone: the convention of enfor. Procedures in Fortran
!    have their arguments on the stack and a result in RAX or XMM0; other registers may be read, but only garbage.
module m_code
  implicit none
  public

  integer, parameter :: i8 = selected_int_kind(18)
  character(len=8) :: target_option = '-wasm'  ! for messages
  logical :: native = .false.                  ! for a real processor: with threads, C functions, saved registers
  integer :: slot_words = 1                    ! length of the entries of the table of jumps
  integer :: table_at = 0, parts_at = 0, parts_to = 0        ! of the table of jumps; of rt/par64.asm
  integer :: imports_from = 0, imports_to = 0  ! addresses of the words with the addresses of C functions
  integer, parameter :: EAX = 0, ECX = 1, EDX = 2, EBX = 3, ESP = 4, EBP = 5, ESI = 6, EDI = 7
  ! ---- instructions; x: general registers 0 to 15, 16 to 31: XMM registers
  integer, parameter :: O_MOV = 1, O_MOVZX = 2, O_MOVSXD = 3, O_LEA = 4, O_ALU = 5, O_TEST = 6, O_INC = 7, O_DEC = 8, &
    O_NEG = 9, O_NOT = 10, O_IMUL = 11, O_SHIFT = 12, O_CDQ = 13, O_IDIV = 14, O_DIV = 15, O_PUSH = 16, O_POP = 17, &
    O_LEAVE = 18, O_RET = 19, O_CALL = 20, O_CALLI = 21, O_JMP = 22, O_JCC = 23, O_JCXZ = 24, O_MOVS = 25, O_STOS = 26, &
    O_REPSTOS = 27, O_SYSCALL = 28, O_TRAP = 29, O_NOP = 30, O_CMOV = 31, O_BSF = 32, O_BSR = 33, O_SETCC = 34
  integer, parameter :: O_FMOV = 40, O_FARITH = 41, O_FLOGIC = 42, O_FCMP = 43, O_UCOMI = 44, O_I2F = 45, O_F2I = 46, &
    O_FCVT = 47, O_SHUFFLE = 48, O_MOVMSK = 49, O_PSHIFT = 50, O_PARITH = 51, O_X2R = 52, O_R2X = 53, O_CVTDQ = 54
  ! only for native code, see `native`: jump to an address, operations of several threads (aux: 1 test and set a bit,
  ! 2 exchange and add, 3 add, 4 subtract 1, 5 compare and exchange), order of memory; the stack pointer of the processor
  ! and the place of the data of a thread (they are written as rdfsbase, wrfsbase, wrgsbase in rt/*.asm); the control
  ! register of the real numbers; the two kinds of special entries, see landing
  integer, parameter :: O_JMPI = 60, O_LOCK = 61, O_FENCE = 62, O_GETSP = 63, O_SETSP = 64, O_SETGS = 65, O_LDCSR = 66, &
    O_LANDING = 67, O_CENTRY = 68
  type :: ins_t
    integer :: op = 0, sz = 0, aux = 0         ! sz: bytes of an integer, or 1 real(8), 2 real(4), 3 vector (kinds below)
    integer :: d = -1, s = -1                  ! registers
    integer :: mem = 0                         ! 1: the source is in memory, 2: the destination
    integer :: base = -1, idx = -1, sc = 0, disp = 0
    logical :: hasimm = .false., gs = .false.  ! gs: memory relative to the data of the thread
    logical :: addr = .false.                  ! the immediate is a static address (macOS: make it position independent)
    logical :: daddr = .false.                 ! the same for disp
    integer(i8) :: imm = 0
    integer :: at = 0, next = 0, target = 0
    integer(i8) :: use = 0, def = 0
  end type ins_t
  integer(i8), parameter :: FLAGS = 4294967296_i8          ! bit 32 of a set of registers
  integer(i8), parameter :: ALLREGS = 4294967295_i8
  integer(i8), parameter :: OWN = 4227922976_i8            ! RBP, R10-R15, XMM10-XMM15: FC00FC20h
  ! kinds of the value in an XMM register; each kind has its own local variable
  integer, parameter :: K_NONE = 0, K_F64 = 1, K_F32 = 2, K_V = 3, K_ZERO = 4

  ! ---- the program
  character(len=1), pointer :: text(:) => null()
  integer :: tbase = 0, tsize = 0
  type :: func_t
    integer :: at = 0, first = 0, n = 0        ! its pieces
    integer :: slot = 0                        ! number in the table, 0: none
    integer(i8) :: params = 0, results = 0, may = 0
    integer(i8) :: max_p = 0, max_r = 0        ! the most that the convention allows
    integer :: sig = 0
    integer :: landing = 0                     ! 1: one gets there by a jump, not a call; 2: called by C functions
  end type func_t
  type(func_t), allocatable :: fu(:)           ! fu(1): stands for every call through an address
  integer :: nfu = 0, nslot = 0
  integer, allocatable :: hash(:)              ! address of a function -> number
  integer :: fortran_from = 0, fortran_to = 0  ! addresses of the procedures in Fortran
  integer, allocatable :: entries(:)           ! those that get arguments in registers, see m_rt
  integer(i8), parameter :: C_ARGS = 16712647_i8           ! RDI, RSI, RDX, RCX, R8, R9, RAX, XMM0-XMM7
  integer(i8), parameter :: LINK = 4, RESULT = 65537_i8               ! RDX; RAX and XMM0
  type :: piece_t                              ! instructions up to a jump or call
    integer(i8) :: use = 0, def = 0, live = 0  ! live: behind it
    integer :: call = 0, s1 = 0, s2 = 0
    logical :: ret = .false.
  end type piece_t
  type(piece_t), allocatable :: pc(:)
  integer :: npc = 0

  ! ---- the function that is translated
  type(ins_t), allocatable :: x(:)
  integer(i8), allocatable :: after(:)         ! registers that are needed behind an instruction
  integer :: nx = 0

  ! ---- which immediates are static addresses (set by m_emit write_mac for macOS). An immediate whose 4-byte field
  !      starts at a marked offset of the code buffer is an address (from a fixup of the program's own code). In the
  !      runtime blob (offset < addr_split), where there are no such fixups, an immediate in [addr_lo, addr_hi) is one.
  logical :: addr_mac = .false.
  logical, allocatable :: addr_mark(:)         ! per byte of the code buffer (0-based offset)
  integer :: addr_split = 0                    ! blob/program boundary (= rtlen) in the code buffer
  integer(i8) :: addr_lo = 0, addr_hi = 0      ! the blob's address range
  type :: block_t
    integer :: at = 0, first = 0, last = 0
    integer :: s1 = 0, s2 = 0                  ! next blocks: where it jumps to, and the following one
    integer :: rpo = 0, idom = 0, preds = 0, child = 0, sister = 0, flagcat = 0
    logical :: head = .false.                  ! of a loop
    integer(i8) :: use = 0, def = 0, livein = 0, liveout = 0
    integer(i8) :: kinds = 0                   ! 3 bits for each XMM register
    logical :: seen = .false.
  end type block_t
  type(block_t), allocatable :: bl(:)
  integer :: nbl = 0
  integer, allocatable :: order(:)
  integer :: norder = 0
  integer, allocatable :: at_block(:)          ! hash table: address -> block

  integer :: framed = -1                       ! size of the frame of an ordinary procedure, else -1
  integer :: framed_by = 0                     ! instruction that makes it
  integer(i8) :: strange = 0                   ! registers of the caller that are only saved
  integer, parameter :: SIGN_AT = 4198464      ! constants of the runtime library, see rt/rtx64.asm; for -esp32p4 with
                                               ! another base, see image_shift in m_emit

contains

  ! ---------------------------------------------------------------- bytes
  integer function byte(at)
    integer, intent(in) :: at
    if (at < tbase .or. at >= tbase + tsize) call trouble('code outside of the program', at)
    byte = iachar(text(at - tbase + 1))
  end function byte

  integer function long(at)
    integer, intent(in) :: at
    long = ior(ior(byte(at), ishft(byte(at + 1), 8)), ior(ishft(byte(at + 2), 16), ishft(byte(at + 3), 24)))
  end function long

  integer function short(at)                   ! one byte with sign
    integer, intent(in) :: at
    short = byte(at)
    if (short > 127) short = short - 256
  end function short

  subroutine trouble(what, at)
    character(len=*), intent(in) :: what
    integer, intent(in) :: at
    character(len=8) :: h
    write(h, '(z8)') at
    write(*, '(6a)') 'enfor: internal error (', trim(target_option), '): ', what, ' at ', trim(adjustl(h))
    stop 3, quiet=.true.
  end subroutine trouble

  pure integer(i8) function bit(r)
    integer, intent(in) :: r
    bit = 0
    if (r >= 0) bit = ishft(1_i8, r)
  end function bit

  pure logical function has(set, r)
    integer(i8), intent(in) :: set
    integer, intent(in) :: r
    has = btest(set, r)
  end function has

  pure integer(i8) function without(a, b)
    integer(i8), intent(in) :: a, b
    without = iand(a, not(b))
  end function without

  ! ---------------------------------------------------------------- one x64 instruction
  subroutine decode(start, i)
    integer, intent(in) :: start
    type(ins_t), intent(out) :: i
    integer :: p, rex, op, pre, md, reg, rm, w, k, sz
    logical :: p66, short_address, locked, gs
    integer(i8) :: m
    i = ins_t()
    i%at = start
    p = start
    rex = 0
    pre = 0
    p66 = .false.
    short_address = .false.
    locked = .false.
    gs = .false.
    do
      op = byte(p)
      p = p + 1
      select case (op)
      case (int(z'66'))
        p66 = .true.
      case (int(z'67'))
        short_address = .true.
      case (int(z'F2'), int(z'F3'))
        pre = op
      case (int(z'F0'))
        locked = .true.
      case (int(z'65'))
        gs = .true.
      case (int(z'40'):int(z'4F'))
        rex = op
      case default
        exit
      end select
    end do
    w = merge(8, 4, btest(rex, 3))
    if (p66 .and. w == 4) w = 2
    sz = w
    if (op /= int(z'0F')) then
      if (p66) call trouble('unknown instruction', start)
      select case (op)
      case (0:63)
        if (iand(op, 7) > 5) call trouble('unknown instruction', start)
        i%op = O_ALU
        i%aux = op / 8
        if (.not. btest(op, 0)) sz = 1
        select case (iand(op, 7))
        case (0, 1)
          call modrm(.true., sz == 1)
          i%s = reg
        case (2, 3)
          call modrm(.false., sz == 1)
          i%d = reg
        case (4)
          i%d = EAX
          call immediate(1)
        case (5)
          i%d = EAX
          call immediate(4)
        end select
      case (int(z'50'):int(z'57'))
        i%op = O_PUSH
        i%s = iand(op, 7) + merge(8, 0, btest(rex, 0))
      case (int(z'58'):int(z'5F'))
        i%op = O_POP
        i%d = iand(op, 7) + merge(8, 0, btest(rex, 0))
      case (int(z'63'))
        i%op = O_MOVSXD
        call modrm(.false., .false.)
        i%d = reg
      case (int(z'68'))
        i%op = O_PUSH
        call immediate(4)
      case (int(z'6A'))
        i%op = O_PUSH
        call immediate(1)
      case (int(z'69'), int(z'6B'))
        i%op = O_IMUL
        call modrm(.false., .false.)
        i%d = reg
        call immediate(merge(4, 1, op == int(z'69')))
      case (int(z'70'):int(z'7F'))
        i%op = O_JCC
        i%aux = iand(op, 15)
        i%target = p + 1 + short(p)
        p = p + 1
      case (int(z'80'), int(z'81'), int(z'83'))
        if (op == int(z'80')) sz = 1
        i%op = O_ALU
        call modrm(.true., sz == 1)
        i%aux = iand(reg, 7)
        call immediate(merge(4, 1, op == int(z'81')))
      case (int(z'84'), int(z'85'))
        if (op == int(z'84')) sz = 1
        i%op = O_TEST
        call modrm(.true., sz == 1)
        i%s = reg
      case (int(z'88'), int(z'89'))
        if (op == int(z'88')) sz = 1
        i%op = O_MOV
        call modrm(.true., sz == 1)
        i%s = reg
      case (int(z'8A'), int(z'8B'))
        if (op == int(z'8A')) sz = 1
        i%op = O_MOV
        call modrm(.false., sz == 1)
        i%d = reg
      case (int(z'8D'))
        i%op = O_LEA
        call modrm(.false., .false.)
        i%d = reg
      case (int(z'90'))
        i%op = O_NOP
      case (int(z'98'))                        ! cdqe
        i%op = O_MOVSXD
        i%d = EAX
        i%s = EAX
      case (int(z'99'))
        i%op = O_CDQ
      case (int(z'A4'), int(z'A5'))
        if (pre == 0) call trouble('unknown instruction', start)
        if (op == int(z'A4')) sz = 1
        i%op = O_MOVS
      case (int(z'AA'), int(z'AB'))
        if (op == int(z'AA')) sz = 1
        i%op = merge(O_REPSTOS, O_STOS, pre /= 0)
        pre = 0
      case (int(z'A8'))
        sz = 1
        i%op = O_TEST
        i%d = EAX
        call immediate(1)
      case (int(z'A9'))
        i%op = O_TEST
        i%d = EAX
        call immediate(4)
      case (int(z'B0'):int(z'B7'))
        sz = 1
        i%op = O_MOV
        i%d = iand(op, 7) + merge(8, 0, btest(rex, 0))
        if (rex == 0 .and. i%d > 3) call trouble('unknown register', start)
        call immediate(1)
      case (int(z'B8'):int(z'BF'))
        i%op = O_MOV
        i%d = iand(op, 7) + merge(8, 0, btest(rex, 0))
        if (w == 8) then
          m = iand(int(long(p), kind=i8), 4294967295_i8)
          i%imm = ior(m, ishft(int(long(p + 4), kind=i8), 32))
          i%hasimm = .true.
          call mark_addr(p)
          p = p + 8
        else
          call immediate(4)
        end if
      case (int(z'C0'), int(z'C1'), int(z'D0'):int(z'D3'))
        if (.not. btest(op, 0)) sz = 1
        i%op = O_SHIFT
        call modrm(.true., sz == 1)
        i%aux = iand(reg, 7)
        if (op <= int(z'C1')) then
          call immediate(1)
        else if (op <= int(z'D1')) then
          i%hasimm = .true.
          i%imm = 1
        else
          i%s = ECX
        end if
        if (i%aux /= 4 .and. i%aux /= 5 .and. i%aux /= 7) call trouble('unknown shift', start)
      case (int(z'C3'))
        i%op = O_RET
      case (int(z'C6'), int(z'C7'))
        if (op == int(z'C6')) sz = 1
        i%op = O_MOV
        call modrm(.true., sz == 1)
        call immediate(merge(1, 4, sz == 1))
      case (int(z'C9'))
        i%op = O_LEAVE
      case (int(z'CC'))
        i%op = O_TRAP
      case (int(z'E3'))
        i%op = O_JCXZ
        if (short_address) sz = 4
        if (.not. short_address) sz = 8
        i%target = p + 1 + short(p)
        p = p + 1
      case (int(z'E8'), int(z'E9'))
        i%op = merge(O_CALL, O_JMP, op == int(z'E8'))
        i%target = p + 4 + long(p)
        p = p + 4
      case (int(z'EB'))
        i%op = O_JMP
        i%target = p + 1 + short(p)
        p = p + 1
      case (int(z'F6'), int(z'F7'))
        if (op == int(z'F6')) sz = 1
        call modrm(.true., sz == 1)
        select case (iand(reg, 7))
        case (0)
          i%op = O_TEST
          call immediate(merge(1, 4, sz == 1))
        case (2)
          i%op = O_NOT
        case (3)
          i%op = O_NEG
        case (6, 7)
          i%op = merge(O_DIV, O_IDIV, iand(reg, 7) == 6)
          i%s = i%d
          i%d = -1
          if (i%mem /= 0) i%mem = 1
        case default
          call trouble('unknown instruction', start)
        end select
      case (int(z'FC'))
        i%op = O_NOP
      case (int(z'FE'), int(z'FF'))
        if (op == int(z'FE')) sz = 1
        call modrm(.true., sz == 1)
        select case (iand(reg, 7))
        case (0)
          i%op = O_INC
        case (1)
          i%op = O_DEC
        case (2, 4, 6)
          i%op = merge(O_CALLI, O_PUSH, iand(reg, 7) == 2)
          if (iand(reg, 7) == 4) i%op = O_JMPI
          i%s = i%d
          i%d = -1
          if (i%mem /= 0) i%mem = 1
          sz = 8
        case default
          call trouble('unknown instruction', start)
        end select
      case default
        call trouble('unknown instruction', start)
      end select
    else
      op = byte(p)
      p = p + 1
      if (sz == 2) sz = 4
      k = K_V                                  ! usual meaning of the prefixes
      if (pre == int(z'F2')) k = K_F64
      if (pre == int(z'F3')) k = K_F32
      select case (op)
      case (int(z'05'))
        i%op = O_SYSCALL
      case (int(z'0B'))
        i%op = O_TRAP
      case (int(z'1E'))                        ! endbr64, endbr32
        i%op = merge(O_LANDING, O_CENTRY, byte(p) == int(z'FA'))
        p = p + 1
        pre = 0
      case (int(z'AE'))
        call modrm(.true., .false.)
        select case (iand(reg, 7))
        case (0)
          i%op = O_GETSP
        case (2)
          i%op = O_LDCSR
          if (pre /= 0) i%op = O_SETSP
          if (i%mem /= 0) i%mem = 1
        case (3)
          i%op = O_SETGS
        case (6)
          i%op = O_FENCE
          i%d = -1
        case default
          call trouble('unknown instruction', start)
        end select
        if (i%op == O_SETSP .or. i%op == O_SETGS) then
          i%s = i%d
          i%d = -1
        end if
      case (int(z'BA'))
        call modrm(.true., .false.)
        call immediate(1)
        if (iand(reg, 7) /= 5 .or. .not. locked) call trouble('unknown instruction', start)
        i%op = O_LOCK
        i%aux = 1
      case (int(z'C1'), int(z'B1'))
        if (.not. locked) call trouble('unknown instruction', start)
        i%op = O_LOCK
        call modrm(.true., .false.)
        i%s = reg
        i%aux = merge(2, 5, op == int(z'C1'))
      case (int(z'10'), int(z'28'))
        i%op = O_FMOV
        call modrm(.false., .false.)
        call vector_operands()
        sz = k
        if (i%mem == 0 .and. k /= K_V) call trouble('unknown instruction', start)
      case (int(z'11'), int(z'29'))
        i%op = O_FMOV
        call modrm(.true., .false.)
        i%s = reg + 16
        sz = k
        if (i%mem == 0) then
          if (k /= K_V) call trouble('unknown instruction', start)
          i%d = i%d + 16
        end if
      case (int(z'12'), int(z'16'), int(z'14'), int(z'15'), int(z'C6'), int(z'70'))
        i%op = O_SHUFFLE                       ! aux: code + 256 * (real(8) or integers)
        call modrm(.false., .false.)
        if ((op == int(z'12') .or. op == int(z'16')) .and. (i%mem /= 0 .or. p66)) call trouble('unknown instruction', start)
        call vector_operands()
        i%aux = op + merge(256, 0, p66)
        if (op == int(z'C6') .or. op == int(z'70')) call immediate(1)
        i%imm = iand(i%imm, 255_i8)
      case (int(z'2A'))
        i%op = O_I2F
        call modrm(.false., .false.)
        i%d = reg + 16
        i%aux = k
      case (int(z'2C'), int(z'2D'))
        if (op == int(z'2D')) call trouble('unknown instruction', start)
        i%op = O_F2I
        call modrm(.false., .false.)
        i%d = reg
        if (i%s >= 0) i%s = i%s + 16
        i%aux = k
      case (int(z'2E'), int(z'2F'))
        i%op = O_UCOMI
        call modrm(.false., .false.)
        call vector_operands()
        sz = merge(K_F64, K_F32, p66)
      case (int(z'40'):int(z'4F'))
        i%op = O_CMOV
        i%aux = iand(op, 15)
        call modrm(.false., .false.)
        i%d = reg
      case (int(z'50'))
        i%op = O_MOVMSK
        call modrm(.false., .false.)
        i%d = reg
        i%s = i%s + 16
        i%aux = merge(2, 4, p66)
      case (int(z'51'), int(z'58'), int(z'59'), int(z'5C'):int(z'5F'))
        i%op = O_FARITH
        call modrm(.false., .false.)
        call vector_operands()
        i%aux = op
        sz = k
        if (k == K_V) sz = merge(4, 3, p66)    ! 3: single precision
      case (int(z'54'):int(z'57'), int(z'EF'), int(z'DB'), int(z'EB'), int(z'DF'))
        i%op = O_FLOGIC                        ! aux: 0 and 1 andnot 2 or 3 xor
        call modrm(.false., .false.)
        call vector_operands()
        i%aux = iand(op, 3)
        if (op == int(z'DB')) i%aux = 0
        if (op == int(z'DF')) i%aux = 1
        if (op == int(z'EB')) i%aux = 2
      case (int(z'5A'))
        i%op = O_FCVT
        call modrm(.false., .false.)
        call vector_operands()
        i%aux = k
        if (k == K_V) i%aux = merge(4, 3, p66)
      case (int(z'5B'), int(z'E6'))
        i%op = O_CVTDQ
        call modrm(.false., .false.)
        call vector_operands()
        i%aux = op
        if (pre /= 0) i%aux = i%aux + 256
        if (p66) i%aux = i%aux + 512
      case (int(z'6E'))
        i%op = O_R2X
        call modrm(.false., .false.)
        i%d = reg + 16
      case (int(z'7E'))
        if (pre /= 0) call trouble('unknown instruction', start)
        i%op = O_X2R
        call modrm(.true., .false.)
        i%s = reg + 16
      case (int(z'72'), int(z'73'))
        i%op = O_PSHIFT
        call modrm(.true., .false.)
        i%d = i%d + 16
        i%aux = 4 * iand(reg, 7) + merge(1, 0, op == int(z'73'))      ! 2 right, 4 right with the sign, 6 left
        call immediate(1)
      case (int(z'D4'), int(z'FB'), int(z'FA'), int(z'FE'))
        i%op = O_PARITH
        call modrm(.false., .false.)
        call vector_operands()
        i%aux = op
      case (int(z'80'):int(z'8F'))
        i%op = O_JCC
        i%aux = iand(op, 15)
        i%target = p + 4 + long(p)
        p = p + 4
      case (int(z'90'):int(z'9F'))
        i%op = O_SETCC
        i%aux = iand(op, 15)
        sz = 1
        call modrm(.true., .true.)
      case (int(z'AF'))
        i%op = O_IMUL
        call modrm(.false., .false.)
        i%d = reg
      case (int(z'B6'))
        i%op = O_MOVZX
        call modrm(.false., .true.)
        i%d = reg
      case (int(z'BC'), int(z'BD'))
        i%op = merge(O_BSF, O_BSR, op == int(z'BC'))
        call modrm(.false., .false.)
        i%d = reg
      case (int(z'C2'))
        i%op = O_FCMP
        call modrm(.false., .false.)
        call vector_operands()
        sz = k
        if (k == K_V) sz = merge(4, 3, p66)
        i%aux = byte(p)
        p = p + 1
      case default
        call trouble('unknown instruction', start)
      end select
      pre = 0
    end if
    if (pre /= 0 .and. i%op /= O_MOVS .and. i%op /= O_NOP) call trouble('unknown prefix', start)
    if (locked) then
      if (i%op == O_ALU .and. i%aux == 0) then
        i%op = O_LOCK
        i%aux = 3
      else if (i%op == O_DEC) then
        i%op = O_LOCK
        i%aux = 4
      else if (i%op /= O_LOCK) then
        call trouble('unknown prefix', start)
      end if
    end if
    if (i%op >= O_JMPI .and. i%op /= O_JMPI .and. .not. native) call trouble('unknown instruction', start)
    i%gs = gs
    i%sz = sz
    i%next = p
    call sets(i)

  contains

    ! destination: the operand that may be in memory is written
    subroutine modrm(destination, bytes)
      logical, intent(in) :: destination, bytes
      integer :: b, r
      b = byte(p)
      p = p + 1
      md = b / 64
      reg = iand(b / 8, 7) + merge(8, 0, btest(rex, 2))
      rm = iand(b, 7)
      if (bytes .and. rex == 0) then           ! AH, BH, CH, DH; reg can be a part of the code of the operation, too
        if (md == 3 .and. rm > 3) call trouble('unknown register', start)
        if (iand(byte(p - 2), 254) == int(z'88') .and. iand(reg, 7) > 3) call trouble('unknown register', start)
      end if
      if (md == 3) then
        r = rm + merge(8, 0, btest(rex, 0))
        if (destination) i%d = r
        if (.not. destination) i%s = r
        return
      end if
      i%mem = merge(2, 1, destination)
      if (rm == 4) then
        b = byte(p)
        p = p + 1
        i%sc = b / 64
        i%idx = iand(b / 8, 7) + merge(8, 0, btest(rex, 1))
        if (i%idx == 4) i%idx = -1
        i%base = iand(b, 7)
        if (i%base == 5 .and. md == 0) then
          i%base = -1
          i%disp = long(p)
          i%daddr = static_address(p, int(i%disp, kind=i8))
          p = p + 4
        end if
      else if (rm == 5 .and. md == 0) then     ! relative to the next instruction
        i%disp = long(p)
        p = p + 4
        i%disp = i%disp + p
        if (iand(op, 254) == int(z'80') .or. op == int(z'C7') .or. op == int(z'69')) i%disp = i%disp + 4
        if (any(op == [int(z'83'), int(z'BA'), int(z'C6'), int(z'C2'), int(z'70')])) i%disp = i%disp + 1
      else
        i%base = rm
      end if
      if (i%base >= 0 .and. btest(rex, 0)) i%base = i%base + 8
      if (md == 1) then
        i%disp = short(p)
        p = p + 1
      else if (md == 2) then
        i%disp = long(p)
        i%daddr = static_address(p, int(i%disp, kind=i8))
        p = p + 4
      end if
    end subroutine modrm

    subroutine vector_operands()
      i%d = reg + 16
      if (i%s >= 0) i%s = i%s + 16
    end subroutine vector_operands

    subroutine immediate(n)
      integer, intent(in) :: n
      i%hasimm = .true.
      if (n == 1) i%imm = short(p)
      if (n == 4) i%imm = long(p)
      if (n == 4) call mark_addr(p)
      p = p + n
    end subroutine immediate

    subroutine mark_addr(fp)                   ! is the immediate whose 4-byte field starts at fp a static address?
      integer, intent(in) :: fp
      i%addr = static_address(fp, i%imm)
    end subroutine mark_addr

    logical function static_address(fp, v) result(res)       ! the same for a field at fp with the value v
      integer, intent(in) :: fp
      integer(i8), intent(in) :: v
      integer :: off
      res = .false.
      if (.not. addr_mac) return
      off = fp - tbase
      if (off < addr_split) then
        res = v >= addr_lo .and. v < addr_hi                 ! the runtime blob: a narrow, safe range
      else if (off <= ubound(addr_mark, dim=1)) then
        res = addr_mark(off)
      end if
    end function static_address
  end subroutine decode

  ! registers that an instruction uses and changes. Loading a part of a register (mov bl,1; cvtsi2sd) counts as a new
  ! value of all of it: rt/*.asm and the compiler never use the rest
  subroutine sets(i)
    type(ins_t), intent(inout) :: i
    integer(i8) :: u, d
    u = ior(bit(i%base), bit(i%idx))
    if (i%s >= 0) u = ior(u, bit(i%s))
    d = 0
    if (i%d >= 0) d = bit(i%d)
    select case (i%op)
    case (O_ALU)
      if (i%aux == 7) d = 0
      if (.not. (i%s == i%d .and. i%s >= 0 .and. (i%aux == 6 .or. i%aux == 3))) u = ior(u, bit(i%d))
      if (i%s == i%d .and. i%s >= 0 .and. (i%aux == 6 .or. i%aux == 3)) u = without(u, bit(i%d))
      if (i%aux == 2 .or. i%aux == 3) u = ior(u, FLAGS)
      d = ior(d, FLAGS)
    case (O_TEST)
      u = ior(u, bit(i%d))
      d = FLAGS
    case (O_INC, O_DEC, O_NEG, O_SHIFT)
      u = ior(u, bit(i%d))
      d = ior(d, FLAGS)
    case (O_NOT, O_PSHIFT)
      u = ior(u, bit(i%d))
    case (O_IMUL)
      if (.not. i%hasimm) u = ior(u, bit(i%d))
      d = ior(d, FLAGS)
    case (O_CDQ)
      u = bit(EAX)
      d = bit(EDX)
    case (O_IDIV, O_DIV)
      u = ior(u, bit(EAX))
      if (i%op == O_DIV .and. i%sz == 4) u = ior(u, bit(EDX))
      d = ior(ior(bit(EAX), bit(EDX)), FLAGS)
    case (O_PUSH)
      u = ior(u, bit(ESP))
      d = bit(ESP)
    case (O_POP)
      u = ior(u, bit(ESP))
      d = ior(d, bit(ESP))
    case (O_LEAVE)
      u = bit(EBP)
      d = ior(bit(EBP), bit(ESP))
    case (O_CALL, O_CALLI)
      u = ior(u, bit(ESP))
      d = 0
    case (O_JCC)
      u = FLAGS
    case (O_JCXZ)
      u = bit(ECX)
    case (O_MOVS)
      u = ior(ior(bit(ECX), bit(ESI)), bit(EDI))
      d = u
    case (O_STOS)
      u = ior(bit(EAX), bit(EDI))
      d = bit(EDI)
    case (O_REPSTOS)
      u = ior(ior(bit(ECX), bit(EAX)), bit(EDI))
      d = ior(bit(ECX), bit(EDI))
    case (O_SYSCALL)
      u = bit(EAX)
      if (i%aux >= 1) u = ior(u, bit(EDI))
      if (i%aux >= 2) u = ior(u, bit(ESI))
      if (i%aux >= 3) u = ior(u, bit(EDX))
      if (i%aux >= 4) u = ior(u, ior(ior(bit(ECX), bit(8)), bit(9)))
      d = bit(EAX)
    case (O_CMOV)
      u = ior(ior(u, bit(i%d)), FLAGS)
    case (O_SETCC)
      u = ior(u, FLAGS)
    case (O_BSF, O_BSR)
      d = ior(d, FLAGS)
    case (O_FARITH)
      if (i%aux /= int(z'51')) u = ior(u, bit(i%d))
    case (O_FLOGIC)
      if (i%s == i%d .and. i%aux == 3) then
        u = 0
      else
        u = ior(u, bit(i%d))
      end if
    case (O_FCMP, O_PARITH)
      u = ior(u, bit(i%d))
    case (O_SHUFFLE)
      if (iand(i%aux, 255) /= int(z'70')) u = ior(u, bit(i%d))
    case (O_UCOMI)
      u = ior(u, bit(i%d))
      d = FLAGS
    case (O_JMPI)
      u = ALLREGS
    case (O_LOCK)
      if (i%aux == 5) u = ior(u, bit(EAX))
      d = FLAGS
      if (i%aux == 2) d = ior(d, bit(i%s))
      if (i%aux == 5) d = ior(d, bit(EAX))
    end select
    i%use = u
    i%def = d
  end subroutine sets

  pure integer function arity(number)          ! of the calls of the system that rt/linux.asm uses
    integer(i8), intent(in) :: number
    select case (number)
    case (24)
      arity = 0
    case (3, 60, 87, 95, 231)
      arity = 1
    case (4, 5, 9, 11, 77, 91, 228)
      arity = 2
    case (0, 1, 2, 8, 16)
      arity = 3
    case default
      arity = 6
    end select
  end function arity

  ! ---------------------------------------------------------------- the instructions and blocks of a function
  integer function follow(at)                  ! jumps from one procedure to another lead to the last one
    integer, intent(in) :: at
    integer :: k
    follow = at
    do k = 1, 10
      if (byte(follow) == int(z'E9')) then
        follow = follow + 5 + long(follow + 1)
      else if (byte(follow) == int(z'EB')) then
        follow = follow + 2 + short(follow + 1)
      else
        exit
      end if
    end do
  end function follow

  subroutine collect(start)
    integer, intent(in) :: start
    integer :: k, n, b, j, first, last
    type(ins_t), allocatable :: tx(:)
    type(ins_t) :: i
    ! --- find the starts of the blocks
    nbl = 0
    nx = 0
    call reset_blocks()
    b = block_at(start)
    k = 0
    do while (k < nbl)                         ! nbl grows
      k = k + 1
      b = bl(k)%at
      first = nx + 1
      do
        if (nx == size(x)) then
          allocate(tx(2 * nx))
          tx(1:nx) = x
          call move_alloc(tx, x)
        end if
        call decode(b, i)
        if (i%op == O_JMP .and. k == 1 .and. nx < 6) then              ! the adapter of an internal procedure
          b = i%target
          cycle
        end if
        if (i%op == O_SYSCALL) then
          i%aux = 6
          if (nx >= first) then
            if (x(nx)%op == O_MOV .and. x(nx)%d == EAX .and. x(nx)%hasimm) i%aux = arity(x(nx)%imm)
          end if
          call sets(i)
        end if
        nx = nx + 1
        x(nx) = i
        b = i%next
        if (i%op == O_JMP .or. i%op == O_JCC .or. i%op == O_JCXZ .or. i%op == O_RET .or. i%op == O_TRAP .or. &
            i%op == O_JMPI) exit
        if (find_block(b) > 0) exit
      end do
      bl(k)%first = first
      bl(k)%last = nx
      if (i%op == O_JMP .or. i%op == O_JCC .or. i%op == O_JCXZ) then
        j = block_at(i%target)
        bl(k)%s1 = j
      end if
      if (i%op /= O_JMP .and. i%op /= O_RET .and. i%op /= O_TRAP .and. i%op /= O_JMPI) then
        j = block_at(i%next)
        bl(k)%s2 = j
      end if
    end do
    ! --- a jump into a block that was read before cuts it
    n = nbl
    do k = 1, n
      last = bl(k)%last
      do j = bl(k)%first + 1, last
        b = find_block(x(j)%at)
        if (b == 0) cycle
        bl(k)%last = j - 1
        bl(k)%s1 = 0
        bl(k)%s2 = b
        exit
      end do
    end do
  end subroutine collect

  subroutine reset_blocks()
    if (.not. allocated(at_block)) allocate(at_block(0:16383))
    at_block = 0
  end subroutine reset_blocks

  integer function find_block(at)
    integer, intent(in) :: at
    integer :: h
    h = iand(at * 7, size(at_block) - 1)
    do
      find_block = at_block(h)
      if (find_block == 0) return
      if (bl(find_block)%at == at) return
      h = iand(h + 1, size(at_block) - 1)
    end do
  end function find_block

  integer function block_at(at)
    integer, intent(in) :: at
    type(block_t), allocatable :: t(:)
    integer :: k, n
    block_at = find_block(at)
    if (block_at > 0) return
    if (nbl == size(bl)) then
      allocate(t(2 * nbl))
      t(1:nbl) = bl
      call move_alloc(t, bl)
    end if
    nbl = nbl + 1
    bl(nbl) = block_t(at=at)
    block_at = nbl
    if (3 * nbl > size(at_block)) then
      n = 4 * size(at_block)
      deallocate(at_block)
      allocate(at_block(0:n-1))
      at_block = 0
      do k = 1, nbl - 1
        call enter(k)
      end do
    end if
    call enter(nbl)
  end function block_at

  subroutine enter(k)
    integer, intent(in) :: k
    integer :: h
    h = iand(bl(k)%at * 7, size(at_block) - 1)
    do while (at_block(h) /= 0)
      h = iand(h + 1, size(at_block) - 1)
    end do
    at_block(h) = k
  end subroutine enter

  ! ---- the registers of the caller that are only saved: the store is left out, the value is never used
  subroutine drop_saves()
    integer :: k
    strange = 0
    framed = -1
    if (native) return                         ! the registers are real ones
    strange = OWN
    do k = bl(1)%first, bl(1)%last
      if (x(k)%op == O_PUSH .and. x(k)%s >= 0) then
        if (has(strange, x(k)%s)) then
          x(k)%s = -2                          ! only the place
          call sets(x(k))
        end if
      else if ((x(k)%op == O_MOV .or. x(k)%op == O_FMOV) .and. x(k)%mem == 2 .and. x(k)%s >= 0) then
        if (has(strange, x(k)%s)) then
          x(k) = ins_t(op=O_NOP, at=x(k)%at, next=x(k)%next)
        end if
      end if
      strange = without(strange, x(k)%def)
    end do
    framed = -1
    do k = bl(1)%first, min(bl(1)%last - 2, bl(1)%first + 6)
      if (x(k)%op == O_PUSH .and. x(k)%s == -2 .and. x(k+1)%op == O_MOV .and. x(k+1)%d == EBP .and. x(k+1)%s == ESP .and. &
          x(k+2)%op == O_ALU .and. x(k+2)%aux == 5 .and. x(k+2)%d == ESP .and. x(k+2)%hasimm) then
        framed = int(x(k+2)%imm)
        framed_by = k + 2
        exit
      end if
    end do
    if (framed < 0) return
    do k = 1, nx                               ! RBP must stay the same up to the end
      if (k /= framed_by - 1 .and. has(x(k)%def, EBP) .and. x(k)%op /= O_LEAVE) framed = -1
    end do
  end subroutine drop_saves

  ! ---------------------------------------------------------------- all functions
  integer function function_at(at) result(k)
    integer, intent(in) :: at
    type(func_t), allocatable :: t(:)
    integer, allocatable :: th(:)
    integer :: h, j
    h = iand(at * 7, size(hash) - 1)
    do while (hash(h) /= 0)
      k = hash(h)
      if (fu(k)%at == at) return
      h = iand(h + 1, size(hash) - 1)
    end do
    if (nfu == size(fu)) then
      allocate(t(2 * nfu))
      t(1:nfu) = fu
      call move_alloc(t, fu)
    end if
    nfu = nfu + 1
    k = nfu
    fu(k) = func_t(at=at, max_p=ALLREGS, max_r=ALLREGS)
    if (at >= fortran_from .and. at < fortran_to .and. .not. (at >= parts_at .and. at < parts_to)) then
      fu(k)%max_p = LINK
      fu(k)%max_r = RESULT
      if (any(entries == at)) then
        fu(k)%max_p = 16777471_i8              ! RAX to RDI and XMM8
        fu(k)%max_r = 5
      end if
    end if
    if (native .and. in_text(at + 3)) then
      if (byte(at) == int(z'F3') .and. byte(at + 1) == int(z'0F') .and. byte(at + 2) == int(z'1E')) then
        fu(k)%landing = merge(1, 2, byte(at + 3) == int(z'FA'))
        fu(k)%max_p = ALLREGS
        fu(k)%max_r = ALLREGS
        if (fu(k)%landing == 2) fu(k)%results = 196613_i8        ! RAX, RDX, XMM0, XMM1
      end if
    end if
    hash(h) = k
    if (3 * nfu > size(hash)) then
      allocate(th(0:4*size(hash)-1))
      th = 0
      do j = 2, nfu
        h = iand(fu(j)%at * 7, size(th) - 1)
        do while (th(h) /= 0)
          h = iand(h + 1, size(th) - 1)
        end do
        th(h) = j
      end do
      call move_alloc(th, hash)
    end if
  end function function_at

  integer function slot_of(at)                 ! number in the table for the address of a procedure
    integer, intent(in) :: at
    integer :: k, j, n
    k = function_at(follow(at))
    if (fu(k)%slot == 0) then
      nslot = nslot + 1
      fu(k)%slot = nslot
      if (at == parts_at .and. native) then    ! its entries have 16 bytes, which are 2 or 4 jumps here
        n = nslot
        do j = 1, 6
          if (j == 3) cycle
          k = function_at(follow(at + 16 * j))
          fu(k)%slot = n + 4 / slot_words * j
          fu(k)%results = 129                  ! RDI and RAX
        end do
        nslot = n + 24 / slot_words
        k = function_at(follow(at))
      end if
    end if
    slot_of = fu(k)%slot
    if (native) slot_of = table_at + 4 * slot_words * fu(k)%slot        ! where a jump to it is
  end function slot_of

  logical function is_c_call(i)                ! a function in a shared library, or the address of one: always in R11
    type(ins_t), intent(in) :: i
    is_c_call = .false.
    if (.not. native .or. i%op /= O_CALLI) return
    if (i%mem == 0) is_c_call = i%s == 11
    if (i%mem == 1) is_c_call = i%base < 0 .and. i%idx < 0 .and. i%disp >= imports_from .and. i%disp < imports_to
  end function is_c_call

  logical function in_text(at)
    integer, intent(in) :: at
    in_text = at >= tbase .and. at < tbase + tsize
  end function in_text

  subroutine new_piece()
    type(piece_t), allocatable :: t(:)
    if (npc == size(pc)) then
      allocate(t(2 * npc))
      t(1:npc) = pc
      call move_alloc(t, pc)
    end if
    npc = npc + 1
    pc(npc) = piece_t()
  end subroutine new_piece

  subroutine collect_all()
    integer :: f, k, j, b, slot
    integer(i8) :: d
    integer, allocatable :: first(:)
    f = 1
    do while (f < nfu)                         ! nfu grows
      f = f + 1
      call collect(fu(f)%at)
      call drop_saves()
      fu(f)%first = npc + 1
      allocate(first(nbl))
      do b = 1, nbl
        call new_piece()
        first(b) = npc
        do k = bl(b)%first, bl(b)%last
          if (x(k)%op == O_LEA .and. x(k)%base < 0 .and. x(k)%idx < 0) then
            if (in_text(x(k)%disp)) slot = slot_of(x(k)%disp)
          end if
          pc(npc)%use = ior(pc(npc)%use, without(x(k)%use, pc(npc)%def))
          pc(npc)%def = ior(pc(npc)%def, x(k)%def)
          if (x(k)%op == O_RET) pc(npc)%ret = .true.
          if (x(k)%op /= O_CALL .and. x(k)%op /= O_CALLI) cycle
          pc(npc)%call = 1
          if (is_c_call(x(k))) pc(npc)%use = ior(pc(npc)%use, without(C_ARGS, pc(npc)%def))
          if (x(k)%op == O_CALL) then
            j = function_at(follow(x(k)%target))
            pc(npc)%call = j
          end if
          call new_piece()
          pc(npc-1)%s2 = npc
        end do
        pc(npc)%s1 = -bl(b)%s1
        if (pc(npc)%s2 == 0) pc(npc)%s2 = -bl(b)%s2
      end do
      d = 0
      do k = fu(f)%first, npc
        if (pc(k)%s1 < 0) pc(k)%s1 = first(-pc(k)%s1)
        if (pc(k)%s2 < 0) pc(k)%s2 = first(-pc(k)%s2)
        d = ior(d, pc(k)%def)
      end do
      deallocate(first)
      fu(f)%n = npc - fu(f)%first + 1
      fu(f)%may = iand(without(without(d, OWN), bit(ESP)), ALLREGS)
    end do
  end subroutine collect_all

  subroutine solve()
    integer :: f, k, g
    logical :: changed, again
    integer(i8) :: m, live, before
    do                                         ! what can a call change?
      changed = .false.
      do f = 2, nfu
        m = fu(f)%may
        do k = fu(f)%first, fu(f)%first + fu(f)%n - 1
          if (pc(k)%call > 0) m = ior(m, fu(pc(k)%call)%may)
        end do
        if (fu(f)%slot > 0 .and. fu(f)%landing == 0) then
          if (without(m, fu(1)%may) /= 0) changed = .true.
          fu(1)%may = ior(fu(1)%may, m)
        end if
        if (m /= fu(f)%may) changed = .true.
        fu(f)%may = m
      end do
      if (.not. changed) exit
    end do
    do                                         ! what is needed?
      changed = .false.
      do f = nfu, 2, -1
        do
          again = .false.
          do k = fu(f)%first + fu(f)%n - 1, fu(f)%first, -1
            live = 0
            if (pc(k)%s1 > 0) live = before_piece(pc(k)%s1)
            if (pc(k)%s2 > 0) live = ior(live, before_piece(pc(k)%s2))
            if (pc(k)%ret) live = ior(live, fu(f)%results)
            g = pc(k)%call
            if (g > 0) then
              m = iand(live, iand(fu(g)%may, fu(g)%max_r))
              if (without(m, fu(g)%results) /= 0) then
                fu(g)%results = ior(fu(g)%results, m)
                changed = .true.
              end if
              live = ior(without(live, fu(g)%may), fu(g)%params)
            end if
            if (live /= pc(k)%live) then
              pc(k)%live = live
              again = .true.
            end if
          end do
          if (.not. again) exit
        end do
        before = iand(without(without(before_piece(fu(f)%first), OWN), bit(ESP)), fu(f)%max_p)
        if (without(before, fu(f)%params) /= 0) changed = .true.
        fu(f)%params = ior(before, fu(f)%params)
        if (fu(f)%slot == 0 .or. fu(f)%landing > 0) cycle
        m = ior(fu(f)%params, fu(1)%params)
        if (m /= fu(f)%params .or. m /= fu(1)%params) changed = .true.
        fu(f)%params = m
        fu(1)%params = m
        m = ior(fu(f)%results, fu(1)%results)
        if (m /= fu(f)%results .or. m /= fu(1)%results) changed = .true.
        fu(f)%results = m
        fu(1)%results = m
      end do
      if (.not. changed) exit
    end do
  end subroutine solve

  integer(i8) function before_piece(k)
    integer, intent(in) :: k
    before_piece = ior(pc(k)%use, without(pc(k)%live, pc(k)%def))
  end function before_piece

  ! the sign bits or the others, for real numbers of kind k?
  logical function sign_constant(i, k)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: k
    sign_constant = .false.
    if (i%mem /= 1 .or. i%base >= 0 .or. i%idx >= 0) return
    if (i%aux == 3) sign_constant = i%disp == SIGN_AT + merge(0, 32, k == K_F64)
    if (i%aux == 0) sign_constant = i%disp == SIGN_AT + merge(16, 48, k == K_F64)
  end function sign_constant

  ! kind of the new value of an XMM register; k: the kinds before
  integer function result_kind(i, k) result(r)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: k(0:15)
    r = K_V
    select case (i%op)
    case (O_FMOV)
      r = i%sz
      if (i%mem == 0) r = k(i%s - 16)
    case (O_FARITH)
      if (i%sz <= 2) r = i%sz
    case (O_FLOGIC)
      if (i%aux == 3 .and. i%s == i%d) then
        r = K_ZERO
      else if (k(i%d - 16) == K_F64 .or. k(i%d - 16) == K_F32) then
        if (sign_constant(i, k(i%d - 16))) r = k(i%d - 16)
      end if
    case (O_I2F)
      r = i%aux
    case (O_FCVT)
      if (i%aux == K_F64) r = K_F32
      if (i%aux == K_F32) r = K_F64
    case (O_R2X)
      r = merge(K_F64, K_F32, i%sz == 8)
    end select
  end function result_kind

  pure integer function joined(a, b)
    integer, intent(in) :: a, b
    if (a == b .or. b == K_NONE) then
      joined = a
    else if (a == K_NONE .or. a == K_ZERO) then
      joined = b
    else if (b == K_ZERO) then
      joined = a
    else
      joined = K_V
    end if
  end function joined

  pure integer(i8) function packed(k)
    integer, intent(in) :: k(0:15)
    integer :: r
    packed = 0
    do r = 0, 15
      packed = ior(packed, ishft(int(k(r), kind=i8), 3 * r))
    end do
  end function packed

  pure subroutine unpack_kinds(p, k)
    integer(i8), intent(in) :: p
    integer, intent(out) :: k(0:15)
    integer :: r
    do r = 0, 15
      k(r) = int(iand(ishft(p, -3 * r), 7_i8))
    end do
  end subroutine unpack_kinds
end module m_code
