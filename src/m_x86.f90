! m_x86 - the machine: everything that knows the instructions of the 80386 and 80387 and of x64
!
! In 64-bit programs (x64) registers have 8 bytes. Instructions work with 4 bytes unless rexw puts a
! prefix in front of them; results of 4 bytes are extended again by extend. Addresses inside of the
! program fit into 4 bytes, because it is loaded below 2 GB.
! The rest of the compiler uses named operations only. Registers hold words; WORD (m_emit) is the
! size of an address. A default integer in a register is extended to a word by its sign, so
! operations whose result may overflow and accesses to memory come in two forms:
!   ..._int    default integers and logicals of the program (4 bytes)
!   ..._word   addresses, sizes, bounds, counters and other internal values
! An integer(8) value ("long") is in EDX:EAX, the second operand of an operation in EBX:ECX;
! in 64-bit programs they are in RAX and RCX.
! Real numbers are on the stack of the 80387; in 64-bit programs the registers XMM0 to XMM7 are used
! like a stack; single says which of them hold numbers of single precision at the moment.
module m_x86
  use m_emit
  implicit none
  public
  private :: e1, e2, e4, sse, sse_reg, to_kind, top, single, ins, op_rm, op_rmw, rexw, extend, modrm, ref, addfix, patch4, op_memory
  integer, parameter :: EAX = 0, ECX = 1, EDX = 2, EBX = 3, ESP = 4, EBP = 5, ESI = 6, EDI = 7
  ! memory operand: [base + idx*scale + disp], disp relative to a section
  type :: opnd
    integer :: base = -1, idx = -1, scale = 1, disp = 0, seg = SEG_NONE
  end type opnd
  ! condition codes for jcc
  integer, parameter :: CC_O = 0, CC_B = 2, CC_AE = 3, CC_E = 4, CC_NE = 5, CC_BE = 6, CC_A = 7, &
                        CC_NS = 9, CC_L = 12, CC_GE = 13, CC_LE = 14, CC_G = 15
  ! two-operand operations
  integer, parameter :: OP_ADD = 0, OP_OR = 1, OP_ADC = 2, OP_SBB = 3, OP_AND = 4, OP_SUB = 5, OP_XOR = 6, OP_CMP = 7
  ! accesses: read or change 4 bytes, a word, reals, 16 bytes with several reals, anything else, use of the address
  integer, parameter :: K_READ4 = 1, K_WRITE4 = 2, K_WORD = 3, K_REAL4 = 4, K_REAL8 = 5, &
    K_VECTOR = 6, K_OTHER = 7, K_ADDRESS = 8
  type :: access_t
    integer :: at = 0, tag = 0, disp = 0, kind = 0
    logical :: change = .false.
  end type access_t
  type(access_t), allocatable :: acc(:)    ! allocated by start_recording
  ! not accesses: a call that may change static variables; a statement that changes the symbol disp
  integer, parameter :: TAG_CALL = -99, TAG_DEFINE = -98
  integer :: nacc = 0
  logical :: recording = .false.
  ! A piece of the frame is known by the number of its reservation (tag), because the same place serves
  ! different purposes one after the other; tag 0: arguments, -SEG_...: static variables
  type :: storage_t                        ! reserved when the code had the size at
    integer :: scope = 0, off = 0, size = 0, at = 0
  end type storage_t
  type(storage_t), allocatable :: places(:)
  integer, parameter :: NEAR = 8192        ! words of the frame with quick access to the reservation
  integer :: nplace = 0, place_of(0:NEAR-1) = 0
  integer, parameter :: MAXHOME = 1023
  type :: home_t
    integer :: tag = 0, disp = 0, reg = 0, kind = 0        ! reg = 0: free entry
    logical :: load = .false.              ! has a value at the start of the procedure
  end type home_t
  type(home_t) :: homes(0:MAXHOME)         ! hash table
  integer :: nhome = 0
  integer :: nkeep = 0, keep_reg(12) = 0, save_area = 0    ! registers in use; where the old values are kept
  logical :: keep_real(12) = .false.
  integer :: top = 0                       ! number of XMM registers in use
  logical :: avx2 = .false.                ! option: vectors in the YMM registers, with 32 bytes
  integer :: vector_bytes = 16
  logical :: tidy = .true.                 ! leave out needless instructions
  logical :: fast = .false.                ! option: sums in another order
  logical :: flush = .false.               ! with -fast: the processor takes subnormal numbers for 0
  logical :: fma = .false.                 ! a * b + c rounded once; with AVX2 and the option -fast
  integer :: stored_place = -1, stored_kind = 0, stored_reg = 0            ! see still_there
  type(opnd) :: stored
  logical :: single(0:7) = .false.
  integer, parameter :: FUSE_ADD = 1, FUSE_FROM = 2, FUSE_LESS = 3          ! see fused
  integer, parameter :: SD = 242, SS = 243, PD = 102       ! prefixes for scalars and pairs
  integer, parameter :: SSE_OP(0:6) = [88, 89, 0, 0, 92, 0, 94]      ! addsd, mulsd, subsd, divsd
  ! runtime entries with one real argument: with a real result, or not
  integer, parameter :: ONE_REAL(18) = [RT_POWI8, RT_POWI4, RT_POWL8, RT_POWL4, RT_EXP, RT_LOG, RT_LOG10, RT_SIN, RT_COS, &
    RT_TAN, RT_ASIN, RT_ACOS, RT_ATAN, RT_SINH, RT_COSH, RT_TANH, RT_AINT, RT_ANINT]
  ! written in Fortran for 64-bit programs (r_math)
  integer, parameter :: MATH(18) = [RT_POWR, RT_EXP, RT_LOG, RT_LOG10, RT_SIN, RT_COS, RT_TAN, RT_ASIN, RT_ACOS, RT_ATAN, &
    RT_ATAN2, RT_SINH, RT_COSH, RT_TANH, RT_FMOD, RT_FMODULO, RT_HYPOT, RT_LOGABS]
  integer, parameter :: ONLY_NUMBERS(6) = [RT_IPOW, RT_LMUL, RT_LDIV, RT_LMODULO, RT_LPOW, RT_LSHIFT]
  integer, parameter :: REAL_TO_OTHER(7) = [RT_TRUNC, RT_NINT, RT_FLOOR, RT_CEIL, RT_LROUND, RT_PR4, RT_PR8]
  integer, parameter :: F_ADD = 0, F_MUL = 1, F_SUB = 4, F_DIV = 6

contains

  ! at the start of a program with -fast: subnormal operands and results are 0 (FTZ and DAZ of MXCSR), because processors
  ! can need 100 times as long for them. m_arm64 translates it, too
  subroutine flush_to_zero()
    call e1(int(z'68'))                    ! push 9FC0h
    call e4(int(z'9FC0'))
    call e1(int(z'0F'))                    ! ldmxcsr [rsp]
    call e1(int(z'AE'))
    call e1(int(z'14'))
    call e1(int(z'24'))
    call e1(int(z'59'))                    ! pop rcx
  end subroutine flush_to_zero

  ! ---------------------------------------------------------------- operands
  ! ModRM byte, SIB and displacement for "reg, [operand]"
  subroutine modrm(reg, o)
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    integer :: md, sc, r, base             ! registers above 7 have the prefix REX.B
    base = iand(o%base, 7)
    r = ishft(reg, 3)
    sc = 0
    if (o%scale == 2) sc = 64
    if (o%scale == 4) sc = 128
    if (o%scale == 8) sc = 192
    if (o%base < 0) then
      if (o%idx < 0 .and. x64) then
        call e2(r + 4, 37)
      else if (o%idx < 0) then
        call e1(r + 5)
      else
        call e2(r + 4, sc + ishft(o%idx, 3) + 5)
      end if
      md = 2
    else
      md = 128
      if (o%seg == SEG_NONE .and. o%disp >= -128 .and. o%disp <= 127) md = 64
      if (o%seg == SEG_NONE .and. o%disp == 0 .and. base /= EBP) md = 0
      if (o%idx >= 0) then
        call e2(md + r + 4, sc + ishft(o%idx, 3) + base)
      else if (base == ESP) then
        call e2(md + r + 4, 36)
      else
        call e1(md + r + base)
      end if
      if (md == 0) return
      if (md == 64) then
        call e1(iand(o%disp, 255))
        return
      end if
    end if
    if (o%seg /= SEG_NONE) call addfix(ncode, o%seg, 0)
    call e4(o%disp)
  end subroutine modrm

  ! ---------------------------------------------------------------- variables in registers
  ! In 64-bit programs words of the frame and scalar variables of the main program can have a home in a
  ! register: R10 to R15 or XMM10 to XMM15. While recording is true the accesses are only noted;
  ! m_opt chooses the homes, and the procedure is translated again.
  subroutine note_storage(scope, off, n)
    integer, intent(in) :: scope, off, n
    type(storage_t), allocatable :: t(:)
    if (.not. allocated(places)) allocate(places(256))
    if (nplace == size(places)) then
      allocate(t(2 * nplace))
      t(1:nplace) = places
      call move_alloc(t, places)
    end if
    nplace = nplace + 1
    places(nplace) = storage_t(scope, off, n, ncode)
    call cover(nplace)
  end subroutine note_storage

  subroutine cover(k)                      ! place k is the last reservation there
    integer, intent(in) :: k
    integer :: a, b
    a = max(0, -(places(k)%off + places(k)%size) / 8)
    b = min(NEAR - 1, (-places(k)%off - 1) / 8)
    if (b >= a) place_of(a:b) = k
  end subroutine cover

  subroutine start_places(scope)           ! only the variables of a procedure
    integer, intent(in) :: scope
    integer :: k
    place_of = 0
    do k = 1, nplace
      if (places(k)%scope == scope) call cover(k)
    end do
  end subroutine start_places

  integer function tag_of(o)               ! -9: no variable
    type(opnd), intent(in) :: o
    integer :: k
    tag_of = -9
    if (o%idx >= 0) return                 ! elements of arrays, which never get a home
    if (o%base < 0) then
      if (o%seg == SEG_BSS .or. o%seg == SEG_DATA) tag_of = -o%seg
    else if (o%base == EBP) then
      tag_of = 0
      if (o%disp >= 0) return
      k = (-o%disp - 1) / 8
      if (k < NEAR) then
        tag_of = place_of(k)
      else
        do k = nplace, 1, -1
          if (places(k)%scope == places(nplace)%scope .and. places(k)%off <= o%disp .and. &
              o%disp < places(k)%off + places(k)%size) exit
        end do
        tag_of = k
      end if
      if (tag_of == 0) tag_of = -9
    end if
  end function tag_of

  subroutine note(o, kind, change)
    type(opnd), intent(in) :: o
    integer, intent(in) :: kind
    logical, intent(in) :: change
    integer :: tag
    tag = tag_of(o)
    if (tag /= -9) call note_access(tag, o%disp, kind, change)
  end subroutine note

  subroutine note_access(tag, disp, kind, change)
    integer, intent(in) :: tag, disp, kind
    logical, intent(in) :: change
    type(access_t), allocatable :: t(:)
    if (nacc == size(acc)) then
      allocate(t(2 * nacc))
      t(1:nacc) = acc
      call move_alloc(t, acc)
    end if
    nacc = nacc + 1
    acc(nacc) = access_t(ncode, tag, disp, kind, change)
  end subroutine note_access

  subroutine note_define(s)
    integer, intent(in) :: s
    if (recording) call note_access(TAG_DEFINE, s, K_OTHER, .true.)
  end subroutine note_define

  subroutine note_call()
    if (recording) call note_access(TAG_CALL, 0, K_OTHER, .true.)
  end subroutine note_call

  ! does this instruction with the operand in memory only read it?
  logical function reads(two, opc, reg)
    logical, intent(in) :: two
    integer, intent(in) :: opc, reg
    if (two) then
      reads = opc == int(z'AF') .or. opc == int(z'10')
    else
      select case (opc)
      case (int(z'8B'), int(z'63'), int(z'39'))
        reads = .true.
      case (int(z'FF'))
        reads = reg >= 2
      case (int(z'81'), int(z'83'))
        reads = reg == 7
      case (int(z'F7'))
        reads = reg >= 4
      case default
        reads = opc < int(z'40') .and. iand(opc, 7) == 3
      end select
    end if
  end function reads

  integer function home_index(tag, disp) result(h)         ! where it is or could be in the table
    integer, intent(in) :: tag, disp
    h = modulo(disp / 4 + 31 * tag, MAXHOME)
    do while (homes(h)%reg /= 0)
      if (homes(h)%tag == tag .and. homes(h)%disp == disp) return
      h = modulo(h + 1, MAXHOME)
    end do
  end function home_index

  subroutine add_home(tag, disp, reg, kind, load)
    integer, intent(in) :: tag, disp, reg, kind
    logical, intent(in) :: load
    integer :: k
    homes(home_index(tag, disp)) = home_t(tag, disp, reg, kind, load)
    nhome = nhome + 1
    do k = 1, nkeep
      if (keep_reg(k) == reg .and. (keep_real(k) .eqv. kind >= K_REAL4)) return
    end do
    nkeep = nkeep + 1
    keep_reg(nkeep) = reg
    keep_real(nkeep) = kind >= K_REAL4
  end subroutine add_home

  subroutine no_homes()
    if (nhome > 0) homes = home_t()
    nhome = 0
    nkeep = 0
  end subroutine no_homes

  subroutine start_recording()
    if (.not. allocated(acc)) allocate(acc(4096))
    nacc = 0
    recording = .true.
  end subroutine start_recording

  integer function home_of(o)              ! number of the register, or -1
    type(opnd), intent(in) :: o
    integer :: tag
    home_of = -1
    if (nhome == 0) return
    tag = tag_of(o)
    if (tag == -9) return
    home_of = homes(home_index(tag, o%disp))%reg
    if (home_of == 0) home_of = -1
  end function home_of

  ! prefix (or 0), operation with words?, 0F in front of the code?
  subroutine ins(prefix, wide, two, opc, reg, o, kind)
    integer, intent(in) :: prefix, opc, reg, kind
    logical, intent(in) :: wide, two
    type(opnd), intent(in) :: o
    integer :: h, rex
    if (recording) call note(o, kind, .not. reads(two, opc, reg))
    h = -1
    if (kind /= K_OTHER .and. kind /= K_ADDRESS) h = home_of(o)
    if (prefix /= 0) call e1(prefix)
    rex = 0
    if (wide .and. x64) rex = int(z'48')
    if (h >= 0 .or. o%base >= 8) rex = ior(rex, int(z'41'))
    if (rex /= 0) call e1(rex)
    if (two) call e1(int(z'0F'))
    call e1(opc)
    if (h >= 0) then
      call e1(192 + 8 * reg + h - 8)
    else
      call modrm(reg, o)
    end if
  end subroutine ins

  subroutine op_rm(opc, reg, o, kind)      ! 4 bytes or no operand size
    integer, intent(in) :: opc, reg, kind
    type(opnd), intent(in) :: o
    call ins(0, .false., .false., opc, reg, o, kind)
  end subroutine op_rm

  subroutine rexw()                        ! the next instruction works with words
    if (x64) call e1(int(z'48'))
  end subroutine rexw

  subroutine op_rmw(opc, reg, o)           ! words
    integer, intent(in) :: opc, reg
    type(opnd), intent(in) :: o
    call ins(0, .true., .false., opc, reg, o, K_WORD)
  end subroutine op_rmw

  subroutine extend(reg)                   ! 4 bytes to a word; keeps the flags
    integer, intent(in) :: reg
    if (.not. x64) return
    call e2(int(z'48'), int(z'63'))
    call e1(192 + 9 * reg)
  end subroutine extend

  type(opnd) function frame(off)           ! [ebp+off]
    integer, intent(in) :: off
    frame%base = EBP
    frame%disp = off
  end function frame

  type(opnd) function indirect(reg, off)
    integer, intent(in) :: reg, off
    indirect%base = reg
    indirect%disp = off
  end function indirect

  ! [address in the word slot + off]; loads ECX, unless the word has its home in a register
  type(opnd) function through(slot, off)
    type(opnd), intent(in) :: slot
    integer, intent(in) :: off
    integer :: h
    h = home_of(slot)
    if (h >= 8) then
      through%base = h
    else
      call load_word(ECX, slot)
      through%base = ECX
    end if
    through%disp = off
  end function through

  type(opnd) function string_pointer()     ! the pointer of the string stack in the runtime library
    if (library .or. target_app) then        ! the address is not known yet
      string_pointer%seg = SEG_STRINGS
    else
      string_pointer%disp = strings_at()
    end if
  end function string_pointer

  ! ---------------------------------------------------------------- jumps and calls
  subroutine ref(l)
    integer, intent(in) :: l
    call addfix(ncode, FIX_LABEL, l)
    call e4(0)
  end subroutine ref

  subroutine jmp(l)
    integer, intent(in) :: l
    call e1(int(z'E9'))
    call ref(l)
  end subroutine jmp

  subroutine jcc(cc, l)
    integer, intent(in) :: cc, l
    call e2(int(z'0F'), int(z'80') + cc)
    call ref(l)
  end subroutine jcc

  subroutine push_code(l)                            ! push the address of a label
    integer, intent(in) :: l
    call e1(int(z'68'))
    call addfix(ncode, FIX_CODE, l)
    call e4(0)
  end subroutine push_code

  subroutine calllab(l)                    ! l < 0: entry of the runtime library, for the library itself
    integer, intent(in) :: l
    if (l < 0) then
      call callrt(-l)
      return
    end if
    call note_call()
    call e1(int(z'E8'))
    call ref(l)
  end subroutine calllab

  subroutine callrt(k)
    integer, intent(in) :: k
    integer :: args
    if (x64) then                          ! a real argument and a real result are in xmm8
      if (any(k == MATH)) then
        call call_math(k)
        return
      end if
      if (k == RT_TRUNC) then
        call truncate_int()
        return
      end if
      args = 0
      if (any(k == ONE_REAL) .or. any(k == REAL_TO_OTHER)) args = 1
      if (args > 0) call to_xmm8()
      if (args == 0 .and. .not. any(k == ONLY_NUMBERS)) call note_call()
      call e1(int(z'E8'))
      call addfix(ncode, FIX_ENTRY, k)
      call e4(0)
      if (any(k == ONE_REAL) .or. k == RT_CPUTIME) call from_xmm8()
      return
    end if
    call e1(int(z'E8'))
    call addfix(ncode, FIX_ENTRY, k)
    call e4(0)
  end subroutine callrt

  subroutine to_xmm8()                     ! the last real number; no static memory, there may be several threads
    top = top - 1
    call to_kind(top, 8)
    call e2(PD, int(z'44'))                ! movapd xmm8,xmm
    call e2(int(z'0F'), int(z'28'))
    call e1(192 + top)
  end subroutine to_xmm8

  subroutine from_xmm8()
    top = top + 1
    if (top > 8) error stop 'internal error: too many real numbers in registers'
    single(top - 1) = .false.
    call e2(PD, int(z'41'))                ! movapd xmm,xmm8
    call e2(int(z'0F'), int(z'28'))
    call e1(192 + 8 * (top - 1))
  end subroutine from_xmm8

  ! function of the runtime library in Fortran: the arguments are passed by reference, the result comes
  ! in xmm0; all the other XMM registers up to 7 may be changed
  subroutine call_math(k)
    integer, intent(in) :: k
    integer :: i, n, live
    n = 1
    if (any(k == [RT_POWR, RT_ATAN2, RT_FMOD, RT_FMODULO, RT_HYPOT, RT_LOGABS])) n = 2
    live = top - n                         ! values that are needed later
    call drop_arguments(-8 * (live + n))   ! these, then the arguments
    if (n == 2) call fstore(8, indirect(ESP, 8 * live + 8))
    call fstore(8, indirect(ESP, 8 * live))
    do i = 0, live - 1
      call sse(SD, int(z'11'), i, indirect(ESP, 8 * i), K_OTHER)
    end do
    if (n == 2) call push_op(indirect(ESP, 8 * live + 8))
    call push_op(indirect(ESP, 8 * (live + n - 1)))
    call e1(int(z'E8'))
    call addfix(ncode, FIX_ENTRY, k)
    call e4(0)
    if (live > 0) call sse_reg(PD, int(z'28'), live, 0)    ! movapd
    do i = 0, live - 1
      call sse(SD, int(z'10'), i, indirect(ESP, 8 * (i + n)), K_OTHER)
    end do
    call drop_arguments(8 * (live + 2 * n))
    single(live) = .false.
    top = live + 1
  end subroutine call_math

  subroutine truncate_int()                ! the last real number to a default integer in EAX
    top = top - 1
    call to_kind(top, 8)
    call sse_reg(SD, int(z'2C'), EAX, top)
    call extend(EAX)
  end subroutine truncate_int

  subroutine truncate_long()               ! the same to an integer(8) in RAX
    top = top - 1
    call to_kind(top, 8)
    call e2(SD, int(z'48'))
    call e2(int(z'0F'), int(z'2C'))
    call e1(192 + top)
  end subroutine truncate_long

  subroutine multiply_long()               ! RAX = RAX * RCX
    call rexw()
    call e2(int(z'0F'), int(z'AF'))
    call e1(193)
  end subroutine multiply_long

  subroutine divide_long()                 ! RAX = RAX / RCX, RCX = remainder
    call e2(int(z'48'), int(z'99'))
    call rexw()
    call e2(int(z'F7'), int(z'F9'))
    call mov(ECX, EDX)
  end subroutine divide_long

  subroutine shift_const_long(n)           ! RAX; n < 0: to the right
    integer, intent(in) :: n
    call rexw()
    call e1(int(z'C1'))
    call e2(merge(232, 224, n < 0), abs(n))
  end subroutine shift_const_long

  subroutine call_at(o)                    ! the address of the procedure is in memory
    type(opnd), intent(in) :: o
    call note_call()
    call op_rm(int(z'FF'), 2, o, K_WORD)
  end subroutine call_at

  ! ---- calls of C functions. The arguments are on the stack, 8 bytes for each, with room for four at least; the
  ! first four go into registers, too. C may change RAX, RCX, RDX, R8 to R11 and XMM0 to XMM5
  subroutine call_import(k)                ! function k of the DLLs, see import_number
    integer, intent(in) :: k
    call note_call()
    call e2(int(z'FF'), 20)                ! call [address]
    call e1(37)
    call addfix(ncode, FIX_IMPORT, k)
    call e4(0)
  end subroutine call_import

  subroutine push_import(k)                ! its address
    integer, intent(in) :: k
    call e2(int(z'FF'), 52)
    call e1(37)
    call addfix(ncode, FIX_IMPORT, k)
    call e4(0)
  end subroutine push_import

  subroutine call_eax()
    call note_call()
    call e2(int(z'FF'), int(z'D0'))
  end subroutine call_eax

  subroutine align_stack(n)                ! before n words are pushed for a C function
    integer, intent(in) :: n
    integer :: k
    call e2(int(z'48'), int(z'83'))        ! and rsp,-16
    call e2(int(z'E4'), int(z'F0'))
    k = max(4, n) - n + mod(max(4, n), 2)
    if (k > 0) call drop_arguments(-8 * k)
  end subroutine align_stack

  subroutine load_arguments(n, kinds)      ! kinds: 4 or 8 for real numbers, else 0
    integer, intent(in) :: n, kinds(:)
    integer, parameter :: CODES(4) = [int(z'4C'), int(z'54'), int(z'44'), int(z'4C')]
    integer :: k
    do k = 1, min(n, 4)
      call e2(merge(int(z'48'), int(z'4C'), k <= 2), int(z'8B'))          ! mov rcx,[rsp] ...
      call e2(CODES(k), int(z'24'))
      call e1(8 * k - 8)
      if (kinds(k) == 0) cycle
      call e2(merge(SS, SD, kinds(k) == 4), int(z'0F'))                   ! movss or movsd
      call e2(int(z'10'), 68 + 8 * (k - 1))
      call e2(int(z'24'), 8 * k - 8)
    end do
  end subroutine load_arguments

  subroutine keep_volatile(off, store)     ! R10 and R11 at frame offset off: homes of variables here or in a caller
    integer, intent(in) :: off
    logical, intent(in) :: store
    call move_high(10, off, store)
    call move_high(11, off + 8, store)
  end subroutine keep_volatile

  ! ---- Linux: the arguments are in RDI, RSI, RDX, RCX, R8, R9 (number 1 to 6) and XMM0 to XMM7; C may change all
  ! registers except RBX, RBP and R12 to R15
  subroutine keep_volatile_linux(off, store)
    integer, intent(in) :: off
    logical, intent(in) :: store
    integer :: k
    call keep_volatile(off, store)
    do k = 10, 15
      call move_xmm(k, off + 16 * (k - 9), store)
    end do
  end subroutine keep_volatile_linux

  subroutine load_c_register(class, number, o)             ! class 1: general registers, 2: XMM registers from 0
    integer, intent(in) :: class, number
    type(opnd), intent(in) :: o
    integer, parameter :: REGS(4) = [EDI, ESI, EDX, ECX]
    if (class == 2) then
      call sse(SD, int(z'10'), number, o, K_OTHER)
    else if (number <= 4) then
      call load_word(REGS(number), o)
    else
      call e2(int(z'4C'), int(z'8B'))
      call modrm(number - 5, o)
    end if
  end subroutine load_c_register

  subroutine load_c_real(number, o, bytes) ! 4 bytes: RISC-V marks a real(4) in its register
    integer, intent(in) :: number, bytes
    type(opnd), intent(in) :: o
    call sse(merge(SS, SD, bytes == 4), int(z'10'), number, o, K_OTHER)
  end subroutine load_c_real

  subroutine store_c_register(number, off)                 ! to the frame
    integer, intent(in) :: number, off
    integer, parameter :: REGS(4) = [EDI, ESI, EDX, ECX]
    if (number <= 4) then
      call store_word(REGS(number), frame(off))
    else
      call move_high(number + 3, off, .true.)
    end if
  end subroutine store_c_register

  subroutine store_c_real(number, o, bytes)
    integer, intent(in) :: number, bytes
    type(opnd), intent(in) :: o
    call sse(merge(SS, SD, bytes == 4), int(z'11'), number, o, K_OTHER)
  end subroutine store_c_real

  subroutine mov_high(reg, from)           ! R8 to R15
    integer, intent(in) :: reg, from
    call e2(int(z'49'), int(z'89'))
    call e1(192 + 8 * from + reg - 8)
  end subroutine mov_high

  subroutine call_r11()
    call note_call()
    call e2(int(z'41'), int(z'FF'))
    call e1(int(z'D3'))
  end subroutine call_r11

  subroutine align_down()                  ! and rsp,-16
    call e2(int(z'48'), int(z'83'))
    call e2(int(z'E4'), int(z'F0'))
  end subroutine align_down

  subroutine move_high(reg, off, store)    ! R8 to R15 and the frame
    integer, intent(in) :: reg, off
    logical, intent(in) :: store
    call e2(int(z'4C'), merge(int(z'89'), int(z'8B'), store))
    call modrm(reg - 8, frame(off))
  end subroutine move_high

  subroutine move_xmm(reg, off, store)     ! all 16 bytes; RISC-V with 32 bits: only 8, the others are never a value there
    integer, intent(in) :: reg, off
    logical, intent(in) :: store
    if (target_bare) call e1(SD)
    if (reg > 7) call e1(int(z'44'))
    call e2(int(z'0F'), merge(int(z'11'), int(z'10'), store))
    call modrm(iand(reg, 7), frame(off))
  end subroutine move_xmm

  subroutine store_real_argument(k, kd)    ! argument k (from 1) of a C function to its place on the stack
    integer, intent(in) :: k, kd
    call e2(merge(SS, SD, kd == 4), int(z'0F'))
    call e1(int(z'11'))
    call modrm(k - 1, frame(8 + 8 * k))
  end subroutine store_real_argument

  subroutine call_entry(reg, off)          ! the same for an entry of 4 bytes in the table of a type
    integer, intent(in) :: reg, off
    call note_call()
    if (x64) then
      call op_rm(int(z'8B'), EAX, indirect(reg, off), K_OTHER)
      call e2(int(z'FF'), int(z'D0'))      ! call rax
    else
      call op_rm(int(z'FF'), 2, indirect(reg, off), K_OTHER)
    end if
  end subroutine call_entry

  subroutine drop_arguments(n)             ! n bytes
    integer, intent(in) :: n
    call rexw()
    call e2(int(z'81'), int(z'C4'))        ! add esp,n
    call e4(n)
  end subroutine drop_arguments

  subroutine move_kept(k, store)           ! the value of the caller in register k of the list
    integer, intent(in) :: k
    logical, intent(in) :: store
    if (keep_real(k)) then                 ! movsd with the prefix for XMM8 to XMM15
      call e2(SD, int(z'44'))
      call e2(int(z'0F'), merge(int(z'11'), int(z'10'), store))
    else
      call e2(int(z'4C'), merge(int(z'89'), int(z'8B'), store))
    end if
    call modrm(keep_reg(k) - 8, frame(-save_area - 8 * k))
  end subroutine move_kept

  subroutine load_home(h)                  ! the first value
    type(home_t), intent(in) :: h
    type(opnd) :: o
    o%disp = h%disp
    if (h%tag == 0) o%base = EBP
    if (h%tag < 0) o%seg = -h%tag
    if (h%kind >= K_REAL4) then
      call e2(merge(SS, SD, h%kind == K_REAL4), int(z'44'))
      call e2(int(z'0F'), int(z'10'))
    else
      call e2(merge(int(z'4C'), int(z'44'), h%kind == K_WORD), int(z'8B'))
    end if
    call modrm(h%reg - 8, o)
  end subroutine load_home

  integer function enter_procedure()       ! the size of the frame is given at the end
    integer :: k
    call push(EBP)
    call mov(EBP, ESP)
    call rexw()
    call e2(int(z'81'), int(z'EC'))        ! sub esp,size
    enter_procedure = ncode
    call e4(0)
    do k = 1, nkeep
      call move_kept(k, .true.)
    end do
    if (nhome == 0) return
    do k = 0, MAXHOME
      if (homes(k)%load) call load_home(homes(k))
    end do
  end function enter_procedure

  subroutine leave_procedure(patch, size)
    integer, intent(in) :: patch, size
    integer :: k, n
    do k = 1, nkeep
      call move_kept(k, .false.)
    end do
    n = size
    if (nkeep > 0) n = max(n, save_area + 8 * nkeep)
    call e2(int(z'C9'), int(z'C3'))        ! leave; ret
    call patch4(patch, (n + WORD - 1) / WORD * WORD)
  end subroutine leave_procedure

  subroutine leave_entry()
    call e2(int(z'C9'), int(z'C3'))        ! leave; ret
  end subroutine leave_entry

  subroutine extend_int()                  ! the lower half of EAX is a default integer
    call extend(EAX)
  end subroutine extend_int

  subroutine push(reg)
    integer, intent(in) :: reg
    call e1(int(z'50') + reg)
  end subroutine push

  subroutine pop(reg)
    integer, intent(in) :: reg
    call e1(int(z'58') + reg)
  end subroutine pop

  subroutine push_zero()
    call e2(int(z'6A'), 0)
  end subroutine push_zero

  subroutine push_at(o)                    ! a word in memory
    type(opnd), intent(in) :: o
    call op_rm(int(z'FF'), 6, o, K_WORD)
  end subroutine push_at

  subroutine push_op(o)                              ! push address of operand
    type(opnd), intent(in) :: o
    if (recording .and. o%base < 0) call note(o, K_ADDRESS, .true.)
    if (o%base < 0 .and. o%idx < 0) then
      call e1(int(z'68'))
      if (o%seg /= SEG_NONE) call addfix(ncode, o%seg, 0)
      call e4(o%disp)
    else
      call lea(EAX, o)
      call e1(int(z'50'))
    end if
  end subroutine push_op

  subroutine load_stack_word(reg, off)     ! off bytes above the last word pushed
    integer, intent(in) :: reg, off
    call rexw()
    call e2(int(z'8B'), int(z'84') + 8 * reg)
    call e1(int(z'24'))
    call e4(off)
  end subroutine load_stack_word

  ! ---------------------------------------------------------------- moving values
  subroutine lea(reg, o)
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    if (recording .and. o%base < 0) call note(o, K_ADDRESS, .true.)
    if (o%base < 0 .and. o%idx < 0) then
      call e1(int(z'B8') + reg)                      ! mov reg, address
      if (o%seg /= SEG_NONE) call addfix(ncode, o%seg, 0)
      call e4(o%disp)
    else
      call ins(0, .true., .false., int(z'8D'), reg, o, K_ADDRESS)
    end if
  end subroutine lea

  subroutine load_imm(reg, v)
    integer, intent(in) :: reg, v
    if (v == 0) then
      call e2(int(z'31'), 192 + 9*reg)               ! xor reg,reg
    else if (x64 .and. v < 0) then
      call rexw()
      call e2(int(z'C7'), 192 + reg)
      call e4(v)
    else
      call e1(int(z'B8') + reg)
      call e4(v)
    end if
  end subroutine load_imm

  subroutine mov(to, from)
    integer, intent(in) :: to, from
    call rexw()
    call e2(int(z'89'), 192 + 8 * from + to)
  end subroutine mov

  subroutine load_int(reg, o)
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    if (x64) then
      call ins(0, .true., .false., int(z'63'), reg, o, K_READ4)      ! movsxd
    else
      call op_rm(int(z'8B'), reg, o, K_OTHER)
    end if
  end subroutine load_int

  subroutine load_word(reg, o)
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    call op_rmw(int(z'8B'), reg, o)
  end subroutine load_word

  subroutine store_int(reg, o)
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    call op_rm(int(z'89'), reg, o, K_WRITE4)
  end subroutine store_int

  subroutine store_word(reg, o)
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    call op_rmw(int(z'89'), reg, o)
  end subroutine store_word

  subroutine store_const_int(o, v)
    type(opnd), intent(in) :: o
    integer, intent(in) :: v
    call op_rm(int(z'C7'), 0, o, K_WRITE4)
    call e4(v)
  end subroutine store_const_int

  subroutine store_const_word(o, v)
    type(opnd), intent(in) :: o
    integer, intent(in) :: v
    call op_rmw(int(z'C7'), 0, o)
    call e4(v)
  end subroutine store_const_word

  subroutine load_byte(reg, o)
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    call ins(0, .false., .true., int(z'B6'), reg, o, K_OTHER)
  end subroutine load_byte

  subroutine store_byte(reg, o)
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    call op_rm(int(z'88'), reg, o, K_OTHER)
  end subroutine store_byte

  subroutine copy_words()                  ! ECX words from ESI to EDI
    call e1(int(z'F3'))
    call rexw()
    call e1(int(z'A5'))
  end subroutine copy_words

  subroutine copy_ints()                   ! ECX times 4 bytes
    call e2(int(z'F3'), int(z'A5'))
  end subroutine copy_ints

  subroutine copy_bytes_up()               ! ECX bytes
    call e2(int(z'F3'), int(z'A4'))
  end subroutine copy_bytes_up

  subroutine copy_size(bytes)              ! that many from ESI to EDI
    integer, intent(in) :: bytes
    integer :: i
    if (x64 .and. mod(bytes, 4) == 0 .and. bytes <= 64) then                   ! rep movsd needs some time to begin
      do i = 0, bytes - 8, 8
        call load_word(ECX, indirect(ESI, i))
        call store_word(ECX, indirect(EDI, i))
      end do
      if (mod(bytes, 8) == 4) then
        call load_int(ECX, indirect(ESI, bytes - 4))
        call store_int(ECX, indirect(EDI, bytes - 4))
      end if
    else if (mod(bytes, 4) == 0) then
      call load_imm(ECX, bytes / 4)
      call copy_ints()
    else
      call load_imm(ECX, bytes)
      call copy_bytes_up()
    end if
  end subroutine copy_size

  subroutine fill_ints()                   ! ECX times EAX to EDI
    call e2(int(z'F3'), int(z'AB'))
  end subroutine fill_ints

  subroutine fill_longs()                  ! ECX times EDX:EAX to EDI
    integer :: l1, l2
    if (x64) then                          ! rep stosq
      call e2(int(z'F3'), int(z'48'))
      call e1(int(z'AB'))
      return
    end if
    l1 = newlabel()
    l2 = newlabel()
    call test_reg(ECX)
    call jcc(CC_E, l2)
    call setlabel(l1)
    call e1(int(z'AB'))                    ! stosd; mov [edi],edx; add edi,4
    call store_int(EDX, indirect(EDI, 0))
    call e2(int(z'83'), int(z'C7'))
    call e1(4)
    call dec_reg(ECX)
    call jcc(CC_NE, l1)
    call setlabel(l2)
  end subroutine fill_longs

  ! ---------------------------------------------------------------- integer arithmetic
  subroutine op_int(op, reg, other)        ! reg = reg op other
    integer, intent(in) :: op, reg, other
    call e2(8 * op + 1, 192 + 8 * other + reg)
    if (op /= OP_CMP) call extend(reg)
  end subroutine op_int

  subroutine op_word(op, reg, other)
    integer, intent(in) :: op, reg, other
    call rexw()
    call e2(8 * op + 1, 192 + 8 * other + reg)
  end subroutine op_word

  subroutine load_op_int(op, reg, o)       ! reg = reg op [o]
    integer, intent(in) :: op, reg
    type(opnd), intent(in) :: o
    call op_rm(8 * op + 3, reg, o, K_READ4)
    if (op /= OP_CMP) call extend(reg)
  end subroutine load_op_int

  subroutine load_op_word(op, reg, o)
    integer, intent(in) :: op, reg
    type(opnd), intent(in) :: o
    call op_rmw(8 * op + 3, reg, o)
  end subroutine load_op_word

  subroutine store_op_int(op, reg, o)      ! [o] = [o] op reg
    integer, intent(in) :: op, reg
    type(opnd), intent(in) :: o
    call op_rm(8 * op + 1, reg, o, K_WRITE4)
  end subroutine store_op_int

  subroutine store_op_word(op, reg, o)
    integer, intent(in) :: op, reg
    type(opnd), intent(in) :: o
    call op_rmw(8 * op + 1, reg, o)
  end subroutine store_op_word

  subroutine const_op_int(op, o, v)        ! [o] = [o] op v
    integer, intent(in) :: op, v
    type(opnd), intent(in) :: o
    call op_memory(.false., op, o, v)
  end subroutine const_op_int

  subroutine const_op_word(op, o, v)
    integer, intent(in) :: op, v
    type(opnd), intent(in) :: o
    call op_memory(.true., op, o, v)
  end subroutine const_op_word

  subroutine op_memory(wide, op, o, v)
    logical, intent(in) :: wide
    integer, intent(in) :: op, v
    type(opnd), intent(in) :: o
    integer :: kind
    kind = merge(K_READ4, K_WRITE4, op == OP_CMP)
    if (wide) kind = K_WORD
    if (v >= -128 .and. v <= 127) then
      call ins(0, wide, .false., int(z'83'), op, o, kind)
      call e1(iand(v, 255))
    else
      call ins(0, wide, .false., int(z'81'), op, o, kind)
      call e4(v)
    end if
  end subroutine op_memory

  subroutine op_const_int(op, v)           ! eax = eax op v
    integer, intent(in) :: op, v
    if ((op == OP_ADD .or. op == OP_SUB) .and. v == 0) return
    if (v >= -128 .and. v <= 127) then
      call e2(int(z'83'), 192 + 8 * op)
      call e1(iand(v, 255))
    else
      call e1(8 * op + 5)
      call e4(v)
    end if
    if (op /= OP_CMP) call extend(EAX)
  end subroutine op_const_int

  subroutine op_const_word(op, v)
    integer, intent(in) :: op, v
    if (.not. x64) then
      call op_const_int(op, v)
    else if (.not. ((op == OP_ADD .or. op == OP_SUB) .and. v == 0)) then
      call rexw()
      call e2(int(z'81'), 192 + 8 * op)
      call e4(v)
    end if
  end subroutine op_const_word

  subroutine sub_const(reg, v)             ! reg = reg - v
    integer, intent(in) :: reg, v
    call rexw()
    call e2(int(z'81'), int(z'E8') + reg)
    call e4(v)
  end subroutine sub_const

  subroutine compare_byte(reg, v)          ! reg with the small constant v
    integer, intent(in) :: reg, v
    call rexw()
    call e2(int(z'83'), int(z'F8') + reg)
    call e1(iand(v, 255))
  end subroutine compare_byte

  subroutine mul_int(reg, other)
    integer, intent(in) :: reg, other
    call e1(int(z'0F'))
    call e2(int(z'AF'), 192 + 8 * reg + other)
    call extend(reg)
  end subroutine mul_int

  subroutine mul_word(reg, other)
    integer, intent(in) :: reg, other
    call rexw()
    call e1(int(z'0F'))
    call e2(int(z'AF'), 192 + 8 * reg + other)
  end subroutine mul_word

  subroutine load_mul_int(reg, o)          ! reg = reg * [o]
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    call ins(0, .false., .true., int(z'AF'), reg, o, K_READ4)
    call extend(reg)
  end subroutine load_mul_int

  subroutine load_mul_word(reg, o)
    integer, intent(in) :: reg
    type(opnd), intent(in) :: o
    call ins(0, .true., .true., int(z'AF'), reg, o, K_WORD)
  end subroutine load_mul_word

  subroutine mul_const_int(v)              ! eax = eax * v
    integer, intent(in) :: v
    integer :: k
    if (v == 1) return
    do k = 1, 30
      if (v == ishft(1, k)) then
        call shift_const_int(k)
        return
      end if
    end do
    call e2(int(z'69'), int(z'C0'))
    call e4(v)
    call extend(EAX)
  end subroutine mul_const_int

  subroutine mul_const_word(v)
    integer, intent(in) :: v
    integer :: k
    if (.not. x64) then
      call mul_const_int(v)
      return
    end if
    if (v == 1) return
    call rexw()
    do k = 1, 30
      if (v == ishft(1, k)) then
        call e2(int(z'C1'), int(z'E0'))
        call e1(k)
        return
      end if
    end do
    call e2(int(z'69'), int(z'C0'))
    call e4(v)
  end subroutine mul_const_word

  subroutine divide_int(reg)               ! eax = eax / reg, edx = remainder
    integer, intent(in) :: reg
    call e1(int(z'99'))
    call e2(int(z'F7'), int(z'F8') + reg)
    call extend(EAX)
    call extend(EDX)
  end subroutine divide_int

  ! the same for a constant, 2 <= abs(v) < 2**30, by a multiplication with 2**(31+k)/v; ecx = v
  subroutine divide_const(v)
    integer, intent(in) :: v
    integer(8) :: m
    integer :: k
    k = 1
    do while (ishft(1, k) < abs(v))
      k = k + 1
    end do
    m = 2_8**(31 + k) / abs(v) + 1
    if (m > 2147483647_8) m = m - 4294967296_8
    call e1(int(z'B9'))                    ! mov ecx,m; imul rcx,rax; sar rcx,31+k
    call e4(int(m))
    call rexw()
    call e2(int(z'0F'), int(z'AF'))
    call e1(192 + 8 * ECX + EAX)
    call rexw()
    call e2(int(z'C1'), int(z'F9'))
    call e1(31 + k)
    call mov(EDX, EAX)                     ! 1 more for negative numbers
    call rexw()
    call e2(int(z'C1'), int(z'FA'))
    call e1(63)
    call op_word(OP_SUB, ECX, EDX)
    if (v < 0) call neg_word(ECX)
    call rexw()
    call e2(int(z'69'), 192 + 8 * EDX + ECX)               ! imul rdx,rcx,v
    call e4(v)
    call op_word(OP_SUB, EAX, EDX)
    call mov(EDX, EAX)
    call mov(EAX, ECX)
    call load_imm(ECX, v)
  end subroutine divide_const

  subroutine divide_word(reg)
    integer, intent(in) :: reg
    call rexw()
    call e1(int(z'99'))
    call rexw()
    call e2(int(z'F7'), int(z'F8') + reg)
  end subroutine divide_word

  subroutine divide_at(o)                  ! by a word in memory
    type(opnd), intent(in) :: o
    call rexw()
    call e1(int(z'99'))
    call op_rmw(int(z'F7'), 7, o)
  end subroutine divide_at

  subroutine divide_unsigned(reg)          ! words
    integer, intent(in) :: reg
    call op_word(OP_XOR, EDX, EDX)
    call rexw()
    call e2(int(z'F7'), int(z'F0') + reg)
  end subroutine divide_unsigned

  subroutine neg_int(reg)
    integer, intent(in) :: reg
    call e2(int(z'F7'), int(z'D8') + reg)
    call extend(reg)
  end subroutine neg_int

  subroutine neg_word(reg)
    integer, intent(in) :: reg
    call rexw()
    call e2(int(z'F7'), int(z'D8') + reg)
  end subroutine neg_word

  subroutine invert(reg)
    integer, intent(in) :: reg
    call rexw()
    call e2(int(z'F7'), int(z'D0') + reg)
  end subroutine invert

  subroutine abs_int()                     ! eax = abs(eax)
    call e1(int(z'99'))                    ! cdq; xor eax,edx; sub eax,edx
    call op_int(OP_XOR, EAX, EDX)
    call op_int(OP_SUB, EAX, EDX)
  end subroutine abs_int

  subroutine inc_reg(reg)
    integer, intent(in) :: reg
    if (x64) then
      call e2(int(z'48'), int(z'FF'))
      call e1(192 + reg)
    else
      call e1(int(z'40') + reg)
    end if
  end subroutine inc_reg

  subroutine dec_reg(reg)
    integer, intent(in) :: reg
    if (x64) then
      call e2(int(z'48'), int(z'FF'))
      call e1(200 + reg)
    else
      call e1(int(z'48') + reg)
    end if
  end subroutine dec_reg

  subroutine inc_int(o)
    type(opnd), intent(in) :: o
    call op_rm(int(z'FF'), 0, o, K_WRITE4)
  end subroutine inc_int

  subroutine inc_word(o)
    type(opnd), intent(in) :: o
    call op_rmw(int(z'FF'), 0, o)
  end subroutine inc_word

  subroutine dec_word(o)
    type(opnd), intent(in) :: o
    call op_rmw(int(z'FF'), 1, o)
  end subroutine dec_word

  subroutine test_reg(reg)                 ! compare with 0
    integer, intent(in) :: reg
    call rexw()
    call e2(int(z'85'), 192 + 9 * reg)
  end subroutine test_reg

  subroutine clamp_eax()                   ! eax = max(eax, 0)
    call rexw()
    call e1(int(z'99'))                    ! cdq; not edx; and eax,edx
    call invert(EDX)
    call op_word(OP_AND, EAX, EDX)
  end subroutine clamp_eax

  subroutine nonzero_to_one()              ! eax = merge(0, 1, eax == 0)
    call neg_word(EAX)                     ! neg eax; sbb eax,eax; neg eax
    call op_word(OP_SBB, EAX, EAX)
    call neg_word(EAX)
  end subroutine nonzero_to_one

  subroutine equal_to_one()                ! eax = merge(1, 0, eax == ebx)
    call op_word(OP_SUB, EAX, EBX)
    call compare_byte(EAX, 1)
    call op_word(OP_SBB, EAX, EAX)
    call neg_word(EAX)
  end subroutine equal_to_one

  subroutine shift_const_int(n)            ! eax by n bits to the left, or to the right if n < 0
    integer, intent(in) :: n
    if (n > 0) then
      call e2(int(z'C1'), int(z'E0'))
      call e1(n)
    else if (n < 0) then
      call e2(int(z'C1'), int(z'E8'))
      call e1(-n)
    end if
    call extend(EAX)
  end subroutine shift_const_int

  subroutine shift_left_int()              ! eax by cl bits
    call e2(int(z'D3'), int(z'E0'))
    call extend(EAX)
  end subroutine shift_left_int

  subroutine shift_right_int()
    call e2(int(z'D3'), int(z'E8'))
    call extend(EAX)
  end subroutine shift_right_int

  ! ---------------------------------------------------------------- integer(8)
  subroutine load_long(o)
    type(opnd), intent(in) :: o
    type(opnd) :: h
    if (x64) then
      call op_rmw(int(z'8B'), EAX, o)
      return
    end if
    h = o
    h%disp = h%disp + 4
    call op_rm(int(z'8B'), EDX, h, K_OTHER)
    call op_rm(int(z'8B'), EAX, o, K_OTHER)
  end subroutine load_long

  subroutine load_other_long(o)            ! second operand
    type(opnd), intent(in) :: o
    type(opnd) :: h
    if (x64) then
      call op_rmw(int(z'8B'), ECX, o)
      return
    end if
    h = o
    h%disp = h%disp + 4
    call op_rm(int(z'8B'), EBX, h, K_OTHER)
    call op_rm(int(z'8B'), ECX, o, K_OTHER)
  end subroutine load_other_long

  subroutine save_long(o)                  ! keeps the flags
    type(opnd), intent(in) :: o
    type(opnd) :: h
    if (x64) then
      call op_rmw(int(z'89'), EAX, o)
      return
    end if
    h = o
    h%disp = h%disp + 4
    call op_rm(int(z'89'), EAX, o, K_OTHER)
    call op_rm(int(z'89'), EDX, h, K_OTHER)
  end subroutine save_long

  subroutine load_long_const(low, high)
    integer, intent(in) :: low, high
    if (x64) then
      call e2(int(z'48'), int(z'B8'))          ! mov rax, 8 bytes
      call e4(low)
      call e4(high)
      return
    end if
    call load_imm(EAX, low)
    call load_imm(EDX, high)
  end subroutine load_long_const

  subroutine load_other_const(low, high)
    integer, intent(in) :: low, high
    if (x64) then
      call e2(int(z'48'), int(z'B9'))
      call e4(low)
      call e4(high)
      return
    end if
    call load_imm(ECX, low)
    call load_imm(EBX, high)
  end subroutine load_other_const

  subroutine store_long_const(o, low, high)
    type(opnd), intent(in) :: o
    integer, intent(in) :: low, high
    type(opnd) :: h
    h = o
    h%disp = h%disp + 4
    if (x64 .and. (high == 0 .and. low >= 0 .or. high == -1 .and. low < 0)) then
      call store_const_word(o, low)
      return
    end if
    call store_const_int(o, low)
    call store_const_int(h, high)
  end subroutine store_long_const

  subroutine push_long()
    if (x64) then
      call push(EAX)
      return
    end if
    call push(EDX)
    call push(EAX)
  end subroutine push_long

  subroutine pop_long()
    if (x64) then
      call pop(EAX)
      return
    end if
    call pop(EAX)
    call pop(EDX)
  end subroutine pop_long

  subroutine pop_long_to(o)                ! o does not use EDX
    type(opnd), intent(in) :: o
    type(opnd) :: h
    if (x64) then
      call pop(EDX)
      call op_rmw(int(z'89'), EDX, o)
      return
    end if
    h = o
    h%disp = h%disp + 4
    call pop(EDX)
    call op_rm(int(z'89'), EDX, o, K_OTHER)
    call pop(EDX)
    call op_rm(int(z'89'), EDX, h, K_OTHER)
  end subroutine pop_long_to

  subroutine long_to_other()               ! second operand = first operand
    if (x64) then
      call mov(ECX, EAX)
      return
    end if
    call mov(ECX, EAX)
    call mov(EBX, EDX)
  end subroutine long_to_other

  subroutine other_to_long()
    if (x64) then
      call mov(EAX, ECX)
      return
    end if
    call mov(EAX, ECX)
    call mov(EDX, EBX)
  end subroutine other_to_long

  subroutine extend_to_long()              ! default integer in eax
    if (x64) then
      continue
      return
    end if
    call e1(int(z'99'))                    ! cdq
  end subroutine extend_to_long

  subroutine op_long(op)                   ! OP_ADD, OP_SUB, OP_AND, OP_OR, OP_XOR
    integer, intent(in) :: op
    if (x64) then
      call op_word(op, EAX, ECX)
      return
    end if
    call e2(8 * op + 1, int(z'C8'))        ! eax with ecx; edx with ebx and the carry
    if (op == OP_ADD) call e2(8 * OP_ADC + 1, int(z'DA'))
    if (op == OP_SUB) call e2(8 * OP_SBB + 1, int(z'DA'))
    if (op /= OP_ADD .and. op /= OP_SUB) call e2(8 * op + 1, int(z'DA'))
  end subroutine op_long

  subroutine neg_long()
    if (x64) then
      call neg_word(EAX)
      return
    end if
    call neg_int(EAX)                      ! neg eax; adc edx,0; neg edx
    call e2(int(z'83'), int(z'D2'))
    call e1(0)
    call neg_int(EDX)
  end subroutine neg_long

  subroutine invert_long()
    if (x64) then
      call invert(EAX)
      return
    end if
    call invert(EAX)
    call invert(EDX)
  end subroutine invert_long

  subroutine test_long_sign()              ! CC_NS: not negative
    if (x64) then
      call test_reg(EAX)
      return
    end if
    call test_reg(EDX)
  end subroutine test_long_sign

  subroutine test_other_sign()
    if (x64) then
      call test_reg(ECX)
      return
    end if
    call test_reg(EBX)
  end subroutine test_other_sign

  ! compares the operands (which are lost) for the relation cc; returns the condition to be tested
  integer function compare_longs(cc)
    integer, intent(in) :: cc
    compare_longs = cc
    if (x64) then
      call op_word(OP_CMP, EAX, ECX)
      return
    end if
    if (cc == CC_E .or. cc == CC_NE) then
      call op_long(OP_SUB)
      call e2(8 * OP_OR + 1, int(z'D0'))   ! or eax,edx
    else if (cc == CC_L .or. cc == CC_GE) then
      call e2(int(z'39'), int(z'C8'))      ! cmp eax,ecx; sbb edx,ebx
      call e2(int(z'19'), int(z'DA'))
    else
      call e2(int(z'39'), int(z'C1'))      ! cmp ecx,eax; sbb ebx,edx
      call e2(int(z'19'), int(z'D3'))
      compare_longs = merge(CC_L, CC_GE, cc == CC_G)
    end if
  end function compare_longs

  subroutine compare_longs_less()          ! keeps the operands; CC_L or CC_GE
    if (x64) then
      call op_word(OP_CMP, EAX, ECX)
      return
    end if
    call mov(ESI, EDX)                     ! mov esi,edx; cmp eax,ecx; sbb esi,ebx
    call e2(int(z'39'), int(z'C8'))
    call e2(int(z'19'), int(z'DE'))
  end subroutine compare_longs_less

  subroutine compare_long_zero(o)          ! CC_GE: not negative
    type(opnd), intent(in) :: o
    type(opnd) :: h
    if (x64) then
      call const_op_word(OP_CMP, o, 0)
      return
    end if
    h = o
    h%disp = h%disp + 4
    call const_op_int(OP_CMP, h, 0)
  end subroutine compare_long_zero

  subroutine test_long_at(o)               ! CC_E: zero
    type(opnd), intent(in) :: o
    type(opnd) :: h
    if (x64) then
      call const_op_word(OP_CMP, o, 0)
      return
    end if
    h = o
    h%disp = h%disp + 4
    call op_rm(int(z'8B'), EAX, o, K_OTHER)
    call op_rm(8 * OP_OR + 3, EAX, h, K_OTHER)
  end subroutine test_long_at

  subroutine halve_long()                  ! one bit to the right; CC_AE: it was 0
    if (x64) then
      call e2(int(z'48'), int(z'D1'))
      call e1(int(z'E8'))                    ! shr rax,1
      return
    end if
    call e2(int(z'D1'), int(z'EA'))        ! shr edx,1; rcr eax,1
    call e2(int(z'D1'), int(z'D8'))
  end subroutine halve_long

  ! ---------------------------------------------------------------- real numbers
  subroutine sse(prefix, opc, reg, o, kind)      ! reg, [o]
    integer, intent(in) :: prefix, opc, reg, kind
    type(opnd), intent(in) :: o
    call ins(prefix, .false., .true., opc, reg, o, kind)
  end subroutine sse

  subroutine sse_reg(prefix, opc, reg, other)
    integer, intent(in) :: prefix, opc, reg, other
    call e2(prefix, int(z'0F'))
    call e2(opc, 192 + 8 * reg + other)
  end subroutine sse_reg

  type(opnd) function runtime_word(k)      ! see the start of the data in rtx64.asm
    integer, intent(in) :: k
    runtime_word%disp = RUNTIME_DATA + image_shift + 8 * k
    if (.not. target_app) return
    runtime_word%seg = SEG_STRINGS           ! the address is not known yet: distance to word 2
    runtime_word%disp = 8 * (k - 2)
  end function runtime_word

  subroutine push_xmm()                    ! a new register; no dependence on its old value
    if (top == 8) error stop 'internal error: too many real numbers in registers'
    call sse_reg(PD, int(z'57'), top, top) ! xorpd
    single(top) = .false.
    top = top + 1
  end subroutine push_xmm

  subroutine to_kind(reg, kd)              ! changes the format
    integer, intent(in) :: reg, kd
    if (single(reg) .eqv. kd == 4) return
    call sse_reg(merge(SD, SS, kd == 4), int(z'5A'), reg, reg)       ! cvtsd2ss or cvtss2sd
    single(reg) = kd == 4
  end subroutine to_kind

  subroutine settle(kd)                    ! the last value gets the format of its kind: before paths meet
    integer, intent(in) :: kd
    if (x64) call to_kind(top - 1, kd)
  end subroutine settle

  subroutine real_result(kd)               ! a function has left its result
    integer, intent(in) :: kd
    if (.not. x64) return
    if (top /= 0) error stop 'internal error: real numbers in registers during a call'
    top = 1
    single(0) = kd == 4
  end subroutine real_result

  subroutine other_path()                  ! the last value was made on a path that does not lead here
    if (x64) top = top - 1
  end subroutine other_path

  subroutine end_of_reals()                ! the code behind a procedure
    top = 0
  end subroutine end_of_reals

  subroutine check_reals()                 ! between statements
    if (top /= 0) error stop 'internal error: real numbers left in registers'
  end subroutine check_reals

  subroutine fround4()                     ! to single precision
    call to_kind(top - 1, 4)
  end subroutine fround4

  ! the last instruction stored a real from the register 'top' at o; does it have to be loaded again?
  subroutine remember_store(kind, o)
    integer, intent(in) :: kind
    type(opnd), intent(in) :: o
    stored_place = ncode
    stored_kind = kind
    stored_reg = top
    stored = o
  end subroutine remember_store

  logical function still_there(kind, o)
    integer, intent(in) :: kind
    type(opnd), intent(in) :: o
    still_there = tidy .and. stored_place == ncode .and. label_place /= ncode .and. stored_kind == kind .and. stored_reg == top
    if (.not. still_there) return
    still_there = stored%base == o%base .and. stored%idx == o%idx .and. stored%scale == o%scale .and. &
                  stored%disp == o%disp .and. stored%seg == o%seg
    if (still_there .and. recording) call note(o, kind, .false.)
  end function still_there

  subroutine fload(kd, o)
    integer, intent(in) :: kd
    type(opnd), intent(in) :: o
    if (x64) then
      if (still_there(merge(K_REAL4, K_REAL8, kd == 4), o)) then
        top = top + 1
        return
      end if
      top = top + 1
      if (top > 8) error stop 'internal error: too many real numbers in registers'
      single(top - 1) = kd == 4
      if (home_of(o) >= 0) then            ! movapd
        call sse(PD, int(z'28'), top - 1, o, K_REAL8)
      else                                 ! movsd or movss; the upper half becomes 0
        call sse(merge(SS, SD, kd == 4), int(z'10'), top - 1, o, merge(K_REAL4, K_REAL8, kd == 4))
      end if
      return
    end if
    if (kd == 8) call op_rm(int(z'DD'), 0, o, K_OTHER)
    if (kd /= 8) call op_rm(int(z'D9'), 0, o, K_OTHER)
  end subroutine fload

  subroutine fstore(kd, o)                 ! store and pop
    integer, intent(in) :: kd
    type(opnd), intent(in) :: o
    if (x64) then
      top = top - 1
      call to_kind(top, kd)
      if (home_of(o) >= 0) then
        call sse(PD, int(z'29'), top, o, K_REAL8)
      else
        call sse(merge(SS, SD, kd == 4), int(z'11'), top, o, merge(K_REAL4, K_REAL8, kd == 4))
      end if
      call remember_store(merge(K_REAL4, K_REAL8, kd == 4), o)
      return
    end if
    if (kd == 8) call op_rm(int(z'DD'), 3, o, K_OTHER)
    if (kd /= 8) call op_rm(int(z'D9'), 3, o, K_OTHER)
  end subroutine fstore

  subroutine fload_int(o)                  ! conversion
    type(opnd), intent(in) :: o
    if (x64) then
      call push_xmm()
      call sse(SD, int(z'2A'), top - 1, o, K_READ4)
      return
    end if
    call op_rm(int(z'DB'), 0, o, K_OTHER)
  end subroutine fload_int

  subroutine fload_long(o, kd)             ! rounded once
    type(opnd), intent(in) :: o
    integer, intent(in) :: kd
    if (x64) then
      call push_xmm()
      call ins(merge(SD, SS, kd == 8), .true., .true., int(z'2A'), top - 1, o, K_WORD)     ! cvtsi2sd or cvtsi2ss
      single(top - 1) = kd == 4
      return
    end if
    call op_rm(int(z'DF'), 5, o, K_OTHER)           ! exact; the caller stores it with its kind
  end subroutine fload_long

  subroutine fload_one()
    if (x64) then
      call fload(8, runtime_word(3))
      return
    end if
    call e2(int(z'D9'), int(z'E8'))
  end subroutine fload_one

  subroutine fload_zero()
    if (x64) then
      call push_xmm()
      return
    end if
    call e2(int(z'D9'), int(z'EE'))
  end subroutine fload_zero

  subroutine fload_op(kd, op, o)           ! top = top op [o]
    integer, intent(in) :: kd, op
    type(opnd), intent(in) :: o
    if (x64) then
      call to_kind(top - 1, kd)
      call sse(merge(SS, SD, kd == 4), SSE_OP(op), top - 1, o, merge(K_REAL4, K_REAL8, kd == 4))
      return
    end if
    if (kd == 8) then
      call op_rm(int(z'DC'), op, o, K_OTHER)
    else
      call op_rm(int(z'D8'), op, o, K_OTHER)
    end if
  end subroutine fload_op

  subroutine fop(kd, op)                   ! next op top; both are replaced by the result
    integer, intent(in) :: kd, op
    if (x64) then
      top = top - 1
      call to_kind(top, kd)
      call to_kind(top - 1, kd)
      call sse_reg(merge(SS, SD, kd == 4), SSE_OP(op), top - 1, top)
      return
    end if
    if (op == F_ADD) call e2(int(z'DE'), int(z'C1'))
    if (op == F_MUL) call e2(int(z'DE'), int(z'C9'))
    if (op == F_SUB) call e2(int(z'DE'), int(z'E9'))
    if (op == F_DIV) call e2(int(z'DE'), int(z'F9'))
  end subroutine fop

  subroutine fswap()
    if (x64) then
      call sse_reg(PD, int(z'28'), top, top - 1)             ! movapd
      call sse_reg(PD, int(z'28'), top - 1, top - 2)
      call sse_reg(PD, int(z'28'), top - 2, top)
      single(top-2:top-1) = [single(top-1), single(top-2)]
      return
    end if
    call e2(int(z'D9'), int(z'C9'))
  end subroutine fswap

  subroutine fop_reversed(kd, op)          ! top op next, for 64-bit programs
    integer, intent(in) :: kd, op
    top = top - 1
    call to_kind(top, kd)
    call to_kind(top - 1, kd)
    call sse_reg(merge(SS, SD, kd == 4), SSE_OP(op), top, top - 1)
    call sse_reg(PD, int(z'28'), top - 1, top)             ! movapd
  end subroutine fop_reversed

  ! ---- several numbers at once: 2 real(8) or 4 real(4) in every register, with AVX2 twice as many. The
  ! registers are used in the same way as a stack; single says of which kind they are. With AVX2 all
  ! instructions between vload (vspread) and leave_vectors have the new form, because mixing it with the
  ! old one costs time while the upper halves are in use
  subroutine vex(wide, prefix, map, second, high, w)       ! high: is the last operand register 8 to 15?
    logical, intent(in) :: wide, high
    logical, intent(in), optional :: w     ! only with map 2
    integer, intent(in) :: prefix, map, second             ! second: register, -1: none
    integer :: p
    needs_avx2 = .true.
    p = 0
    if (prefix == PD) p = 1
    if (prefix == SS) p = 2
    if (prefix == SD) p = 3
    p = p + merge(4, 0, wide) + 8 * (15 - max(second, 0))
    if (map == 1 .and. .not. high) then
      call e2(int(z'C5'), 128 + p)
    else
      if (present(w)) then
        if (w) p = p + 128
      end if
      call e2(int(z'C4'), merge(192, 224, high) + map)
      call e1(p)
    end if
  end subroutine vex

  subroutine vex_at(wide, prefix, map, opc, reg, second, o, kind)
    logical, intent(in) :: wide
    integer, intent(in) :: prefix, map, opc, reg, second, kind
    type(opnd), intent(in) :: o
    integer :: h
    if (recording) call note(o, kind, .not. any(opc == [int(z'10'), int(z'28'), int(z'18'), int(z'19')]))
    h = -1
    if (kind /= K_OTHER) h = home_of(o)
    call vex(wide, prefix, map, second, h >= 8 .or. o%base >= 8)
    call e1(opc)
    if (h >= 8) then
      call e1(192 + 8 * reg + h - 8)
    else
      call modrm(reg, o)
    end if
  end subroutine vex_at

  integer function first_source(opc, reg)  ! arithmetic has two sources, movements and sqrt have one
    integer, intent(in) :: opc, reg
    first_source = reg
    if (any(opc == [int(z'10'), int(z'11'), int(z'28'), int(z'29'), int(z'51')])) first_source = -1
  end function first_source

  subroutine packed(opc, reg, other)       ! between registers
    integer, intent(in) :: opc, reg, other
    if (avx2) then
      call vex(.true., merge(0, PD, single(reg)), 1, first_source(opc, reg), .false.)
      call e1(opc)
    else
      if (.not. single(reg)) call e1(PD)
      call e2(int(z'0F'), opc)
    end if
    call e1(192 + 8 * reg + other)
  end subroutine packed

  subroutine packed_at(opc, reg, o, kind)
    integer, intent(in) :: opc, reg, kind
    type(opnd), intent(in) :: o
    if (avx2) then
      call vex_at(.true., merge(0, PD, single(reg)), 1, opc, reg, first_source(opc, reg), o, kind)
    else
      call sse(merge(0, PD, single(reg)), opc, reg, o, kind)
    end if
  end subroutine packed_at

  subroutine vload(kd, o)                  ! movupd, movups; movapd from a register
    integer, intent(in) :: kd
    type(opnd), intent(in) :: o
    if (top == 8) error stop 'internal error: too many vectors in registers'
    if (still_there(K_VECTOR, o)) then
      top = top + 1
      return
    end if
    single(top) = kd == 4
    top = top + 1
    call packed_at(merge(int(z'28'), int(z'10'), home_of(o) >= 0), top - 1, o, K_VECTOR)
  end subroutine vload

  subroutine vstore(kd, o)
    integer, intent(in) :: kd
    type(opnd), intent(in) :: o
    top = top - 1
    single(top) = kd == 4
    call packed_at(merge(int(z'29'), int(z'11'), home_of(o) >= 0), top, o, K_VECTOR)
    call remember_store(K_VECTOR, o)
  end subroutine vstore

  subroutine vop(op)                       ! next op top
    integer, intent(in) :: op
    top = top - 1
    call packed(SSE_OP(op), top - 1, top)
  end subroutine vop

  subroutine vop_at(op, o)                 ! top op [o]; without AVX2 o is at a multiple of 16 or in a register
    integer, intent(in) :: op
    type(opnd), intent(in) :: o
    call packed_at(SSE_OP(op), top - 1, o, K_VECTOR)
  end subroutine vop_at

  subroutine vneg()
    call packed_at(int(z'57'), top - 1, runtime_word(merge(24, 16, single(top - 1))), K_OTHER)
  end subroutine vneg

  subroutine vabs()
    call packed_at(int(z'54'), top - 1, runtime_word(merge(28, 20, single(top - 1))), K_OTHER)
  end subroutine vabs

  subroutine vsqrt()
    call packed(int(z'51'), top - 1, top - 1)
  end subroutine vsqrt

  subroutine vsquare()
    call packed(int(z'59'), top - 1, top - 1)
  end subroutine vsquare

  ! maximum or minimum of next (a) and top (b), exactly as gen_real does it: b if the numbers are equal;
  ! if one of them is not a number, the maximum is a and the minimum is b
  subroutine vchoose(maximum)
    logical, intent(in) :: maximum
    integer :: a, b, m, t
    top = top - 1
    a = top - 1
    b = top
    if (.not. maximum) then                ! minpd takes the second operand in both cases
      call packed(int(z'5D'), a, b)
      return
    end if
    m = top + 1
    t = top + 2
    if (t > 7) error stop 'internal error: too many vectors in registers'
    single(m) = single(a)
    single(t) = single(a)
    call packed(int(z'28'), m, a)          ! m = max(a, b)
    call packed(int(z'5F'), m, b)
    call packed(int(z'28'), t, a)          ! t: where one is not a number
    call packed(int(z'C2'), t, b)
    call e1(3)
    call packed(int(z'54'), a, t)          ! (a and t) or (m and not t)
    call packed(int(z'55'), t, m)
    call packed(int(z'56'), a, t)
  end subroutine vchoose

  ! c, a, b on the stack: c becomes a * b + c, c - a * b or a * b - c, rounded once. With squared there is no
  ! b; at: b is [o]. packs: for vectors, otherwise for one number
  subroutine fused(kd, op, packs, squared, o)
    integer, intent(in) :: kd, op
    logical, intent(in) :: packs, squared
    type(opnd), intent(in), optional :: o
    integer :: opc, a, c, h
    select case (op)
    case (FUSE_ADD);  opc = int(z'B8')
    case (FUSE_FROM); opc = int(z'BC')
    case default;     opc = int(z'BA')
    end select
    if (.not. packs) opc = opc + 1
    if (squared .or. present(o)) then
      a = top - 1
    else
      a = top - 2
    end if
    c = a - 1
    if (.not. packs) then
      do h = c, top - 1
        call to_kind(h, kd)
      end do
    end if
    if (present(o)) then
      if (recording) call note(o, merge(K_VECTOR, merge(K_REAL4, K_REAL8, kd == 4), packs), .false.)
      h = home_of(o)
      call vex(packs, PD, 2, a, h >= 8 .or. o%base >= 8, kd == 8)
      call e1(opc)
      if (h >= 8) then
        call e1(192 + 8 * c + h - 8)
      else
        call modrm(c, o)
      end if
    else
      call vex(packs, PD, 2, a, .false., kd == 8)
      call e1(opc)
      call e1(192 + 8 * c + merge(a, a + 1, squared))
    end if
    top = a
    single(c) = kd == 4
  end subroutine fused

  ! masks have all bits set where a condition is true. predicate: 0 =, 1 <, 2 <=, 4 /=, 5 not <, 6 not <=
  subroutine vcompare(predicate)           ! next, top: replaced by the mask
    integer, intent(in) :: predicate
    top = top - 1
    call packed(int(z'C2'), top - 1, top)
    call e1(predicate)
  end subroutine vcompare

  subroutine vcompare_at(predicate, o)     ! top and [o], see vop_at
    integer, intent(in) :: predicate
    type(opnd), intent(in) :: o
    if (o%seg /= SEG_NONE .and. o%base < 0) then           ! the immediate byte would disturb the fix-up
      call vload(merge(4, 8, single(top - 1)), o)
      call vcompare(predicate)
      return
    end if
    call packed_at(int(z'C2'), top - 1, o, K_VECTOR)
    call e1(predicate)
  end subroutine vcompare_at

  subroutine vmask(both)                   ! next and top, or next or top
    logical, intent(in) :: both
    top = top - 1
    call packed(merge(int(z'54'), int(z'56'), both), top - 1, top)
  end subroutine vmask

  subroutine vbut_not()                    ! next and not top
    top = top - 1
    call packed(int(z'55'), top, top - 1)
    call packed(int(z'28'), top - 1, top)
  end subroutine vbut_not

  subroutine vselect()                     ! a, b, mask: a where the mask is set, otherwise b
    top = top - 2
    call packed(int(z'54'), top - 1, top + 1)
    call packed(int(z'55'), top + 1, top)
    call packed(int(z'56'), top - 1, top + 1)
  end subroutine vselect

  subroutine vfunction(k)                  ! function k of the runtime library for one or two vectors, see rt/vmath.asm
    integer, intent(in) :: k               ! nothing else is in the registers
    integer :: i
    do i = 1, size(VECTOR_MATH)
      if (VECTOR_MATH(i) == k) exit
    end do
    if (top /= merge(2, 1, k == RT_POWR .or. k == RT_ATAN2)) error stop 'internal error: vectors in registers'
    call e1(int(z'E8'))
    call addfix(ncode, FIX_VECTOR, 2 * i - merge(1, 2, single(0)))
    call e4(0)
    top = 1
  end subroutine vfunction

  subroutine matrix_product(kd)            ! rt/mat.asm; EAX: address of the parameters
    integer, intent(in) :: kd
    if (avx2) needs_avx2 = .true.
    fused_products = fma
    call e1(int(z'E8'))
    call addfix(ncode, FIX_PRODUCT, merge(0, 1, kd == 8))
    call e4(0)
  end subroutine matrix_product

  subroutine vspread(kd, o)                ! copies of the scalar at o
    integer, intent(in) :: kd
    type(opnd), intent(in) :: o
    if (avx2) then                         ! vbroadcastsd, vbroadcastss
      top = top + 1
      single(top - 1) = kd == 4
      call vex_at(.true., PD, 2, merge(int(z'18'), int(z'19'), kd == 4), top - 1, -1, o, merge(K_REAL4, K_REAL8, kd == 4))
      return
    end if
    call fload(kd, o)
    if (single(top - 1)) then              ! shufps
      call packed(int(z'C6'), top - 1, top - 1)
      call e1(0)
    else                                   ! unpcklpd
      call packed(int(z'14'), top - 1, top - 1)
    end if
  end subroutine vspread

  subroutine vlast(kd, o)                  ! stores the scalar of the last iteration
    integer, intent(in) :: kd
    type(opnd), intent(in) :: o
    if (avx2) then
      top = top - 1
      call vex(.true., PD, 3, -1, .false.)                 ! vextractf128 xmm, ymm, 1
      call e2(int(z'19'), 192 + 9 * top)
      call e1(1)
      call vex(.false., merge(0, PD, kd == 4), 1, top, .false.)             ! vshufps or vunpckhpd
      call e2(merge(int(z'C6'), int(z'15'), kd == 4), 192 + 9 * top)
      if (kd == 4) call e1(255)
      if (home_of(o) >= 0) then
        call vex_at(.false., PD, 1, int(z'29'), top, -1, o, merge(K_REAL4, K_REAL8, kd == 4))
      else
        call vex_at(.false., merge(SS, SD, kd == 4), 1, int(z'11'), top, -1, o, merge(K_REAL4, K_REAL8, kd == 4))
      end if
      return
    end if
    if (single(top - 1)) then
      call packed(int(z'C6'), top - 1, top - 1)
      call e1(255)
    else                                   ! unpckhpd
      call packed(int(z'15'), top - 1, top - 1)
    end if
    call fstore(kd, o)
  end subroutine vlast

  subroutine leave_vectors()               ! vzeroupper; the lower halves stay
    if (.not. avx2) return
    call vex(.false., 0, 1, -1, .false.)
    call e1(int(z'77'))
  end subroutine leave_vectors

  subroutine fdrop()
    if (x64) then
      top = top - 1
      return
    end if
    call e2(int(z'DD'), int(z'D8'))
  end subroutine fdrop

  subroutine fneg()
    if (x64) then
      call sse(PD, int(z'57'), top - 1, runtime_word(merge(12, 8, single(top - 1))), K_OTHER)       ! xorpd with the sign bit
      return
    end if
    call e2(int(z'D9'), int(z'E0'))
  end subroutine fneg

  subroutine fabs()
    if (x64) then
      call sse(PD, int(z'54'), top - 1, runtime_word(merge(14, 10, single(top - 1))), K_OTHER)      ! andpd with the other bits
      return
    end if
    call e2(int(z'D9'), int(z'E1'))
  end subroutine fabs

  subroutine fsqrt(kd)
    integer, intent(in) :: kd
    if (x64) then
      call to_kind(top - 1, kd)
      call sse_reg(merge(SS, SD, kd == 4), int(z'51'), top - 1, top - 1)
      return
    end if
    call e2(int(z'D9'), int(z'FA'))
  end subroutine fsqrt

  subroutine fsquare(kd)
    integer, intent(in) :: kd
    if (x64) then
      call to_kind(top - 1, kd)
      call sse_reg(merge(SS, SD, kd == 4), int(z'59'), top - 1, top - 1)
      return
    end if
    call e2(int(z'D8'), int(z'C8'))
  end subroutine fsquare

  ! compares top with next and drops both. equality: CC_E, CC_NE; otherwise CC_A, CC_AE, which are
  ! false for NaN
  subroutine fcompare(equality)
    logical, intent(in) :: equality
    if (x64) then
      top = top - 2
      if (.not. (single(top) .and. single(top + 1))) then
        call to_kind(top, 8)
        call to_kind(top + 1, 8)
      end if
      if (equality) then                   ! cmpneqsd, also true for NaN; movmskpd eax or movmskps eax; test al,1
        call sse_reg(merge(SS, SD, single(top)), int(z'C2'), top, top + 1)
        call e1(4)
        if (.not. single(top)) call e1(PD)
        call e2(int(z'0F'), int(z'50'))
        call e1(192 + 8 * EAX + top)
        call e2(int(z'A8'), 1)
      else                                 ! ucomisd or ucomiss
        if (.not. single(top)) call e1(PD)
        call e2(int(z'0F'), int(z'2E'))
        call e1(192 + 8 * (top + 1) + top)
      end if
      return
    end if
    call e2(int(z'DE'), int(z'D9'))        ! fcompp; fnstsw ax
    call e2(int(z'DF'), int(z'E0'))
    if (equality) then
      call e2(int(z'80'), int(z'E4'))      ! and ah,45h; cmp ah,40h
      call e1(int(z'45'))
      call e2(int(z'80'), int(z'FC'))
      call e1(int(z'40'))
    else
      call e1(int(z'9E'))                  ! sahf
    end if
  end subroutine fcompare

  subroutine fcompare_at(o)                ! top, which stays, with a real(8): CC_BE, CC_AE
    type(opnd), intent(in) :: o
    if (x64) then
      call to_kind(top - 1, 8)
      call sse(PD, int(z'2E'), top - 1, o, K_REAL8)
      return
    end if
    call op_rm(int(z'DC'), 2, o, K_OTHER)
    call e2(int(z'DF'), int(z'E0'))        ! fnstsw ax; sahf
    call e1(int(z'9E'))
  end subroutine fcompare_at

  subroutine test_real_sign(o)             ! real(8); CC_E: the sign bit is 0
    type(opnd), intent(in) :: o
    type(opnd) :: h
    h = o
    h%disp = h%disp + 7
    call op_rm(int(z'F6'), 0, h, K_OTHER)
    call e1(128)
  end subroutine test_real_sign
end module m_x86
