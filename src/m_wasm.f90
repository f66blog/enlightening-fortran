! m_wasm - WebAssembly: translates the finished x64 code of a program to a module
!
! The code of a Linux program (rt/rtx64.asm with -DWASM, the library, the procedures) is the intermediate form: registers
! become local variables, jumps become structured control flow, SSE2 becomes the 128-bit operations of WebAssembly. So the
! module calculates exactly what the x64 program does. Addresses, words and descriptors are the same, too; the memory has
! at most 4 GB, so addresses are cut to 4 bytes when they are used.
!
! 1. collect_all: functions are what is reached from the start, from calls and from addresses of procedures (they are
!    numbers of table entries here). For each of them the registers that are used and changed are noted.
! 2. solve: which registers does a function need from its caller (parameters), which ones does it give back (results)?
!    RBP, R10 to R15 and XMM10 to XMM15 belong to every function alone: the convention of enfor. Procedures in Fortran
!    have their arguments on the stack and a result in RAX or XMM0; other registers may be read, but only garbage.
! 3. translate: the blocks of a function form a tree (each below the last block that always comes before it). Blocks
!    with one predecessor are written in its place, the others behind a WebAssembly block from which one jumps to them;
!    see N. Ramsey, Beyond Relooper (2022). This works because Fortran without goto has no loops with two entries.
module m_wasm
  use m_code
  implicit none
  private
  public :: wasm_module

  logical, public :: with_names = .false.      ! option -names: x64 addresses as names of the functions, to find errors here
  logical, public :: tracing = .false.         ! option -trace: every store is reported, see tests/trace.py
  ! the traceback (not -notraceback): before a call of a procedure in Fortran (or through an address, or of sv_frame in
  ! rt/rtx64.asm) the caller writes what call and push rbp would write on x86-64: the return address (of the x64 code)
  ! below the stack pointer and its own RBP below that. So [rbp] and [rbp+8] lead to the caller, see tb_walk in lib/r_io.f90
  ! After a trap (wasm/host.js), tbframe (FRAME_AT) is the frame of the innermost procedure in Fortran: the caller writes
  ! it before the call and again after the return. A division checks its divisor and calls `divide` (rt/linux.asm), which
  ! shows the place like after a crash. The custom section enfor.traceback (see m_emit, wasm_map) leads from the
  ! functions and the places in the module to the x64 code.
  logical, public :: wasm_traceback = .false.
  integer, public :: wasm_frame = 0            ! the entry of sv_frame
  integer, public :: wasm_divide = 0           ! the entry of divide
  integer, parameter, public :: FRAME_AT = 4198656       ! 401100h: tbframe in rt/rtx64.asm (-DTRACEBACK)
  integer, allocatable, public :: wpairs(:,:)  ! place in the module, x64 address of each instruction
  integer, public :: nwpairs = 0
  integer, allocatable, public :: wfunc(:,:)   ! for each function from 1: x64 address, frame size + 1 (0: none), 1 in Fortran
  integer :: current = 0                       ! the function that is translated
  logical, allocatable :: reaches(:)           ! the function may call a procedure in Fortran
  ! ---- output
  character(len=1), allocatable :: ob(:)       ! the code of the function
  integer :: nob = 0
  character(len=1), allocatable :: cb(:)       ! all the code
  integer :: ncb = 0
  integer, parameter :: T_I32 = 127, T_I64 = 126, T_F32 = 125, T_F64 = 124, T_V = 123
  integer, parameter :: L_KEYS = 80
  integer :: loc(0:L_KEYS) = -1                ! numbers of the local variables, see local
  integer :: nloc = 0, nparam = 0, loctype(0:L_KEYS) = 0
  ! keys: 0-15 registers, 16-31 the same as real(8), 32-47 real(4), 48-63 vectors, and
  integer, parameter :: L_FA = 64, L_FB = 65, L_FC = 66, L_FX = 67, L_FY = 68, L_LOW = 69, L_T32 = 70, L_T32B = 71, &
    L_T64 = 72, L_T64B = 73, L_D1 = 74, L_D2 = 75, L_S1 = 76, L_S2 = 77, L_V1 = 78, L_V2 = 79
  integer :: kind_of(0:15) = 0
  integer :: cat = 0                           ! what the saved flags mean:
  integer, parameter :: C_CMP = 1, C_RES = 2, C_COUNT = 3, C_SHIFT = 4, C_REAL = 5, C_NEG = 6
  integer :: fused = 0                         ! instruction whose flags are used directly by the next one
  ! ---- function types
  integer(i8), allocatable :: sig_p(:), sig_r(:)
  integer :: nsig = 0
  integer :: section_at = 0

contains


  integer function signature(p, r) result(k)   ! number of a function type
    integer(i8), intent(in) :: p, r
    integer(i8), allocatable :: t(:)
    do k = 1, nsig
      if (sig_p(k) == p .and. sig_r(k) == r) return
    end do
    if (nsig == size(sig_p)) then
      allocate(t(2 * nsig))
      t(1:nsig) = sig_p
      call move_alloc(t, sig_p)
      allocate(t(2 * nsig))
      t(1:nsig) = sig_r
      call move_alloc(t, sig_r)
    end if
    nsig = nsig + 1
    sig_p(nsig) = p
    sig_r(nsig) = r
    k = nsig
  end function signature

  ! ---------------------------------------------------------------- output
  subroutine o(b)
    integer, intent(in) :: b
    if (nob == size(ob)) call larger(ob)
    nob = nob + 1
    ob(nob) = achar(b)
  end subroutine o

  subroutine larger(b)
    character(len=1), allocatable, intent(inout) :: b(:)
    character(len=1), allocatable :: t(:)
    integer :: n
    n = size(b)
    allocate(t(2 * n))
    t(1:n) = b
    call move_alloc(t, b)
  end subroutine larger

  subroutine unsigned(v)                       ! LEB128
    integer, intent(in) :: v
    integer :: r
    r = v
    do while (iand(r, not(127)) /= 0)
      call o(ior(iand(r, 127), 128))
      r = ishft(r, -7)
    end do
    call o(r)
  end subroutine unsigned

  subroutine signed(v)
    integer(i8), intent(in) :: v
    integer(i8) :: r
    integer :: b
    r = v
    do
      b = int(iand(r, 127_i8))
      r = shifta(r, 7)
      if ((r == 0 .and. b < 64) .or. (r == -1 .and. b >= 64)) exit
      call o(b + 128)
    end do
    call o(b)
  end subroutine signed

  subroutine const32(v)
    integer, intent(in) :: v
    call o(int(z'41'))
    call signed(int(v, kind=i8))
  end subroutine const32

  subroutine const64(v)
    integer(i8), intent(in) :: v
    call o(int(z'42'))
    call signed(v)
  end subroutine const64

  subroutine simd(op)
    integer, intent(in) :: op
    call o(int(z'FD'))
    call unsigned(op)
  end subroutine simd

  subroutine memory_op(op, log, off)           ! log: usual alignment
    integer, intent(in) :: op, log, off
    call o(op)
    call unsigned(log)
    call unsigned(off)
  end subroutine memory_op

  subroutine zero_vector()
    integer :: k
    call simd(12)
    do k = 1, 16
      call o(0)
    end do
  end subroutine zero_vector

  ! ---- local variables get their numbers when they are used first
  integer function local(key)
    integer, intent(in) :: key
    if (loc(key) < 0) then
      loc(key) = nloc
      select case (key)
      case (ESP, EBP, L_FC, L_LOW, L_T32, L_T32B)
        loctype(nloc) = T_I32
      case (16:31, L_FX, L_FY, L_D1, L_D2)
        loctype(nloc) = T_F64
      case (32:47, L_S1, L_S2)
        loctype(nloc) = T_F32
      case (48:63, L_V1, L_V2)
        loctype(nloc) = T_V
      case default
        loctype(nloc) = T_I64
      end select
      nloc = nloc + 1
    end if
    local = loc(key)
  end function local

  subroutine get(key)
    integer, intent(in) :: key
    call o(int(z'20'))
    call unsigned(local(key))
  end subroutine get

  subroutine set(key)
    integer, intent(in) :: key
    call o(int(z'21'))
    call unsigned(local(key))
  end subroutine set

  subroutine tee(key)
    integer, intent(in) :: key
    call o(int(z'22'))
    call unsigned(local(key))
  end subroutine tee

  ! ---- general registers. Values of 4 bytes are of type i32 on the stack of WebAssembly, others i64
  subroutine read_reg(r, sz)
    integer, intent(in) :: r, sz
    call get(r)
    if (r == ESP .or. r == EBP) then
      if (sz == 8) call o(int(z'AD'))
    else if (sz /= 8) then
      call o(int(z'A7'))
    end if
    if (sz == 1) then
      call const32(255)
      call o(int(z'71'))
    end if
  end subroutine read_reg

  subroutine write_reg(r, sz)
    integer, intent(in) :: r, sz
    if (r == ESP .or. r == EBP) then
      if (sz == 8) call o(int(z'A7'))
    else if (sz /= 8) then
      call o(int(z'AD'))
    end if
    call set(r)
  end subroutine write_reg

  ! the address of an operand; the result is the constant part for the memory instruction. It is only used relative to
  ! the stack: other addresses are calculated completely, because a first part may be negative
  integer function address(i) result(off)
    type(ins_t), intent(in) :: i
    off = 0
    if (i%base < 0 .and. i%idx < 0) then
      if (in_text(i%disp)) call trouble('data in the code', i%at)
      call const32(i%disp)
      return
    end if
    if (i%base == EBP .and. framed >= 0 .and. i%disp + framed >= 0) then
      call get(L_LOW)
      off = i%disp + framed
    else if (i%base >= 0) then
      call read_reg(i%base, 4)
      if (i%base == ESP .and. i%disp >= 0) off = i%disp
    end if
    if (i%idx >= 0) then
      if (i%base == EBP .or. i%base == ESP) then           ! the constant part belongs to the first part
        if (off /= 0) then
          call const32(off)
          call o(int(z'6A'))
        end if
      end if
      call read_reg(i%idx, 4)
      if (i%sc > 0) then
        call const32(i%sc)
        call o(int(z'74'))
      end if
      if (i%base >= 0) call o(int(z'6A'))
      if (off /= 0 .or. (i%base == EBP .and. framed >= 0 .and. i%disp + framed >= 0)) then
        off = 0
        return
      end if
    end if
    if (off /= 0 .or. i%disp == 0) return
    if (i%base == EBP .and. framed >= 0 .and. i%disp + framed >= 0) return
    call const32(i%disp)
    call o(int(z'6A'))
  end function address

  subroutine load_mem(i, sz)                   ! an integer
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz
    integer :: off
    off = address(i)
    if (sz == 8) call memory_op(int(z'29'), 3, off)
    if (sz == 4) call memory_op(int(z'28'), 2, off)
    if (sz == 1) call memory_op(int(z'2D'), 0, off)
  end subroutine load_mem

  subroutine store_op(sz, off)
    integer, intent(in) :: sz, off
    if (sz == 8) call memory_op(int(z'37'), 3, off)
    if (sz == 4) call memory_op(int(z'36'), 2, off)
    if (sz == 1) call memory_op(int(z'3A'), 0, off)
  end subroutine store_op

  subroutine source(i, sz)                     ! constant, memory or register
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz
    if (i%hasimm) then
      if (sz == 8) call const64(i%imm)
      if (sz == 4) call const32(int(i%imm))
      if (sz == 1) call const32(iand(int(i%imm), 255))
    else if (i%mem == 1) then
      call load_mem(i, sz)
    else
      call read_reg(i%s, sz)
    end if
  end subroutine source

  subroutine arith(op, sz)                     ! code for i32; the ones for i64 are 18 higher
    integer, intent(in) :: op, sz
    call o(op + merge(18, 0, sz == 8))
  end subroutine arith

  ! ---- XMM registers
  subroutine get_real(r, k)                    ! register r (0 to 15) as kind k
    integer, intent(in) :: r, k
    integer :: c
    c = kind_of(r)
    if (c == k) then
      call get(16 * k + r)
    else if (c == K_ZERO) then
      call zero_real(k)
    else if (k == K_V) then
      if (c == K_NONE) then
        call zero_vector()
        return
      end if
      call zero_vector()
      call get(16 * c + r)
      call simd(merge(34, 32, c == K_F64))
      call o(0)
    else if (c == K_V) then
      call get(48 + r)
      call simd(merge(33, 31, k == K_F64))
      call o(0)
    else if (c == K_NONE) then
      call zero_real(k)
    else                                       ! the bits of the other kind
      call zero_vector()
      call get(16 * c + r)
      call simd(merge(34, 32, c == K_F64))
      call o(0)
      call simd(merge(33, 31, k == K_F64))
      call o(0)
    end if
  end subroutine get_real

  subroutine zero_real(k)
    integer, intent(in) :: k
    integer :: j
    if (k == K_V) then
      call zero_vector()
      return
    end if
    call o(merge(int(z'44'), int(z'43'), k == K_F64))
    do j = 1, merge(8, 4, k == K_F64)
      call o(0)
    end do
  end subroutine zero_real

  subroutine set_real(r, k)
    integer, intent(in) :: r, k
    call set(16 * k + r)
    kind_of(r) = k
  end subroutine set_real

  subroutine real_source(i, k)                 ! of kind k: register or memory
    type(ins_t), intent(in) :: i
    integer, intent(in) :: k
    integer :: off
    if (i%mem == 0) then
      call get_real(i%s - 16, k)
      return
    end if
    off = address(i)
    if (k == K_F64) call memory_op(int(z'2B'), 3, off)
    if (k == K_F32) call memory_op(int(z'2A'), 2, off)
    if (k == K_V) then
      call o(int(z'FD'))
      call memory_op(0, 0, off)
    end if
  end subroutine real_source



  ! ---------------------------------------------------------------- order of the blocks
  subroutine arrange()
    integer, allocatable :: stack(:), state(:)
    integer :: n, k, j, s, t, p
    logical :: changed
    allocate(stack(nbl + 1), state(nbl))
    if (allocated(order)) then
      if (size(order) < nbl) deallocate(order)
    end if
    if (.not. allocated(order)) allocate(order(2 * nbl))
    state = 0
    n = 1
    stack(1) = 1
    state(1) = 1
    norder = nbl
    do while (n > 0)                           ! depth first
      k = stack(n)
      s = 0
      if (state(k) == 1) s = bl(k)%s1
      if (state(k) == 2) s = bl(k)%s2
      state(k) = state(k) + 1
      if (state(k) > 3) then
        order(norder) = k
        norder = norder - 1
        n = n - 1
      else if (s > 0) then
        if (state(s) == 0) then
          state(s) = 1
          n = n + 1
          stack(n) = s
        end if
      end if
    end do
    do k = 1, nbl - norder                     ! blocks that are not reached are gone
      order(k) = order(k + norder)
    end do
    norder = nbl - norder
    do k = 1, norder
      bl(order(k))%rpo = k
    end do
    bl(1)%idom = 1
    do                                         ! Cooper, Harvey and Kennedy: the block above each block
      changed = .false.
      do j = 1, norder
        k = order(j)
        do p = 1, 2
          s = merge(bl(k)%s1, bl(k)%s2, p == 1)
          if (s == 0 .or. s == 1) cycle
          t = common(k, bl(s)%idom)
          if (t /= bl(s)%idom) then
            bl(s)%idom = t
            changed = .true.
          end if
        end do
      end do
      if (.not. changed) exit
    end do
    do j = 1, norder
      k = order(j)
      do p = 1, 2
        s = merge(bl(k)%s1, bl(k)%s2, p == 1)
        if (s == 0) cycle
        if (bl(s)%rpo > bl(k)%rpo) then
          bl(s)%preds = bl(s)%preds + 1
        else
          t = k
          do while (t /= s .and. t /= 1)
            t = bl(t)%idom
          end do
          if (t /= s) call trouble('a loop with two entries', bl(s)%at)
          bl(s)%head = .true.
        end if
      end do
    end do
    do j = norder, 2, -1                       ! lists of the blocks below, in this order
      k = order(j)
      t = bl(k)%idom
      bl(k)%sister = bl(t)%child
      bl(t)%child = k
    end do
  end subroutine arrange

  integer function common(a, b)
    integer, intent(in) :: a, b
    integer :: i, j
    i = a
    j = b
    if (j == 0) then
      common = i
      return
    end if
    do while (i /= j)
      do while (bl(i)%rpo > bl(j)%rpo)
        i = bl(i)%idom
      end do
      do while (bl(j)%rpo > bl(i)%rpo)
        j = bl(j)%idom
      end do
    end do
    common = i
  end function common

  ! ---- what is needed behind each instruction, and the kinds of the real numbers at the start of each block
  subroutine liveness(f)
    integer, intent(in) :: f
    integer :: j, k, m, g, r
    integer(i8) :: live, n
    logical :: changed
    integer :: ks(0:15)
    if (allocated(after)) then
      if (size(after) < nx) deallocate(after)
    end if
    if (.not. allocated(after)) allocate(after(2 * nx))
    do j = 1, norder
      k = order(j)
      live = 0                                 ! use: what the block needs if nothing is needed behind it
      n = 0
      do m = bl(k)%first, bl(k)%last
        call effect(m)
        live = ior(live, without(x(m)%use, n))
        n = ior(n, x(m)%def)
      end do
      bl(k)%use = live
      bl(k)%def = n
    end do
    do
      changed = .false.
      do j = norder, 1, -1
        k = order(j)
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
    do j = 1, norder
      k = order(j)
      live = bl(k)%liveout
      do m = bl(k)%last, bl(k)%first, -1
        after(m) = live
        live = ior(without(live, x(m)%def), x(m)%use)
      end do
    end do
    if (has(bl(1)%livein, 32)) call trouble('flags from the caller', bl(1)%at)
    ! ---- kinds
    do k = 1, nbl
      bl(k)%seen = .false.
      bl(k)%kinds = 0
    end do
    ks = K_NONE
    do r = 0, 15
      if (has(fu(f)%params, r + 16)) ks(r) = K_V
    end do
    bl(1)%kinds = packed(ks)
    bl(1)%seen = .true.
    do
      changed = .false.
      do j = 1, norder
        k = order(j)
        if (.not. bl(k)%seen) cycle
        call unpack_kinds(bl(k)%kinds, ks)
        do m = bl(k)%first, bl(k)%last
          if (iand(x(m)%def, 4294901760_i8) == 0) cycle
          if (x(m)%op == O_CALL .or. x(m)%op == O_CALLI) then
            do r = 0, 15
              if (has(x(m)%def, r + 16)) ks(r) = K_V
            end do
          else
            g = result_kind(x(m), ks)
            ks(x(m)%d - 16) = g
          end if
        end do
        if (bl(k)%s1 > 0) call flow(bl(k)%s1)
        if (bl(k)%s2 > 0) call flow(bl(k)%s2)
      end do
      if (.not. changed) exit
    end do

  contains

    subroutine effect(m)                       ! of calls and of the end
      integer, intent(in) :: m
      integer :: g
      select case (x(m)%op)
      case (O_CALL, O_CALLI)
        g = 1
        if (x(m)%op == O_CALL) g = function_at(follow(x(m)%target))
        call sets(x(m))
        x(m)%use = ior(x(m)%use, fu(g)%params)
        if (marked(g) .or. resets(g)) x(m)%use = ior(x(m)%use, 32_i8)       ! RBP, see call_function
        x(m)%def = ior(fu(g)%results, FLAGS)
        x(m)%aux = g
      case (O_RET)
        x(m)%use = fu(f)%results
      end select
    end subroutine effect

    subroutine flow(s)
      integer, intent(in) :: s
      integer :: ka(0:15), r
      integer(i8) :: v
      call unpack_kinds(bl(s)%kinds, ka)
      do r = 0, 15
        if (.not. has(bl(s)%livein, r + 16)) then
          ka(r) = K_NONE
        else if (.not. bl(s)%seen) then
          ka(r) = ks(r)
        else
          ka(r) = joined(ka(r), ks(r))
        end if
      end do
      v = packed(ka)
      if (.not. bl(s)%seen .or. v /= bl(s)%kinds) changed = .true.
      bl(s)%kinds = v
      bl(s)%seen = .true.
    end subroutine flow
  end subroutine liveness




  ! ---------------------------------------------------------------- flags
  ! After an instruction that sets flags which are needed, FA and FB hold two numbers whose comparison gives them
  subroutine keep_result(i, code)              ! the result is in a register or was left in T64
    type(ins_t), intent(in) :: i
    integer, intent(in) :: code
    if (i%d >= 0) then
      call read_reg(i%d, i%sz)
      call widen(i%sz)
      call set(L_FA)
    end if
    call const64(0_i8)
    call set(L_FB)
    cat = code
  end subroutine keep_result

  subroutine widen(sz)                         ! with the sign
    integer, intent(in) :: sz
    if (sz == 4) call o(int(z'AC'))
    if (sz == 1) then
      call o(int(z'C0'))                       ! i32.extend8_s
      call o(int(z'AC'))
    end if
  end subroutine widen

  subroutine negate()
    call o(int(z'45'))
  end subroutine negate

  subroutine condition(cc, k)                  ! leaves 0 or 1 (i32); k: instruction that uses it
    integer, intent(in) :: cc, k
    integer, parameter :: CODES(0:15) = [0, 0, int(z'54'), int(z'5A'), int(z'51'), int(z'52'), int(z'58'), int(z'56'), &
      int(z'53'), int(z'59'), 0, 0, int(z'53'), int(z'59'), int(z'57'), int(z'55')]
    integer :: c, sz
    type(ins_t) :: i
    if (fused > 0) then
      i = x(fused)
      sz = i%sz
      if (i%op == O_ALU .and. i%aux == 7) then           ! cmp a,b; jcc
        call first_operand(i, sz)
        if (sz == 1) call o(int(z'C0'))
        if (sz == 1 .and. i%hasimm) then
          call const32(int(i%imm))
        else
          call source(i, sz)
          if (sz == 1) call o(int(z'C0'))
        end if
        cat = C_CMP
      else                                     ! compare a register with 0
        call read_reg(i%d, sz)
        if (sz == 1) call o(int(z'C0'))
        if (cc == 4) then
          call o(merge(int(z'50'), int(z'45'), sz == 8))
          return
        end if
        if (sz == 8) call const64(0_i8)
        if (sz /= 8) call const32(0)
        cat = C_RES
        if (i%op == O_INC .or. i%op == O_DEC .or. i%op == O_ALU) cat = C_COUNT
        if (i%op == O_TEST .or. (i%op == O_ALU .and. any(i%aux == [1, 4, 6]))) cat = C_RES
      end if
      if (cat == C_CMP .and. (cc == 8 .or. cc == 9)) then            ! the sign of the difference
        call arith(int(z'6B'), sz)
        if (sz == 8) call const64(0_i8)
        if (sz /= 8) call const32(0)
      end if
      c = CODES(cc)
      if (sz /= 8) c = c - 11
      call check(cc, k)
      call o(c)
      return
    end if
    if (cat == C_REAL) then
      select case (cc)
      case (7)                                 ! above
        call reals(int(z'64'))
      case (6)
        call reals(int(z'64'))
        call negate()
      case (3)
        call reals(int(z'66'))
      case (2)
        call reals(int(z'66'))
        call negate()
      case (4, 5)
        call reals(int(z'63'))
        call reals(int(z'64'))
        call o(int(z'72'))
        if (cc == 4) call negate()
      case (10, 11)                            ! not comparable
        call get(L_FX)
        call get(L_FX)
        call o(int(z'62'))
        call get(L_FY)
        call get(L_FY)
        call o(int(z'62'))
        call o(int(z'72'))
        if (cc == 11) call negate()
      case default
        call trouble('unknown condition', x(k)%at)
      end select
      return
    end if
    if (cat == C_SHIFT .and. (cc == 2 .or. cc == 3)) then
      call get(L_FC)
      if (cc == 3) call negate()
      return
    end if
    if (cat == C_NEG .and. (cc == 2 .or. cc == 3)) then
      call get(L_FA)
      call o(int(z'50'))
      if (cc == 2) call negate()
      return
    end if
    call check(cc, k)
    call get(L_FA)
    call get(L_FB)
    if (cat == C_CMP .and. (cc == 8 .or. cc == 9)) then
      call o(int(z'7D'))
      call const64(0_i8)
    end if
    call o(CODES(cc))
  end subroutine condition

  subroutine check(cc, k)                      ! do the kept values give this condition?
    integer, intent(in) :: cc, k
    if (cc <= 1 .or. cc == 10 .or. cc == 11 .or. cat == 0) call trouble('unknown condition', x(k)%at)
    if (cat == C_CMP .or. cat == C_RES) return
    if (cc /= 4 .and. cc /= 5 .and. cc /= 8 .and. cc /= 9) call trouble('unknown condition', x(k)%at)
  end subroutine check

  subroutine reals(op)
    integer, intent(in) :: op
    call get(L_FX)
    call get(L_FY)
    call o(op)
  end subroutine reals

  subroutine first_operand(i, sz)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz
    if (i%mem == 2) then
      call load_mem(i, sz)
    else
      call read_reg(i%d, sz)
    end if
  end subroutine first_operand

  ! can the instruction behind k take its flags from the registers?
  logical function fusible(k, last)
    integer, intent(in) :: k, last
    integer :: cc
    fusible = .false.
    if (k >= last) return
    if (.not. has(x(k+1)%use, 32) .or. has(after(k+1), 32)) return
    if (x(k+1)%op /= O_JCC .and. x(k+1)%op /= O_CMOV .and. x(k+1)%op /= O_SETCC) return
    cc = x(k+1)%aux
    select case (x(k)%op)
    case (O_ALU)
      if (x(k)%aux == 7) then
        fusible = .true.
      else
        fusible = x(k)%d >= 0 .and. (cc == 4 .or. cc == 5 .or. any(x(k)%aux == [1, 4, 6]))
      end if
    case (O_TEST)
      fusible = x(k)%d >= 0 .and. x(k)%d == x(k)%s
    case (O_INC, O_DEC, O_NEG)
      fusible = x(k)%d >= 0 .and. (cc == 4 .or. cc == 5 .or. ((cc == 8 .or. cc == 9) .and. x(k)%op /= O_NEG))
    end select
  end function fusible

  subroutine report(i)                         ! call 9999 of the system: address of the instruction, place, value
    type(ins_t), intent(in) :: i
    integer :: off, k, sz
    type(ins_t) :: m
    if (i%op /= O_PUSH .and. i%mem /= 2) return
    if (i%op == O_TEST .or. (i%op == O_ALU .and. i%aux == 7) .or. (i%op == O_PUSH .and. i%s == -2)) return
    m = i
    sz = i%sz
    if (i%op == O_FMOV) sz = merge(4, 8, i%sz == K_F32)
    if (i%op == O_PUSH) then
      m = ins_t(base=ESP)
      sz = 8
    end if
    call const32(9999)
    call const64(int(i%at, kind=i8))
    off = address(m)
    call const32(off)
    call o(int(z'6A'))
    call o(int(z'AD'))
    off = address(m)
    if (sz == 8) call memory_op(int(z'29'), 0, off)
    if (sz == 4) call memory_op(int(z'35'), 0, off)
    if (sz == 1) call memory_op(int(z'31'), 0, off)
    do k = 1, 3
      call const64(0_i8)
    end do
    call o(int(z'10'))
    call unsigned(0)
    call o(int(z'1A'))
  end subroutine report

  ! ---------------------------------------------------------------- one instruction
  subroutine one(k, last)
    integer, intent(in) :: k, last
    type(ins_t) :: i
    logical :: flagged
    integer :: sz, off, r, n, z
    integer(i8) :: live
    i = x(k)
    live = after(k)
    flagged = has(i%def, 32) .and. has(live, 32)
    if (flagged) then
      fused = 0
      if (fusible(k, last)) then
        fused = k
        flagged = .false.
        if ((i%op == O_ALU .and. i%aux == 7) .or. i%op == O_TEST) return
      end if
    end if
    ! --- results that nobody needs
    if (i%def /= 0 .and. iand(i%def, live) == 0 .and. i%mem /= 2 .and. i%op /= O_CALL .and. i%op /= O_CALLI .and. &
        i%op /= O_MOVS .and. i%op /= O_STOS .and. i%op /= O_REPSTOS .and. i%op /= O_PUSH .and. i%op /= O_SYSCALL .and. &
        i%op /= O_IDIV .and. i%op /= O_DIV) return
    sz = i%sz
    select case (i%op)
    case (O_NOP)
    case (O_MOV)
      if (i%mem == 2) then
        off = address(i)
        call source_plain(i, sz)
        call store_op(sz, off)
      else if (i%hasimm .and. i%d /= ESP .and. i%d /= EBP) then
        if (sz == 4) call const64(iand(i%imm, 4294967295_i8))
        if (sz == 8) call const64(i%imm)
        if (sz == 1) call const64(iand(i%imm, 255_i8))
        call set(i%d)
      else if (i%mem == 0 .and. .not. i%hasimm .and. (i%d == ESP .or. i%d == EBP) .and. (i%s == ESP .or. i%s == EBP)) then
        call get(i%s)
        call set(i%d)
      else if (i%mem == 1 .and. sz == 4 .and. i%d /= ESP .and. i%d /= EBP) then
        off = address(i)
        call memory_op(int(z'35'), 2, off)     ! i64.load32_u
        call set(i%d)
      else
        call source(i, sz)
        call write_reg(i%d, sz)
      end if
    case (O_MOVZX)
      if (i%mem == 1) then
        off = address(i)
        call memory_op(int(z'31'), 0, off)     ! i64.load8_u
        call set(i%d)
      else
        call read_reg(i%s, 1)
        call write_reg(i%d, 4)
      end if
    case (O_MOVSXD)
      if (i%mem == 1) then
        off = address(i)
        call memory_op(int(z'34'), 2, off)     ! i64.load32_s
      else
        call get(i%s)
        call o(int(z'C4'))
      end if
      call set(i%d)
    case (O_LEA)
      if (i%base < 0 .and. i%idx < 0) then
        if (in_text(i%disp)) then
          call const64(int(slot_of(i%disp), kind=i8))
        else
          call const64(int(i%disp, kind=i8))
        end if
        call write_reg(i%d, 8)
        return
      end if
      n = 0
      if (i%base == EBP .and. framed >= 0) then
        call get(L_LOW)
        if (i%disp + framed /= 0) then
          call const32(i%disp + framed)
          call o(int(z'6A'))
        end if
        call o(int(z'AD'))
        n = 1
      else if (i%base >= 0) then
        call read_reg(i%base, 8)
      end if
      if (i%idx >= 0) then
        call read_reg(i%idx, 8)
        if (i%sc > 0) then
          call const64(int(i%sc, kind=i8))
          call o(int(z'86'))
        end if
        if (i%base >= 0) call o(int(z'7C'))
      end if
      if (n == 0 .and. i%disp /= 0) then
        call const64(int(i%disp, kind=i8))
        call o(int(z'7C'))
      end if
      if (sz == 4) call o(int(z'A7'))
      call write_reg(i%d, sz)
    case (O_ALU)
      call alu(i, k, flagged)
    case (O_TEST)
      if (.not. flagged) return
      call first_operand(i, sz)
      if (.not. (i%mem == 0 .and. i%s == i%d)) then
        call source_plain(i, sz)
        call arith(int(z'71'), sz)
      end if
      call widen(sz)
      call set(L_FA)
      call const64(0_i8)
      call set(L_FB)
      cat = C_RES
    case (O_INC, O_DEC, O_NEG, O_NOT)
      if (i%mem == 2) then
        off = address(i)
        call tee(L_T32)
        call get(L_T32)
        if (sz == 8) call memory_op(int(z'29'), 3, off)
        if (sz == 4) call memory_op(int(z'28'), 2, off)
        if (sz == 1) call memory_op(int(z'2D'), 0, off)
        if (i%op == O_NEG .or. i%op == O_NOT) call trouble('unknown instruction', i%at)
        call number(sz, merge(1, -1, i%op == O_INC))
        call arith(int(z'6A'), sz)
        if (flagged) then
          if (sz /= 8) call o(int(z'AC'))
          call tee(L_FA)
          if (sz /= 8) call o(int(z'A7'))
        end if
        call store_op(sz, off)
      else
        if (i%op == O_NEG) call number(sz, 0)
        call read_reg(i%d, sz)
        if (i%op == O_NEG) then
          call arith(int(z'6B'), sz)
        else if (i%op == O_NOT) then
          call number(sz, -1)
          call arith(int(z'73'), sz)
        else
          call number(sz, merge(1, -1, i%op == O_INC))
          call arith(int(z'6A'), sz)
        end if
        call write_reg(i%d, sz)
      end if
      if (flagged) call keep_result(i, merge(C_NEG, C_COUNT, i%op == O_NEG))
    case (O_IMUL)
      if (flagged) call trouble('unknown condition', i%at)
      if (i%hasimm) then
        if (i%mem == 1) call load_mem(i, sz)
        if (i%mem == 0) call read_reg(i%s, sz)
        call number8(sz, i%imm)
      else
        call read_reg(i%d, sz)
        call source(i, sz)
      end if
      call arith(int(z'6C'), sz)
      call write_reg(i%d, sz)
    case (O_SHIFT)
      call shift(i, flagged)
    case (O_CDQ)
      call read_reg(EAX, sz)
      call number(sz, 8 * sz - 1)
      call arith(int(z'75'), sz)
      call write_reg(EDX, sz)
    case (O_IDIV)
      call check_divisor(i, sz)
      call read_reg(EAX, sz)                   ! EDX is the sign of EAX
      call source(i, sz)
      call arith(int(z'6D'), sz)
      if (sz == 4) call o(int(z'AD'))
      call set(L_T64)
      if (has(live, EDX)) then
        call read_reg(EAX, sz)
        call source(i, sz)
        call arith(int(z'6F'), sz)
        call write_reg(EDX, sz)
      end if
      call get(L_T64)
      call set(EAX)
    case (O_DIV)
      call check_divisor(i, sz)
      if (sz == 8) then                        ! EDX is 0
        call get(EAX)
        call set(L_T64)
        call source(i, 8)
        call set(L_T64B)
      else
        call get(EDX)
        call const64(32_i8)
        call o(int(z'86'))
        call read_reg(EAX, 4)
        call o(int(z'AD'))
        call o(int(z'84'))
        call set(L_T64)
        call source(i, 4)
        call o(int(z'AD'))
        call set(L_T64B)
      end if
      call get(L_T64)
      call get(L_T64B)
      call o(int(z'80'))
      call set(EAX)
      if (has(live, EDX)) then
        call get(L_T64)
        call get(L_T64B)
        call o(int(z'82'))
        call set(EDX)
      end if
    case (O_PUSH)
      if (i%s == -2) then
        call move_stack(-8)
        return
      end if
      if (i%mem == 1 .or. i%s == ESP) then     ! the operand is calculated with the old value of RSP
        call source(i, 8)
        call set(L_T64)
      end if
      call get(ESP)
      call const32(-8)
      call o(int(z'6A'))
      call tee(ESP)
      if (i%mem == 1 .or. i%s == ESP) then
        call get(L_T64)
      else
        call source(i, 8)
      end if
      call store_op(8, 0)
    case (O_POP)
      if (has(live, i%d)) then
        call get(ESP)
        call memory_op(int(z'29'), 3, 0)
        call write_reg(i%d, 8)
      end if
      call move_stack(8)
    case (O_LEAVE)
      call get(EBP)
      call const32(8)
      call o(int(z'6A'))
      call set(ESP)
      if (has(live, EBP)) call trouble('unknown use of RBP', i%at)
    case (O_CALL, O_CALLI)
      call call_function(i)
    case (O_MOVS)
      call get(EDI)
      call o(int(z'A7'))
      call get(ESI)
      call o(int(z'A7'))
      call byte_count(sz)
      call o(int(z'A7'))
      call o(int(z'FC'))
      call o(10)
      call o(0)
      call o(0)
      if (has(live, ESI)) call advance(ESI, sz)
      if (has(live, EDI)) call advance(EDI, sz)
      if (has(live, ECX)) then
        call const64(0_i8)
        call set(ECX)
      end if
    case (O_STOS)
      call read_reg(EDI, 4)
      call read_reg(EAX, sz)
      call store_op(sz, 0)
      call get(EDI)
      call const64(int(sz, kind=i8))
      call o(int(z'7C'))
      call set(EDI)
    case (O_REPSTOS)
      call fill(sz)
      if (has(live, EDI)) call advance(EDI, sz)
      if (has(live, ECX)) then
        call const64(0_i8)
        call set(ECX)
      end if
    case (O_SYSCALL)
      call read_reg(EAX, 4)
      do r = 1, 6
        if (r > i%aux) then
          call const64(0_i8)
        else
          n = merge(EDI, ESI, r == 1)
          if (r == 3) n = EDX
          if (r == 4) n = ECX
          if (r >= 5) n = r + 3
          call read_reg(n, 8)
        end if
      end do
      call o(int(z'10'))
      call unsigned(0)
      call set(EAX)
    case (O_CMOV)
      call source(i, sz)
      if (sz == 4) call o(int(z'AD'))
      call read_reg(i%d, 8)
      call condition(i%aux, k)
      fused = 0
      call o(int(z'1B'))
      call write_reg(i%d, 8)
    case (O_SETCC)
      if (i%mem /= 0) call trouble('unknown instruction', i%at)
      call condition(i%aux, k)
      fused = 0
      call write_reg(i%d, 4)
    case (O_BSF, O_BSR)
      if (flagged) call trouble('unknown condition', i%at)
      if (i%op == O_BSR) call number(sz, 8 * sz - 1)
      call source(i, sz)
      if (sz == 8) call o(merge(int(z'7A'), int(z'79'), i%op == O_BSF))
      if (sz == 4) call o(merge(int(z'68'), int(z'67'), i%op == O_BSF))
      if (i%op == O_BSR) call arith(int(z'6B'), sz)
      call write_reg(i%d, sz)
    case (O_FMOV)
      if (i%mem == 2) then
        off = address(i)
        call get_real(i%s - 16, sz)
        if (sz == K_F64) call memory_op(int(z'39'), 3, off)
        if (sz == K_F32) call memory_op(int(z'38'), 2, off)
        if (sz == K_V) then
          call o(int(z'FD'))
          call memory_op(11, 0, off)
        end if
      else if (i%mem == 1) then
        call real_source(i, sz)
        call set_real(i%d - 16, sz)
      else
        z = kind_of(i%s - 16)
        if (z == K_ZERO .or. z == K_NONE) then
          kind_of(i%d - 16) = z
        else
          call get_real(i%s - 16, z)
          call set_real(i%d - 16, z)
        end if
      end if
    case (O_UCOMI)
      call get_real(i%d - 16, sz)
      if (sz == K_F32) call o(int(z'BB'))
      call set(L_FX)
      call real_source(i, sz)
      if (sz == K_F32) call o(int(z'BB'))
      call set(L_FY)
      cat = C_REAL
    case default
      call real_one(i)
    end select

  contains

    subroutine byte_count(sz)
      integer, intent(in) :: sz
      call get(ECX)
      if (sz > 1) then
        call const64(merge(3_i8, 2_i8, sz == 8))
        call o(int(z'86'))
      end if
    end subroutine byte_count

    subroutine advance(r, sz)
      integer, intent(in) :: r, sz
      call get(r)
      call byte_count(sz)
      call o(int(z'7C'))
      call set(r)
    end subroutine advance

    subroutine fill(sz)                        ! rep stos
      integer, intent(in) :: sz
      if (sz > 1) then                         ! words that are not 0 one by one
        call get(EAX)
        call o(int(z'50'))
        call o(int(z'04'))
        call o(int(z'40'))
      end if
      call read_reg(EDI, 4)
      call read_reg(EAX, 4)
      call byte_count(sz)
      call o(int(z'A7'))
      call o(int(z'FC'))
      call o(11)
      call o(0)
      if (sz == 1) return
      call o(int(z'05'))                       ! else
      call read_reg(EDI, 4)
      call tee(L_T32)
      call byte_count(sz)
      call o(int(z'A7'))
      call o(int(z'6A'))
      call set(L_T32B)
      call o(int(z'02'))
      call o(int(z'40'))
      call o(int(z'03'))
      call o(int(z'40'))
      call get(L_T32)
      call get(L_T32B)
      call o(int(z'46'))
      call o(int(z'0D'))
      call o(1)
      call get(L_T32)
      call read_reg(EAX, sz)
      call store_op(sz, 0)
      call get(L_T32)
      call const32(sz)
      call o(int(z'6A'))
      call set(L_T32)
      call o(int(z'0C'))
      call o(0)
      call o(int(z'0B'))
      call o(int(z'0B'))
      call o(int(z'0B'))
    end subroutine fill
  end subroutine one

  subroutine source_plain(i, sz)               ! constant or register; the memory operand is the destination
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz
    if (i%hasimm) then
      call number8(sz, i%imm)
    else
      call read_reg(i%s, sz)
    end if
  end subroutine source_plain

  subroutine number(sz, v)
    integer, intent(in) :: sz, v
    if (sz == 8) call const64(int(v, kind=i8))
    if (sz /= 8) call const32(v)
  end subroutine number

  subroutine number8(sz, v)
    integer, intent(in) :: sz
    integer(i8), intent(in) :: v
    if (sz == 8) call const64(v)
    if (sz /= 8) call const32(int(v))
  end subroutine number8

  subroutine move_stack(n)
    integer, intent(in) :: n
    call get(ESP)
    call const32(n)
    call o(int(z'6A'))
    call set(ESP)
  end subroutine move_stack

  subroutine alu(i, k, flagged)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: k
    logical, intent(in) :: flagged
    integer, parameter :: CODES(0:7) = [int(z'6A'), int(z'72'), 0, 0, int(z'71'), int(z'6B'), int(z'73'), 0]
    integer :: sz, off
    sz = i%sz
    if (i%aux == 2) call trouble('unknown instruction', i%at)
    if (i%mem /= 2 .and. i%s == i%d .and. i%s >= 0) then
      if (i%aux == 6) then                     ! xor r,r
        call const64(0_i8)
        if (i%d == ESP .or. i%d == EBP) call trouble('unknown instruction', i%at)
        call set(i%d)
        if (flagged) call keep_result(i, C_RES)
        return
      end if
      if (i%aux == 3) then                     ! sbb r,r
        if (flagged) call trouble('unknown condition', i%at)
        call const64(0_i8)
        call condition(2, k)
        call o(int(z'AD'))
        call o(int(z'7D'))
        if (sz == 4) call o(int(z'A7'))
        call write_reg(i%d, sz)
        return
      end if
    end if
    if (i%aux == 3) call trouble('unknown instruction', i%at)
    if (flagged .and. (i%aux == 7 .or. i%aux == 5)) then
      call first_operand(i, sz)
      call widen(sz)
      call set(L_FA)
      call source(i, sz)
      call widen(sz)
      call set(L_FB)
      cat = C_CMP
    end if
    if (i%aux == 7) return
    if (i%mem == 2) then
      off = address(i)
      call tee(L_T32)
      call get(L_T32)
      if (sz == 8) call memory_op(int(z'29'), 3, off)
      if (sz == 4) call memory_op(int(z'28'), 2, off)
      if (sz == 1) call memory_op(int(z'2D'), 0, off)
      call source_plain(i, sz)
      call arith(CODES(i%aux), sz)
      if (flagged .and. i%aux /= 5) then
        call widen(sz)
        call tee(L_FA)
        if (sz /= 8) call o(int(z'A7'))
      end if
      call store_op(sz, off)
    else
      if (i%aux == 1 .and. i%s == i%d .and. i%s >= 0) then            ! or r,r: only the flags
        if (sz == 4) then
          call read_reg(i%d, 4)
          call write_reg(i%d, 4)
        end if
      else if ((i%d == ESP .or. i%d == EBP) .and. i%hasimm) then
        call get(i%d)
        call const32(int(i%imm))
        call o(CODES(i%aux))
        call set(i%d)
      else
        call read_reg(i%d, sz)
        call source(i, sz)
        call arith(CODES(i%aux), sz)
        call write_reg(i%d, sz)
      end if
    end if
    if (flagged .and. i%aux /= 5) call keep_result(i, merge(C_COUNT, C_RES, i%aux == 0))
  end subroutine alu

  subroutine shift(i, flagged)
    type(ins_t), intent(in) :: i
    logical, intent(in) :: flagged
    integer :: sz, op, off
    sz = i%sz
    if (sz == 1) call trouble('unknown instruction', i%at)
    op = merge(int(z'74'), int(z'76'), i%aux == 4)
    if (i%aux == 7) op = int(z'75')
    if (i%mem == 2) then
      if (flagged) call trouble('unknown condition', i%at)
      off = address(i)
      call tee(L_T32)
      call get(L_T32)
      if (sz == 8) call memory_op(int(z'29'), 3, off)
      if (sz == 4) call memory_op(int(z'28'), 2, off)
      call source_plain(i, sz)
      call arith(op, sz)
      call store_op(sz, off)
      return
    end if
    if (flagged .and. i%aux == 5 .and. i%hasimm) then      ! the last bit that is lost
      call read_reg(i%d, 8)
      call const64(i%imm - 1)
      call o(int(z'88'))
      call o(int(z'A7'))
      call const32(1)
      call o(int(z'71'))
      call set(L_FC)
    end if
    call read_reg(i%d, sz)
    call source(i, sz)                         ! only the last 5 or 6 bits count, as in x64
    call arith(op, sz)
    call write_reg(i%d, sz)
    if (flagged) call keep_result(i, merge(C_SHIFT, C_COUNT, i%aux == 5 .and. i%hasimm))
  end subroutine shift

  subroutine call_function(i)
    type(ins_t), intent(in) :: i
    integer :: r, g
    g = i%aux
    if (marked(g)) then                        ! the frame for the traceback: RBP, the return address
      call get(ESP)
      call const32(-16)
      call o(int(z'6A'))
      call tee(L_T32)
      call get(EBP)                            ! 0 before the frame is made
      call o(int(z'AD'))
      call memory_op(int(z'37'), 3, 0)         ! i64.store
      call get(L_T32)
      call const64(int(i%next, kind=i8))
      call memory_op(int(z'37'), 3, 8)
      if (fortran(g)) call keep_frame(L_T32)   ! the innermost frame
      call get(L_T32)                          ! the place of the address of return
      call const32(8)
      call o(int(z'6A'))
    else
      call get(ESP)                            ! the place of the address of return
      call const32(-8)
      call o(int(z'6A'))
    end if
    do r = 0, 31
      if (.not. has(fu(g)%params, r)) cycle
      if (r < 16) call read_reg(r, 8)
      if (r >= 16) call get_real(r - 16, K_V)
    end do
    if (i%op == O_CALLI) then
      call source(i, 8)
      call o(int(z'A7'))
      call o(int(z'11'))
      call unsigned(fu(1)%sig)                 ! number 0 is the type of the import
      call o(0)
    else
      call o(int(z'10'))
      call unsigned(g - 1)                     ! number 0 is the import; fu(1) is no function
    end if
    do r = 31, 0, -1
      if (.not. has(fu(g)%results, r)) cycle
      if (r < 16) call write_reg(r, 8)
      if (r >= 16) call set_real(r - 16, K_V)
    end do
    if (resets(g)) call keep_frame(EBP)    ! this one is the innermost frame again
  end subroutine call_function

  subroutine keep_frame(key)                   ! the innermost frame: tbframe in rt/rtx64.asm
    integer, intent(in) :: key
    call const32(FRAME_AT)
    call get(key)
    call memory_op(int(z'36'), 2, 0)           ! i32.store
  end subroutine keep_frame

  logical function fortran(g)                  ! is function g a procedure in Fortran (or reached through an address)?
    integer, intent(in) :: g
    fortran = g == 1 .or. (fu(g)%at >= fortran_from .and. fu(g)%at < fortran_to)
  end function fortran

  logical function resets(g)                   ! after a call of g, the caller sets the innermost frame again
    integer, intent(in) :: g
    resets = .false.
    if (.not. wasm_traceback .or. current < 2) return
    if (.not. (fu(current)%at >= fortran_from .and. fu(current)%at < fortran_to)) return
    resets = fortran(g) .or. reaches(g)
  end function resets

  ! before a division: if the divisor is 0, divide in rt/linux.asm gets the place (RDI), the frame (RSI), RSP (RDX)
  subroutine check_divisor(i, sz)
    type(ins_t), intent(in) :: i
    integer, intent(in) :: sz
    integer :: g, r
    if (.not. wasm_traceback) return
    g = function_at(follow(wasm_divide))
    call source(i, sz)
    call o(merge(int(z'45'), int(z'50'), sz == 4))
    call o(int(z'04'))
    call o(int(z'40'))
    call get(ESP)
    call const32(-8)
    call o(int(z'6A'))
    do r = 0, 31
      if (.not. has(fu(g)%params, r)) cycle
      if (r == EDI) then
        call const64(int(i%at, kind=i8))
      else if (r == ESI) then
        call get(EBP)
        call o(int(z'AD'))
      else if (r == EDX) then
        call get(ESP)
        call o(int(z'AD'))
      else if (r < 16) then
        call const64(0_i8)
      else
        call zero_vector()
      end if
    end do
    call o(int(z'10'))
    call unsigned(g - 1)
    call o(0)                                  ! unreachable
    call o(int(z'0B'))
  end subroutine check_divisor

  subroutine reaching()                        ! which functions may call a procedure in Fortran?
    integer :: f, k, g
    logical :: changed
    if (allocated(reaches)) deallocate(reaches)
    allocate(reaches(nfu))
    reaches = .false.
    do
      changed = .false.
      do f = 2, nfu
        if (reaches(f)) cycle
        do k = fu(f)%first, fu(f)%first + fu(f)%n - 1
          g = pc(k)%call
          if (g <= 0) cycle
          if (fortran(g) .or. reaches(g)) then
            reaches(f) = .true.
            changed = .true.
            exit
          end if
        end do
      end do
      if (.not. changed) exit
    end do
  end subroutine reaching

  logical function marked(g)                   ! does the call of function g write the frame for the traceback?
    integer, intent(in) :: g
    marked = .false.
    if (.not. wasm_traceback) return
    marked = fortran(g) .or. fu(g)%at == follow(wasm_frame)
  end function marked

  ! ---------------------------------------------------------------- real numbers
  subroutine real_one(i)
    type(ins_t), intent(in) :: i
    integer, parameter :: CMP8(0:7) = [71, 73, 75, 0, 72, 0, 0, 0], CMP4(0:7) = [65, 67, 69, 0, 66, 0, 0, 0]
    integer :: d, k, c, j, a(4)
    d = i%d - 16
    select case (i%op)
    case (O_FARITH)
      k = min(i%sz, K_V)
      if (k /= K_V .and. (i%aux == int(z'5D') .or. i%aux == int(z'5F'))) then         ! the second one if not comparable
        c = merge(L_D1, L_S1, k == K_F64)
        call get_real(d, k)
        call set(c)
        call real_source(i, k)
        call set(c + 1)
        call get(c)
        call get(c + 1)
        call get(c)
        call get(c + 1)
        j = merge(int(z'63'), int(z'5D'), k == K_F64)
        if (i%aux == int(z'5F')) j = j + 1
        call o(j)
        call o(int(z'1B'))
        call set_real(d, k)
        return
      end if
      if (k == K_V .and. (i%aux == int(z'5D') .or. i%aux == int(z'5F'))) then
        call real_source(i, k)
        call get_real(d, k)
        call simd(merge(246, 234, i%sz == 4) + merge(1, 0, i%aux == int(z'5F')))
        call set_real(d, k)
        return
      end if
      if (i%aux /= int(z'51')) call get_real(d, k)
      call real_source(i, k)
      select case (i%aux)
      case (int(z'58'))
        c = 0
      case (int(z'5C'))
        c = 1
      case (int(z'59'))
        c = 2
      case (int(z'5E'))
        c = 3
      case default
        c = -1
      end select
      if (k == K_V) then
        call simd(merge(240, 228, i%sz == 4) + c)
      else
        call o(merge(int(z'A0'), int(z'92'), k == K_F64) + c)
      end if
      call set_real(d, k)
    case (O_FLOGIC)
      k = kind_of(d)
      if (i%aux == 3 .and. i%s == i%d) then
        kind_of(d) = K_ZERO
        return
      end if
      if (k == K_F64 .or. k == K_F32) then
        if (sign_constant(i, k)) then
          call get_real(d, k)
          call o(merge(int(z'99'), int(z'8B'), k == K_F64) + merge(1, 0, i%aux == 3))
          call set_real(d, k)
          return
        end if
      end if
      if (i%aux == 1) then                     ! not d and s
        call real_source(i, K_V)
        call get_real(d, K_V)
        call simd(79)
      else
        call get_real(d, K_V)
        call real_source(i, K_V)
        call simd(merge(78, merge(80, 81, i%aux == 2), i%aux == 0))
      end if
      call set_real(d, K_V)
    case (O_FCMP)
      call compare(i)
    case (O_I2F)
      k = i%aux
      call source(i, i%sz)
      c = merge(int(z'B7'), int(z'B2'), k == K_F64)
      if (i%sz == 8) c = c + 2
      call o(c)
      call set_real(d, k)
    case (O_F2I)                               ! x64 gives the smallest number if the result does not fit
      k = i%aux
      c = merge(L_D1, L_S1, k == K_F64)
      call real_source(i, k)
      call tee(c)
      call o(int(z'FC'))
      call o(merge(4, 0, i%sz == 8) + merge(2, 0, k == K_F64))
      if (i%sz == 8) call const64(ishft(1_i8, 63))
      if (i%sz == 4) call const32(ishft(1, 31))
      call get(c)
      call o(merge(int(z'99'), int(z'8B'), k == K_F64))
      if (k == K_F64) then
        call o(int(z'44'))
        call bytes8(merge(4890909195324358656_i8, 4746794007248502784_i8, i%sz == 8))         ! 2**63, 2**31
        call o(int(z'63'))
      else
        call o(int(z'43'))
        call bytes4(merge(1593835520, 1325400064, i%sz == 8))
        call o(int(z'5D'))
      end if
      call o(int(z'1B'))
      call write_reg(i%d, i%sz)
    case (O_FCVT)
      select case (i%aux)
      case (K_F64)
        call real_source(i, K_F64)
        call o(int(z'B6'))
        call set_real(d, K_F32)
      case (K_F32)
        call real_source(i, K_F32)
        call o(int(z'BB'))
        call set_real(d, K_F64)
      case (3)                                 ! 2 real(4) to real(8); only 8 bytes of the memory belong to it
        if (i%mem == 1) then
          j = address(i)
          call o(int(z'FD'))
          call memory_op(93, 3, j)
        else
          call real_source(i, K_V)
        end if
        call simd(95)
        call set_real(d, K_V)
      case default
        call real_source(i, K_V)
        call simd(94)
        call set_real(d, K_V)
      end select
    case (O_CVTDQ)
      select case (i%aux)
      case (256 + int(z'E6'))                  ! 2 integers to real(8)
        if (i%mem == 1) then
          j = address(i)
          call o(int(z'FD'))
          call memory_op(93, 3, j)
        else
          call real_source(i, K_V)
        end if
        call simd(254)
      case (int(z'5B'))
        call real_source(i, K_V)
        call simd(250)
      case (512 + int(z'E6'))                  ! real(8) to integers
        call real_source(i, K_V)
        call tee(L_V1)
        call simd(252)
        call splat_int(ishft(1, 31), .true.)
        call get(L_V1)
        call simd(236)
        call o(int(z'44'))
        call bytes8(4746794007248502784_i8)
        call simd(20)
        call simd(73)
        call tee(L_V2)
        call get(L_V2)
        call shuffle4([0, 2, 0, 2])
        call simd(82)
      case (256 + int(z'5B'))
        call real_source(i, K_V)
        call tee(L_V1)
        call simd(248)
        call splat_int(ishft(1, 31), .false.)
        call get(L_V1)
        call simd(224)
        call o(int(z'43'))
        call bytes4(1325400064)
        call simd(19)
        call simd(67)
        call simd(82)
      case default
        call trouble('unknown instruction', i%at)
      end select
      call set_real(d, K_V)
    case (O_SHUFFLE)
      c = iand(i%aux, 255)
      if (c /= int(z'70')) then
        if (c == int(z'14') .and. i%aux > 256 .and. i%s == i%d .and. kind_of(d) == K_F64) then
          call get_real(d, K_F64)              ! the same number twice
          call simd(20)
          call set_real(d, K_V)
          return
        end if
        if (c == int(z'C6') .and. i%aux < 256 .and. i%imm == 0 .and. i%s == i%d .and. kind_of(d) == K_F32) then
          call get_real(d, K_F32)
          call simd(19)
          call set_real(d, K_V)
          return
        end if
        call get_real(d, K_V)
        call real_source(i, K_V)
      else
        call real_source(i, K_V)
        call tee(L_V1)
        call get(L_V1)
      end if
      if (c == int(z'C6') .and. i%aux > 256) then
        j = int(i%imm)
        a = [2 * iand(j, 1), 2 * iand(j, 1) + 1, 4 + iand(j, 2), 5 + iand(j, 2)]
      else if (c == int(z'C6') .or. c == int(z'70')) then
        j = int(i%imm)
        a = [iand(j, 3), iand(j / 4, 3), 4 + iand(j / 16, 3), 4 + iand(j / 64, 3)]
      else if (c == int(z'14')) then
        a = [0, 1, 4, 5]
        if (i%aux < 256) a = [0, 4, 1, 5]
      else if (c == int(z'15')) then
        a = [2, 3, 6, 7]
        if (i%aux < 256) a = [2, 6, 3, 7]
      else if (c == int(z'12')) then           ! movhlps
        a = [6, 7, 2, 3]
      else                                     ! movlhps
        a = [0, 1, 4, 5]
      end if
      call shuffle4(a)
      call set_real(d, K_V)
    case (O_MOVMSK)
      call get_real(i%s - 16, K_V)
      call simd(merge(196, 164, i%aux == 2))
      call write_reg(i%d, 4)
    case (O_PSHIFT)
      call get_real(d, K_V)
      call const32(int(i%imm))
      j = i%aux / 4
      if (btest(i%aux, 0)) then
        if (j /= 2 .and. j /= 6) call trouble('unknown instruction', i%at)
        call simd(merge(203, 205, j == 6))
      else
        call simd(merge(171, merge(172, 173, j == 4), j == 6))
      end if
      call set_real(d, K_V)
    case (O_PARITH)
      call get_real(d, K_V)
      call real_source(i, K_V)
      if (i%aux == int(z'D4')) call simd(206)
      if (i%aux == int(z'FB')) call simd(209)
      if (i%aux == int(z'FE')) call simd(174)
      if (i%aux == int(z'FA')) call simd(177)
      call set_real(d, K_V)
    case (O_X2R)
      if (i%mem /= 0) call trouble('unknown instruction', i%at)
      if (i%sz == 8) then
        call get_real(i%s - 16, K_F64)
        call o(int(z'BD'))
      else
        call get_real(i%s - 16, K_F32)
        call o(int(z'BC'))
      end if
      call write_reg(i%d, i%sz)
    case (O_R2X)
      call source(i, i%sz)
      call o(merge(int(z'BF'), int(z'BE'), i%sz == 8))
      call set_real(d, merge(K_F64, K_F32, i%sz == 8))
    case default
      call trouble('unknown instruction', i%at)
    end select

  contains

    subroutine compare(i)
      type(ins_t), intent(in) :: i
      integer :: c, p
      logical :: turned
      p = iand(i%aux, 7)
      turned = p >= 5                          ! 5 not less, 6 not less or equal, 7 comparable
      if (p >= 5) p = p - 4
      ! scalars: only the lower half counts, and memory may end behind them
      call operands()
      if (p == 3) then
        call tee(L_V2)
        call get(L_V2)
        call simd(merge(72, 66, i%sz == K_F64 .or. i%sz == 4))
        call set(L_V2)
        call tee(L_V1)
        call get(L_V1)
        call simd(merge(72, 66, i%sz == K_F64 .or. i%sz == 4))
        call get(L_V2)
        call simd(80)
      else
        c = merge(CMP8(p), CMP4(p), i%sz == K_F64 .or. i%sz == 4)
        call simd(c)
      end if
      if (turned) call simd(77)
      call set_real(i%d - 16, K_V)
    end subroutine compare

    subroutine operands()
      call get_real(d, K_V)
      if (i%mem == 1 .and. i%sz <= 2) then
        call real_source(i, i%sz)
        call simd(merge(20, 19, i%sz == K_F64))
      else
        call real_source(i, K_V)
      end if
    end subroutine operands
  end subroutine real_one

  subroutine shuffle4(a)                       ! of numbers of 4 bytes: 0-3 from the first, 4-7 from the second vector
    integer, intent(in) :: a(4)
    integer :: j, k
    call simd(13)
    do j = 1, 4
      do k = 0, 3
        call o(4 * a(j) + k)
      end do
    end do
  end subroutine shuffle4

  subroutine splat_int(v, half)                ! half: 0 in the upper half
    integer, intent(in) :: v
    logical, intent(in) :: half
    integer :: j
    call simd(12)
    do j = 1, 4
      call bytes4(merge(0, v, half .and. j > 2))
    end do
  end subroutine splat_int

  subroutine bytes4(v)
    integer, intent(in) :: v
    integer :: k
    do k = 0, 3
      call o(iand(ishft(v, -8 * k), 255))
    end do
  end subroutine bytes4

  subroutine bytes8(v)
    integer(i8), intent(in) :: v
    integer :: k
    do k = 0, 7
      call o(int(iand(ishft(v, -8 * k), 255_i8)))
    end do
  end subroutine bytes8

  ! ---------------------------------------------------------------- one function
  subroutine translate(f)
    integer, intent(in) :: f
    integer, parameter :: A_TREE = 1, A_BODY = 2, A_CLOSE = 3
    integer, allocatable :: what(:), which(:), labels(:)            ! things to do, the last one first; open constructs
    integer :: n, m, k, c, b, a, r, start, first_pair
    current = f
    first_pair = nwpairs + 1
    call collect(fu(f)%at)
    call drop_saves()
    if (wasm_traceback) wfunc(:, f - 1) = [fu(f)%at, framed + 1, merge(1, 0, fu(f)%at >= fortran_from .and. &
      fu(f)%at < fortran_to)]
    call arrange()
    call liveness(f)
    nob = 0
    loc = -1
    nloc = 0
    r = local(ESP)
    do k = 0, 31
      if (.not. has(fu(f)%params, k)) cycle
      if (k < 16) r = local(k)
      if (k >= 16) r = local(48 + k - 16)
    end do
    nparam = nloc
    if (wasm_traceback) call pair(0, fu(f)%at)   ! the start: before the first instruction (the browser's stack check)
    allocate(what(4 * nbl + 10), which(4 * nbl + 10), labels(2 * nbl + 10))
    n = 1
    what(1) = A_TREE
    which(1) = 1
    m = 0
    do while (n > 0)
      a = what(n)
      b = which(n)
      n = n - 1
      select case (a)
      case (A_CLOSE)
        call o(int(z'0B'))
        m = m - 1
      case (A_TREE)
        if (bl(b)%head) then
          call o(int(z'03'))
          call o(int(z'40'))
          m = m + 1
          labels(m) = -b                       ! a jump to it goes to its start
          call todo(A_CLOSE, 0)
        end if
        ! blocks below b with several predecessors come behind it, each at the end of a construct
        c = bl(b)%child
        k = 0
        do while (c > 0)
          if (bl(c)%preds > 1) k = k + 1
          c = bl(c)%sister
        end do
        if (k > 0) call merges(k)
        call todo(A_BODY, b)
      case (A_BODY)
        call body(b)
      end select
    end do
    call o(int(z'00'))
    call o(int(z'0B'))
    ! --- size, local variables, code
    start = nob
    call unsigned(nloc - nparam)
    do k = nparam, nloc - 1
      call o(1)
      call o(loctype(k))
    end do
    k = nob
    call unsigned(nob)                         ! the size of all of it, which came before these bytes
    if (.not. allocated(cb)) allocate(cb(1000000))
    do while (ncb + nob > size(cb))
      call larger(cb)
    end do
    do r = first_pair, nwpairs                 ! the places in cb
      wpairs(1, r) = wpairs(1, r) + ncb + (nob - k) + (k - start)
    end do
    if (first_pair <= nwpairs) wpairs(1, first_pair) = ncb
    call copy(k + 1, nob)
    call copy(start + 1, k)
    call copy(1, start)

  contains

    subroutine copy(first, last)
      integer, intent(in) :: first, last
      cb(ncb+1:ncb+last-first+1) = ob(first:last)
      ncb = ncb + last - first + 1
    end subroutine copy

    subroutine pair(place, at)
      integer, intent(in) :: place, at
      integer, allocatable :: t(:,:)
      if (nwpairs == size(wpairs, dim=2)) then
        allocate(t(2, 2 * nwpairs))
        t(:, 1:nwpairs) = wpairs(:, 1:nwpairs)
        call move_alloc(t, wpairs)
      end if
      nwpairs = nwpairs + 1
      wpairs(:, nwpairs) = [place, at]
    end subroutine pair

    subroutine todo(a, b)
      integer, intent(in) :: a, b
      n = n + 1
      what(n) = a
      which(n) = b
    end subroutine todo

    subroutine merges(count)
      integer, intent(in) :: count
      integer :: list(count), j, c
      c = bl(b)%child
      j = 0
      do while (c > 0)
        if (bl(c)%preds > 1) then
          j = j + 1
          list(j) = c
        end if
        c = bl(c)%sister
      end do
      do j = count, 1, -1
        call o(int(z'02'))
        call o(int(z'40'))
        m = m + 1
        labels(m) = list(j)
        call todo(A_TREE, list(j))
        call todo(A_CLOSE, 0)
      end do
    end subroutine merges

    integer function depth(s)                  ! of the construct for a jump to block s
      integer, intent(in) :: s
      integer :: j
      do j = m, 1, -1
        if (abs(labels(j)) == s) exit
      end do
      if (j == 0) call trouble('no way to a block', bl(s)%at)
      depth = m - j
    end function depth

    logical function near(b, s)                ! is block s written in its place behind b?
      integer, intent(in) :: b, s
      near = bl(s)%rpo > bl(b)%rpo .and. bl(s)%preds == 1
    end function near

    subroutine body(b)
      integer, intent(in) :: b
      integer :: k, r, last
      type(ins_t) :: t
      call unpack_kinds(bl(b)%kinds, kind_of)
      cat = bl(b)%flagcat
      fused = 0
      last = bl(b)%last
      do k = bl(b)%first, last
        t = x(k)
        select case (t%op)
        case (O_JMP, O_JCC, O_JCXZ, O_RET, O_TRAP)
          exit
        end select
        if (wasm_traceback) call pair(nob, x(k)%at)
        call one(k, last)
        if (tracing) call report(x(k))
        if (framed >= 0 .and. k == framed_by - 1) then     ! before the frame is made, which may be left out
          call get(ESP)
          call const32(-framed)
          call o(int(z'6A'))
          call set(L_LOW)
        end if
      end do
      select case (t%op)
      case (O_RET)
        do r = 0, 31
          if (.not. has(fu(f)%results, r)) cycle
          if (r < 16) call read_reg(r, 8)
          if (r >= 16) call get_real(r - 16, K_V)
        end do
        call o(int(z'0F'))
      case (O_TRAP)
        call o(0)
      case (O_JCC, O_JCXZ)
        call prepare(bl(b)%s1)
        call prepare(bl(b)%s2)
        if (near(b, bl(b)%s1) .and. .not. near(b, bl(b)%s2)) then
          call decide(k, .false.)
          call o(int(z'0D'))
          call unsigned(depth(bl(b)%s2))
          call todo(A_TREE, bl(b)%s1)
        else if (near(b, bl(b)%s1)) then
          call decide(k, .true.)
          call o(int(z'04'))
          call o(int(z'40'))
          m = m + 1
          labels(m) = 0
          call todo(A_TREE, bl(b)%s2)
          call todo(A_CLOSE, 0)
          call todo(A_TREE, bl(b)%s1)
        else
          call decide(k, .true.)
          call o(int(z'0D'))
          call unsigned(depth(bl(b)%s1))
          call go(b, bl(b)%s2)
        end if
      case (O_JMP)
        call prepare(bl(b)%s1)
        call go(b, bl(b)%s1)
      case default
        call prepare(bl(b)%s2)
        call go(b, bl(b)%s2)
      end select
    end subroutine body

    subroutine go(b, s)
      integer, intent(in) :: b, s
      if (near(b, s)) then
        call todo(A_TREE, s)
      else
        call o(int(z'0C'))
        call unsigned(depth(s))
      end if
    end subroutine go

    subroutine decide(k, yes)
      integer, intent(in) :: k
      logical, intent(in) :: yes
      if (x(k)%op == O_JCXZ) then
        call read_reg(ECX, x(k)%sz)
        call o(merge(int(z'50'), int(z'45'), x(k)%sz == 8))
        if (.not. yes) call negate()
      else
        call condition(ieor(x(k)%aux, merge(0, 1, yes)), k)
      end if
    end subroutine decide

    subroutine prepare(s)                      ! real numbers in the kinds that block s expects, and the flags
      integer, intent(in) :: s
      integer :: ka(0:15), r
      call unpack_kinds(bl(s)%kinds, ka)
      do r = 0, 15
        if (.not. has(bl(s)%livein, r + 16)) cycle
        if (ka(r) == kind_of(r) .or. ka(r) == K_ZERO .or. ka(r) == K_NONE) cycle
        call get_real(r, ka(r))
        call set(16 * ka(r) + r)
      end do
      if (.not. has(bl(s)%livein, 32)) return
      if (bl(s)%flagcat /= 0 .and. bl(s)%flagcat /= cat) call trouble('different flags', bl(s)%at)
      bl(s)%flagcat = cat
    end subroutine prepare
  end subroutine translate

  ! ---------------------------------------------------------------- the module
  ! code: the code of the program, whose address is base; in it the addresses of procedures are still 0 at the places
  ! list(1, :) (in the code) or -list(1, :) - 1 (in the data dat, whose address is data_at); list(2, :) are the addresses.
  ! from, to: addresses of the procedures in Fortran, entry_list: of those with arguments in registers;
  ! pre: another piece of data at pre_at; bytes: memory in use; stack: address of its end
  subroutine wasm_module(code, base, list, from, to, entry_list, finish_at, main_place, main_at, pre, pre_at, dat, data_at, &
                         bytes, stack, b, n)
    character(len=1), target, intent(inout) :: code(:)
    integer, intent(in) :: base, list(:,:), from, to, entry_list(:), finish_at, main_place, main_at
    character(len=1), intent(inout) :: pre(:), dat(:)
    integer, intent(in) :: pre_at, data_at, stack
    integer(i8), intent(in) :: bytes
    character(len=1), allocatable, intent(out) :: b(:)
    integer, intent(out) :: n
    integer :: k, f, finish, start, pages, s
    character(len=1), allocatable :: head(:), tail(:)
    integer :: nhead
    text => code
    tbase = base
    tsize = size(code)
    fortran_from = from
    fortran_to = to
    entries = entry_list
    allocate(fu(1024), hash(0:4095), pc(65536), x(65536), bl(4096), ob(65536), sig_p(256), sig_r(256))
    hash = 0
    if (tracing) then                          ! the x64 program for tests/trace.py
      open(newunit=k, file='trace.img', access='stream', form='unformatted', status='replace', action='write')
      write(k) base, size(code), pre_at, size(pre), data_at, size(dat), stack
      write(k) code, pre, dat
      close(k)
    end if
    nfu = 1
    fu(1)%max_p = LINK
    fu(1)%max_r = RESULT
    do k = 1, size(list, dim=2)
      s = slot_of(list(2, k))
      if (list(1, k) >= 0) call put(code, list(1, k), s)
      if (list(1, k) < 0) call put(dat, -list(1, k) - 1, s)
    end do
    s = slot_of(main_at)
    call put(pre, main_place, s)
    start = function_at(follow(base))
    finish = function_at(follow(finish_at))
    if (wasm_traceback) f = function_at(follow(wasm_divide))
    call collect_all()
    call solve()
    if (wasm_traceback) call reaching()
    nwpairs = 0
    if (wasm_traceback) then
      if (allocated(wpairs)) deallocate(wpairs)
      if (allocated(wfunc)) deallocate(wfunc)
      allocate(wpairs(2, 65536), wfunc(3, nfu))
      wfunc = 0
    end if
    nsig = 0
    do f = 1, nfu
      fu(f)%sig = signature(fu(f)%params, fu(f)%results)
    end do
    ncb = 0
    do f = 2, nfu
      call translate(f)
    end do
    current = 0
    ! --- everything in front of the code
    nob = 0
    call bytes4(1836278016)                    ! 0, 'asm'
    call bytes4(1)
    call types()
    call section(2, [1, 3, iachar('e'), iachar('n'), iachar('v'), 6, iachar('s'), iachar('y'), iachar('s'), iachar('t'), &
      iachar('e'), iachar('m'), 0, 0])
    call open_section(3)
    call unsigned(nfu - 1)
    do f = 2, nfu
      call unsigned(fu(f)%sig)
    end do
    call close_section()
    call open_section(4)                       ! table
    call o(1)
    call o(112)
    call o(0)
    call unsigned(nslot + 1)
    call close_section()
    pages = int((bytes + 65535) / 65536) + 1
    call open_section(5)
    call o(1)
    call o(0)
    call unsigned(pages)
    call close_section()
    call open_section(6)                       ! the end of the stack
    call o(1)
    call o(T_I32)
    call o(0)
    call const32(stack)
    call o(11)
    call close_section()
    call open_section(7)
    call o(4)
    call name('memory')
    call o(2)
    call unsigned(0)
    call name('stack')
    call o(3)
    call unsigned(0)
    call name('start')
    call o(0)
    call unsigned(start - 1)
    call name('finish')
    call o(0)
    call unsigned(finish - 1)
    call close_section()
    call open_section(9)
    call o(1)
    call o(0)
    call const32(1)
    call o(11)
    call unsigned(nslot)
    do s = 1, nslot
      do f = 2, nfu
        if (fu(f)%slot == s) call unsigned(f - 1)
      end do
    end do
    call close_section()
    ! --- the head of the code
    k = nob
    call unsigned(nfu - 1)
    s = nob - k
    nob = k
    call o(10)
    call unsigned(ncb + s)
    call unsigned(nfu - 1)
    nhead = nob
    allocate(head(nob))
    head = ob(1:nob)
    ! --- data
    nob = 0
    call open_section(11)
    call o(2)
    call piece(pre, pre_at)
    call piece(dat, data_at)
    call close_section()
    if (with_names) call names()
    allocate(tail(nob))
    tail = ob(1:nob)
    n = nhead + ncb + nob
    allocate(b(n))
    b(1:nhead) = head
    b(nhead+1:nhead+ncb) = cb(1:ncb)
    b(nhead+ncb+1:n) = tail
    do k = 1, nwpairs                          ! places in the module
      wpairs(1, k) = wpairs(1, k) + nhead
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

    subroutine name(s)
      character(len=*), intent(in) :: s
      integer :: j
      call unsigned(len(s))
      do j = 1, len(s)
        call o(iachar(s(j:j)))
      end do
    end subroutine name

    subroutine piece(d, at)
      character(len=1), intent(in) :: d(:)
      integer, intent(in) :: at
      integer :: j, last
      last = size(d)
      do while (last > 0)                      ! zeros at the end are there already
        if (d(last) /= achar(0)) exit
        last = last - 1
      end do
      call o(0)
      call const32(at)
      call o(11)
      call unsigned(last)
      do j = 1, last
        call o(iachar(d(j)))
      end do
    end subroutine piece

    subroutine names()
      integer :: f, at
      character(len=9) :: h
      call open_section(0)
      call name('name')
      call o(1)
      at = nob
      do f = 1, 5
        call o(0)
      end do
      call unsigned(nfu - 1)
      do f = 2, nfu
        call unsigned(f - 1)
        write(h, '(a,z6.6)') 'x_', fu(f)%at
        call name(trim(h))
      end do
      f = section_at
      section_at = at
      call close_section()
      section_at = f
      call close_section()
    end subroutine names

    subroutine types()
      integer :: j, r, m
      call open_section(1)
      call unsigned(nsig + 1)
      call o(96)                               ! the calls of the system: number, six arguments
      call o(7)
      call o(T_I32)
      do j = 1, 6
        call o(T_I64)
      end do
      call o(1)
      call o(T_I64)
      do j = 1, nsig
        call o(96)
        m = popcnt(sig_p(j)) + 1
        call unsigned(m)
        call o(T_I32)
        do r = 0, 31
          if (has(sig_p(j), r)) call o(merge(T_I64, T_V, r < 16))
        end do
        m = popcnt(sig_r(j))
        call unsigned(m)
        do r = 0, 31
          if (has(sig_r(j), r)) call o(merge(T_I64, T_V, r < 16))
        end do
      end do
      call close_section()
    end subroutine types
  end subroutine wasm_module

  ! ---- a section has its size in front: 5 bytes are kept for it
  subroutine open_section(number)
    integer, intent(in) :: number
    integer :: k
    call o(number)
    section_at = nob
    do k = 1, 5
      call o(0)
    end do
  end subroutine open_section

  subroutine close_section()
    integer :: v, k
    v = nob - section_at - 5
    do k = 1, 5
      ob(section_at + k) = achar(ior(iand(v, 127), merge(128, 0, k < 5)))
      v = ishft(v, -7)
    end do
  end subroutine close_section

  subroutine section(number, b)
    integer, intent(in) :: number, b(:)
    integer :: k
    call open_section(number)
    do k = 1, size(b)
      call o(b(k))
    end do
    call close_section()
  end subroutine section
end module m_wasm
