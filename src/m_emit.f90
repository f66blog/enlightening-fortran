! m_emit - code/data buffers, labels, fixups, EXE writer, layout of words and descriptors
module m_emit
  use m_lex, only: dp, fail, fail_at, srcname_of, source_name, LINEBASE
  use m_blob
  use m_lib
  use m_lib64
  use m_dll, only: find_export, dll_name, find_shared, windows_function, mac_function, beside, mac_library
  use m_wasm, only: wasm_module, wasm_traceback, wasm_frame, wasm_divide, wpairs, nwpairs, wfunc, FRAME_AT
  use m_arm64, only: arm_module, arm_mac, mac_at, mac_table, arm_traceback, tb_pairs, ntb_pairs
  use m_code, only: addr_mac, addr_mark, addr_split, addr_lo, addr_hi
  use m_riscv64, only: riscv_module, rv_traceback, rv_pairs, nrv_pairs
  use m_riscv32, only: riscv32_module, soft
  implicit none
  private
  integer, parameter, public :: SEG_NONE = 0, SEG_DATA = 1, SEG_BSS = 2
  integer, parameter, public :: FIX_LABEL = 3, FIX_CODE = 4, FIX_VTAB = 5      ! relative and absolute code addresses
  integer, parameter, public :: FIX_ENTRY = 6, SEG_STRINGS = 7     ! runtime entry; string pointer (only in the library)
  integer, parameter, public :: FIX_VECTOR = 8, FIX_PRODUCT = 9    ! entry of rt/vmath.asm, rt/mat.asm
  integer, parameter, public :: FIX_IMPORT = 10          ! word with the address of a function in a DLL
  integer, parameter :: FIX_RVA = 11                     ! in the data: distance from the start of the program
  ! Size of an address. Frame words, descriptors and arguments on the stack are words.
  ! A pair is an address with the length of a string, a type or a static link behind it.
  ! descriptor: address, virtual origin, then lower bound, extent and stride of every dimension.
  ! Descriptors of class arrays are followed by the type; a class scalar is a pair
  integer, public :: WORD = 4                   ! 8 in 64-bit programs
  integer, public :: PAIR = 8
  integer, public :: ARG1 = 8      ! frame offset of the last word pushed by the caller
  ! runtime entry points, same order as the jump table in rt32.asm
  integer, parameter, public :: RT_PBEGIN = 0, RT_PINT = 1, RT_PR4 = 2, RT_PR8 = 3, RT_PLOG = 4, &
    RT_PSTR = 5, RT_PEND = 6, RT_STOPI = 7, RT_STOPS = 8, RT_IPOW = 9, RT_POWI8 = 10, RT_POWI4 = 11, &
    RT_POWR = 12, RT_EXP = 13, RT_LOG = 14, RT_LOG10 = 15, RT_SIN = 16, RT_COS = 17, RT_TAN = 18, &
    RT_ASIN = 19, RT_ACOS = 20, RT_ATAN = 21, RT_ATAN2 = 22, RT_SINH = 23, RT_COSH = 24, RT_TANH = 25, &
    RT_TRUNC = 26, RT_NINT = 27, RT_FLOOR = 28, RT_CEIL = 29, RT_FMOD = 30, RT_FMODULO = 31, &
    RT_CMOVE = 32, RT_CCOMP = 33, RT_BOUNDS = 34, RT_CPUTIME = 35, RT_ALLOCATE = 36, &
    RT_DEALLOC = 37, RT_ASHAPE = 38, RT_REALLOC = 39, RT_ERROR = 40, RT_CONFORM = 41, RT_PACK = 42, &
    RT_UNPACK = 43, RT_GROW = 44, RT_TINIT = 45, RT_TFREE = 46, RT_TASSIGN = 47, RT_TMOVE = 48, &
    RT_TDEALLOC = 49, RT_SALLOC = 50, RT_SRELEASE = 51, RT_TRIM = 52, RT_ADJUSTL = 53, RT_ADJUSTR = 54, &
    RT_REPEAT = 55, RT_INDEX = 56, RT_SCAN = 57, RT_VERIFY = 58, RT_SASSIGN = 59, RT_SCOPY = 60, RT_CONCAT = 61, &
    RT_IONEW = 62, RT_IOSET = 63, RT_IOGO = 64, RT_RINT = 65, RT_RR4 = 66, RT_RR8 = 67, RT_RLOG = 68, RT_RSTR = 69, &
    RT_ARGC = 70, RT_GETARG = 71, RT_AINT = 72, RT_ANINT = 73, &
    RT_PALLOCATE = 74, RT_PCHECK = 75, RT_ASSOCIATED = 76, RT_EXTENDS = 77, &
    RT_PLONG = 78, RT_RLONG = 79, RT_PCPX = 80, RT_RCPX = 81, RT_LMUL = 82, RT_LDIV = 83, RT_LMODULO = 84, &
    RT_LPOW = 85, RT_LSHIFT = 86, RT_LROUND = 87, RT_HYPOT = 88, RT_POWL8 = 89, &
    RT_POWL4 = 90, RT_LOGABS = 91, RT_CHARTYPE = 92, RT_ERRTEXT = 122, RT_TRACEBACK = 127
  ! the functions in rt/vmath.asm, which has two entries for each of them: real(8) and real(4)
  integer, parameter, public :: VECTOR_MATH(14) = [RT_EXP, RT_LOG, RT_SIN, RT_COS, RT_TAN, RT_ATAN, RT_TANH, RT_LOG10, &
    RT_POWR, RT_ASIN, RT_ACOS, RT_SINH, RT_COSH, RT_ATAN2]

  character(len=1), allocatable :: code(:), dat(:)
  integer, public :: ncode = 0, ndata = 0, nbss = 0
  type :: code_state                            ! to translate a procedure again
    integer :: ncode = 0, nfix = 0, nlab = 0, ndata = 0, nbss = 0, nev = 0
  end type code_state
  integer, allocatable :: fix(:,:)              ! position, kind, label
  integer :: nfix = 0
  ! A block is the code of a procedure. Blocks that are not needed are left out of the program
  integer, allocatable :: block_at(:), own_blocks(:), own_range(:,:)     ! own: see own_code
  integer :: nblock = 0
  integer, allocatable :: lab(:)
  integer :: nlab = 0
  integer, public :: stack_bytes = 1048576
  logical, public :: target_dos = .false., target_linux = .false., x64 = .false.
  logical, public :: target_wasm = .false.      ! WebAssembly: made from a program for Linux, so target_linux is true, too
  logical, public :: target_riscv = .false.     ! RISC-V with 64 bits; then target_arm is set, too
  logical, public :: target_bare = .false.      ! RISC-V with 32 bits without a system; then target_wasm is set, too
  logical, public :: target_p4 = .false.        ! ... for the ESP32-P4, else for QEMU
  integer, parameter :: P4_STACK = 1341390848, P4_BASE = 1341456384, P4_END = 1341784064    ! 4FF40000h, 4FF50000h, 4FFA0000h
  integer, parameter :: P4_OUTSIDE = 1207959552       ! 48000000h: 32 MB outside the chip
  integer, parameter :: S31_OUTSIDE = 1342177280      ! 50000000h: 16 or 32 MB outside the chip
  logical, public :: target_lin32 = .false.     ! RISC-V with 32 bits for Linux; then target_bare is set, too
  logical, public :: target_s31 = .false.       ! ... for the ESP32-S31; then target_p4 is set, too
  integer, parameter :: S31_STACK = 788529152, S31_BASE = 788594688, S31_END = 788959232      ! 2F000000h, 2F010000h, 2F069000h:
                                                ! behind are the buffers of the program in ROM that receives the program
  logical, public :: target_app = .false.       ! ... for the shell there, see samples/apps.f90; then target_p4 is set, too
  integer, public :: image_shift = 0            ! start of the program - WIN_BASE
  logical, public :: target_arm = .false.       ! AArch64: also made from a program for Linux
  logical, public :: target_mac = .false.       ! macOS (Apple silicon): AArch64 code in a signed Mach-O; then target_arm is set, too
  logical, public :: needs_avx2 = .false.       ! the program contains such instructions
  logical, public :: fused_products = .false.   ! rt/mat.asm may round a*b + c once
  integer, parameter :: BY_ASSEMBLER(5) = [40, 108, 109, 110, 127]        ! entries used in rt\*.asm: errors, start, end
  integer, parameter :: WIN_BASE = 4194304       ! address of a Windows program
  integer, parameter :: WIN_DATA = 3072          ! data part in front of the Windows runtime code
  logical, public :: library = .false.          ! translate the runtime library itself
  type :: sizes_t                               ! of the library
    integer :: code = 0, data = 0, bss = 0, size = 0, nfix = 0, ntab = 0, nentry = 0, nblock = 0
  end type sizes_t
  type(sizes_t), parameter :: sizes32 = sizes_t(lib_code, lib_data, lib_bss, lib_size, lib_nfix, lib_ntab, lib_nentry, lib_nblock)
  type(sizes_t), parameter :: sizes64 = sizes_t(lib64_code, lib64_data, lib64_bss, lib64_size, lib64_nfix, lib64_ntab, &
                                                lib64_nentry, lib64_nblock)
  integer :: nentry = 0, en_num(128) = 0, en_pos(128) = 0   ! runtime entries written in Fortran
  integer, parameter, public :: STRINGS_DOS = 20, STRINGS_WIN = 4198408, STRINGS_X64 = 4198416   ! pointer of the string stack
  integer, parameter, public :: RUNTIME_DATA = 4198400       ! 401000h
  integer :: busy_at = -1                                ! library: address of the variable that is null if there is no I/O statement
  logical :: own_code = .false.                          ! what is translated now belongs to the program, not to the library
  integer :: assembler_at = -1                           ! label where the code of rt/vmath.asm or rt/mat.asm starts
  integer, public :: rtlen = 0                           ! size of the runtime code of the current target

  ! Traceback: the translation notes where the code of a statement, a procedure or a procedure translated in place
  ! begins, and where the latter ends. make_table writes this into the data of the program, see r_os in lib/r_io.f90
  integer, parameter, public :: EV_LINE = 1, EV_PROC = 2, EV_INLINE = 3, EV_BACK = 4, EV_NONE = 5
  logical, public :: traceback = .true.                  ! the program gets the table (not -notraceback)
  integer, allocatable :: ev(:,:)                        ! position in the code, kind, name and line or line
  integer :: nev = 0
  character(len=63), allocatable :: tb_name(:)           ! names of the procedures in the table, with the number of the file
  integer, allocatable :: tb_file(:)
  integer :: ntbname = 0, table_at = -1, spare_at = -1  ! places of the table in the data and of a stack for crashes in the bss

  ! functions in DLLs: names and the lines that declare them
  character(len=128), allocatable :: imp_name(:)
  integer, allocatable :: imp_line(:)
  integer :: nimport = 0, import_at = -1, import_size = 0    ! the table of the DLLs in the data

  type :: shared_t                                 ! places in the data of what the dynamic linker of Linux needs
    integer :: nsym = 0, nlib = 0, lib(45) = 0
    integer :: text = 0, text_size = 0, origin = 0, interp = 0, symbols = 0, hash = 0, rela = 0, words = 0, table = 0, &
               table_size = 0
    integer, allocatable :: name(:)
  end type shared_t
  type(shared_t) :: dy
  character(len=128), allocatable :: mac_names(:)  ! macOS: the functions of the program

  ! procedures of lib/f_gpu.f90 that the runtime library calls, see rt/rtx64.asm: two for large arrays (malloc), one at the end
  integer, public :: big_labels(3) = 0
  integer, public :: par_label = 0         ! the code of rt/par64.asm
  integer, public :: file_bytes = 0        ! size of the program
  public :: import_number
  public :: emit_init, write_exe, e1, e2, e4, patch4, addfix, newlabel, setlabel, bss_alloc
  public :: data_label, data_byte, data_char, data_word, data_patch, data_int, data_align
  public :: label_wanted
  public :: code_state, save_state, restore_state, list_loops
  public :: own_code, busy_at, write_library, add_entry, new_block, use_x64, strings_at
  public :: desc_size, lb_at, ext_at, stride_at, type_at
  public :: note_event, name_number

  integer, public :: label_place = -1              ! position of the last label

contains

  subroutine use_x64()                     ! before anything else
    x64 = .true.
    WORD = 8
    PAIR = 2 * WORD
    ARG1 = 2 * WORD
  end subroutine use_x64

  integer function strings_at()
    strings_at = merge(STRINGS_DOS, STRINGS_WIN, target_dos)
    if (x64) strings_at = STRINGS_X64 + image_shift
  end function strings_at

  subroutine emit_init()
    rtlen = rtw_size - WIN_DATA
    if (target_dos) rtlen = rt_size
    if (x64) rtlen = rtx_size - WIN_DATA
    if (target_linux) rtlen = rtl_size - WIN_DATA
    if (target_wasm) rtlen = rta_size - WIN_DATA
    if (target_wasm .and. traceback) rtlen = rtb_size - WIN_DATA          ! with sv_frame for the traceback
    if (target_bare) rtlen = rtq_size - WIN_DATA
    if (target_p4) rtlen = rtp_size - WIN_DATA
    if (target_p4) image_shift = P4_BASE - WIN_BASE
    if (target_s31) image_shift = S31_BASE - WIN_BASE
    if (target_arm) rtlen = arm_size - WIN_DATA
    if (target_riscv) rtlen = rvl_size - WIN_DATA
    allocate(code(65536), dat(4096), fix(3,4096), lab(1024), block_at(1024))
    if (.not. library) call load_library()
  end subroutine emit_init

  ! ---------------------------------------------------------------- the part of the runtime library
  ! that is written in Fortran: code and data come first in every program
  subroutine load_library()
    character(len=1), allocatable :: b(:)
    integer :: i, p, w, k
    type(sizes_t) :: s
    s = sizes32
    if (x64) s = sizes64
    allocate(b(s%size))
    if (x64) call unhex(lib64_hex, s%size, b, 0)
    if (.not. x64) call unhex(lib_hex, s%size, b, 0)
    if (s%code + 1024 > size(code)) call grow(code, s%code + 1024)
    if (s%data + 1024 > size(dat)) call grow(dat, s%data + 1024)
    code(1:s%code) = b(1:s%code)
    dat(1:s%data) = b(s%code+1:s%code+s%data)
    ncode = s%code
    ndata = s%data
    nbss = s%bss
    k = s%code + s%data
    p = 0
    do i = 1, s%nfix                               ! distance to the last one, kind, number
      w = get4(b, k)
      k = k + 4
      p = p + iand(w, 65535)
      call addfix(p, iand(ishft(w, -16), 255), ishft(w, -24))
      if (fix(2, nfix) == FIX_CODE .or. fix(2, nfix) == FIX_LABEL) then
        fix(3, nfix) = newlabel()
        lab(nlab) = get4(code, p)
      end if
    end do
    do i = 1, s%ntab                               ! code addresses in the data
      p = get4(b, k)
      k = k + 4
      call addfix(p, FIX_VTAB, newlabel())
      lab(nlab) = get4(dat, p)
    end do
    do i = 1, s%nentry
      w = get4(b, k)
      k = k + 4
      call add_entry(ishft(w, -24), iand(w, 16777215))
    end do
    do i = 1, s%nblock
      call add_block(get4(b, k))
      k = k + 4
    end do
  end subroutine load_library

  subroutine new_block()                             ! the code that follows belongs to a new procedure
    call add_block(ncode)
    call note_event(EV_NONE, 0, 0)
  end subroutine new_block

  subroutine add_block(pos)
    integer, intent(in) :: pos
    integer, allocatable :: t(:)
    if (nblock == size(block_at)) then
      allocate(t(2*nblock))
      t(1:nblock) = block_at
      call move_alloc(t, block_at)
    end if
    nblock = nblock + 1
    block_at(nblock) = pos
    if (.not. own_code) return
    if (.not. allocated(own_blocks)) allocate(own_blocks(0))
    own_blocks = [own_blocks, nblock]
  end subroutine add_block

  integer function block_of(pos) result(a)           ! number of the block that contains a position
    integer, intent(in) :: pos
    integer :: b, m
    a = 1
    b = nblock
    do while (a < b)
      m = (a + b + 1) / 2
      if (block_at(m) <= pos) then
        a = m
      else
        b = m - 1
      end if
    end do
  end function block_of

  ! the code of rt/vmath.asm if the program calls it. An entry has 16 bytes: mov edx,data; jmp function; jmp to
  ! the function of the runtime library for single numbers (only used in the entry for real(8)). The file
  ! starts with the data, their size comes first
  subroutine attach_vectors()
    character(len=1), allocatable :: b(:)
    integer :: labels(0:2*size(VECTOR_MATH)-1), i, k, n, first, at, start
    if (.not. any(fix(2, 1:nfix) == FIX_VECTOR)) return
    n = merge(vm32_size, vm16_size, needs_avx2)
    allocate(b(n))
    if (needs_avx2) call unhex(vm32_hex, n, b, 0)
    if (.not. needs_avx2) call unhex(vm16_hex, n, b, 0)
    first = get4(b, 0)
    call data_align(32)
    at = ndata
    call grow(dat, ndata + first)
    dat(ndata+1:ndata+first) = b(1:first)
    ndata = ndata + first
    call new_block()
    start = ncode
    call mark_assembler()
    call grow(code, ncode + n - first)
    code(ncode+1:ncode+n-first) = b(first+1:n)
    ncode = ncode + n - first
    labels = 0
    n = nfix
    do i = 1, n
      if (fix(2, i) /= FIX_VECTOR) cycle
      k = fix(3, i)
      if (labels(k) == 0) then
        labels(k) = newlabel()
        lab(labels(k)) = start + 16 * k
        call patch4(start + 16 * k + 1, at)
        call addfix(start + 16 * k + 1, SEG_DATA, 0)
        if (labels(ieor(k, 1)) == 0) &      ! both kinds use the jump of the first one
          call addfix(start + 32 * (k / 2) + 11, FIX_ENTRY, VECTOR_MATH(k / 2 + 1))
      end if
      fix(2, i) = FIX_LABEL
      fix(3, i) = labels(k)
    end do
  end subroutine attach_vectors

  subroutine mark_assembler()
    if (assembler_at >= 0) return
    assembler_at = newlabel()
    lab(assembler_at) = ncode
  end subroutine mark_assembler

  ! the same for rt/mat.asm, which has no data. Entry 0 for real(8), 1 for real(4)
  subroutine attach_products()
    character(len=1), allocatable :: b(:)
    integer :: i, n, labels(0:1)
    if (.not. any(fix(2, 1:nfix) == FIX_PRODUCT)) return
    n = mm16_size
    if (needs_avx2) n = merge(mmfma_size, mm32_size, fused_products)
    if (target_wasm .or. target_arm) n = mma_size
    allocate(b(n))
    if (target_wasm .or. target_arm) then
      call unhex(mma_hex, n, b, 0)
    else if (.not. needs_avx2) then
      call unhex(mm16_hex, n, b, 0)
    else if (fused_products) then
      call unhex(mmfma_hex, n, b, 0)
    else
      call unhex(mm32_hex, n, b, 0)
    end if
    call new_block()
    call mark_assembler()
    do i = 0, 1
      labels(i) = newlabel()
      lab(labels(i)) = ncode + 16 * i
    end do
    call grow(code, ncode + n)
    code(ncode+1:ncode+n) = b
    ncode = ncode + n
    do i = 1, nfix
      if (fix(2, i) /= FIX_PRODUCT) cycle
      fix(2, i) = FIX_LABEL
      fix(3, i) = labels(fix(3, i))
    end do
  end subroutine attach_products

  integer function import_number(name, line) result(k)     ! for the function name of some DLL
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    character(len=128), allocatable :: t(:)
    integer, allocatable :: u(:)
    if (.not. allocated(imp_name)) allocate(imp_name(50), imp_line(50))
    do k = 1, nimport
      if (imp_name(k) == name) return
    end do
    if (nimport == size(imp_name)) then
      allocate(t(2 * nimport), u(2 * nimport))
      t(1:nimport) = imp_name
      u(1:nimport) = imp_line
      call move_alloc(t, imp_name)
      call move_alloc(u, imp_line)
    end if
    nimport = nimport + 1
    imp_name(nimport) = name
    imp_line(nimport) = line
    k = nimport
  end function import_number

  ! The table of the DLLs that Windows loads with the program (the entry for the runtime library is filled in by
  ! write_win), for each of them the words that get the addresses of its functions, and the names
  subroutine attach_imports()
    integer :: i, k, n, dll(nimport), at(nimport), list(nimport)
    if (target_wasm) then
      do i = 1, nfix
        if (fix(2, i) /= FIX_IMPORT) cycle
        k = fix(3, i)
        if (srcname_of(imp_line(k)) /= '(library)') call fail_at(imp_line(k), &
          "'" // trim(imp_name(k)) // "': C functions cannot be called with -wasm")
      end do
      return
    end if
    if (target_linux) then
      if (target_mac) then
        call attach_mac()
      else
        call attach_shared()
      end if
      return
    end if
    dll = 0
    n = 0
    do i = 1, nfix
      if (fix(2, i) /= FIX_IMPORT) cycle
      k = fix(3, i)
      if (dll(k) == 0 .and. srcname_of(imp_line(k)) == '(library)' .and. .not. windows_function(trim(imp_name(k)))) &
        cycle                                        ! for Linux; it is never reached
      if (dll(k) == 0) dll(k) = find_export(trim(imp_name(k)), imp_line(k))
      if (any(list(1:n) == dll(k))) cycle
      n = n + 1
      list(n) = dll(k)
    end do
    if (n == 0) return
    call data_align(16)
    import_at = ndata
    import_size = 20 * (n + 2)
    call zeros(import_size)
    do i = 1, n
      call data_align(8)
      call refer(import_at + 20 * i + 16)
      do k = 1, nimport
        if (dll(k) /= list(i)) cycle
        at(k) = ndata
        call zeros(8)
      end do
      call zeros(8)
      call refer(import_at + 20 * i + 12)
      call text(trim(dll_name(list(i))))
    end do
    do k = 1, nimport
      if (dll(k) == 0) cycle
      call data_align(2)
      call refer(at(k))
      call zeros(2)
      call text(trim(imp_name(k)))
    end do
    do i = 1, nfix
      if (fix(2, i) /= FIX_IMPORT) cycle
      if (dll(fix(3, i)) == 0) cycle
      call patch4(fix(1, i), at(fix(3, i)))
      fix(2, i) = SEG_DATA
    end do

  contains

    subroutine zeros(count)
      integer, intent(in) :: count
      integer :: j
      do j = 1, count
        call data_byte(achar(0))
      end do
    end subroutine zeros

    subroutine refer(pos)                  ! what follows belongs to the word at pos
      integer, intent(in) :: pos
      call put4(dat, pos, ndata)
      call addfix(pos, FIX_RVA, 0)
    end subroutine refer

    subroutine text(s)
      character(len=*), intent(in) :: s
      integer :: j
      do j = 1, len(s)
        call data_byte(s(j:j))
      end do
      call data_byte(achar(0))
    end subroutine text
  end subroutine attach_imports

  ! macOS: words for the addresses of the functions; write_mac puts the names behind the program
  subroutine attach_mac()
    integer :: i, k, sym(nimport)
    dy = shared_t()
    sym = 0
    mac_names = [character(len=128) ::]
    do i = 1, nfix
      if (fix(2, i) /= FIX_IMPORT) cycle
      k = fix(3, i)
      if (srcname_of(imp_line(k)) == '(library)' .and. windows_function(trim(imp_name(k)))) cycle
      if (sym(k) == 0) then
        mac_names = [character(len=128) :: mac_names, imp_name(k)]
        sym(k) = size(mac_names)
      end if
    end do
    if (size(mac_names) == 0) return
    mac_names = [character(len=128) :: mac_names, 'exit']                  ! the last one, as in attach_shared
    dy%nsym = size(mac_names)
    call data_align(8)
    dy%words = ndata
    do i = 1, 8 * dy%nsym
      call data_byte(achar(0))
    end do
    do i = 1, nfix
      if (fix(2, i) /= FIX_IMPORT) cycle
      if (sym(fix(3, i)) == 0) cycle
      call patch4(fix(1, i), dy%words + 8 * sym(fix(3, i)) - 8)
      fix(2, i) = SEG_DATA
    end do
  end subroutine attach_mac

  ! Linux: the tables for the dynamic linker. Their addresses are written later, by complete_shared
  subroutine attach_shared()
    integer :: i, k, n, sym(nimport), number_exit
    character(len=256) :: lib
    dy = shared_t()
    sym = 0
    n = 0
    do i = 1, nfix
      if (fix(2, i) /= FIX_IMPORT) cycle
      k = fix(3, i)
      if (sym(k) /= 0) cycle
      if (srcname_of(imp_line(k)) == '(library)') then
        if (windows_function(trim(imp_name(k))) .or. mac_function(trim(imp_name(k)))) cycle      ! it is never reached
      else
        if (find_shared(trim(imp_name(k)), imp_line(k)) < 0) cycle
      end if
      n = n + 1
      sym(k) = n
    end do
    if (n == 0) return
    ! --- libraries
    call data_align(8)
    dy%text = ndata
    call data_byte(achar(0))
    call library('libc.so.6')
    call library('libm.so.6')
    if (any(imp_name(1:nimport) == 'dlopen' .and. sym > 0)) call library('libdl.so.2')
    k = 0
    do
      k = k + 1
      lib = dll_name(k)
      if (lib == ' ') exit
      call library(trim(lib))
    end do
    if (beside) then
      dy%origin = ndata - dy%text
      call string('$ORIGIN')
    end if
    ! --- names; the last one is exit, which the runtime library calls at the end
    dy%nsym = n + 1
    allocate(dy%name(n + 1))
    do k = 1, nimport
      if (sym(k) == 0) cycle
      dy%name(sym(k)) = ndata - dy%text
      call string(trim(imp_name(k)))
    end do
    number_exit = n + 1
    dy%name(number_exit) = ndata - dy%text
    call string('exit')
    dy%text_size = ndata - dy%text
    call data_align(8)
    dy%interp = ndata
    if (target_arm) then
      if (target_riscv) call string('/lib/ld-linux-riscv64-lp64d.so.1')
      if (.not. target_riscv) call string('/lib/ld-linux-aarch64.so.1')
    else
      call string('/lib64/ld-linux-x86-64.so.2')
    end if
    call data_align(8)
    dy%symbols = ndata
    call zeros(24 * (dy%nsym + 1))
    dy%hash = ndata
    call zeros(4 * (dy%nsym + 4))
    call data_align(8)
    dy%rela = ndata
    call zeros(24 * dy%nsym)
    dy%words = ndata
    call zeros(8 * dy%nsym)
    dy%table = ndata
    dy%table_size = 16 * (dy%nlib + 14)
    call zeros(dy%table_size)
    do i = 1, nfix
      if (fix(2, i) /= FIX_IMPORT) cycle
      if (sym(fix(3, i)) == 0) cycle
      call patch4(fix(1, i), dy%words + 8 * sym(fix(3, i)) - 8)
      fix(2, i) = SEG_DATA
    end do

  contains

    subroutine zeros(count)
      integer, intent(in) :: count
      integer :: j
      do j = 1, count
        call data_byte(achar(0))
      end do
    end subroutine zeros

    subroutine string(s)
      character(len=*), intent(in) :: s
      integer :: j
      do j = 1, len(s)
        call data_byte(s(j:j))
      end do
      call data_byte(achar(0))
    end subroutine string

    subroutine library(name)
      character(len=*), intent(in) :: name
      if (dy%nlib == size(dy%lib)) return
      dy%nlib = dy%nlib + 1
      dy%lib(dy%nlib) = ndata - dy%text
      call string(name)
    end subroutine library
  end subroutine attach_shared

  subroutine complete_shared(first)                  ! first: address of the data
    integer, intent(in) :: first
    integer :: k, p
    do k = 1, dy%nsym
      p = dy%symbols + 24 * k
      call put4(dat, p, dy%name(k))
      call put4(dat, p + 4, 16)                      ! global, defined somewhere else
      p = dy%rela + 24 * k - 24
      call put4(dat, p, first + dy%words + 8 * k - 8)
      call put4(dat, p + 8, merge(merge(2, 257, target_riscv), 1, target_arm))       ! R_RISCV_64, R_AARCH64_ABS64, R_X86_64_64: the address of the symbol k
      call put4(dat, p + 12, k)
    end do
    call put4(dat, dy%hash, 1)
    call put4(dat, dy%hash + 4, dy%nsym + 1)
    p = dy%table
    do k = 1, dy%nlib
      call entry(1, dy%lib(k))
    end do
    call entry(4, first + dy%hash)
    call entry(5, first + dy%text)
    call entry(6, first + dy%symbols)
    call entry(10, dy%text_size)
    call entry(11, 24)
    call entry(7, first + dy%rela)
    call entry(8, 24 * dy%nsym)
    call entry(9, 24)
    call entry(30, 8)                                ! everything is resolved at the start
    call entry(24, 0)
    if (dy%origin > 0) call entry(29, dy%origin)
    call entry(21, 0)                                ! for debuggers
  contains
    subroutine entry(tag, value)
      integer, intent(in) :: tag, value
      call put4(dat, p, tag)
      call put4(dat, p + 8, value)
      p = p + 16
    end subroutine entry
  end subroutine complete_shared

  ! removes the procedures that cannot be reached from the main program
  subroutine remove_unused(mainlab)
    integer, intent(in) :: mainlab
    logical, allocatable :: used(:)
    integer, allocatable :: from(:), to(:), moved(:)
    integer :: entry_block(0:127), i, k, p, n, last
    logical :: changed
    allocate(used(nblock), from(nfix), to(nfix), moved(nblock))
    used = .false.
    entry_block = 0
    do i = 1, nentry
      if (en_num(i) == RT_TRACEBACK .and. .not. traceback) cycle        ! see connect_entries
      entry_block(en_num(i)) = block_of(en_pos(i))
      if (any(en_num(i) == BY_ASSEMBLER)) used(block_of(en_pos(i))) = .true.
    end do
    used(block_of(lab(mainlab))) = .true.
    if (big_labels(1) /= 0) then
      do i = 1, size(big_labels)
        used(block_of(lab(big_labels(i)))) = .true.
      end do
    end if
    n = 0                                            ! references between blocks
    do i = 1, nfix
      select case (fix(2, i))
      case (FIX_VTAB)                                ! procedures bound to types may be called anywhere
        used(block_of(lab(fix(3, i)))) = .true.
        cycle
      case (FIX_LABEL, FIX_CODE)
        k = block_of(lab(fix(3, i)))
      case (FIX_ENTRY)
        k = entry_block(fix(3, i))
      case default
        cycle
      end select
      if (k == 0) cycle
      p = block_of(fix(1, i))
      if (k == p) cycle
      n = n + 1
      from(n) = p
      to(n) = k
    end do
    changed = .true.
    do while (changed)
      changed = .false.
      do i = 1, n
        if (used(from(i)) .and. .not. used(to(i))) then
          used(to(i)) = .true.
          changed = .true.
        end if
      end do
    end do
    ! --- move the code together; moved: by how many bytes, -1: removed
    p = 0
    if (.not. allocated(own_blocks)) allocate(own_blocks(0))
    allocate(own_range(2, size(own_blocks)))
    own_range = 0
    do i = 1, nblock
      last = ncode
      if (i < nblock) last = block_at(i + 1)
      moved(i) = -1
      if (.not. used(i)) cycle
      moved(i) = block_at(i) - p
      do k = block_at(i) + 1, last
        p = p + 1
        code(p) = code(k)
      end do
      do k = 1, size(own_blocks)
        if (own_blocks(k) == i) own_range(:, k) = [block_at(i) - moved(i), p]
      end do
    end do
    do i = 1, nlab
      if (lab(i) < 0) cycle
      k = moved(block_of(lab(i)))
      lab(i) = merge(-1, lab(i) - k, k < 0)
    end do
    n = 0
    do i = 1, nentry
      k = moved(block_of(en_pos(i)))
      if (k < 0) cycle
      n = n + 1
      en_num(n) = en_num(i)
      en_pos(n) = en_pos(i) - k
    end do
    nentry = n
    n = 0
    do i = 1, nfix
      k = 0
      if (fix(2, i) /= FIX_VTAB) k = moved(block_of(fix(1, i)))
      if (k < 0) cycle
      n = n + 1
      fix(:, n) = [fix(1, i) - k, fix(2, i), fix(3, i)]
    end do
    nfix = n
    n = 0
    do i = 1, nev
      k = moved(block_of(ev(1, i)))
      if (k < 0) cycle
      n = n + 1
      ev(:, n) = [ev(1, i) - k, ev(2:4, i)]
    end do
    nev = n
    ncode = p
  end subroutine remove_unused

  logical function label_wanted(l)                   ! is there a reference to label l?
    integer, intent(in) :: l
    integer :: i
    label_wanted = .true.
    do i = 1, nfix
      if (fix(3, i) == l .and. (fix(2, i) == FIX_LABEL .or. fix(2, i) == FIX_CODE)) return
    end do
    label_wanted = .false.
  end function label_wanted

  subroutine add_entry(k, pos)
    integer, intent(in) :: k, pos
    nentry = nentry + 1
    en_num(nentry) = k
    en_pos(nentry) = pos
  end subroutine add_entry

  ! jumps from the table of the runtime library, whose code starts at b(first+1)
  subroutine connect_entries(b, first)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: first
    integer :: i, p
    do i = 1, nentry
      p = 64 + 5 * en_num(i)
      call put4(b, first + p + 1, rtlen + en_pos(i) - (p + 5))
    end do
    if (.not. traceback) b(first + 64 + 5 * RT_TRACEBACK + 1) = achar(195)       ! ret: without a table there is nothing to do
  end subroutine connect_entries

  ! writes the module m_lib
  subroutine write_library(fname)
    character(len=*), intent(in) :: fname
    integer, parameter :: PART = 200
    character(len=16), parameter :: hex = '0123456789ABCDEF'
    character(len=1), allocatable :: b(:)
    character(len=100) :: line
    character(len=5) :: name
    integer :: i, j, k, p, u, v, n, nl, last, ntab
    name = merge('lib64', 'lib  ', x64)
    call data_align(16)
    allocate(b(ncode + ndata + 4 * (nfix + nentry + nblock)))
    ! --- jumps inside of a procedure are final; the others keep their target in the code or data
    do i = 1, nfix
      p = fix(1, i)
      if (fix(2, i) == FIX_LABEL) then
        if (block_of(p) == block_of(lab(fix(3, i)))) then
          call patch4(p, lab(fix(3, i)) - (p + 4))
          fix(2, i) = 0
        else
          call patch4(p, lab(fix(3, i)))
        end if
      end if
      if (fix(2, i) == FIX_CODE) call patch4(p, lab(fix(3, i)))
      if (fix(2, i) == FIX_VTAB) call put4(dat, p, lab(fix(3, i)))
    end do
    b(1:ncode) = code(1:ncode)
    b(ncode+1:ncode+ndata) = dat(1:ndata)
    k = ncode + ndata
    last = 0
    n = 0
    do i = 1, nfix
      p = fix(1, i)
      if (fix(2, i) == 0 .or. fix(2, i) == FIX_VTAB) cycle
      if (p < last .or. p - last > 65535) error stop 'internal error: order of the references'
      v = 0
      if (fix(2, i) == FIX_ENTRY) v = fix(3, i)
      call put4(b, k, p - last + 65536 * fix(2, i) + 16777216 * v)
      last = p
      k = k + 4
      n = n + 1
    end do
    ntab = 0
    do i = 1, nfix
      if (fix(2, i) /= FIX_VTAB) cycle
      call put4(b, k, fix(1, i))
      k = k + 4
      ntab = ntab + 1
    end do
    do i = 1, nentry
      call put4(b, k, 16777216 * en_num(i) + en_pos(i))
      k = k + 4
    end do
    do i = 1, nblock
      call put4(b, k, block_at(i))
      k = k + 4
    end do
    open(newunit=u, file=fname, status='replace', action='write')
    write(u, '(a)') '! generated by enfor -library from lib/*.f90 - do not edit', 'module m_' // trim(name), '  implicit none'
    write(u, '(a,i0,a,i0,a,i0,a,i0)') '  integer, parameter :: ' // trim(name) // '_code = ', ncode, &
      ', ' // trim(name) // '_data = ', ndata, ', ' // trim(name) // '_bss = ', roundup(nbss, 16), &
      ', ' // trim(name) // '_size = ', k
    write(u, '(a,i0,a,i0,a,i0,a,i0,a,i0)') '  integer, parameter :: ' // trim(name) // '_nfix = ', n, &
      ', ' // trim(name) // '_ntab = ', ntab, ', ' // trim(name) // '_nentry = ', nentry, &
      ', ' // trim(name) // '_nblock = ', nblock, ', ' // trim(name) // '_busy = ', busy_at
    nl = (k + 49) / 50
    do i = 1, nl
      line = repeat('0', 100)
      do j = 1, min(50, k - 50 * (i - 1))
        v = iachar(b(50 * (i - 1) + j))
        line(2*j-1:2*j-1) = hex(v/16+1:v/16+1)
        line(2*j:2*j) = hex(mod(v, 16)+1:mod(v, 16)+1)
      end do
      if (mod(i, PART) == 1) write(u, '(a,i0,a,i0,a)') '  character(len=100), parameter, private :: ' // trim(name) // '_', &
        (i + PART - 1) / PART, '(', min(PART, nl - i + 1), ') = [ &'
      if (i < nl .and. mod(i, PART) /= 0) then
        write(u, '(4a)') "    '", line, "', &"
      else
        write(u, '(4a)') "    '", line, "' ]"
      end if
    end do
    write(u, '(a,i0,a)', advance='no') '  character(len=100), parameter :: ' // trim(name) // '_hex(', nl, ') = [ &'
    write(u, '(/,a)', advance='no') '    '
    do i = 1, (nl + PART - 1) / PART
      if (i > 1) write(u, '(a)', advance='no') ', '
      if (i > 1 .and. mod(i, 10) == 1) write(u, '(a,/,a)', advance='no') '&', '    '
      write(u, '(a,i0)', advance='no') trim(name) // '_', i
    end do
    write(u, '(a)') ']', 'end module m_' // trim(name)
    close(u)
  end subroutine write_library

  subroutine grow(buf, n)
    character(len=1), allocatable, intent(inout) :: buf(:)
    integer, intent(in) :: n
    character(len=1), allocatable :: t(:)
    integer :: m
    m = size(buf)
    if (n <= m) return
    allocate(t(max(2*m, n)))
    t(1:m) = buf
    call move_alloc(t, buf)
  end subroutine grow

  character(len=1) function byte_of(v, k)            ! k-th byte of v
    integer, intent(in) :: v, k
    byte_of = achar(iand(ishft(v, -8*k), 255))
  end function byte_of

  pure integer function desc_size(rank)
    integer, intent(in) :: rank
    desc_size = WORD * (2 + 3 * rank)
  end function desc_size

  pure integer function type_at(rank)                ! the type information of a class object
    integer, intent(in) :: rank
    type_at = WORD * (2 + 3 * rank)
    if (rank == 0) type_at = WORD
  end function type_at

  pure integer function lb_at(d)                     ! offsets in a descriptor for dimension d
    integer, intent(in) :: d
    lb_at = WORD * (3 * d - 1)
  end function lb_at

  pure integer function ext_at(d)
    integer, intent(in) :: d
    ext_at = WORD * 3 * d
  end function ext_at

  pure integer function stride_at(d)
    integer, intent(in) :: d
    stride_at = WORD * (3 * d + 1)
  end function stride_at

  subroutine e1(b)
    integer, intent(in) :: b
    if (ncode == size(code)) call grow(code, ncode + 1)
    ncode = ncode + 1
    code(ncode) = achar(b)
  end subroutine e1

  subroutine e2(a, b)
    integer, intent(in) :: a, b
    call e1(a)
    call e1(b)
  end subroutine e2

  subroutine e4(v)
    integer, intent(in) :: v
    integer :: k
    do k = 0, 3
      call e1(iand(ishft(v, -8*k), 255))
    end do
  end subroutine e4

  subroutine patch4(pos, v)                          ! pos: 0-based
    integer, intent(in) :: pos, v
    integer :: k
    do k = 0, 3
      code(pos+1+k) = byte_of(v, k)
    end do
  end subroutine patch4

  subroutine addfix(pos, kind, val)
    integer, intent(in) :: pos, kind, val
    integer, allocatable :: t(:,:)
    if (nfix == size(fix, dim=2)) then
      allocate(t(3, 2*nfix))
      t(:, 1:nfix) = fix
      call move_alloc(t, fix)
    end if
    nfix = nfix + 1
    fix(:, nfix) = [pos, kind, val]
  end subroutine addfix

  integer function newlabel()
    integer, allocatable :: t(:)
    if (nlab == size(lab)) then
      allocate(t(2*nlab))
      t(1:nlab) = lab
      call move_alloc(t, lab)
    end if
    nlab = nlab + 1
    lab(nlab) = -1
    newlabel = nlab
  end function newlabel

  subroutine setlabel(l)
    integer, intent(in) :: l
    lab(l) = ncode
    label_place = ncode
  end subroutine setlabel

  subroutine save_state(s)
    type(code_state), intent(out) :: s
    s = code_state(ncode, nfix, nlab, ndata, nbss, nev)
  end subroutine save_state

  ! back to the state s; keep_data: only the code is taken back
  subroutine restore_state(s, keep_data)
    type(code_state), intent(in) :: s
    logical, intent(in) :: keep_data
    integer :: i, n
    n = s%nfix
    if (keep_data) then
      do i = s%nfix + 1, nfix
        if (fix(2, i) /= FIX_VTAB) cycle
        n = n + 1
        fix(:, n) = fix(:, i)
      end do
    else
      ndata = s%ndata
    end if
    nbss = s%nbss
    nfix = n
    ncode = s%ncode
    nlab = s%nlab
    nev = min(nev, s%nev)
    label_place = ncode
  end subroutine restore_state

  ! loops behind the state s: jumps back make them. first, last: positions in the code
  subroutine list_loops(s, first, last, n)
    type(code_state), intent(in) :: s
    integer, allocatable, intent(out) :: first(:), last(:)
    integer, intent(out) :: n
    integer :: i, a, b, pass
    do pass = 1, 2
      n = 0
      do i = s%nfix + 1, nfix
        if (fix(2, i) /= FIX_LABEL) cycle
        a = lab(fix(3, i))
        b = fix(1, i)
        if (a <= s%ncode .or. a > b) cycle
        n = n + 1
        if (pass == 2) then
          first(n) = a
          last(n) = b + 4
        end if
      end do
      if (pass == 1) allocate(first(n), last(n))
    end do
  end subroutine list_loops

  subroutine data_byte(c)
    character(len=1), intent(in) :: c
    if (ndata == size(dat)) call grow(dat, ndata + 1)
    ndata = ndata + 1
    dat(ndata) = c
  end subroutine data_byte

  character(len=1) function data_char(pos)           ! byte at 1-based position
    integer, intent(in) :: pos
    data_char = dat(pos)
  end function data_char

  integer function data_word(pos)                    ! 32-bit value at 0-based position
    integer, intent(in) :: pos
    data_word = get4(dat, pos)
  end function data_word

  subroutine data_patch(pos, c)                      ! byte at 0-based position
    integer, intent(in) :: pos
    character(len=1), intent(in) :: c
    dat(pos+1) = c
  end subroutine data_patch

  subroutine data_int(v)
    integer, intent(in) :: v
    integer :: k
    do k = 0, 3
      call data_byte(byte_of(v, k))
    end do
  end subroutine data_int

  subroutine data_label(pos, l)                      ! address of code label l at 0-based position
    integer, intent(in) :: pos, l
    call addfix(pos, FIX_VTAB, l)
  end subroutine data_label

  subroutine data_align(n)
    integer, intent(in) :: n
    do while (mod(ndata, n) /= 0)
      call data_byte(achar(0))
    end do
  end subroutine data_align

  integer function bss_alloc(n)
    integer, intent(in) :: n
    nbss = (nbss + 7) / 8 * 8
    bss_alloc = nbss
    if (n > 2130000000 - nbss) call fail('the static variables are too large together; use allocatable')
    nbss = nbss + n
  end function bss_alloc

  integer function get4(b, pos)
    character(len=1), intent(in) :: b(:)
    integer, intent(in) :: pos
    integer :: k
    get4 = 0
    do k = 3, 0, -1
      get4 = ior(ishft(get4, 8), iachar(b(pos+1+k)))
    end do
  end function get4

  subroutine unhex(h, n, b, off)
    character(len=100), intent(in) :: h(:)
    integer, intent(in) :: n, off
    character(len=1), intent(inout) :: b(:)
    integer :: i, l, c, x, y
    l = 1
    c = -1
    do i = 1, n
      c = c + 2
      if (c > 100) then
        c = 1
        l = l + 1
      end if
      x = iachar(h(l)(c:c)) - 48
      y = iachar(h(l)(c+1:c+1)) - 48
      if (x > 9) x = x - 7
      if (y > 9) y = y - 7
      b(off+i) = achar(16 * x + y)
    end do
  end subroutine unhex

  subroutine put4(b, pos, v)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: pos, v
    integer :: k
    do k = 0, 3
      b(pos+1+k) = byte_of(v, k)
    end do
  end subroutine put4

  ! resolve all references; dbase, bbase, cbase: addresses of the data, the bss section and the code
  subroutine apply_fixups(dbase, bbase, cbase, strings)
    integer, intent(in) :: dbase, bbase, cbase, strings
    integer :: i, p, v
    do i = 1, nfix
      p = fix(1, i)
      select case (fix(2, i))
      case (SEG_DATA)
        call patch4(p, get4(code, p) + dbase)
      case (SEG_BSS)
        call patch4(p, get4(code, p) + bbase)
      case (FIX_LABEL)
        v = lab(fix(3, i))
        if (v < 0) error stop 'internal error: undefined label'
        call patch4(p, v - (p + 4))
      case (FIX_CODE)
        if (lab(fix(3, i)) < 0) error stop 'internal error: undefined address'
        call patch4(p, cbase + lab(fix(3, i)))
      case (FIX_ENTRY)
        call patch4(p, 64 + 5 * fix(3, i) - (rtlen + p + 4))
      case (SEG_STRINGS)
        call patch4(p, get4(code, p) + strings)
      case (FIX_VTAB)                              ! word in the data
        call put4(dat, p, cbase + lab(fix(3, i)))
      case (FIX_RVA)
        call put4(dat, p, get4(dat, p) + dbase - WIN_BASE)
      end select
    end do
  end subroutine apply_fixups

  subroutine write_exe(fname, mainlab)
    character(len=*), intent(in) :: fname
    integer, intent(in) :: mainlab
    call attach_vectors()
    call attach_products()
    call remove_unused(mainlab)
    call attach_imports()
    if (traceback) call make_table()
    if (target_dos) then
      call write_dos(fname, mainlab)
    else if (target_app) then
      call write_app(fname, mainlab)
    else if (target_bare) then
      call write_bare(fname, mainlab)
    else if (target_wasm) then
      call write_wasm(fname, mainlab)
    else if (target_mac) then
      call write_mac(fname, mainlab)
    else if (target_arm) then
      call write_arm(fname, mainlab)
    else if (target_linux) then
      call write_linux(fname, mainlab)
    else
      call write_win(fname, mainlab)
    end if
  end subroutine write_exe

  ! ---------------------------------------------------------------- traceback
  subroutine note_event(kind, a, b)                  ! at the present place in the code
    integer, intent(in) :: kind, a, b
    integer, allocatable :: t(:,:)
    if (.not. traceback .or. library) return
    if (kind /= EV_NONE .and. .not. own_code) return
    if (.not. allocated(ev)) allocate(ev(4, 4096))
    if (nev == size(ev, dim=2)) then
      allocate(t(4, 2*nev))
      t(:, 1:nev) = ev
      call move_alloc(t, ev)
    end if
    nev = nev + 1
    ev(:, nev) = [ncode, kind, a, b]
  end subroutine note_event

  integer function name_number(name, line) result(k) ! of a procedure that is defined in the file of line
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    character(len=63), allocatable :: t(:)
    integer, allocatable :: u(:)
    if (.not. allocated(tb_name)) allocate(tb_name(256), tb_file(256))
    do k = 1, ntbname
      if (tb_name(k) == name .and. tb_file(k) == line / LINEBASE) return
    end do
    if (ntbname == size(tb_name)) then
      allocate(t(2 * ntbname), u(2 * ntbname))
      t(1:ntbname) = tb_name
      u(1:ntbname) = tb_file
      call move_alloc(t, tb_name)
      call move_alloc(u, tb_file)
    end if
    ntbname = ntbname + 1
    k = ntbname
    tb_name(k) = name
    tb_file(k) = line / LINEBASE
  end function name_number

  ! The table in the data: 12 words, then the names of the files and of the procedures, then the events.
  ! Words: address of the code (that of the library first), its size, the end of a stack for crashes or 0, number of files,
  ! number of procedures, places of the names of the procedures, of the events and of their end (from the start of the table);
  ! for the code of another processor (see make_map): the place of the map from the start of the code, its size, the processor
  ! (1 AArch64, 2 RISC-V; 0 x86-64, no map), 0.
  ! File: length, characters (without folders). Procedure: length, characters, number of its file (from 0).
  ! Event: two bytes for a line, d < 240 bytes further, line + l - 128; or 240, d, line difference (zigzag): a line;
  ! 241, d, procedure, line: the start of a procedure; 242, d, procedure, line: the start of a procedure translated in place;
  ! 243, d: its end, back to the line before; 244, d: code without a procedure. d and the numbers as in LEB128
  subroutine make_table()
    integer, parameter :: DEPTH = 16                 ! the same in lib/r_io.f90
    integer, allocatable :: number(:), file_number(:)
    integer :: stack(DEPTH), i, k, n, d, l, pos, line, top, nfile, nname, files_at, names_at, events_at
    character(len=256) :: f
    if (nev == 0) return
    allocate(number(ntbname), file_number(0:LINEBASE / 1000))
    number = -1
    file_number = -1
    nname = 0
    nfile = 0
    do i = 1, nev                                    ! the names that are needed, in their order
      if (ev(2, i) /= EV_PROC .and. ev(2, i) /= EV_INLINE) cycle
      k = ev(3, i)
      if (number(k) >= 0) cycle
      number(k) = nname
      nname = nname + 1
      if (file_number(tb_file(k)) < 0) then
        file_number(tb_file(k)) = nfile
        nfile = nfile + 1
      end if
    end do
    call data_align(8)
    table_at = ndata
    do i = 1, 12
      call data_int(0)
    end do
    files_at = ndata
    do n = 0, nfile - 1
      do k = 0, ubound(file_number, dim=1)
        if (file_number(k) /= n) cycle
        f = source_name(k * LINEBASE)
        l = max(index(f, '/', back=.true.), index(f, achar(92), back=.true.), index(f, ':', back=.true.))
        f = f(l+1:)                                  ! no folders in the program
        call text(trim(f))
      end do
    end do
    names_at = ndata
    do n = 0, nname - 1
      do k = 1, ntbname
        if (number(k) /= n) cycle
        call text(trim(tb_name(k)))
        call data_byte(achar(file_number(tb_file(k))))
      end do
    end do
    events_at = ndata
    pos = 0
    line = 0
    top = 0
    do i = 1, nev
      d = ev(1, i) - pos
      if (d < 0) error stop 'internal error: order of the lines'
      select case (ev(2, i))
      case (EV_LINE)
        if (ev(3, i) == line) cycle
        l = ev(3, i) - line
        if (d < 240 .and. abs(l) <= 127 .and. l /= -128) then
          call data_byte(achar(d))
          call data_byte(achar(l + 128))
        else
          call data_byte(achar(240))
          call varint(d)
          call varint(merge(2 * l, -2 * l - 1, l >= 0))
        end if
        line = ev(3, i)
      case (EV_PROC, EV_INLINE)
        call data_byte(achar(239 + ev(2, i)))
        call varint(d)
        call varint(number(ev(3, i)))
        call varint(ev(4, i))
        if (ev(2, i) == EV_PROC) then
          top = 0
        else
          top = top + 1
          if (top <= DEPTH) stack(top) = line
        end if
        line = ev(4, i)
      case (EV_BACK)
        call data_byte(achar(243))
        call varint(d)
        if (top > 0) then
          if (top <= DEPTH) line = stack(top)
          top = top - 1
        end if
      case (EV_NONE)
        call data_byte(achar(244))
        call varint(d)
        top = 0
        line = 0
      end select
      pos = ev(1, i)
    end do
    call put4(dat, table_at + 4, ncode)
    call put4(dat, table_at + 12, nfile)
    call put4(dat, table_at + 16, nname)
    call put4(dat, table_at + 20, names_at - table_at)
    call put4(dat, table_at + 24, events_at - table_at)
    call put4(dat, table_at + 28, ndata - table_at)
    if (.not. target_linux .and. .not. target_dos) spare_at = bss_alloc(65536)  ! Windows: the stack after a stack overflow
  contains
    subroutine text(t)
      character(len=*), intent(in) :: t
      integer :: j
      call data_byte(achar(min(len(t), 255)))
      do j = 1, min(len(t), 255)
        call data_byte(t(j:j))
      end do
    end subroutine text
    subroutine varint(v)
      integer, intent(in) :: v
      integer :: u
      u = v
      do while (u >= 128)
        call data_byte(achar(iand(u, 127) + 128))
        u = ishft(u, -7)
      end do
      call data_byte(achar(u))
    end subroutine varint
  end subroutine make_table

  ! The code of another processor (m_arm64, m_riscv64) has other places than the x64 code of the table. Behind it is a map:
  ! for every place in the new code (words of 4 bytes) where another line or procedure begins, the x64 place (from the start of
  ! the library) + 1, or 0 for code that is not in the table; as differences: d words further (LEB128), the change of the
  ! number (zigzag). arm: the code, which gets the map; d: the data with the table; first: the address of the code; xbase: that of
  ! the x64 code of the library
  subroutine make_map(arm, d, first, xbase, cpu, pairs, npairs)
    character(len=1), allocatable, intent(inout) :: arm(:)
    character(len=1), intent(inout) :: d(:)
    integer, intent(in) :: first, xbase, cpu, pairs(:,:), npairs
    character(len=1), allocatable :: m(:), t(:)
    integer :: i, nm, o, key, last_key, v, last_v, last_w, lo, hi, mid, n0
    if (table_at < 0) return
    allocate(m(65536))
    nm = 0
    last_key = -2
    last_v = 0
    last_w = 0
    do i = 1, npairs
      o = pairs(2, i) - xbase
      if (o < 0 .or. o >= ncode) then
        key = -1
        v = 0
      else
        lo = 0                                       ! the last event at or before o
        hi = nev
        do while (lo < hi)
          mid = (lo + hi + 1) / 2
          if (ev(1, mid) <= o) then
            lo = mid
          else
            hi = mid - 1
          end if
        end do
        key = lo
        v = o + 1
      end if
      if (key == last_key) cycle
      call varint(pairs(1, i) - last_w)
      call varint(merge(2 * (v - last_v), -2 * (v - last_v) - 1, v >= last_v))
      last_key = key
      last_v = v
      last_w = pairs(1, i)
    end do
    n0 = size(arm)
    allocate(t(n0 + roundup(nm, 4)))
    t = achar(0)
    t(1:n0) = arm
    t(n0+1:n0+nm) = m(1:nm)
    call move_alloc(t, arm)
    call put4(d, table_at, first)
    call put4(d, table_at + 4, n0)
    call put4(d, table_at + 32, n0)
    call put4(d, table_at + 36, nm)
    call put4(d, table_at + 40, cpu)
  contains
    subroutine varint(value)
      integer, intent(in) :: value
      integer :: u
      u = value
      do
        if (nm + 1 > size(m)) then
          allocate(t(2 * size(m)))
          t(1:nm) = m(1:nm)
          call move_alloc(t, m)
        end if
        nm = nm + 1
        if (u < 128) then
          m(nm) = achar(u)
          exit
        end if
        m(nm) = achar(iand(u, 127) + 128)
        u = ishft(u, -7)
      end do
    end subroutine varint
  end subroutine make_map

  ! the runtime library finds the table in its data at 44; the address of the code and the stack for crashes are in the table
  subroutine tell_table(rt, first, dbase, bbase)
    character(len=1), intent(inout) :: rt(:)
    integer, intent(in) :: first, dbase, bbase
    if (table_at < 0) return
    call put4(rt, 44, dbase + table_at)
    call put4(dat, table_at, first)
    if (spare_at >= 0) call put4(dat, table_at + 8, bbase + spare_at + 65536 - 64)
  end subroutine tell_table

  subroutine write_file(fname, b)
    character(len=*), intent(in) :: fname
    character(len=1), intent(in) :: b(:)
    integer :: u, ios, now, start, rate
    call system_clock(start, rate)
    do                                               ! under Linux a program can be in use for a moment after its end
      open(newunit=u, file=fname, access='stream', form='unformatted', status='replace', action='write', iostat=ios)
      if (ios == 0 .or. .not. target_linux .or. rate == 0) exit
      call system_clock(now)
      if (now < start .or. now - start > rate / 2) exit
    end do
    if (ios /= 0) then
      write(*,'(a,a)') 'enfor: cannot write ', trim(fname)
      stop 1, quiet=.true.
    end if
    write(u) b
    close(u)
    file_bytes = size(b)
  end subroutine write_file

  integer function roundup(n, m)
    integer, intent(in) :: n, m
    roundup = (n + m - 1) / m * m
  end function roundup

  integer function add32(a, b)                     ! without overflow
    integer, intent(in) :: a, b
    integer :: low
    low = iand(a, 65535) + iand(b, 65535)
    add32 = ior(ishft(ishft(a, -16) + ishft(b, -16) + ishft(low, -16), 16), iand(low, 65535))
  end function add32

  subroutine put_text(b, pos, s)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: pos
    character(len=*), intent(in) :: s
    integer :: i
    do i = 1, len(s)
      b(pos+i) = s(i:i)
    end do
  end subroutine put_text

  ! Windows console program (PE32 or PE32+): sections .idata (runtime data and
  ! imports), .text (runtime and program code), .data (constants and variables)
  subroutine write_win(fname, mainlab)
    character(len=*), intent(in) :: fname
    integer, intent(in) :: mainlab
    integer, parameter :: BASE = WIN_BASE, SALIGN = 4096, FALIGN = 512
    integer, parameter :: PE = 128, OPT = PE + 24                    ! file offsets
    integer, parameter :: RVA_ID = 4096, RVA_TEXT = 16384, RAW_ID = 512
    integer, parameter :: RW = -1073741760, RX = 1610612768          ! section flags
    character(len=1), allocatable :: b(:), rt(:)
    integer :: sec, wide, ntext, rawtext, rawdata, nraw, rva_data, vdata, posdata
    wide = merge(16, 0, x64)                               ! PE32+: more bytes in the optional header
    sec = OPT + 224 + wide
    ntext = rtlen + ncode
    rva_data = RVA_TEXT + roundup(ntext, SALIGN)
    vdata = max(16, roundup(ndata, 16) + nbss)
    call apply_fixups(BASE + rva_data, BASE + rva_data + roundup(ndata, 16), BASE + RVA_TEXT + rtlen, strings_at())
    rawtext = roundup(ntext, FALIGN)
    rawdata = roundup(ndata, FALIGN)
    posdata = RAW_ID + WIN_DATA + rawtext
    nraw = posdata + rawdata
    allocate(b(nraw), rt(WIN_DATA + rtlen))
    b = achar(0)
    ! --- MZ header with the usual message for DOS
    call put_text(b, 0, 'MZ')
    call put4(b, 2, 128 + 65536)                           ! 128 bytes used, 1 page
    call put4(b, 8, 4)                                     ! header paragraphs
    call put4(b, 12, 65535)
    call put4(b, 16, 184)                                  ! SP
    call put4(b, 24, 64)
    call put4(b, 60, PE)
    call unhex_str('0E1FBA0E00B409CD21B8014CCD21', b, 64)
    call put_text(b, 78, 'This program cannot be run in DOS mode.' // achar(13) // achar(10) // '$')
    ! --- PE file header
    call put_text(b, PE, 'PE')
    if (x64) then
      call put4(b, PE + 4, 34404 + 3 * 65536)              ! x64, 3 sections
      call put4(b, PE + 20, 240 + 35 * 65536)              ! no relocations, more than 2 GB, executable
    else
      call put4(b, PE + 4, 332 + 3 * 65536)                ! i386, 3 sections
      call put4(b, PE + 20, 224 + 259 * 65536)             ! no relocations, 32 bit, executable
    end if
    ! --- optional header
    call put4(b, OPT, merge(523, 267, x64) + 65536)        ! magic 20Bh or 10Bh, linker version 1.0
    call put4(b, OPT + 4, rawtext)
    call put4(b, OPT + 8, WIN_DATA + rawdata)
    call put4(b, OPT + 12, roundup(vdata, FALIGN) - rawdata)
    call put4(b, OPT + 16, RVA_TEXT)                       ! entry point
    call put4(b, OPT + 20, RVA_TEXT)
    if (.not. x64) call put4(b, OPT + 24, rva_data)
    call put4(b, OPT + merge(24, 28, x64), BASE)
    call put4(b, OPT + 32, SALIGN)
    call put4(b, OPT + 36, FALIGN)
    call put4(b, OPT + 40, merge(6, 4, x64))               ! OS version 4.0 or 6.0
    call put4(b, OPT + 48, merge(6, 4, x64))               ! subsystem version
    call put4(b, OPT + 56, rva_data + roundup(vdata, SALIGN))
    call put4(b, OPT + 60, RAW_ID)                         ! size of headers
    call put4(b, OPT + 68, 3 + 256 * 65536)                ! console, NX compatible
    call put4(b, OPT + 72, roundup(stack_bytes, SALIGN) + 131072)
    call put4(b, OPT + 76 + wide / 4, SALIGN)              ! these sizes have 4 or 8 bytes
    call put4(b, OPT + 80 + wide / 2, 1048576)
    call put4(b, OPT + 84 + 3 * wide / 4, SALIGN)
    call put4(b, OPT + 92 + wide, 16)                      ! data directories
    call put4(b, OPT + 104 + wide, RVA_ID + merge(256, 64, x64))   ! import table
    call put4(b, OPT + 108 + wide, 40)
    if (import_at >= 0) then
      call put4(b, OPT + 104 + wide, rva_data + import_at)
      call put4(b, OPT + 108 + wide, import_size)
    end if
    ! --- section headers
    call section(b, sec, '.idata', RVA_TEXT - RVA_ID, RVA_ID, WIN_DATA, RAW_ID, RW)
    call section(b, sec + 40, '.text', ntext, RVA_TEXT, rawtext, RAW_ID + WIN_DATA, RX)
    call section(b, sec + 80, '.data', vdata, rva_data, rawdata, posdata, RW)
    ! --- contents
    if (x64) call unhex(rtx_hex, rtx_size, rt, 0)
    if (.not. x64) call unhex(rtw_hex, rtw_size, rt, 0)
    call connect_entries(rt, WIN_DATA)
    call tell_runtime(rt, BASE + RVA_TEXT + rtlen, mainlab)
    call tell_table(rt, BASE + RVA_TEXT + rtlen, BASE + rva_data, BASE + rva_data + roundup(ndata, 16))
    b(RAW_ID+1:RAW_ID+size(rt)) = rt
    b(RAW_ID+size(rt)+1:RAW_ID+size(rt)+ncode) = code(1:ncode)
    b(posdata+1:posdata+ndata) = dat(1:ndata)
    if (import_at >= 0) then                               ! the functions of the runtime library
      call put4(b, posdata + import_at + 12, get4(rt, 256 + 12))
      call put4(b, posdata + import_at + 16, get4(rt, 256 + 16))
    end if
    call write_file(fname, b)
  end subroutine write_win

  ! the first words of the data of the runtime library
  subroutine tell_runtime(rt, first, mainlab)
    character(len=1), intent(inout) :: rt(:)
    integer, intent(in) :: first, mainlab            ! address of the program's own code
    call put4(rt, 0, first + lab(mainlab))
    call put4(rt, WORD, roundup(stack_bytes, 4096))
    if (needs_avx2) call put4(rt, 48, 1)             ! rt_start looks for them
    if (big_labels(1) /= 0) then
      call put4(rt, 52, first + lab(big_labels(1)))
      call put4(rt, 56, first + lab(big_labels(2)))
      call put4(rt, 40, first + lab(big_labels(3)))
    end if
  end subroutine tell_runtime

  ! Linux program (ELF64), which needs no other library: data of the runtime library, code, data; at the same addresses
  ! as in a Windows program
  subroutine write_linux(fname, mainlab)
    character(len=*), intent(in) :: fname
    integer, intent(in) :: mainlab
    integer, parameter :: PAGE = 4096, AT_RT = 4096, AT_TEXT = 8192          ! places in the file
    integer, parameter :: RT_DATA = WIN_BASE + 4096, TEXT = WIN_BASE + 16384
    integer, parameter :: LOAD = 1, DYNAMIC = 2, INTERP = 3, PHDR = 6, STACK = 1685382481, R = 4, W = 2, X = 1
    character(len=1), allocatable :: b(:), rt(:)
    integer :: ntext, data_first, at_data, at, parts
    ntext = rtlen + ncode
    data_first = TEXT + roundup(ntext, PAGE)
    at_data = AT_TEXT + roundup(ntext, PAGE)
    call apply_fixups(data_first, data_first + roundup(ndata, 16), TEXT + rtlen, strings_at())
    allocate(b(at_data + max(ndata, 16)), rt(WIN_DATA + rtlen))
    b = achar(0)
    call unhex(rtl_hex, rtl_size, rt, 0)
    call connect_entries(rt, WIN_DATA)
    call tell_runtime(rt, TEXT + rtlen, mainlab)
    call tell_table(rt, TEXT + rtlen, data_first, data_first + roundup(ndata, 16))
    if (dy%nsym > 0) then
      call complete_shared(data_first)
      call put4(rt, 32, data_first + dy%words + 8 * dy%nsym - 8)             ! exit of the C library
    end if
    call unhex_str('7F454C46020101', b, 0)
    call put4(b, 16, 2 + 62 * 65536)                 ! program, x86-64
    call put4(b, 20, 1)
    call put4(b, 24, TEXT)                           ! it starts here
    call put4(b, 32, 64)                             ! the following table
    call put4(b, 52, 64 + 56 * 65536)
    parts = merge(8, 4, dy%nsym > 0)
    call put4(b, 56, parts + 64 * 65536)
    at = 64
    if (dy%nsym > 0) then                            ! needed at first
      call segment(PHDR, R, 64, WIN_BASE + 64, 56 * parts, 56 * parts)
      call segment(INTERP, R, at_data + dy%interp, data_first + dy%interp, 28, 28)
      call segment(LOAD, R, 0, WIN_BASE, 64 + 56 * parts, 64 + 56 * parts)
    end if
    call segment(LOAD, R + W, AT_RT, RT_DATA, WIN_DATA, TEXT - RT_DATA)
    call segment(LOAD, R + X, AT_TEXT, TEXT, ntext, ntext)
    call segment(LOAD, R + W, at_data, data_first, size(b) - at_data, max(16, roundup(ndata, 16) + nbss))
    if (dy%nsym > 0) call segment(DYNAMIC, R + W, at_data + dy%table, data_first + dy%table, dy%table_size, dy%table_size)
    call segment(STACK, R + W, 0, 0, 0, 0)
    b(AT_RT+1:AT_RT+WIN_DATA) = rt(1:WIN_DATA)
    b(AT_TEXT+1:AT_TEXT+rtlen) = rt(WIN_DATA+1:)
    b(AT_TEXT+rtlen+1:AT_TEXT+ntext) = code(1:ncode)
    b(at_data+1:at_data+ndata) = dat(1:ndata)
    call write_file(fname, b)
  contains
    subroutine segment(kind, flags, place, address, bytes, room)
      integer, intent(in) :: kind, flags, place, address, bytes, room
      call put4(b, at, kind)
      call put4(b, at + 4, flags)
      call put4(b, at + 8, place)
      call put4(b, at + 16, address)
      call put4(b, at + 24, address)
      call put4(b, at + 32, bytes)
      call put4(b, at + 40, room)
      call put4(b, at + 48, merge(PAGE, 8, kind == LOAD))
      at = at + 56
    end subroutine segment
  end subroutine write_linux

  ! WebAssembly: the program for Linux without its frame is translated by m_wasm. The addresses are the same as there;
  ! the stack is below them, so that it ends at address 0, below which is no memory
  subroutine write_wasm(fname, mainlab)
    character(len=*), intent(in) :: fname
    integer, intent(in) :: mainlab
    integer, parameter :: RT_DATA = WIN_BASE + 4096, TEXT = WIN_BASE + 16384
    character(len=1), allocatable :: b(:), rt(:), c(:), d(:)
    integer, allocatable :: list(:,:)
    integer :: ntext, data_first, i, n, nb
    ntext = rtlen + ncode
    data_first = TEXT + roundup(ntext, 4096)
    call apply_fixups(data_first, data_first + roundup(ndata, 16), TEXT + rtlen, strings_at())
    allocate(rt(WIN_DATA + rtlen), c(ntext), d(max(ndata, 1)))
    if (traceback) then
      call unhex(rtb_hex, rtb_size, rt, 0)
    else
      call unhex(rta_hex, rta_size, rt, 0)
    end if
    call connect_entries(rt, WIN_DATA)
    call tell_runtime(rt, TEXT + rtlen, mainlab)
    call tell_table(rt, TEXT + rtlen, data_first, data_first + roundup(ndata, 16))
    wasm_traceback = table_at >= 0                 ! m_wasm writes the frames, see sv_frame in rt/rtx64.asm
    wasm_frame = TEXT + 64 + 5 * 126
    wasm_divide = TEXT + 10                        ! see the start of rt/rtx64.asm
    c(1:rtlen) = rt(WIN_DATA+1:)
    c(rtlen+1:ntext) = code(1:ncode)
    d = achar(0)
    d(1:ndata) = dat(1:ndata)
    call code_addresses(list, TEXT)
    n = ncode                                      ! rt/vmath.asm and rt/mat.asm are behind the procedures
    if (assembler_at >= 0) n = lab(assembler_at)
    call wasm_module(c, TEXT, list, TEXT + rtlen, TEXT + rtlen + n, TEXT + rtlen + en_pos(1:nentry), TEXT + 5, 0, &
      TEXT + rtlen + lab(mainlab), rt(1:WIN_DATA), RT_DATA, d, data_first, &
      int(data_first, kind=selected_int_kind(18)) + roundup(ndata, 16) + nbss, stack_bytes + 65536, b, nb)
    if (wasm_traceback) call wasm_map(b, nb, TEXT + rtlen, data_first + table_at)
    call write_file(fname, b(1:nb))
  end subroutine write_wasm

  ! the custom section enfor.traceback for wasm/host.js, behind the module b: the addresses of the table and of the innermost
  ! frame (tbframe in rt/rtx64.asm), the code in Fortran (from, to); the functions (x64 address, frame size + 1 or 0, 1 in Fortran); then the places in the module where the
  ! table (make_table) has another event, with the x64 address there (+ 1 from the code in Fortran, 0 elsewhere), as
  ! differences: LEB128 and zigzag, as in make_map
  subroutine wasm_map(b, nb, first, table)
    character(len=1), allocatable, intent(inout) :: b(:)
    integer, intent(inout) :: nb
    integer, intent(in) :: first, table
    character(len=1), allocatable :: m(:), t(:)
    integer :: i, nm, o, key, last_key, v, last_v, last_w, lo, hi, mid, nf, k
    character(len=*), parameter :: title = 'enfor.traceback'
    allocate(m(65536))
    nm = 0
    nf = size(wfunc, dim=2) - 1
    do while (nf > 0)
      if (wfunc(1, nf) /= 0) exit
      nf = nf - 1
    end do
    call varint(table)
    call varint(FRAME_AT)
    call varint(first)
    call varint(first + ncode)
    call varint(nf)
    do i = 1, nf
      call varint(wfunc(1, i))
      call varint(wfunc(2, i))
      call varint(wfunc(3, i))
    end do
    last_key = -2
    last_v = 0
    last_w = 0
    do i = 1, nwpairs
      o = wpairs(2, i) - first
      if (o < 0 .or. o >= ncode) then
        key = -1
        v = 0
      else
        lo = 0                                       ! the last event at or before o
        hi = nev
        do while (lo < hi)
          mid = (lo + hi + 1) / 2
          if (ev(1, mid) <= o) then
            lo = mid
          else
            hi = mid - 1
          end if
        end do
        key = lo
        v = o + 1
      end if
      if (key == last_key) cycle
      call varint(wpairs(1, i) - last_w)
      call varint(merge(2 * (v - last_v), -2 * (v - last_v) - 1, v >= last_v))
      last_key = key
      last_v = v
      last_w = wpairs(1, i)
    end do
    k = 1 + len(title) + nm                          ! the section: 0, its size, the name, the contents
    allocate(t(nb + 12 + k))
    t(1:nb) = b(1:nb)
    t(nb + 1) = achar(0)
    nb = nb + 1
    call leb(t, nb, k)
    call leb(t, nb, len(title))
    do i = 1, len(title)
      t(nb + i) = title(i:i)
    end do
    nb = nb + len(title)
    t(nb + 1:nb + nm) = m(1:nm)
    nb = nb + nm
    call move_alloc(t, b)
  contains
    subroutine leb(d, n, value)
      character(len=1), intent(inout) :: d(:)
      integer, intent(inout) :: n
      integer, intent(in) :: value
      integer :: u
      u = value
      do
        n = n + 1
        if (u < 128) then
          d(n) = achar(u)
          exit
        end if
        d(n) = achar(iand(u, 127) + 128)
        u = ishft(u, -7)
      end do
    end subroutine leb

    subroutine varint(value)
      integer, intent(in) :: value
      integer :: u
      u = value
      do
        if (nm + 1 > size(m)) then
          allocate(t(2 * size(m)))
          t(1:nm) = m(1:nm)
          call move_alloc(t, m)
        end if
        nm = nm + 1
        if (u < 128) then
          m(nm) = achar(u)
          exit
        end if
        m(nm) = achar(iand(u, 127) + 128)
        u = ishft(u, -7)
      end do
    end subroutine varint
  end subroutine wasm_map

  ! RISC-V with 32 bits without an operating system: the program for WebAssembly, translated by m_riscv32, with rt/bare32.c.
  ! An ELF file for the computer `virt` of QEMU: address v of the program is at RAM + v; or for the ESP32-P4
  subroutine write_bare(fname, mainlab)
    character(len=*), intent(in) :: fname
    integer, intent(in) :: mainlab
    integer, parameter :: TEXT = 1610612736        ! 60000000h: the x64 code is only there for the translation
    integer, parameter :: PAGE = 4096, AREA = 4194304
    integer, parameter :: RAM = -huge(1) - 1, INFO = 128, BOOT = 104, AT_RT = 4096
    character(len=1), allocatable :: b(:), rt(:), c(:), d(:), pieces(:), rv(:)
    integer, allocatable :: list(:,:)
    integer :: ntext, data_first, i, n, at, code_first, first, finish, at_code, at_data, stack_low, stack_size
    integer :: base, rt_data, heap, physical, bss_first, outside, outside_first, program_at, far, inside, total
    integer(kind=selected_int_kind(18)) :: last
    ntext = rtlen + ncode
    base = WIN_BASE + image_shift
    rt_data = base + 4096
    data_first = base + 16384
    bss_first = data_first + roundup(ndata, 16)
    last = int(data_first, kind=kind(last)) + roundup(ndata, 16) + nbss + PAGE
    outside_first = merge(S31_OUTSIDE, P4_OUTSIDE, target_s31)
    outside = outside_first
    if (target_p4) then                            ! what is too large for the internal memory goes to the external one
      stack_low = merge(S31_STACK, P4_STACK, target_s31)
      stack_size = merge(S31_BASE - S31_STACK, P4_BASE - P4_STACK, target_s31)
      if (stack_bytes > stack_size .and. stack_bytes /= 1048576) then
        stack_low = outside_first + 262144            ! behind 256 KB that are forbidden
        stack_size = roundup(stack_bytes, PAGE)
        outside = stack_low + stack_size
      end if
      if (nbss > 65536) then
        bss_first = outside
        outside = outside + roundup(nbss, PAGE)
        last = data_first + roundup(ndata, 16) + PAGE
      end if
      n = 32 * 1048576
      if (outside - outside_first > n .or. nbss > n) &
        call fail('the static variables and the stack are too large for the ESP32-' // merge('S31', 'P4 ', target_s31))
    end if
    call apply_fixups(data_first, bss_first, TEXT + rtlen, strings_at())
    allocate(rt(WIN_DATA + rtlen), c(ntext), d(max(ndata, 1)), &
             pieces(roundup(merge(merge(s32_size, p32_size, target_s31), merge(l32_size, r32_size, target_lin32), target_p4), 4)))
    pieces = achar(0)
    if (target_s31) then
      call unhex(rtp_hex, rtp_size, rt, 0)
      call unhex(s32_hex, s32_size, pieces, 0)
      call move_runtime(rt, S31_BASE)
    else if (target_p4) then
      call unhex(rtp_hex, rtp_size, rt, 0)
      call unhex(p32_hex, p32_size, pieces, 0)
    else
      call unhex(rtq_hex, rtq_size, rt, 0)
      if (target_lin32) call unhex(l32_hex, l32_size, pieces, 0)
      if (.not. target_lin32) call unhex(r32_hex, r32_size, pieces, 0)
    end if
    soft = target_lin32
    call connect_entries(rt, WIN_DATA)
    call tell_runtime(rt, TEXT + rtlen, mainlab)
    c(1:rtlen) = rt(WIN_DATA+1:)
    c(rtlen+1:ntext) = code(1:ncode)
    d = achar(0)
    d(1:ndata) = dat(1:ndata)
    call code_addresses(list, TEXT)
    n = ncode                                      ! rt/vmath.asm and rt/mat.asm are behind the procedures
    if (assembler_at >= 0) n = lab(assembler_at)
    if (target_s31) then
      if (last > S31_END) call fail('the static variables are too large for the ESP32-S31')
    else if (target_p4 .and. last > P4_END) then
      call fail('the static variables are too large for the ESP32-P4')
    end if
    if (.not. target_p4 .and. last > 1700000000) call fail('the static variables are too large together; use allocatable')
    code_first = int(last) / PAGE * PAGE
    far = 0
    do                                             ! if it is too large: again, with the program itself outside
      block
        character(len=1), allocatable :: c1(:), rt1(:), d1(:)
        c1 = c
        rt1 = rt(1:WIN_DATA)
        d1 = d
        i = 0
        if (par_label /= 0) i = TEXT + rtlen + lab(par_label)
        call riscv32_module(c1, TEXT, list, TEXT + rtlen, TEXT + rtlen + n, TEXT + rtlen + en_pos(1:nentry), 0, &
                            TEXT + rtlen + lab(mainlab), TEXT + 5, rt1, d1, pieces, image_shift, &
                            code_first, own_range, far, i, first, finish, program_at, rv)
        inside = size(rv)
        if (far /= 0) inside = program_at - code_first
        if (far == 0 .and. target_p4 .and. .not. target_s31 .and. P4_END - code_first - inside < 32768) then
          far = outside
          cycle
        end if
        rt(1:WIN_DATA) = rt1
        d = d1
      end block
      exit
    end do
    if (far /= 0) outside = far + roundup(size(rv) - inside, PAGE)
    if (target_s31) then
      heap = roundup(code_first + inside, PAGE)
      if (code_first + inside > S31_END) then
        write(*, '(a,i0,a)') 'the program is ', roundup(code_first + inside - S31_END, 1024) / 1024, ' KB too large'
        call fail('the program is too large for the ESP32-S31')
      end if
      physical = 0
    else if (target_p4) then                       ! the stack is in front of the program or outside, the rest is free
      heap = roundup(code_first + inside, PAGE)
      if (P4_END - heap < 16384) then
        write(*, '(a,i0,a)') 'the program is ', roundup(16384 - (P4_END - heap), 1024) / 1024, ' KB too large'
        call fail('the program is too large for the ESP32-P4')
      end if
      physical = 0
    else                                           ! behind the code 4 MB that are missing, the stack, free memory
      stack_low = (code_first + size(rv) - 1) / AREA * AREA + 2 * AREA
      stack_size = (stack_bytes + 65536 - 1) / AREA * AREA + AREA
      heap = stack_low + stack_size
      physical = merge(0, RAM, target_lin32)
    end if
    call put4(rv, INFO, first)
    call put4(rv, INFO + 4, finish)
    call put4(rv, INFO + 8, stack_low)
    call put4(rv, INFO + 12, stack_size)
    call put4(rv, INFO + 16, heap)
    call put4(rv, INFO + 20, base + 2048)
    call put4(rv, INFO + 24, rt_data + WIN_DATA)
    call put4(rv, INFO + 28, data_first)
    call put4(rv, INFO + 32, data_first + size(d))
    call put4(rv, INFO + 36, code_first)
    if (target_p4 .and. bss_first >= outside_first .and. bss_first < outside_first + 67108864) then
      call put4(rv, INFO + 32, bss_first)
      call put4(rv, INFO + 36, outside)
    end if
    call put4(rv, INFO + 40, outside)
    call put4(rv, INFO + 44, bss_first + lib64_busy)
    call put4(rv, INFO + 48, merge(far, program_at, far /= 0))
    call put4(rv, INFO + 52, merge(far, program_at, far /= 0) + size(rv) - (program_at - code_first))
    if (far /= 0) then
      call put4(rv, INFO + 56, size(rv) - inside)
      total = 0
      do i = inside, size(rv) - 4, 4               ! they are added with 32 bits
        total = add32(total, get4(rv, i))
      end do
      call put4(rv, INFO + 60, total)
    end if
    at_data = AT_RT + roundup(WIN_DATA, PAGE)
    at_code = at_data + roundup(size(d), PAGE)
    allocate(b(at_code + size(rv)))
    b = achar(0)
    call unhex_str('7F454C46010101', b, 0)
    call put4(b, 16, 2 + 243 * 65536)              ! program, RISC-V
    call put4(b, 20, 1)
    call put4(b, 24, merge(code_first + BOOT, RAM, target_p4 .or. target_lin32))
    call put4(b, 28, 52)                           ! the following table
    call put4(b, 36, merge(0, 2, target_lin32))    ! real(4) in registers
    call put4(b, 40, 52 + 32 * 65536)
    call put4(b, 44, merge(3, 4, (target_p4 .and. far == 0) .or. target_lin32) + 40 * 65536)
    at = 52
    if (.not. (target_p4 .or. target_lin32)) call segment(2048, 0, 8, 8)
    call segment(AT_RT, rt_data, WIN_DATA, data_first - rt_data)
    call segment(at_data, data_first, size(d), merge(size(d), roundup(ndata, 16) + max(nbss, 16), target_p4))
    call segment(at_code, code_first, inside, inside)
    if (far /= 0) call segment(at_code + inside, far, size(rv) - inside, size(rv) - inside)   ! tools/p4run.py sends it later
    i = code_first + BOOT                          ! at the start of the memory: lui t0; jalr t0
    n = iand(i, 4095)
    if (n > 2047) n = n - 4096
    call put4(b, 2048, ior(ieor(i - n, RAM), 5 * 128 + 55))
    call put4(b, 2052, ior(ishft(iand(n, 4095), 20), 5 * 32768 + 103))
    b(AT_RT+1:AT_RT+WIN_DATA) = rt(1:WIN_DATA)
    b(at_data+1:at_data+size(d)) = d
    b(at_code+1:) = rv
    call write_file(fname, b)
  contains
    subroutine segment(place, address, bytes, room)
      integer, intent(in) :: place, address, bytes, room
      call put4(b, at, 1)
      call put4(b, at + 4, place)
      call put4(b, at + 8, address)
      call put4(b, at + 12, ieor(address, physical))
      call put4(b, at + 16, bytes)
      call put4(b, at + 20, room)
      call put4(b, at + 24, 7)
      call put4(b, at + 28, 4)
      at = at + 32
    end subroutine segment
  end subroutine write_bare

  ! rtp was made for the ESP32-P4: the addresses in it for another place, see rt/rtx64.asm
  subroutine move_runtime(rt, base)
    character(len=1), intent(inout) :: rt(:)
    integer, intent(in) :: base
    integer, parameter :: PAGE = 4096
    integer :: i, v
    i = 0
    do while (i <= size(rt) - 4)
      v = get4(rt, i)
      if (v >= P4_BASE + PAGE .and. v < P4_BASE + 4 * PAGE) then
        call put4(rt, i, v - P4_BASE + base)
        i = i + 3
      end if
      i = i + 1
    end do
  end subroutine move_runtime

  ! A program that a task of samples/apps.f90 loads from a file. It is made twice for places that are 16 MB apart: where the
  ! results differ is the last byte of an address, and there is no other dependence on the place. The file: 16 words
  ! (mark, mark, memory that it needs, places of the start, of the procedure after an error and of struct info in
  ! rt/bare32.c, place and length of the data and of the code, number of addresses), data, code, places of the addresses.
  subroutine write_app(fname, mainlab)
    character(len=*), intent(in) :: fname
    integer, intent(in) :: mainlab
    integer, parameter :: TEXT = 1610612736, PAGE = 4096, ROOM = 2097152
    integer, parameter :: PLACE = 1509949440, APART = 16777216, HEAD = 64            ! 5A000000h
    character(len=1), allocatable :: b(:), rt(:), c(:), d(:), pieces(:), rv(:), one(:), code_was(:), dat_was(:), &
      rt_file(:)
    integer, allocatable :: list(:,:), places(:)
    integer :: pass, base, data_first, bss_first, code_first, first, finish, program_at, n, i, v, last, length, np
    if (nbss > ROOM / 2 .or. ndata > ROOM / 2) call fail('the static variables are too large for a program of the shell (1 MB)')
    code_was = code(1:ncode)
    dat_was = dat(1:ndata)
    length = 0
    do pass = 0, 1
      code(1:ncode) = code_was
      dat(1:ndata) = dat_was
      base = PLACE + pass * APART
      image_shift = base - WIN_BASE
      data_first = base + 16384
      bss_first = data_first + roundup(ndata, 16)
      code_first = roundup(bss_first + roundup(nbss, 16), PAGE)
      call apply_fixups(data_first, bss_first, TEXT + rtlen, strings_at())
      if (allocated(rt)) deallocate(rt, c, d, pieces)
      allocate(rt(WIN_DATA + rtlen), c(rtlen + ncode), d(roundup(max(ndata, 1), 16)), pieces(roundup(p32_size, 4)))
      pieces = achar(0)
      call unhex(rtp_hex, rtp_size, rt, 0)
      call unhex(p32_hex, p32_size, pieces, 0)
      call move_runtime(rt, base)
      call connect_entries(rt, WIN_DATA)
      call tell_runtime(rt, TEXT + rtlen, mainlab)
      c(1:rtlen) = rt(WIN_DATA+1:)
      c(rtlen+1:) = code(1:ncode)
      d = achar(0)
      d(1:ndata) = dat(1:ndata)
      call code_addresses(list, TEXT)
      n = ncode
      if (assembler_at >= 0) n = lab(assembler_at)
      i = 0
      if (par_label /= 0) i = TEXT + rtlen + lab(par_label)
      call riscv32_module(c, TEXT, list, TEXT + rtlen, TEXT + rtlen + n, TEXT + rtlen + en_pos(1:nentry), 0, &
                          TEXT + rtlen + lab(mainlab), TEXT + 5, rt(1:WIN_DATA), d, pieces, image_shift, &
                          code_first, own_range, 0, i, first, finish, program_at, rv)
      last = roundup(code_first + size(rv), PAGE)
      if (last - base > ROOM - 262144) call fail('the program is too large for the shell (2 MB)')
      call put4(rv, 128, first)
      call put4(rv, 132, finish)
      call put4(rv, 144, last)                       ! stack_low is 0
      call put4(rv, 148, base + 2048)
      call put4(rv, 152, base + PAGE + WIN_DATA)
      call put4(rv, 156, data_first)
      call put4(rv, 160, bss_first)
      call put4(rv, 164, code_first)
      call put4(rv, 172, bss_first + lib64_busy)
      call put4(rv, 176, program_at)
      call put4(rv, 180, code_first + size(rv))
      n = 4 * PAGE - PAGE + size(d)                  ! from the runtime data to the end of the data
      if (pass == 0) then
        length = n + size(rv)
        allocate(b(HEAD + length), one(length))
      else if (length /= n + size(rv)) then
        error stop 'internal error: the length depends on the place'
      end if
      one = achar(0)
      one(1:WIN_DATA) = rt(1:WIN_DATA)
      one(3*PAGE+1:n) = d
      one(n+1:) = rv
      if (pass == 0) b(HEAD+1:) = one
    end do
    allocate(places(count(b(HEAD+1:) /= one)))
    np = 0
    do i = 1, length
      if (b(HEAD+i) == one(i)) cycle
      if (iachar(one(i)) /= iachar(b(HEAD+i)) + 1 .or. i < 4) error stop 'internal error: not an address'
      np = np + 1
      places(np) = i - 4
      if (i > n) places(np) = code_first - base + i - 4 - n
      if (i <= n) places(np) = PAGE + i - 4
    end do
    b(1:HEAD) = achar(0)
    call put_text(b, 0, 'DF90APP2')
    call put4(b, 8, last - base)
    call put4(b, 12, code_first - base + 108)
    call put4(b, 16, code_first - base + 112)
    call put4(b, 20, code_first - base + 128)
    call put4(b, 24, PAGE)
    call put4(b, 28, n)
    call put4(b, 32, code_first - base)
    call put4(b, 36, size(rv))
    call put4(b, 40, np)
    allocate(rt_file(size(b) + 4 * np))
    rt_file(1:size(b)) = b
    do i = 1, np
      call put4(rt_file, size(b) + 4 * (i - 1), places(i))
    end do
    call write_file(fname, rt_file)
  end subroutine write_app

  ! places with addresses of procedures, for wasm_module and arm_module
  subroutine code_addresses(list, first)
    integer, allocatable, intent(out) :: list(:,:)
    integer, intent(in) :: first               ! address of the runtime code
    integer :: i, n
    n = count(fix(2, 1:nfix) == FIX_CODE .or. fix(2, 1:nfix) == FIX_VTAB)
    allocate(list(2, n))
    n = 0
    do i = 1, nfix
      if (fix(2, i) /= FIX_CODE .and. fix(2, i) /= FIX_VTAB) cycle
      n = n + 1
      list(1, n) = rtlen + fix(1, i)
      if (fix(2, i) == FIX_VTAB) list(1, n) = -fix(1, i) - 1
      list(2, n) = first + rtlen + lab(fix(3, i))
    end do
  end subroutine code_addresses

  ! AArch64: the program for Linux, translated by m_arm64. The data are at the same addresses, the code is behind them;
  ! there are systems with pages of 4, 16 and 64 KB
  subroutine write_arm(fname, mainlab)
    character(len=*), intent(in) :: fname
    integer, intent(in) :: mainlab
    integer, parameter :: PAGE = 65536, AT_RT = 4096, AT_DATA = 8192         ! places in the file
    integer, parameter :: TEXT = WIN_BASE + 16384
    integer, parameter :: LOAD = 1, DYNAMIC = 2, INTERP = 3, PHDR = 6, STACK = 1685382481, R = 4, W = 2, X = 1
    integer, parameter :: PLACES(4) = [0, 40, 52, 56]                        ! see tell_runtime
    integer, parameter :: i8 = selected_int_kind(18)
    character(len=1), allocatable :: b(:), rt(:), c(:), d(:), arm(:), pieces(:)
    integer, allocatable :: list(:,:)
    integer :: ntext, data_first, i, n, at, parts, at_code, code_first, first, addresses(4)
    integer(i8) :: last
    ntext = rtlen + ncode
    data_first = roundup(TEXT + ntext, PAGE) + AT_DATA
    call apply_fixups(data_first, data_first + roundup(ndata, 16), TEXT + rtlen, strings_at())
    allocate(rt(WIN_DATA + rtlen), c(ntext), d(max(ndata, 16)), pieces(merge(r64_size, a64_size, target_riscv)))
    if (target_riscv) then
      call unhex(rvl_hex, rvl_size, rt, 0)
      call unhex(r64_hex, r64_size, pieces, 0)
    else
      call unhex(arm_hex, arm_size, rt, 0)
      call unhex(a64_hex, a64_size, pieces, 0)
    end if
    call connect_entries(rt, WIN_DATA)
    call tell_runtime(rt, TEXT + rtlen, mainlab)
    call tell_table(rt, 0, data_first, data_first + roundup(ndata, 16))
    if (dy%nsym > 0) then
      call complete_shared(data_first)
      call put4(rt, 32, data_first + dy%words + 8 * dy%nsym - 8)             ! exit of the C library
    end if
    c(1:rtlen) = rt(WIN_DATA+1:)
    c(rtlen+1:ntext) = code(1:ncode)
    d = achar(0)
    d(1:ndata) = dat(1:ndata)
    call code_addresses(list, TEXT)
    addresses = [TEXT + rtlen + lab(mainlab), 0, 0, 0]
    if (big_labels(1) /= 0) addresses(2:4) = TEXT + rtlen + lab([big_labels(3), big_labels(1), big_labels(2)])
    n = ncode                                  ! rt/vmath.asm and rt/mat.asm are behind the procedures
    if (assembler_at >= 0) n = lab(assembler_at)
    i = 0
    if (par_label /= 0) i = TEXT + rtlen + lab(par_label)
    at_code = roundup(AT_DATA + size(d), 16)
    last = int(data_first, kind=i8) + roundup(ndata, 16) + nbss
    last = (last + PAGE - 1) / PAGE * PAGE + mod(at_code, PAGE)
    if (last > 2000000000_i8) call fail('the static variables are too large together; use allocatable')
    code_first = int(last)
    if (target_riscv) then
      rv_traceback = table_at >= 0
      nrv_pairs = 0
      call riscv_module(c, TEXT, list, TEXT + rtlen, TEXT + rtlen + n, TEXT + rtlen + en_pos(1:nentry), PLACES, addresses, &
                        rt(1:WIN_DATA), d, data_first + dy%words, data_first + dy%words + 8 * dy%nsym, pieces, i, &
                        code_first, first, arm)
      if (rv_traceback) call make_map(arm, d, code_first, TEXT + rtlen, 2, rv_pairs, nrv_pairs)
    else
      arm_traceback = table_at >= 0
      ntb_pairs = 0
      call arm_module(c, TEXT, list, TEXT + rtlen, TEXT + rtlen + n, TEXT + rtlen + en_pos(1:nentry), PLACES, addresses, &
                      rt(1:WIN_DATA), d, data_first + dy%words, data_first + dy%words + 8 * dy%nsym, pieces, i, &
                      code_first, first, arm)
      if (arm_traceback) call make_map(arm, d, code_first, TEXT + rtlen, 1, tb_pairs, ntb_pairs)
    end if
    allocate(b(at_code + size(arm)))
    b = achar(0)
    call unhex_str('7F454C46020101', b, 0)
    call put4(b, 16, 2 + merge(243, 183, target_riscv) * 65536)            ! program, RISC-V or AArch64
    if (target_riscv) call put4(b, 48, 4)            ! real numbers in registers
    call put4(b, 20, 1)
    call put4(b, 24, first)
    call put4(b, 32, 64)                             ! the following table
    call put4(b, 52, 64 + 56 * 65536)
    parts = merge(7, 4, dy%nsym > 0)
    call put4(b, 56, parts + 64 * 65536)
    at = 64
    if (dy%nsym > 0) then                            ! needed at first
      call segment(PHDR, R, 64, WIN_BASE + 64, 56 * parts, 56 * parts)
      call segment(INTERP, R, AT_DATA + dy%interp, data_first + dy%interp, merge(33, 27, target_riscv), &
                   merge(33, 27, target_riscv))
    end if
    call segment(LOAD, R + W, 0, WIN_BASE, AT_RT + WIN_DATA, TEXT - WIN_BASE)         ! with this table
    call segment(LOAD, R + W, AT_DATA, data_first, size(d), max(16, roundup(ndata, 16) + nbss))
    call segment(LOAD, R + X, at_code, code_first, size(arm), size(arm))
    if (dy%nsym > 0) call segment(DYNAMIC, R + W, AT_DATA + dy%table, data_first + dy%table, dy%table_size, dy%table_size)
    call segment(STACK, R + W, 0, 0, 0, 0)
    b(AT_RT+1:AT_RT+WIN_DATA) = rt(1:WIN_DATA)
    b(AT_DATA+1:AT_DATA+size(d)) = d
    do i = 1, size(arm)
      b(at_code+i) = arm(i)
    end do
    call write_file(fname, b)
  contains
    subroutine segment(kind, flags, place, address, bytes, room)
      integer, intent(in) :: kind, flags, place, address, bytes, room
      call put4(b, at, kind)
      call put4(b, at + 4, flags)
      call put4(b, at + 8, place)
      call put4(b, at + 16, address)
      call put4(b, at + 24, address)
      call put4(b, at + 32, bytes)
      call put4(b, at + 40, room)
      call put4(b, at + 48, merge(PAGE, 8, kind == LOAD))
      at = at + 56
    end subroutine segment
  end subroutine write_arm

  ! macOS program (Mach-O, Apple silicon): the same AArch64 code as write_arm, but placed above 4 GB, position
  ! independent and ad-hoc signed. The writable data (runtime data at 0x401000 and the program's data) lies in
  ! __DATA segments at the low addresses; the header, load commands and all the code are in __TEXT above them, so
  ! the LC_MAIN entry offset (which dyld adds to the __TEXT address) is right. See m_macho.
  subroutine write_mac(fname, mainlab)
    use m_macho, only: make_macho, mseg_t
    character(len=*), intent(in) :: fname
    integer, intent(in) :: mainlab
    integer, parameter :: PAGE = 16384, HDR = 16384            ! 16 KB pages; one page reserved for the header
    integer, parameter :: TEXT = WIN_BASE + 16384              ! x64 notional base of the code (= blob .text vstart)
    integer, parameter :: PLACES(4) = [0, 40, 52, 56]          ! see tell_runtime
    integer, parameter :: i8 = selected_int_kind(18)
    integer(i8), parameter :: G = ishft(1_i8, 32), SHIFT = G - WIN_BASE
    character(len=1), allocatable :: rt(:), c(:), d(:), arm(:), pieces(:), image(:), file(:)
    integer, allocatable :: list(:,:)
    type(mseg_t) :: segs(2)
    integer :: ntext, data_first, data_end, text32, code_first, first, n, i, addresses(4)
    integer :: tfsize, ft, fp, pfsize, le, entry, s, nreb
    integer, allocatable :: reb(:), offsets(:)
    character(len=128), allocatable :: names(:)
    character(len=256), allocatable :: libs(:)
    character(len=256) :: ident
    if (int(ndata, kind=i8) + nbss > 1900000000_i8) then
      write(*,'(a)') 'enfor: the static variables are too large together; use allocatable'
      stop 1, quiet=.true.
    end if
    ntext = rtlen + ncode
    data_first = roundup(TEXT + ntext, PAGE)                   ! program data, 16 KB aligned, behind the code
    data_end = data_first + roundup(ndata, 16) + nbss
    text32 = roundup(max(data_end, data_first + 16), PAGE)     ! __TEXT base (the code follows a reserved header page)
    code_first = text32 + HDR
    arm_mac = .true.
    mac_at = roundup(a64_size, 16) / 4                         ! rt/mac64.s stands behind rt/arm64.s
    mac_table = WIN_BASE                                       ! 64 words at the start of __DATA
    ! --- tell the decoder which immediates are static addresses (to make them position independent). In the program's
    !     own code, an immediate at a fixup of an absolute address (data, bss, string pointer, code) is one; in the
    !     runtime blob (before rtlen) an immediate in the runtime-data page [WIN_BASE, TEXT) is one.
    if (allocated(addr_mark)) deallocate(addr_mark)
    allocate(addr_mark(0:ntext - 1))
    addr_mark = .false.
    do i = 1, nfix
      if (fix(2, i) == SEG_DATA .or. fix(2, i) == SEG_BSS .or. fix(2, i) == SEG_STRINGS .or. fix(2, i) == FIX_CODE) then
        if (rtlen + fix(1, i) <= ntext - 1) addr_mark(rtlen + fix(1, i)) = .true.
      end if
    end do
    addr_split = rtlen
    addr_lo = WIN_BASE
    addr_hi = TEXT
    addr_mac = .true.
    call apply_fixups(data_first, data_first + roundup(ndata, 16), TEXT + rtlen, strings_at())
    allocate(rt(WIN_DATA + rtlen), c(ntext), d(max(ndata, 16)), pieces(4 * mac_at + mac_size))
    call unhex(arm_hex, arm_size, rt, 0)
    pieces = achar(0)
    call unhex(a64_hex, a64_size, pieces, 0)
    call unhex(mac_hex, mac_size, pieces, 4 * mac_at)
    call connect_entries(rt, WIN_DATA)
    call tell_runtime(rt, TEXT + rtlen, mainlab)
    call tell_table(rt, 0, data_first, data_first + roundup(ndata, 16))
    c(1:rtlen) = rt(WIN_DATA+1:)
    c(rtlen+1:ntext) = code(1:ncode)
    d = achar(0)
    d(1:ndata) = dat(1:ndata)
    call code_addresses(list, TEXT)
    addresses = [TEXT + rtlen + lab(mainlab), 0, 0, 0]
    if (big_labels(1) /= 0) addresses(2:4) = TEXT + rtlen + lab([big_labels(3), big_labels(1), big_labels(2)])
    n = ncode
    if (assembler_at >= 0) n = lab(assembler_at)
    i = 0
    if (par_label /= 0) i = TEXT + rtlen + lab(par_label)
    arm_traceback = table_at >= 0
    ntb_pairs = 0
    call arm_module(c, TEXT, list, TEXT + rtlen, TEXT + rtlen + n, TEXT + rtlen + en_pos(1:nentry), PLACES, addresses, &
                    rt(1:WIN_DATA), d, data_first + dy%words, data_first + dy%words + 8 * dy%nsym, pieces, i, &
                    code_first, first, arm)
    if (arm_traceback) call make_map(arm, d, code_first, TEXT + rtlen, 1, tb_pairs, ntb_pairs)   ! addresses before the shift
    ! --- one __DATA segment [WIN_BASE, text32) holds the runtime data and the program's data (the gap for the
    !     notional x64 code is zero); __TEXT [text32, ...) holds the header and the code. dyld wants no gaps between
    !     segments, so they are made contiguous in the address space.
    tfsize = HDR + size(arm)                                   ! __TEXT: a header page then the code
    ft = roundup(tfsize, PAGE)                                 ! file offset of __DATA
    fp = data_first - WIN_BASE                                 ! offset of the program data within __DATA
    pfsize = fp + ndata                                        ! file bytes of __DATA (runtime data, gap, program data)
    le = roundup(ft + pfsize, PAGE)
    ! --- PIE: store each 8-byte data pointer as its preferred address (value + SHIFT) and record its __DATA offset,
    !     so dyld's rebase adds the actual load slide: the FIX_RVA fixups of the program and, for the runtime library, the
    !     address of the word with the address of exit
    allocate(reb(nfix + 1))
    nreb = 0
    if (dy%nsym > 0) call place(rt, 32, data_first + dy%words + 8 * dy%nsym - 8, int(z'1000') + 32)
    do i = 1, nfix
      ! FIX_RVA are addresses of data in the data. FIX_VTAB (procedures in the tables of the types) stay as they are:
      ! 4 bytes, the address before the shift; see code_address in m_arm64
      if (fix(2, i) == FIX_RVA) call place(d, fix(1, i), get4(d, fix(1, i)), fp + fix(1, i))
    end do
    allocate(image(le))
    image = achar(0)
    image(HDR+1 : HDR+size(arm)) = arm                         ! the code, after the reserved header page
    image(ft + int(z'1000') + 1 : ft + int(z'1000') + WIN_DATA) = rt(1:WIN_DATA)     ! runtime data at offset 0x1000
    if (ndata > 0) image(ft + fp + 1 : ft + fp + ndata) = d(1:ndata)
    entry = HDR + (first - code_first)                         ! file offset of the entry within __TEXT
    segs(1) = mseg_t('__DATA', G, text32 - WIN_BASE, ft, pfsize, 3)
    segs(2) = mseg_t('__TEXT', int(text32, kind=i8) + SHIFT, roundup(tfsize, PAGE), 0, tfsize, 5)
    s = max(index(fname, '/', back=.true.), index(fname, achar(92), back=.true.))
    ident = fname(s+1:)
    ! --- the functions of libSystem for rt/mac64.c, in the order of its table, and those of the program
    names = [character(len=128) :: 'mmap', 'munmap', 'mprotect', 'write', 'read', 'open', 'close', 'lseek', 'stat', 'fstat', &
             'ftruncate', 'unlink', 'clock_gettime', 'isatty', '_exit', '__error', 'fchmod', 'umask', 'sched_yield', &
             'sigaction', 'pthread_create', 'sysconf', '?os_sync_wait_on_address', '?os_sync_wake_by_address_any', &
             '?os_sync_wake_by_address_all', '_NSGetEnviron']
    n = size(names)
    offsets = [(8 * i, i = 0, n - 1)]
    if (dy%nsym > 0) then
      names = [character(len=128) :: names, mac_names]
      offsets = [offsets, (fp + dy%words + 8 * i, i = 0, dy%nsym - 1)]
    end if
    libs = [character(len=256) ::]
    do i = 1, 40
      if (mac_library(i) == ' ') exit
      libs = [character(len=256) :: libs, mac_library(i)]
    end do
    file = make_macho(image, G, segs, entry, 0, roundup(tfsize, PAGE), names, offsets, n, libs, 1, reb(1:nreb), trim(ident))
    call write_file(fname, file)
  contains
    subroutine place(b, pos, address, offset)                  ! an address before the shift, to b
      character(len=1), intent(inout) :: b(:)
      integer, intent(in) :: pos, address, offset
      integer(i8) :: v
      integer :: j
      v = int(address, kind=i8) + SHIFT
      do j = 0, 7
        b(pos + 1 + j) = achar(int(iand(ishft(v, -8 * j), 255_i8)))
      end do
      nreb = nreb + 1
      reb(nreb) = offset
    end subroutine place
  end subroutine write_mac

  subroutine section(b, pos, name, vsize, rva, rawsize, rawpos, flags)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: pos, vsize, rva, rawsize, rawpos, flags
    character(len=*), intent(in) :: name
    call put_text(b, pos, name)
    call put4(b, pos + 8, vsize)
    call put4(b, pos + 12, rva)
    call put4(b, pos + 16, rawsize)
    if (rawsize > 0) call put4(b, pos + 20, rawpos)
    call put4(b, pos + 36, flags)
  end subroutine section

  subroutine unhex_str(h, b, off)
    character(len=*), intent(in) :: h
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: off
    character(len=100) :: line(1)
    line(1) = h
    call unhex(line, len(h) / 2, b, off)
  end subroutine unhex_str

  ! DOS program: MZ header, 16-bit DPMI stub, flat 32-bit image
  subroutine write_dos(fname, mainlab)
    character(len=*), intent(in) :: fname
    integer, intent(in) :: mainlab
    integer, parameter :: HDR = 32, LOWMEM = 8192    ! stub + buffers + 16-bit stack
    character(len=1), allocatable :: b(:)
    integer :: dbase, bbase, img, head, v
    dbase = roundup(rtlen + ncode, 16)
    img = dbase + ndata
    bbase = roundup(img, 16)
    call apply_fixups(dbase, bbase, rtlen, STRINGS_DOS)
    head = HDR + stub_size
    allocate(b(head + img))
    b = achar(0)
    ! --- MZ header
    b(1) = 'M'
    b(2) = 'Z'
    call put4(b, 2, mod(head, 512) + 65536 * ((head + 511) / 512))
    call put4(b, 6, HDR / 16 * 65536)                               ! 0 relocations, header size
    v = (LOWMEM - stub_size + 15) / 16
    call put4(b, 10, v + 65536 * v)                                 ! min = max extra memory
    call put4(b, 14, 65536 * (LOWMEM - 2))                          ! SS=0, SP
    call put4(b, 24, 28)                                            ! relocation table offset
    call unhex(stub_hex, stub_size, b, HDR)
    call put4(b, HDR + 4, head)
    call put4(b, HDR + 8, img)
    v = (bbase + nbss + stack_bytes + 4095) / 4096 * 4096
    call put4(b, HDR + 12, v)
    ! --- 32-bit image
    call unhex(rt_hex, rt_size, b, head)
    call connect_entries(b, head)
    call put4(b, head + 8, rt_size + lab(mainlab))
    call put4(b, head + 12, img)
    call put4(b, head + 16, bbase + nbss)
    if (table_at >= 0) then                          ! the table for the traceback, see tell_table
      call put4(b, head + 44, dbase + table_at)
      call put4(dat, table_at, rt_size)
    end if
    b(head+rt_size+1:head+rt_size+ncode) = code(1:ncode)
    b(head+dbase+1:head+dbase+ndata) = dat(1:ndata)
    call write_file(fname, b)
  end subroutine write_dos
end module m_emit
