! enfor - a compiler for a modern Fortran subset, producing 64-bit or (with -32) 32-bit Windows
! console programs or, with -dos, 32-bit DOS (DPMI) programs
program enfor
  use, intrinsic :: iso_fortran_env, only: compiler_options
  use m_lex, only: scan_file, scan_end, scan_library, for_dos, for_linux, for_app, for_one, for_wasm, for_x64, for_gpu, &
    for_parallel, for_images, &
    for_mac, &
    source_lines
  use m_dll, only: for_arm, for_riscv, add_dll
  use m_emit, only: emit_init, write_exe, stack_bytes, target_dos, target_linux, target_wasm, target_arm, target_riscv, &
    target_bare, target_p4, target_s31, target_lin32, target_app, target_mac, &
    library, write_library, traceback, &
    use_x64, ncode, ndata, nbss, file_bytes
  use m_wasm, only: with_names, tracing
  use m_expr, only: folding, option_text, check_sizes
  use m_const, only: constant_value
  use m_gen, only: opt_check
  use m_stmt, only: compile, opt_registers, opt_parallel, opt_images, par_emit
  use m_vec, only: vectorize
  use m_gpu, only: opt_gpu, gpu_always
  use m_x86, only: avx2, vector_bytes, tidy, fast, flush, fma
  implicit none
  character(len=256) :: arg, src, out, files(100)
  integer :: nsrc, i, k, mainlab, kb, ios
  integer(8) :: start, finish, rate
  logical :: verbose, bits32, notraceback
  call system_clock(start, rate)
  folding => constant_value
  nsrc = 0
  out = ' '
  verbose = .false.
  bits32 = .false.
  notraceback = .false.
  target_wasm = index(' ' // compiler_options() // ' ', ' -wasm ') > 0     ! the compiler itself runs there
  target_s31 = index(' ' // compiler_options() // ' ', ' -esp32s31 ') > 0
  target_p4 = target_s31 .or. index(' ' // compiler_options() // ' ', ' -esp32p4 ') > 0
  target_lin32 = index(' ' // compiler_options() // ' ', ' -rv32linux ') > 0
  target_bare = target_p4 .or. target_lin32 .or. index(' ' // compiler_options() // ' ', ' -riscv32 ') > 0
  if (target_bare) target_wasm = .true.
  target_riscv = index(' ' // compiler_options() // ' ', ' -riscv64 ') > 0
  target_mac = index(' ' // compiler_options() // ' ', ' -mac ') > 0
  target_arm = target_riscv .or. target_mac .or. index(' ' // compiler_options() // ' ', ' -arm64 ') > 0
  target_linux = target_wasm .or. target_arm .or. index(' ' // compiler_options() // ' ', ' -linux ') > 0
  i = 1
  do while (i <= command_argument_count())
    call get_command_argument(i, arg)
    if (any(arg == [character(len=10) :: '-dos', '-linux', '-wasm', '-arm64', '-riscv32', '-riscv64', '-esp32p4', '-esp32s31', &
                                      '-64', '-win', '-32', '-mac', '-rv32linux'])) then
      target_riscv = .false.
      target_bare = .false.
      target_p4 = .false.
      target_s31 = .false.
      target_lin32 = .false.
      target_mac = .false.
    end if
    select case (arg)
    case ('-o')
      i = i + 1
      call get_command_argument(i, out)
      if (out == ' ') call usage()
    case ('-dos')
      target_linux = .false.
      target_wasm = .false.
      target_arm = .false.
      target_dos = .true.
    case ('-linux')
      target_linux = .true.
      target_wasm = .false.
      target_arm = .false.
      target_dos = .false.
      bits32 = .false.
    case ('-wasm')
      target_linux = .true.
      target_wasm = .true.
      target_arm = .false.
      target_dos = .false.
      bits32 = .false.
    case ('-riscv32', '-esp32p4', '-esp32s31', '-rv32linux', '-app')
      ! without an operating system: QEMU, a microcontroller, a program for its shell
      target_lin32 = arg == '-rv32linux'         ! with an operating system: Linux
      target_p4 = arg /= '-riscv32' .and. .not. target_lin32
      target_s31 = arg == '-esp32s31'
      target_app = arg == '-app'
      target_linux = .true.
      target_wasm = .true.
      target_bare = .true.
      target_arm = .false.
      target_dos = .false.
      bits32 = .false.
    case ('-arm64')
      target_linux = .true.
      target_wasm = .false.
      target_arm = .true.
      target_dos = .false.
      bits32 = .false.
    case ('-mac')                          ! macOS on Apple silicon: AArch64 code in a signed Mach-O
      target_linux = .true.
      target_wasm = .false.
      target_arm = .true.
      target_mac = .true.
      target_dos = .false.
      bits32 = .false.
    case ('-riscv64')
      target_linux = .true.
      target_wasm = .false.
      target_arm = .true.
      target_riscv = .true.
      target_dos = .false.
      bits32 = .false.
    case ('-trace')
      tracing = .true.
    case ('-names')
      with_names = .true.
    case ('-64', '-win')
      target_wasm = .false.
      target_arm = .false.
      target_linux = .false.
      target_dos = .false.
      bits32 = .false.
    case ('-32')
      target_wasm = .false.
      target_arm = .false.
      target_linux = .false.
      target_dos = .false.
      bits32 = .true.
    case ('-O0')                           ! no variables in registers
      opt_registers = .false.
      vectorize = .false.
      tidy = .false.
    case ('-fast')                         ! results may differ in the last digits
      fast = .true.
    case ('-avx2')                         ! only for processors that have it
      avx2 = .true.
      vector_bytes = 32
    case ('-gpu')                          ! do concurrent also for the GPU
      opt_gpu = .true.
    case ('-gpu-always')                   ! even if it is not worth it
      opt_gpu = .true.
      gpu_always = .true.
    case ('-parallel')                     ! do concurrent on several processors
      opt_parallel = .true.
    case ('-check')
      opt_check = .true.
      check_sizes = .true.
    case ('-notraceback')                  ! no table of the lines for the messages of run time errors
      traceback = .false.
      notraceback = .true.
    case ('-library')                      ! translates lib/*.f90 to the module m_lib
      library = .true.
    case ('-v')
      verbose = .true.
    case ('-stack')
      i = i + 1
      call get_command_argument(i, arg)
      read(arg, *, iostat=ios) kb
      if (ios /= 0) call usage()
      if (kb < 16 .or. kb > 1000000) call usage()
      stack_bytes = kb * 1024
    case ('-images')                       ! coarrays: how many, if the environment variable ENFOR_IMAGES is not set
      i = i + 1
      call get_command_argument(i, arg)
      read(arg, *, iostat=ios) opt_images
      if (ios /= 0) call usage()
      if (opt_images < 1 .or. opt_images > 64) call usage()
    case default
      if (arg(1:1) == '@') then
        call read_list(arg(2:))
      else
        call add_file(arg)
      end if
    end select
    i = i + 1
  end do
  if (nsrc == 0) call usage()
  if (avx2 .and. (target_dos .or. bits32)) then
    write(*,'(a)') 'enfor: -avx2 is only possible for 64-bit programs'
    stop 2, quiet=.true.
  end if
  if (fast .and. (target_dos .or. bits32)) then
    write(*,'(a)') 'enfor: -fast is only possible for 64-bit programs'
    stop 2, quiet=.true.
  end if
  if (opt_gpu .and. (target_dos .or. bits32)) then
    write(*,'(a)') 'enfor: -gpu is only possible for 64-bit programs'
    stop 2, quiet=.true.
  end if
  if (opt_parallel .and. (target_dos .or. bits32)) then
    write(*,'(a)') 'enfor: -parallel is only possible for 64-bit programs'
    stop 2, quiet=.true.
  end if
  if (opt_parallel .and. target_bare .and. .not. (target_app .or. target_s31)) then
    write(*,'(a)') 'enfor: with 32 bits or without an operating system -parallel is only possible with -app and -esp32s31'
    stop 2, quiet=.true.
  end if
  if (target_bare .and. (avx2 .or. opt_gpu)) then
    write(*,'(a)') 'enfor: -avx2 and -gpu are not possible with -riscv32, -rv32linux, -esp32p4, -esp32s31, -app'
    stop 2, quiet=.true.
  end if
  if (target_wasm .and. .not. target_bare .and. (avx2 .or. opt_parallel)) then
    write(*,'(a)') 'enfor: -avx2 and -parallel are not possible with -wasm'
    stop 2, quiet=.true.
  end if
  if (target_mac .and. avx2) then
    write(*,'(a)') 'enfor: -avx2 is not possible with -mac'
    stop 2, quiet=.true.
  end if
  if (target_arm .and. avx2) then
    write(*,'(2a)') 'enfor: -avx2 is not possible with ', trim(merge('-riscv64', '-arm64  ', target_riscv))
    stop 2, quiet=.true.
  end if
  if (target_wasm .and. .not. target_bare .and. stack_bytes > 4000 * 1024) then
    write(*,'(a)') 'enfor: with -wasm the stack can have 4000 KB'
    stop 2, quiet=.true.
  end if
  if (target_linux) option_text = '-linux'                 ! the value of compiler_options
  if (target_wasm) option_text = '-wasm'
  if (target_bare) option_text = '-riscv32'
  if (target_p4) option_text = '-esp32p4'
  if (target_s31) option_text = '-esp32s31'
  if (target_lin32) option_text = '-rv32linux'
  if (target_arm) option_text = '-arm64'
  if (target_riscv) option_text = '-riscv64'
  if (target_mac) option_text = '-mac'
  if (target_dos) option_text = '-dos'
  if (bits32) option_text = '-32'
  if (opt_check) option_text = trim(option_text) // ' -check'
  if (.not. opt_registers) option_text = trim(option_text) // ' -O0'
  if (avx2) option_text = trim(option_text) // ' -avx2'
  if (fast) option_text = trim(option_text) // ' -fast'
  if (opt_gpu) option_text = trim(option_text) // ' -gpu'
  if (opt_parallel) option_text = trim(option_text) // ' -parallel'
  if (notraceback) option_text = trim(option_text) // ' -notraceback'
  option_text = adjustl(option_text)
  for_gpu = opt_gpu .and. .not. opt_check
  for_parallel = opt_parallel .and. .not. opt_check
  if (target_wasm .and. fast .and. .not. opt_check) traceback = .false.   ! -wasm -fast: speed first, as -notraceback
  if (target_riscv .or. target_bare) vectorize = .false.   ! no registers for vectors
  flush = fast .and. .not. target_wasm     ! there is no such mode in WebAssembly, and RISC-V ignores it
  fma = fast .and. avx2 .and. vectorize
  fast = fast .and. vectorize
  if (.not. (target_dos .or. bits32)) call use_x64()
  if (target_bare .or. library) traceback = .false.        ! not yet for ESP32-P4 (and -riscv32)
  src = files(nsrc)                        ! the EXE is named after the last file
  if (out == ' ') then
    k = index(src, '.', back=.true.)
    if (k <= max(index(src, '/', back=.true.), index(src, achar(92), back=.true.))) k = len_trim(src) + 1
    out = src(1:k-1) // '.exe'
    if (target_linux) out = src(1:k-1)
    if (target_wasm .and. .not. target_bare) out = src(1:k-1) // '.wasm'
    if (out == src) out = 'a.out'
  end if
  do i = 1, nsrc
    call scan_file(trim(files(i)))
  end do
  call scan_end()
  for_dos = target_dos
  for_linux = target_linux
  for_app = target_app .or. target_s31     ! two threads with memory of 32 bits; for_one: without a system
  for_one = target_s31
  for_wasm = target_wasm
  for_mac = target_mac
  for_arm = target_arm .and. .not. target_riscv
  for_riscv = target_riscv
  for_x64 = .not. (target_dos .or. bits32)
  for_images = for_x64 .and. .not. (target_wasm .or. (target_arm .and. .not. target_mac))
  if (.not. library) call scan_library()
  call emit_init()
  call compile(mainlab)
  call par_emit()
  if (library) then
    call write_library(trim(out))
  else
    call write_exe(trim(out), mainlab)
  end if
  if (.not. library) then                  ! always the same for the same sources, so that messages can be compared
    write(*,'(2a,i0,a,i0,a)') trim(out), ': ', source_lines, ' lines, ', file_bytes, ' bytes'
  end if
  call system_clock(finish)
  if (verbose) write(*,'(a,i0,a,i0,a,i0,a,f7.3,a)') 'code ', ncode, '  data ', ndata, '  bss ', nbss, '  time', &
    real(finish - start, kind=8) / real(rate, kind=8), ' s'
contains
  subroutine add_file(name)
    character(len=*), intent(in) :: name
    integer :: n
    n = len_trim(name)
    if (index(name, '.so.') > 0 .or. name(max(n-2, 1):n) == '.so') then      ! a library for Linux
      call add_dll(trim(name))
      return
    end if
    if (name(max(n-5, 1):n) == '.dylib' .or. index(name, '.framework') > 0) then                    ! for macOS
      call add_dll(trim(name))
      return
    end if
    if (n > 4) then
      if (any(name(n-3:n) == ['.dll', '.DLL', '.Dll'])) then
        call add_dll(name)
        return
      end if
    end if
    if (name(1:1) == '-' .or. nsrc == size(files)) call usage()
    nsrc = nsrc + 1
    files(nsrc) = name
  end subroutine add_file

  subroutine read_list(name)               ! a file with one name in every line
    character(len=*), intent(in) :: name
    character(len=256) :: line
    integer :: u, ios
    open(newunit=u, file=name, status='old', action='read', iostat=ios)
    if (ios /= 0) then
      write(*,'(2a)') 'enfor: cannot open ', trim(name)
      stop 1, quiet=.true.
    end if
    do
      read(u, '(a)', iostat=ios) line
      if (ios /= 0) exit
      if (line /= ' ') call add_file(line)
    end do
    close(u)
  end subroutine read_list

  subroutine usage()
    write(*,'(a)') 'enfor 1.3.0 (Enlightening Fortran)'
    write(*,'(4a)') 'usage: enfor [-32 | -dos | -linux | -arm64 | -mac | -riscv64 | -riscv32 | -esp32p4', &
      ' | -esp32s31 | -rv32linux | -wasm] [-o out.exe]', &
      ' [-check] [-O0 | -avx2] [-fast] [-gpu]', &
      ' [-parallel] [-images n] [-stack kbytes] [-notraceback] [-v] file.f90 ... or @list [name.dll | name.so | name.dylib ...]'
    stop 2, quiet=.true.
  end subroutine usage
end program enfor
