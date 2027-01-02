! m_dll - the functions of DLLs: which DLL has the name of a procedure with bind(c)? For Linux: shared libraries (.so)
module m_dll
  use m_lex, only: fail_at
  implicit none
  private
  public :: add_dll, find_export, dll_name, find_shared, windows_function, mac_function, beside, mac_library
  type :: dll_t
    character(len=256) :: path = ' '
    character(len=256) :: name = ' '                 ! without the folder, as it stands in the program
    logical :: loaded = .false.
    integer :: names = 0, nname = 0                  ! table with the places of the names, their number
    integer :: texts = 0                             ! Linux: the names
    character(len=1), allocatable :: b(:)            ! the file
  end type dll_t
  integer, parameter :: MAXDLL = 40
  type(dll_t) :: dlls(MAXDLL)
  integer :: ndll = 0
  character(len=*), parameter :: SYSTEM = 'C:' // achar(92) // 'Windows' // achar(92) // 'System32' // achar(92)
  character(len=12), parameter :: always(2) = [character(len=12) :: 'kernel32.dll', 'msvcrt.dll']
  character(len=32), parameter :: own(27) = [character(len=32) :: 'LoadLibraryA', 'GetProcAddress', 'VirtualAlloc', &
    'VirtualFree', 'QueryPerformanceCounter', 'QueryPerformanceFrequency', 'CreateThread', 'CreateSemaphoreA', &
    'CreateEventA', 'ReleaseSemaphore', 'WaitForSingleObject', 'GetModuleHandleA', 'GetActiveProcessorCount', &
    'GetEnvironmentVariableA', 'CreateFileMappingA', 'CreateProcessA', 'GetCommandLineA', 'GetCurrentProcessId', &
    'GetExitCodeProcess', 'GetModuleFileNameA', 'MapViewOfFile', 'OpenProcess', 'SetEnvironmentVariableA', 'SetEvent', &
    'TerminateProcess', 'VirtualAlloc', 'WaitForMultipleObjects']          ! of the library, in kernel32.dll
  character(len=8), parameter :: own_mac(8) = [character(len=8) :: 'fork', 'waitpid', 'kill', 'pipe', 'poll', 'read', &
    'write', 'mmap']                                 ! of the library, in libSystem
  character(len=12), parameter :: known(12) = [character(len=12) :: 'user32.dll', 'gdi32.dll', 'shell32.dll', &
    'advapi32.dll', 'winmm.dll', 'ws2_32.dll', 'ole32.dll', 'comdlg32.dll', 'comctl32.dll', 'opengl32.dll', &
    'psapi.dll', 'ucrtbase.dll']

  ! where Linux has its libraries
  character(len=32), parameter :: folders(9) = [character(len=32) :: '/lib/x86_64-linux-gnu/', '/usr/lib/x86_64-linux-gnu/', &
    '/lib64/', '/usr/lib64/', '/usr/lib/', '/lib/', '/usr/local/lib/', '/usr/local/lib64/', '/usr/lib/x86_64/']
  character(len=40), parameter :: arm_folders(9) = [character(len=40) :: '/lib/aarch64-linux-gnu/', &
    '/usr/lib/aarch64-linux-gnu/', '/usr/aarch64-linux-gnu/lib/', '/usr/local/lib/aarch64-linux-gnu/', '/lib64/', &
    '/usr/lib64/', '/usr/lib/', '/lib/', '/usr/local/lib/']
  character(len=40), parameter :: riscv_folders(9) = [character(len=40) :: '/lib/riscv64-linux-gnu/', &
    '/usr/lib/riscv64-linux-gnu/', '/usr/riscv64-linux-gnu/lib/', '/usr/local/lib/riscv64-linux-gnu/', '/lib64/lp64d/', &
    '/usr/lib64/', '/usr/lib/', '/lib/', '/usr/local/lib/']
  logical, public :: for_arm = .false., for_riscv = .false.    ! AArch64, RISC-V (then for_arm is .false.)
  logical :: beside = .false.                        ! a library is in the current folder, it will be beside the program

contains

  logical function windows_function(name)            ! which the library of the compiler uses
    character(len=*), intent(in) :: name
    windows_function = any(own == name)
  end function windows_function

  logical function mac_function(name)                ! the same for macOS
    character(len=*), intent(in) :: name
    mac_function = any(own_mac == name)
  end function mac_function

  ! The same for Linux. The dynamic linker will look for the name in all the libraries of the program; here is only
  ! checked if it is there, as far as the libraries can be read. k: number of the library, 0: it is one of libc or libm
  integer function find_shared(name, line) result(k)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    character(len=8), parameter :: usual(2) = [character(len=8) :: 'libc.so', 'libm.so']
    type(dll_t) :: d
    character(len=500) :: list
    integer :: i, unknown
    logical :: ok
    unknown = 0
    list = ' '
    do k = 1, ndll
      if (.not. dlls(k)%loaded) then
        call load_shared(dlls(k), ok)
        dlls(k)%loaded = .true.
        if (.not. ok) call stop_with('cannot find ' // trim(dlls(k)%path))
      end if
      if (has_symbol(dlls(k), name)) return
      list = trim(list) // ' ' // dlls(k)%name
    end do
    k = 0
    do i = 1, size(usual)
      d = dll_t(path=trim(usual(i)) // '.6', name=trim(usual(i)) // '.6')
      call load_shared(d, ok)
      if (.not. ok) unknown = unknown + 1            ! not under Linux
      if (.not. ok) cycle
      if (has_symbol(d, name)) return
      list = trim(list) // ' ' // d%name
    end do
    if (unknown == 0) call fail_at(line, "'" // name // "' is not in the libraries:" // trim(list) // &
                                         '; add the right one (for example libz.so.1) to the command line')
  end function find_shared

  subroutine load_shared(d, ok)
    type(dll_t), intent(inout) :: d
    logical, intent(out) :: ok
    integer :: i, k, u, ios, n, at, count, dynamic, text, machine
    logical :: found
    character(len=256) :: path
    path = d%path
    ios = 1
    open(newunit=u, file=path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
    ok = index(path, '/') > 0
    found = .false.
    machine = merge(183, 62, for_arm)
    if (for_riscv) machine = 243
    if (ios == 0 .and. .not. ok) beside = .true.
    if (ios /= 0 .and. .not. ok) then
      do i = 1, size(folders)
        path = trim(folders(i)) // d%path
        if (for_arm) path = trim(arm_folders(i)) // d%path
        if (for_riscv) path = trim(riscv_folders(i)) // d%path
        found = .true.
        open(newunit=u, file=path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
        if (ios == 0) exit
      end do
    end if
    ok = ios == 0
    if (.not. ok) return
    inquire(unit=u, size=n)
    if (allocated(d%b)) deallocate(d%b)
    allocate(d%b(max(n, 64)))
    d%b = achar(0)
    read(u, iostat=ios) d%b(1:n)
    close(u)
    if (ios /= 0) call stop_with('cannot read ' // trim(path))
    if (found .and. (for_arm .or. for_riscv) .and. ishft(word_at(d, 16), -16) /= machine) ok = .false.        ! one of the other processor
    if (.not. ok) return
    if (word_at(d, 0) /= 1179403647 .or. iand(word_at(d, 16), 65535) /= 3 .or. ishft(word_at(d, 16), -16) /= machine) &
      call stop_with(trim(path) // ' is not a shared library for ' // &
                     trim(merge('RISC-V ', merge('AArch64', 'x86-64 ', for_arm), for_riscv)) // &
                     ' (a file like libm.so can be a text for the linker; ' // &
                     'use the name with the version, like libm.so.6)')
    at = word_at(d, 40)                              ! the table of the sections
    count = iand(word_at(d, 60), 65535)
    dynamic = -1
    do i = 0, count - 1
      k = at + 64 * i
      if (word_at(d, k + 4) == 11) then              ! the symbols: 24 bytes for each
        d%names = word_at(d, k + 24)
        d%nname = word_at(d, k + 32) / 24
        text = word_at(d, k + 40)
        d%texts = word_at(d, at + 64 * text + 24)
      end if
      if (word_at(d, k + 4) == 6) dynamic = word_at(d, k + 24)
    end do
    d%name = d%path
    if (dynamic < 0 .or. index(d%path, '/') > 0) return
    do                                               ! its official name
      if (word_at(d, dynamic) == 0) exit
      if (word_at(d, dynamic) == 14) then
        k = d%texts + word_at(d, dynamic + 8)
        d%name = ' '
        do i = 1, len(d%name)
          if (d%b(k+i) == achar(0)) exit
          d%name(i:i) = d%b(k+i)
        end do
      end if
      dynamic = dynamic + 16
    end do
  end subroutine load_shared

  logical function has_symbol(d, name)
    type(dll_t), intent(in) :: d
    character(len=*), intent(in) :: name
    integer :: i, k, p
    has_symbol = .false.
    if (.not. allocated(d%b)) return
    do i = 1, d%nname - 1
      k = d%names + 24 * i
      if (iand(word_at(d, k + 4), -65536) == 0) cycle                        ! not defined there
      p = d%texts + word_at(d, k)
      if (p < 0 .or. p + len(name) >= size(d%b)) cycle
      if (d%b(p+1) /= name(1:1) .or. d%b(p+len(name)+1) /= achar(0)) cycle
      do k = 2, len(name)
        if (d%b(p+k) /= name(k:k)) exit
      end do
      has_symbol = k > len(name)
      if (has_symbol) return
    end do
  end function has_symbol

  subroutine add_dll(path)                           ! from the command line
    character(len=*), intent(in) :: path
    if (ndll == MAXDLL) call stop_with('too many DLLs')
    ndll = ndll + 1
    dlls(ndll)%path = path
    dlls(ndll)%name = path(max(index(path, '/', back=.true.), index(path, achar(92), back=.true.)) + 1:)
  end subroutine add_dll

  function dll_name(k) result(r)
    integer, intent(in) :: k
    character(len=256) :: r
    r = ' '
    if (k <= ndll) r = dlls(k)%name
  end function dll_name

  ! macOS: where dyld finds the library k of the command line, blank if there is none. Most of those of the system are no
  ! files, so nothing is checked: dyld looks for the functions when the program starts
  function mac_library(k) result(r)
    integer, intent(in) :: k
    character(len=256) :: r
    integer :: n
    logical :: here
    r = ' '
    if (k > ndll) return
    r = dlls(k)%path
    n = index(r, '.framework')
    if (n > 0) then
      if (index(r, '/') == 0) r = '/System/Library/Frameworks/' // trim(r)
      n = index(r, '.framework')
      if (len_trim(r) == n + 9) r = trim(r) // '/' // r(index(r(:n), '/', back=.true.)+1:n-1)       ! X.framework/X
    else if (r(1:1) /= '/') then
      inquire(file=trim(dlls(k)%path), exist=here)
      if (here) r = '@executable_path/' // dlls(k)%name                   ! it will be beside the program
      if (.not. here) r = '/usr/lib/' // dlls(k)%name
    end if
  end function mac_library

  subroutine stop_with(text)
    character(len=*), intent(in) :: text
    write(*,'(2a)') 'enfor: ', text
    stop 1, quiet=.true.
  end subroutine stop_with

  ! number of the DLL that has the function name; line: where the program declares it
  integer function find_export(name, line) result(k)
    character(len=*), intent(in) :: name
    integer, intent(in) :: line
    character(len=500) :: list
    character(len=64) :: other
    integer :: i, given
    logical :: ok
    if (any(own == name)) then                       ! no need to look
      do k = 1, ndll
        if (dlls(k)%name == always(1)) return
      end do
      call add_dll(trim(always(1)))
      call load(dlls(ndll), ok)
      dlls(ndll)%loaded = .true.
      k = ndll
      return
    end if
    given = ndll
    list = ' '
    do k = 1, given                                  ! those of the command line come first
      if (.not. dlls(k)%loaded) then
        call load(dlls(k), ok)
        if (.not. ok) call stop_with('cannot open ' // trim(dlls(k)%path))
      end if
      if (has(dlls(k), name)) return
      list = trim(list) // ' ' // dlls(k)%name
    end do
    do i = 1, size(always)
      if (any(dlls(1:ndll)%name == always(i))) cycle
      call add_dll(always(i))
      call load(dlls(ndll), ok)
      if (.not. ok) then
        ndll = ndll - 1
        cycle
      end if
      k = ndll
      if (has(dlls(k), name)) return
      list = trim(list) // ' ' // dlls(k)%name
    end do
    if (list == ' ') call fail_at(line, "'" // name // "' is not found: no DLL is given behind the source files")
    do k = 1, ndll
      call similar(dlls(k), name, other)
      if (other /= ' ') call fail_at(line, "there is no '" // name // "' in the DLLs, but '" // trim(other) // "' in " // &
                                     trim(dlls(k)%name) // "; use name='" // trim(other) // "'")
    end do
    if (ndll < MAXDLL) then
      ndll = ndll + 1
      do i = 1, size(known)
        dlls(ndll) = dll_t(path=known(i), name=known(i))
        call load(dlls(ndll), ok)
        if (.not. ok) cycle
        if (has(dlls(ndll), name)) call fail_at(line, "'" // name // "' is in " // trim(known(i)) // &
                                                '; add this name to the command line')
      end do
    end if
    call fail_at(line, "'" // name // "' is not in the DLLs:" // trim(list))
    k = 0
  end function find_export

  subroutine load(d, ok)
    type(dll_t), intent(inout) :: d
    logical, intent(out) :: ok
    integer :: u, ios, n, pe, table
    open(newunit=u, file=d%path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
    if (ios /= 0 .and. index(d%path, '/') == 0 .and. index(d%path, achar(92)) == 0) &
      open(newunit=u, file=SYSTEM // d%path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
    ok = ios == 0
    if (.not. ok) return
    inquire(unit=u, size=n)
    if (allocated(d%b)) deallocate(d%b)
    allocate(d%b(max(n, 1)))
    read(u, iostat=ios) d%b(1:n)
    close(u)
    if (ios /= 0) call stop_with('cannot read ' // trim(d%path))
    d%loaded = .true.
    pe = word_at(d, 60)
    if (word_at(d, 0) == 0 .or. iand(word_at(d, 0), 65535) /= 23117 .or. word_at(d, pe) /= 17744) &
      call stop_with(trim(d%path) // ' is not a DLL')
    if (iand(word_at(d, pe + 4), 65535) /= 34404) call stop_with(trim(d%path) // ' is not a 64-bit DLL')
    table = place(d, word_at(d, pe + 136))           ! the export directory
    d%nname = 0
    if (table == 0) return
    d%nname = word_at(d, table + 24)
    d%names = place(d, word_at(d, table + 32))
  end subroutine load

  integer function word_at(d, pos)                   ! 32 bits; 0 outside the file
    type(dll_t), intent(in) :: d
    integer, intent(in) :: pos
    integer :: i
    word_at = 0
    if (pos < 0 .or. pos > size(d%b) - 4) return
    do i = 4, 1, -1
      word_at = ior(ishft(word_at, 8), iachar(d%b(pos+i)))
    end do
  end function word_at

  integer function place(d, rva)                     ! position in the file, or 0
    type(dll_t), intent(in) :: d
    integer, intent(in) :: rva
    integer :: pe, sec, i, first
    place = 0
    if (rva == 0) return
    pe = word_at(d, 60)
    sec = pe + 24 + iand(word_at(d, pe + 20), 65535)
    do i = 1, ishft(word_at(d, pe + 4), -16)
      first = word_at(d, sec + 12)
      if (rva >= first .and. rva < first + word_at(d, sec + 16)) place = rva - first + word_at(d, sec + 20)
      sec = sec + 40
    end do
  end function place

  logical function has(d, name)
    type(dll_t), intent(in) :: d
    character(len=*), intent(in) :: name
    integer :: i, k, p
    has = .false.
    if (.not. allocated(d%b)) return
    do i = 0, d%nname - 1
      p = place(d, word_at(d, d%names + 4 * i))
      if (p == 0 .or. p + len(name) >= size(d%b)) cycle
      if (d%b(p+1) /= name(1:1) .or. d%b(p+len(name)+1) /= achar(0)) cycle
      do k = 2, len(name)
        if (d%b(p+k) /= name(k:k)) exit
      end do
      has = k > len(name)
      if (has) return
    end do
  end function has

  ! a name that differs only by capital letters or an A or W at the end, which many functions of Windows have
  subroutine similar(d, name, other)
    type(dll_t), intent(in) :: d
    character(len=*), intent(in) :: name
    character(len=*), intent(out) :: other
    character(len=64) :: s
    integer :: i, k, p, n
    other = ' '
    do i = 0, d%nname - 1
      p = place(d, word_at(d, d%names + 4 * i))
      if (p == 0) cycle
      s = ' '
      do k = 1, min(len(s), size(d%b) - p)
        if (d%b(p+k) == achar(0)) exit
        s(k:k) = d%b(p+k)
      end do
      n = len_trim(s)
      if (n == len(name) + 1) then
        if (s(n:n) /= 'A') cycle
        n = n - 1
      end if
      if (n /= len(name)) cycle
      do k = 1, n
        if (small(s(k:k)) /= small(name(k:k))) exit
      end do
      if (k <= n) cycle
      other = s
      return
    end do
  end subroutine similar

  character(len=1) function small(c)
    character(len=1), intent(in) :: c
    small = c
    if (c >= 'A' .and. c <= 'Z') small = achar(iachar(c) + 32)
  end function small
end module m_dll
