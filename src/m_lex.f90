! m_lex - diagnostics and the free-form scanner (whole file -> token arrays)
module m_lex
  use m_blob, only: source_text
  implicit none
  private
  integer, parameter, public :: dp = kind(1.0d0)
  integer, parameter, public :: i8 = selected_int_kind(18)
  integer, parameter, public :: NAMELEN = 63
  integer, parameter, public :: T_EOF = 0, T_EOS = 1, T_NAME = 2, T_INT = 3, &
                                T_REAL = 4, T_STR = 5, T_OP = 6
  integer, parameter :: LINELEN = 1024

  ! text of token i: tk_text(i) is the name (lower case), operator or digits, tk_kind(i) the
  ! text after '_'. Every different text is stored once in words; hash chains start at first
  integer, allocatable :: tk_word(:), tk_kword(:)
  character(len=NAMELEN), allocatable :: words(:)
  integer, allocatable :: chain(:)
  integer, parameter :: NHASH = 1009
  integer :: first(NHASH) = 0, nword = 0
  integer, allocatable, public :: tk_type(:), tk_line(:), tk_pos(:), tk_len(:)
  character(len=1), allocatable, public :: pool(:)       ! string literals
  integer, public :: ntok = 0, npool = 0
  integer, public :: ip = 1                              ! parser position
  ! line numbers are stored as file*LINEBASE + line
  integer, parameter, public :: LINEBASE = 1000000
  integer, parameter :: MAXFILE = 100
  character(len=256) :: srcname(MAXFILE) = ' '
  integer :: nfile = 0
  character(len=300), public :: context = ' '              ! which version of a generic procedure is it?
  integer, parameter :: MAXTOLD = 500      ! notes and warnings about them are given once
  integer :: ntold = 0, told_line(MAXTOLD) = 0
  character(len=80) :: told(MAXTOLD) = ' '
  logical, public :: quiet = .false.       ! no warnings: the text is translated for the second time
  ! modules of lib/f_intrinsics.f90 that the program needs: their first tokens, which follow T_EOF
  integer, parameter, public :: MAXLIB = 40
  integer, public :: source_lines = 0      ! of all files, without the library
  integer, public :: nlib = 0, lib_token(MAXLIB) = 0
  logical, public :: in_library = .false., for_dos = .false., for_linux = .false., for_app = .false., for_one = .false., &
    for_wasm = .false., &
    for_x64 = .false., for_mac = .false., &
    for_gpu = .false., for_parallel = .false., &
    for_images = .false.                   ! coarrays: can there be several images?
  integer :: text_at = 0                   ! last line of source_text that was read
  integer :: rep_first = 0, rep_item = 0   ! text behind !repeat, which type is it translated for?
  public :: scan_library, library_name, srcname_of, source_name, in_own_text
  public :: tk_text, tk_kind, add_token, copy_token, program_uses, scan_file, scan_end, fail, fail_at, note_at, warn_at

contains

  character(len=NAMELEN) function tk_text(i)
    integer, intent(in) :: i
    tk_text = ' '
    if (tk_word(i) > 0) tk_text = words(tk_word(i))      ! nothing at the end of the file
  end function tk_text

  character(len=NAMELEN) function tk_kind(i)
    integer, intent(in) :: i
    tk_kind = words(tk_kword(i))
  end function tk_kind

  integer function word(text)              ! number of a text, which is entered if it is new
    character(len=*), intent(in) :: text
    integer :: h, i
    character(len=NAMELEN), allocatable :: w(:)
    integer, allocatable :: c(:)
    h = 0
    do i = 1, len_trim(text)
      h = mod(31 * h + iachar(text(i:i)), NHASH)
    end do
    h = h + 1
    word = first(h)
    do while (word /= 0)
      if (words(word) == text) return
      word = chain(word)
    end do
    if (nword == size(words)) then
      allocate(w(2*nword)); w(1:nword) = words; call move_alloc(w, words)
      allocate(c(2*nword)); c(1:nword) = chain; call move_alloc(c, chain)
    end if
    nword = nword + 1
    words(nword) = text
    chain(nword) = first(h)
    first(h) = nword
    word = nword
  end function word

  subroutine fail_at(line, msg)
    integer, intent(in) :: line
    character(len=*), intent(in) :: msg
    call message(line, 'error', msg)
    stop 1, quiet=.true.
  end subroutine fail_at

  function srcname_of(line) result(r)      ! name of the file
    integer, intent(in) :: line
    character(len=20) :: r
    r = srcname(max(1, line / LINEBASE))
  end function srcname_of

  function source_name(line) result(r)     ! the same without a limit on its length
    integer, intent(in) :: line
    character(len=256) :: r
    r = srcname(max(1, line / LINEBASE))
  end function source_name

  logical function in_own_text()           ! in a module of the library: what does not belong to this system is never executed
    in_own_text = srcname_of(tk_line(max(1, min(ip, ntok)))) == '(library)'
  end function in_own_text

  subroutine note_at(line, msg)
    integer, intent(in) :: line
    character(len=*), intent(in) :: msg
    call message(line, 'note', msg)
  end subroutine note_at

  subroutine warn_at(line, msg)
    integer, intent(in) :: line
    character(len=*), intent(in) :: msg
    if (quiet) return
    call message(line, 'warning', msg)
  end subroutine warn_at

  subroutine message(line, what, msg)
    integer, intent(in) :: line
    character(len=*), intent(in) :: what, msg
    integer :: i
    if (context /= ' ' .and. what /= 'error') then
      do i = 1, ntold
        if (told_line(i) == line .and. told(i) == msg(:min(len(msg), len(told)))) return
      end do
      if (ntold < MAXTOLD) then
        ntold = ntold + 1
        told_line(ntold) = line
        told(ntold) = msg
      end if
    end if
    if (context /= ' ' .and. what /= 'note') then
      write(*,'(a,a,i0,8a)') trim(srcname(max(1, line / LINEBASE))), ':', mod(line, LINEBASE), &
        ': ', what, ': ', trim(msg), ' (', trim(context), ')'
      return
    end if
    write(*,'(a,a,i0,5a)') trim(srcname(max(1, line / LINEBASE))), ':', mod(line, LINEBASE), &
      ': ', what, ': ', trim(msg)
  end subroutine message

  subroutine fail(msg)
    character(len=*), intent(in) :: msg
    call fail_at(tk_line(max(1, min(ip, ntok))), msg)
  end subroutine fail

  subroutine add(ty, text, knd, line)
    integer, intent(in) :: ty, line
    character(len=*), intent(in) :: text, knd
    integer, allocatable :: t(:)
    integer :: n
    if (ntok == size(tk_type)) then
      n = ntok + ntok / 2
      allocate(t(n)); t(1:ntok) = tk_type; call move_alloc(t, tk_type)
      allocate(t(n)); t(1:ntok) = tk_line; call move_alloc(t, tk_line)
      allocate(t(n)); t(1:ntok) = tk_pos;  call move_alloc(t, tk_pos)
      allocate(t(n)); t(1:ntok) = tk_len;  call move_alloc(t, tk_len)
      allocate(t(n)); t(1:ntok) = tk_word; call move_alloc(t, tk_word)
      allocate(t(n)); t(1:ntok) = tk_kword; call move_alloc(t, tk_kword)
    end if
    ntok = ntok + 1
    tk_type(ntok) = ty
    tk_line(ntok) = line
    tk_word(ntok) = word(text)
    tk_kword(ntok) = word(knd)
    tk_pos(ntok) = npool
    tk_len(ntok) = 0
  end subroutine add

  subroutine add_token(ty, text, line)
    integer, intent(in) :: ty, line
    character(len=*), intent(in) :: text
    call add(ty, text, ' ', line)
  end subroutine add_token

  subroutine copy_token(i)                 ! to the end
    integer, intent(in) :: i
    integer :: ty, line
    ty = tk_type(i)                        ! the tables may move
    line = tk_line(i)
    call add(ty, tk_text(i), tk_kind(i), line)
    tk_pos(ntok) = tk_pos(i)
    tk_len(ntok) = tk_len(i)
  end subroutine copy_token

  logical function program_uses(name)      ! is there such a name anywhere?
    character(len=*), intent(in) :: name
    program_uses = any(tk_word(1:ntok) == word(name))
  end function program_uses

  subroutine addpool(c)
    character(len=1), intent(in) :: c
    character(len=1), allocatable :: p(:)
    if (npool == size(pool)) then
      allocate(p(2*npool)); p(1:npool) = pool; call move_alloc(p, pool)
    end if
    npool = npool + 1
    pool(npool) = c
  end subroutine addpool

  logical function is_letter(c)
    character(len=1), intent(in) :: c
    is_letter = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
  end function is_letter

  logical function is_digit(c)
    character(len=1), intent(in) :: c
    is_digit = c >= '0' .and. c <= '9'
  end function is_digit

  logical function is_word(c)
    character(len=1), intent(in) :: c
    is_word = is_letter(c) .or. is_digit(c) .or. c == '_'
  end function is_word

  character(len=NAMELEN) function lower(s)
    character(len=*), intent(in) :: s
    integer :: i
    lower = s
    do i = 1, min(len(s), NAMELEN)
      if (s(i:i) >= 'A' .and. s(i:i) <= 'Z') lower(i:i) = achar(iachar(s(i:i)) + 32)
    end do
  end function lower

  subroutine scan_file(fname)
    character(len=*), intent(in) :: fname
    integer :: u, ios
    call scan_begin(fname)
    open(newunit=u, file=fname, status='old', action='read', iostat=ios)
    if (ios /= 0) then
      write(*,'(a,a)') 'enfor: cannot open ', trim(fname)
      stop 1, quiet=.true.
    end if
    call scan_unit(u)
    close(u)
  end subroutine scan_file

  subroutine scan_begin(fname)
    character(len=*), intent(in) :: fname
    if (nfile == MAXFILE) then
      write(*,'(a)') 'enfor: too many source files'
      stop 1, quiet=.true.
    end if
    nfile = nfile + 1
    srcname(nfile) = fname
    if (.not. allocated(tk_type)) then
      allocate(tk_type(1000), tk_line(1000), tk_pos(1000), tk_len(1000))
      allocate(tk_word(1000), tk_kword(1000), words(500), chain(500), pool(1000))
    end if
  end subroutine scan_begin

  subroutine scan_unit(u)                  ! an open file; u = 0: a module of the library
    integer, intent(in) :: u
    character(len=LINELEN) :: ln, rest
    integer :: ios, nline, n, i, j, k
    logical :: cont, instr, dotted, glue
    character(len=1) :: q, c
    character(len=2) :: two
    character(len=NAMELEN) :: ks

    nline = nfile * LINEBASE
    glue = .false.          ! a word directly in front of the &
    cont = .false.          ! previous line ended with &
    instr = .false.         ! inside a character literal continued over lines
    q = ' '
    do
      if (u == 0) then
        call library_line(ln, ios)
      else
        read(u, '(a)', advance='no', size=n, iostat=ios) ln
        if (ios == 0) then                 ! there is more
          read(u, '(a)', iostat=ios) rest
          if (rest /= ' ') call fail_at(nline + 1, 'line too long')
          ios = 0
        end if
        if (is_iostat_eor(ios)) then
          ln(n+1:) = ' '
          ios = 0
        end if
      end if
      if (ios /= 0) exit
      nline = nline + 1
      do i = 1, LINELEN
        if (ln(i:i) == achar(9) .or. ln(i:i) == achar(13)) ln(i:i) = ' '
      end do
      if (nline == nfile * LINEBASE + 1 .and. ln(1:3) == achar(239) // achar(187) // achar(191)) ln(1:3) = ' '
      n = len_trim(ln)
      if (n == LINELEN) call fail_at(nline, 'line too long')
      i = 1
      do while (i <= n)
        if (ln(i:i) /= ' ') exit
        i = i + 1
      end do
      if (i > n) cycle
      if (.not. instr .and. ln(i:i) == '!') cycle
      if (cont .and. ln(i:i) == '&') then
        i = i + 1
        if (glue .and. is_word(ln(i:i))) then              ! a name or number goes on: read it again
          j = len_trim(tk_text(ntok))
          if (n - i + 1 + j > LINELEN) call fail_at(nline, 'line too long')
          ln = trim(tk_text(ntok)) // ln(i:n)
          n = len_trim(ln)
          i = 1
          ntok = ntok - 1
        end if
      else if (instr) then
        call fail_at(nline, 'continued character literal must resume with &')
      end if
      cont = .false.
      glue = .false.
      do while (i <= n .or. instr)
        if (instr) then
          if (i > n) call fail_at(nline, 'unterminated character literal')
          c = ln(i:i)
          if (c == '&' .and. i == n) then
            cont = .true.
            exit
          end if
          if (c == q) then
            if (i < n .and. ln(i+1:i+1) == q) then
              i = i + 1
            else
              instr = .false.
              i = i + 1
              tk_len(ntok) = npool - tk_pos(ntok)
              cycle
            end if
          end if
          call addpool(c)
          i = i + 1
          cycle
        end if
        c = ln(i:i)
        if (c == ' ') then
          i = i + 1
        else if (c == '!') then
          exit
        else if (c == '&') then
          cont = .true.
          if (i > 1) glue = is_word(ln(i-1:i-1))
          if (glue) glue = tk_type(ntok) == T_NAME .or. tk_type(ntok) == T_INT
          if (i < n) then
            two = adjustl(ln(i+1:n))
            if (two(1:1) /= '!') call fail_at(nline, 'text behind the continuation mark &')
          end if
          exit
        else if (c == ';') then
          call eos(nline)
          i = i + 1
        else if (c == '"' .or. c == "'") then
          q = c
          instr = .true.
          call add(T_STR, ' ', ' ', nline)
          i = i + 1
        else if (is_letter(c)) then
          j = i
          do while (j < n)
            if (.not. is_word(ln(j+1:j+1))) exit
            j = j + 1
          end do
          if (j - i + 1 > NAMELEN) call fail_at(nline, 'name too long')
          call add(T_NAME, lower(ln(i:j)), ' ', nline)
          i = j + 1
        else if (is_digit(c) .or. (c == '.' .and. is_digit(ln(i+1:i+1)))) then
          k = T_INT
          j = i
          do while (is_digit(ln(j:j)))
            j = j + 1
          end do
          if (ln(j:j) == '.') then
            dotted = .false.                 ! "1.eq.2" is not a real constant
            if (is_letter(ln(j+1:j+1))) then
              ks = lower(ln(j+1:min(j+NAMELEN, LINELEN)))
              if (index(ks, '.') > 1) dotted = .true.
              if ((ks(1:1) == 'e' .or. ks(1:1) == 'd') .and. &
                  (is_digit(ks(2:2)) .or. ks(2:2) == '+' .or. ks(2:2) == '-')) dotted = .false.
            end if
            if (.not. dotted) then
              k = T_REAL
              j = j + 1
              do while (is_digit(ln(j:j)))
                j = j + 1
              end do
            end if
          end if
          c = ln(j:j)
          if (index('eEdD', c) > 0) then
            two = ln(j+1:j+2)
            if (is_digit(two(1:1)) .or. (index('+-', two(1:1)) > 0 .and. is_digit(two(2:2)))) then
              k = T_REAL
              j = j + 2
              do while (is_digit(ln(j:j)))
                j = j + 1
              end do
            end if
          end if
          ks = ' '
          call add(k, lower(ln(i:j-1)), ' ', nline)
          if (ln(j:j) == '_') then
            i = j + 1
            j = i
            do while (is_word(ln(j:j)))
              j = j + 1
            end do
            if (j == i) call fail_at(nline, "a kind is expected behind '_'")
            tk_kword(ntok) = word(lower(ln(i:j-1)))
          end if
          if (is_letter(ln(j:j))) call fail_at(nline, 'malformed number')
          i = j
        else if (c == '.') then
          j = index(ln(i+1:n), '.')
          if (ln(i:i+1) == '..') call fail_at(nline, 'assumed rank (..) is not supported')
          if (j < 2) call fail_at(nline, "unexpected '.'")
          call dotop(lower(ln(i+1:i+j-1)), nline)
          i = i + j + 1
        else
          two = ln(i:i+1)
          if (index('** // == /= <= >= => ::', two) > 0 .and. two(2:2) /= ' ' .and. &
              any(two == ['**', '//', '==', '/=', '<=', '>=', '=>', '::'])) then
            call add(T_OP, two, ' ', nline)
            i = i + 2
          else if (index('+-*/=<>(),:%[]', c) > 0) then
            call add(T_OP, c, ' ', nline)
            i = i + 1
          else
            call fail_at(nline, "unexpected character '" // c // "'")
          end if
        end if
      end do
      if (.not. cont) call eos(nline)
    end do
    if (cont) call fail_at(nline, 'file ends inside a continued statement')
    if (u /= 0) source_lines = source_lines + nline - nfile * LINEBASE
    call eos(nline)
  end subroutine scan_unit

  ! ---------------------------------------------------------------- intrinsic procedures written in Fortran
  ! The modules whose names are used in the program. A module may use those before it
  subroutine scan_library()                ! after scan_end
    integer :: first_line(MAXLIB), at(MAXLIB), k, i, n, last
    integer, allocatable :: module_of(:)   ! for every word
    character(len=40) :: name
    call scan_begin('(library)')
    n = 0
    do k = 1, size(source_text)            ! enter the names first
      if (source_text(k)(1:2) /= '!@') cycle
      n = n + 1
      if (n > MAXLIB) error stop 'internal error: too many modules in the library'
      first_line(n) = k
      do i = 1, 20
        call list_item(source_text(k), i, name)
        if (name == ' ') exit
        if (word(name) < 0) exit
      end do
    end do
    allocate(module_of(nword))
    module_of = 0
    do k = 1, n
      do i = 1, 20
        call list_item(source_text(first_line(k)), i, name)
        if (name == ' ') exit
        module_of(word(name)) = k
      end do
    end do
    at = 0
    i = 0
    last = ntok
    if (for_gpu) then                      ! needed by the compiler itself, see m_kernel
      for_gpu = any(tk_word(1:ntok) == word('concurrent'))
      if (for_gpu) then
        call load_module(module_of(word('iso_c_binding')))
        call load_module(module_of(word('gpu_sin')))
        if (for_wasm) call load_module(module_of(word('run_on_webgpu')))
        if (for_mac) call load_module(module_of(word('run_on_metal')))
        if (.not. (for_wasm .or. for_mac)) call load_module(module_of(word('run_on_gpu')))
      end if
    end if
    if (for_parallel) then
      for_parallel = any(tk_word(1:last) == word('concurrent'))
      if (for_parallel) then
        if (at(module_of(word('iso_c_binding'))) == 0) call load_module(module_of(word('iso_c_binding')))
        call load_module(module_of(word('run_parallel')))
      end if
    end if
    if (coarray_text()) then               ! needed by the compiler itself, see m_stmt
      if (at(module_of(word('iso_c_binding'))) == 0) call load_module(module_of(word('iso_c_binding')))
      call load_module(module_of(word('this_image')))
    end if
    do while (i < ntok)                    ! the modules add tokens
      i = i + 1
      if (tk_type(i) /= T_NAME .or. tk_word(i) > size(module_of)) cycle
      k = module_of(tk_word(i))
      if (i <= last .and. tk_text(i) == 'dim' .and. tk_text(i+1) == '=') then              ! sum(a, dim=k)
        if (i > 1 .and. tk_text(max(1, i-1)) == ',' .and. (tk_type(i+2) == T_NAME .or. tk_type(i+2) == T_OP)) then
          if (at(module_of(word('sum_'))) == 0) call load_module(module_of(word('sum_')))
        end if
      end if
      if (k == 0) cycle
      if (at(k) /= 0) cycle
      if (tk_text(i) == 'iso_c_binding') then
        if (i > last) cycle                ! c_kinds is enough for the library
      else if (tk_text(i) == 'ieee_arithmetic') then
        if (i == 1 .or. i > last) cycle
        if (tk_text(i-1) /= 'use' .and. tk_text(i-1) /= '::') cycle
        if (own_module('ieee_arithmetic')) cycle
      else if (tk_type(i+1) /= T_OP .or. tk_text(i+1) /= '(') then
        if (i == 1) cycle
        if (tk_text(i-1) /= 'call') cycle
      end if
      call load_module(k)
    end do
    do k = 1, n
      if (at(k) == 0) cycle
      nlib = nlib + 1
      lib_token(nlib) = at(k)
    end do

  contains

    logical function coarray_text() result(r)        ! are there images in the program?
      integer :: m
      do m = 1, last - 2
        if (tk_type(m) == T_OP) then       ! name[*]
          if (tk_text(m) == '[' .and. tk_text(m+1) == ':' .and. (tk_text(m+2) == ']' .or. tk_text(m+2) == ',')) exit
          if (tk_text(m) == '*' .and. tk_text(m+1) == ']') exit
        else if (tk_type(m) == T_NAME .and. (m == 1 .or. tk_type(max(1, m-1)) == T_EOS)) then
          if (tk_text(m) == 'sync' .and. tk_type(m+1) == T_NAME) exit
          if (tk_text(m) == 'critical' .and. tk_type(m+1) == T_EOS) exit
        end if
        if (tk_type(m) == T_NAME .and. tk_text(m) == 'call' .and. any(tk_text(m+1) == &
            [character(len=12) :: 'co_sum', 'co_max', 'co_min', 'co_broadcast'])) exit
        if (tk_type(m) /= T_NAME .or. tk_type(m+1) /= T_OP) cycle
        if ((tk_text(m) == 'this_image' .or. tk_text(m) == 'num_images') .and. tk_text(m+1) == '(' .and. &
            tk_text(m+2) == ')') exit
      end do
      r = m <= last - 2
      if (.not. r) return
      if (.not. for_x64) call fail_at(tk_line(m), 'coarrays and images need a 64-bit program')
      if (for_mac .and. for_gpu) call fail_at(tk_line(m), 'coarrays and images cannot be used together with -gpu on macOS')
      if (.not. for_images) call warn_at(tk_line(m), 'programs for this system have only one image')
    end function coarray_text

    logical function own_module(name)      ! does the program contain such a module?
      character(len=*), intent(in) :: name
      integer :: m
      own_module = .true.
      do m = 2, last - 1
        if (tk_type(m-1) == T_EOS .and. tk_text(m) == 'module' .and. tk_text(m+1) == name) return
      end do
      own_module = tk_text(1) == 'module' .and. tk_text(2) == name
    end function own_module

    subroutine load_module(k)
      integer, intent(in) :: k
      at(k) = ntok + 1
      text_at = first_line(k)
      rep_item = 0
      call scan_unit(0)
      call add(T_EOF, ' ', ' ', tk_line(ntok))
    end subroutine load_module
  end subroutine scan_library

  logical function in_list(name, list)     ! list: !@ name name ...
    character(len=*), intent(in) :: name, list
    integer :: i
    i = index(list, ' ' // trim(name) // ' ')
    in_list = i > 0
  end function in_list

  logical function library_name(name)      ! an intrinsic procedure of the library?
    character(len=*), intent(in) :: name
    integer :: k
    library_name = .true.
    do k = 1, size(source_text)
      if (source_text(k)(1:2) /= '!@') cycle
      if (in_list(name, source_text(k))) return
    end do
    library_name = .false.
  end function library_name

  subroutine library_line(ln, ios)         ! the next line of the module, ios = 1 at its end
    character(len=*), intent(out) :: ln
    integer, intent(out) :: ios
    character(len=40) :: ty
    ios = 0
    ln = ' '
    text_at = text_at + 1
    if (text_at > size(source_text)) then
      ios = 1
      return
    end if
    ln = source_text(text_at)
    call replace(ln, '$DOS', merge('.true. ', '.false.', for_dos))
    call replace(ln, '$APP', merge('.true. ', '.false.', for_app))
    call replace(ln, '$ONE', merge('.true. ', '.false.', for_one))
    call replace(ln, '$IMAGES', merge('.true. ', '.false.', for_images))
    call replace(ln, '$MAC', merge('.true. ', '.false.', for_mac))
    call replace(ln, '$LINUX', merge('.true. ', '.false.', for_linux))
    call replace(ln, '$IX', merge('8', '4', for_x64))      ! kind of numbers that count the elements of large arrays
    if (ln(1:1) /= '!') then
      if (rep_item > 0) then
        call list_item(items(), rep_item, ty)
        call fields(ln, trim(ty))
        call replace(ln, '$N', achar(48 + rep_item))
      end if
    else if (ln(1:2) == '!@') then
      ios = 1
    else if (ln(1:4) == '!end') then
      call list_item(items(), rep_item + 1, ty)
      if (ty == ' ') then
        rep_item = 0
      else
        rep_item = rep_item + 1
        text_at = rep_first
      end if
    else if (ln(1:4) /= '!and') then
      rep_first = text_at
      rep_item = 1
    end if
  end subroutine library_line

  function items() result(list)            ! the words behind !repeat and !and
    character(len=500) :: list
    integer :: k
    list = source_text(rep_first)
    k = rep_first + 1
    do while (source_text(k)(1:4) == '!and')
      list = trim(list) // source_text(k)(5:)
      k = k + 1
    end do
  end function items

  subroutine fields(ln, item)              ! item is $T; if it is a:b:c, its parts are $1, $2, $3
    character(len=*), intent(inout) :: ln
    character(len=*), intent(in) :: item
    integer :: i, k, n
    call replace(ln, '$T', item)
    k = 1
    do n = 1, 5
      i = index(item(k:), ':')
      if (i == 0) i = len(item) - k + 2
      call replace(ln, '$' // achar(48 + n), item(k:k+i-2))
      k = k + i
      if (k > len(item)) exit
    end do
  end subroutine fields

  subroutine list_item(list, n, item)      ! word n behind the first one
    character(len=*), intent(in) :: list
    integer, intent(in) :: n
    character(len=*), intent(out) :: item
    integer :: i, k
    k = 1
    do i = 1, n
      k = k + index(list(k:), ' ')
      if (list(k:) == ' ') then
        item = ' '
        return
      end if
    end do
    item = list(k:k+index(list(k:), ' ')-1)
  end subroutine list_item

  subroutine replace(ln, old, new)
    character(len=*), intent(inout) :: ln
    character(len=*), intent(in) :: old, new
    integer :: i
    do
      i = index(ln, old)
      if (i == 0) exit
      ln = ln(1:i-1) // new // ln(i+len(old):)
    end do
  end subroutine replace

  subroutine scan_end()                    ! after the last file
    integer :: line
    line = LINEBASE
    if (ntok > 0) line = tk_line(ntok)
    call add(T_EOF, ' ', ' ', line)
  end subroutine scan_end

  subroutine eos(line)
    integer, intent(in) :: line
    if (ntok == 0) return
    if (tk_type(ntok) /= T_EOS) call add(T_EOS, ' ', ' ', line)
  end subroutine eos

  subroutine dotop(s, line)
    character(len=*), intent(in) :: s
    integer, intent(in) :: line
    character(len=NAMELEN) :: t
    integer :: i
    select case (s)
    case ('eq'); t = '=='
    case ('ne'); t = '/='
    case ('lt'); t = '<'
    case ('le'); t = '<='
    case ('gt'); t = '>'
    case ('ge'); t = '>='
    case ('and', 'or', 'not', 'eqv', 'neqv', 'true', 'false'); t = '.' // trim(s) // '.'
    case default                           ! perhaps a defined operator
      do i = 1, len_trim(s)
        if (.not. is_letter(s(i:i))) call fail_at(line, 'unknown operator .' // trim(s) // '.')
      end do
      if (len_trim(s) > NAMELEN - 12) call fail_at(line, 'name too long')
      t = '.' // trim(s) // '.'
    end select
    call add(T_OP, t, ' ', line)
  end subroutine dotop
end module m_lex
