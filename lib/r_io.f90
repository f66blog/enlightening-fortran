! r_io - input and output, part of the runtime library
!
! A data transfer statement is: rt_ionew, rt_ioset for every specifier, rt_iogo, one call for every
! scalar item, rt_pend. The other statements end with rt_iogo. A function called from an I/O list
! may do input or output itself, so the statements form a stack.
module r_os
  use, intrinsic :: iso_c_binding, only: wp => c_intptr_t
  implicit none
  public
  interface                                ! services of the machine, in rt32.asm; names end with a zero
    integer function os_write(h, s)        ! bytes written
      integer, intent(in) :: h
      character(len=*), intent(in) :: s
    end function os_write
    integer function os_read(h, s)         ! bytes read, at most 4096
      integer, intent(in) :: h
      character(len=*), intent(inout) :: s
    end function os_read
    integer(wp) function os_seek(h, distance, whence)     ! from the start, here or the end: 0, 1, 2
      import :: wp
      integer, intent(in) :: h, whence
      integer(wp), intent(in) :: distance
    end function os_seek
    integer function os_open(name, mode, create)          ! mode: 0 read, 1 write, 2 both; -1: failed
      character(len=*), intent(in) :: name
      integer, intent(in) :: mode, create
    end function os_open
    subroutine os_close(h)
      integer, intent(in) :: h
    end subroutine os_close
    subroutine os_delete(name)
      character(len=*), intent(in) :: name
    end subroutine os_delete
    logical function os_exists(name)
      character(len=*), intent(in) :: name
    end function os_exists
    subroutine os_truncate(h)
      integer, intent(in) :: h
    end subroutine os_truncate
    logical function os_linux()
    end function os_linux
    logical function os_terminal(h)
      integer, intent(in) :: h
    end function os_terminal
    integer function os_standard(k)        ! handle of standard input, output, error: 0, 1, 2
      integer, intent(in) :: k
    end function os_standard
    subroutine os_exit(code)
      integer, intent(in) :: code
    end subroutine os_exit
    ! pointers to objects given by their address
    subroutine int_at(p, a)
      import :: wp
      integer, pointer, intent(out) :: p
      integer(wp), intent(in) :: a
    end subroutine int_at
    subroutine real_at(p, a)
      import :: wp
      real(4), pointer, intent(out) :: p
      integer(wp), intent(in) :: a
    end subroutine real_at
    subroutine double_at(p, a)
      import :: wp
      real(8), pointer, intent(out) :: p
      integer(wp), intent(in) :: a
    end subroutine double_at
    subroutine text_at(p, a, n)
      import :: wp
      character(len=:), pointer, intent(out) :: p
      integer(wp), intent(in) :: a, n
    end subroutine text_at
    integer(wp) function os_getmem(n)      ! 0: there is not enough
      import :: wp
      integer(wp), intent(in) :: n
    end function os_getmem
    subroutine os_freemem(a)
      import :: wp
      integer(wp), intent(in) :: a
    end subroutine os_freemem
    subroutine words_at(p, a, n)
      import :: wp
      integer(wp), pointer, intent(out) :: p(:)
      integer(wp), intent(in) :: a
      integer, intent(in) :: n
    end subroutine words_at
    subroutine os_frame(info)              ! frame pointer, place of a crash or 0, table, stack from, to, stack pointer,
      import :: wp                         ! x30 or ra after a crash (AArch64, RISC-V), 0, the shift of the code (macOS),
                                           ! the stack of the main thread from, to
      integer(wp), intent(inout) :: info(11)
    end subroutine os_frame
    subroutine os_traceback()              ! rt_traceback; nothing in 32-bit programs
    end subroutine os_traceback
  end interface
contains
  subroutine os_message(s)                 ! to standard error
    character(len=*), intent(in) :: s
    integer :: n
    n = os_write(os_standard(2), s)
  end subroutine os_message

  ! ---------------------------------------------------------------- traceback
  ! After an error: the procedures that were active, with the lines, from the table that src/m_emit.f90 (make_table)
  ! puts into the program. Every procedure has a frame: [bp] is the frame of the caller, [bp+8] the return address.
  ! Neither allocate nor formatted output: it also works after a crash, with little stack (rt/rtx64.asm, crash)
  subroutine rt_traceback()
    integer(wp) :: info(11)
    integer :: total, width
    info = 0
    call os_frame(info)
    if (info(3) == 0) return               ! no table
    total = 0
    width = 8
    call tb_walk(info, .false., total, width)
    call tb_walk(info, .true., total, width)
  end subroutine rt_traceback

  ! once to count the lines and to find the width of the names, once to show them
  subroutine tb_walk(info, show, total, width)
    integer(wp), intent(in) :: info(11)
    logical, intent(in) :: show
    integer, intent(inout) :: total, width
    integer, parameter :: DEPTH = 16, CACHE = 8, FIRST = 20, LAST = 10
    character(len=:), pointer :: t, c, m
    integer(wp), pointer :: w(:)
    integer(wp) :: bp, next, pc, base, size, low, high, sp, v, o
    integer :: saves(2), insn
    integer, parameter :: SAVES_RISCV(2) = [1650723, 8990755]   ! sd ra,0(s2); sd s0,0(s2): 193023h, 893023h
    integer :: shown, last_name, last_line, count, frames, slot, rp, cpu, nm
    logical :: other
    integer :: keys(CACHE), ns(CACHE), names(DEPTH+1, CACHE), lines(DEPTH+1, CACHE), pslot
    integer(wp) :: pkeys(CACHE), pvalues(CACHE)        ! the last places found in the map (recursion)
    call text_at(t, info(3), 48_wp)
    call text_at(t, info(3), int(word4(29), kind=wp))
    base = word4(1) + info(9)
    size = word4(5)
    cpu = word4(41)                        ! 0: x86-64; else the code is translated, and a map leads to the places of x86-64
    nm = word4(37)
    if (cpu /= 0) call text_at(m, base + word4(33), int(nm, kind=wp))
    saves = [-132149346, -132149347]     ! the first two instructions of a procedure: F81F8F9Eh, F81F8F9Dh
    if (cpu == 2) saves = [SAVES_RISCV(1), SAVES_RISCV(2)]
    low = info(4)
    high = info(5)
    if ((info(6) < low .or. info(6) > high) .and. info(6) >= info(10) .and. info(6) <= info(11)) then   ! in that of main
      low = info(10)
      high = info(11)
    end if
    other = low /= info(10) .and. info(11) > info(10)    ! another thread: its frames end in a copy of a frame (-parallel)
    keys = -1
    slot = 0
    pkeys = -1
    pvalues = -1
    pslot = 0
    shown = 0
    last_name = -1
    last_line = 0
    count = 0
    bp = info(1)
    pc = info(2)
    sp = info(6)
    if (pc /= 0 .and. cpu /= 0) then       ! translated code
      o = place(pc, 0_wp)
      if (o >= 0) then
        call frame(o)
        call text_at(c, pc, 4_wp)
        insn = code_word(c)
        if (insn == saves(1)) then            ! str x30,[x28,#-8]!: the return address is still in x30 (ra)
          call frame(place(info(7), 1_wp))
        else if (insn == saves(2) .and. on_stack(sp)) then  ! str x29,[x28,#-8]!: the frame is not there yet
          call words_at(w, sp, 2)
          call frame(place(w(merge(2, 1, cpu == 2)), 1_wp))  ! RISC-V: sp is lower by 8 already
        end if
      else if (place(info(7), 1_wp) >= 0) then   ! in a piece of the translator, which was called with bl
        call frame(place(info(7), 1_wp))
      else if (on_stack(sp) .and. on_stack(bp)) then  ! in the part in assembly language
        v = sp
        do while (v < bp .and. v < sp + 4096)
          call words_at(w, v, 1)
          if (place(w(1), 1_wp) >= 0) then
            call text_at(c, w(1) - 4, 4_wp)
            if (is_call(code_word(c))) then
              call frame(place(w(1), 1_wp))
              exit
            end if
          end if
          v = v + 8
        end do
      end if
    else if (pc /= 0) then                 ! a crash: first the place itself
      if (pc >= base .and. pc < base + size) then
        call text_at(c, pc, 1_wp)
        call frame(pc - base)
        if (iachar(c(1:1)) == 85 .and. on_stack(sp)) then    ! push rbp: the frame is not there yet
          call words_at(w, sp, 1)
          if (w(1) >= base .and. w(1) < base + size) call frame(w(1) - base - 1)
        end if
      else if (on_stack(sp) .and. on_stack(bp)) then  ! in the part in assembly language: the call of it is on the stack
        v = sp
        do while (v < bp .and. v < sp + 4096)
          call words_at(w, v, 1)
          if (w(1) >= base + 5 .and. w(1) < base + size) then
            call text_at(c, w(1) - 5, 1_wp)
            if (iachar(c(1:1)) == 232) then       ! call
              call frame(w(1) - base - 1)
              exit
            end if
          end if
          v = v + 8
        end do
      end if
    end if
    frames = 0
    do while (on_stack(bp) .and. frames < 100000000)
      call words_at(w, bp, 2)
      next = w(1)
      v = w(2)
      if (v <= base .or. v > base + size) exit       ! back in the start of the program, or in a C function
      if (cpu /= 0) then
        o = place(v, 1_wp)
        if (o < 0) exit
        call frame(o)
      else
        call frame(v - base - 1)
      end if
      if (.not. on_stack(next) .and. other) then         ! from the copy of a frame (-parallel) back to the main thread
        if (next >= info(10) .and. next <= info(11) - 16 .and. iand(next, int(wp - 1, kind=wp)) == 0) then
          low = info(10)
          high = info(11)
          other = .false.
          bp = next
          frames = frames + 1
          cycle
        end if
      end if
      if (next <= bp) exit
      bp = next
      frames = frames + 1
    end do
    call done()
    if (.not. show) total = shown
  contains
    integer(wp) function place(a, back) result(r)    ! translated code: the place in the x86-64 code, or -1
      integer(wp), intent(in) :: a, back             ! back: 1 for a return address
      integer :: at, here, j
      integer(wp) :: value
      r = -1
      if (a - back < base .or. a - back >= base + size) return
      do j = 1, CACHE
        if (pkeys(j) == a - back) then
          r = pvalues(j)
          return
        end if
      end do
      at = int((a - back - base) / 4)
      rp = 1
      here = 0
      value = 0
      do while (rp <= nm)
        here = here + map_varint()
        if (here > at) exit
        r = map_varint()
        value = value + merge(r / 2, -(r + 1) / 2, mod(r, 2_wp) == 0)
      end do
      r = value - 1
      pslot = mod(pslot, CACHE) + 1
      pkeys(pslot) = a - back
      pvalues(pslot) = r
    end function place

    integer function map_varint()          ! in the map at rp
      integer :: s, x
      map_varint = 0
      s = 0
      do while (rp <= nm)
        x = iachar(m(rp:rp))
        rp = rp + 1
        map_varint = ior(map_varint, ishft(iand(x, 127), s))
        if (x < 128) exit
        s = s + 7
      end do
    end function map_varint

    integer function code_word(s)          ! an instruction of 4 bytes
      character(len=*), intent(in) :: s
      integer :: j
      code_word = 0
      do j = 4, 1, -1
        code_word = ior(ishft(code_word, 8), iachar(s(j:j)))
      end do
    end function code_word

    logical function is_call(i)            ! does a call end at the instruction i?
      integer, intent(in) :: i
      if (cpu == 1) then                   ! bl, blr: FC000000h 94000000h, FFFFFC1Fh D63F0000h
        is_call = iand(i, -67108864) == -1811939328 .or. iand(i, -993) == -700514304
      else                                 ! jal, jalr with ra
        is_call = iand(i, 4095) == 239 .or. iand(i, 28799) == 231
      end if
    end function is_call

    logical function on_stack(a)
      integer(wp), intent(in) :: a
      on_stack = a >= low .and. a <= high - 16 .and. iand(a, int(wp - 1, kind=wp)) == 0      ! 4 or 8
    end function on_stack

    integer function word4(k)              ! the k-th byte begins an integer(4) of the table
      integer, intent(in) :: k
      integer :: j
      word4 = 0
      do j = 3, 0, -1
        word4 = ior(ishft(word4, 8), iachar(t(k+j:k+j)))
      end do
    end function word4

    subroutine frame(at)                   ! the lines for a place in the code, the innermost first
      integer(wp), intent(in) :: at
      integer :: e, j
      if (at < 0) return
      e = 0
      do j = 1, CACHE
        if (keys(j) == at) e = j
      end do
      if (e == 0) then
        slot = mod(slot, CACHE) + 1
        e = slot
        keys(e) = int(at)
        call decode(int(at), ns(e), names(:, e), lines(:, e))
      end if
      do j = 1, ns(e)
        call one(names(j, e), lines(j, e))
      end do
    end subroutine frame

    subroutine decode(at, n, nm, ln)       ! the state of the table at the place at
      integer, intent(in) :: at
      integer, intent(out) :: n, nm(:), ln(:)
      integer :: pos, name, line, top, b, d, k, l, endp
      integer :: sname(DEPTH), sline(DEPTH)
      rp = word4(25) + 1
      endp = word4(29)
      pos = 0
      name = -1
      line = 0
      top = 0
      do while (rp <= endp)
        b = iachar(t(rp:rp))
        rp = rp + 1
        if (b < 240) then
          if (pos + b > at) exit
          pos = pos + b
          line = line + iachar(t(rp:rp)) - 128
          rp = rp + 1
          cycle
        end if
        d = varint()
        if (pos + d > at) exit
        pos = pos + d
        select case (b)
        case (240)
          l = varint()
          line = line + merge(l / 2, -(l + 1) / 2, mod(l, 2) == 0)
        case (241)
          name = varint()
          line = varint()
          top = 0
        case (242)
          k = varint()
          l = varint()
          top = top + 1
          if (top <= DEPTH) then
            sname(top) = name
            sline(top) = line
          end if
          name = k
          line = l
        case (243)
          if (top > 0) then
            if (top <= DEPTH) then
              name = sname(top)
              line = sline(top)
            end if
            top = top - 1
          end if
        case default
          name = -1
          line = 0
          top = 0
        end select
      end do
      n = 0
      if (name < 0) return
      n = 1
      nm(1) = name
      ln(1) = line
      do k = min(top, DEPTH), 1, -1
        n = n + 1
        nm(n) = sname(k)
        ln(n) = sline(k)
      end do
    end subroutine decode

    integer function varint()              ! at rp
      integer :: s, x
      varint = 0
      s = 0
      do
        x = iachar(t(rp:rp))
        rp = rp + 1
        varint = ior(varint, ishft(iand(x, 127), s))
        if (x < 128) exit
        s = s + 7
      end do
    end function varint

    subroutine one(name, line)             ! a line of the traceback; the same ones are counted
      integer, intent(in) :: name, line
      if (name == last_name .and. line == last_line .and. count > 0) then
        count = count + 1
        return
      end if
      call done()
      last_name = name
      last_line = line
      count = 1
    end subroutine one

    subroutine done()                      ! the line that was counted
      character(len=300) :: s
      character(len=12) :: number
      integer :: p, q, n, f, k, j, at
      if (count == 0) return
      shown = shown + 1
      p = word4(21) + 1                    ! the name
      do k = 1, last_name
        p = p + iachar(t(p:p)) + 2
      end do
      n = iachar(t(p:p))
      f = iachar(t(p+n+1:p+n+1))
      if (.not. show) then
        width = max(width, min(n, 40))
        count = 0
        return
      end if
      if (shown > FIRST .and. shown <= total - LAST) then
        if (shown == FIRST + 1) then
          call tb_number(total - FIRST - LAST, number)
          call tb_line('  ... ' // trim(number) // ' more')
        end if
        count = 0
        return
      end if
      s = ' '
      s(3:2+n) = t(p+1:p+n)
      at = 3 + max(n, width) + 2
      q = 49                               ! the file
      do k = 1, f
        q = q + iachar(t(q:q)) + 1
      end do
      j = iachar(t(q:q))
      s(at:at+j-1) = t(q+1:q+j)
      at = at + j
      call tb_number(last_line, number)
      s(at:) = ':' // trim(number)
      if (count > 1) then
        call tb_number(count, number)
        s = trim(s) // '  (' // trim(number) // ' times)'
      end if
      call tb_line(trim(s))
      count = 0
    end subroutine done
  end subroutine tb_walk

  subroutine tb_line(s)
    character(len=*), intent(in) :: s
    call os_message(s)
    if (.not. os_linux()) call os_message(achar(13))
    call os_message(achar(10))
  end subroutine tb_line

  subroutine tb_number(k, s)               ! left-justified
    integer, intent(in) :: k
    character(len=*), intent(out) :: s
    character(len=12) :: r
    integer :: i, n
    r = ' '
    i = 12
    n = abs(k)
    do
      r(i:i) = achar(48 + mod(n, 10))
      n = n / 10
      if (n == 0) exit
      i = i - 1
    end do
    if (k < 0) then
      i = i - 1
      r(i:i) = '-'
    end if
    s = r(i:12)
  end subroutine tb_number
end module r_os

module r_io
  use r_os
  use r_num
  implicit none
  private
  public :: rt_ioinit, rt_flush, rt_closeall, assign_text, rt_ionew, rt_ioset, rt_iogo, rt_pbegin, rt_pend
  public :: rt_pint, rt_plog, rt_plong, rt_pr4, rt_pr8, rt_pstr, rt_pcpx
  public :: rt_rint, rt_rlog, rt_rlong, rt_rr4, rt_rr8, rt_rstr, rt_rcpx

  character(len=2) :: newline = achar(13) // achar(10)     ! end of a line, nl characters
  integer :: nl = 2
  character(len=1), parameter :: NUL = achar(0), TAB = achar(9)
  integer, parameter :: BUFSIZE = 4096
  integer, parameter :: IDLE = 0, READING = 1, WRITING = 2

  type :: unit_t
    type(unit_t), pointer :: next => null()
    integer :: number = 0, handle = -1
    logical :: can_read = .false., can_write = .false., unformatted = .false., stream = .false., direct = .false.
    logical :: terminal = .false., scratch = .false., internal = .false., standard = .false.
    character(len=:), allocatable :: buf   ! of the file
    integer :: bpos = 0, blen = 0          ! position; valid bytes when reading
    integer :: mode = IDLE
    character(len=:), pointer :: rec => null()            ! the current record
    integer :: rlen = 0, rpos = 0
    logical :: have = .false.              ! the record is still being read (advance='no')
    logical :: part = .false.              ! an unfinished record was written
    logical :: dirty = .false.             ! written since the last change of the position
    logical :: at_end = .false.            ! the last read met the end of the file
    integer :: recl = 0, nrec = 0
    character(len=:), allocatable :: name  ! with a zero at the end
  end type unit_t

  ! specifiers, same numbers as in m_stmt.f90
  integer, parameter :: S_UNIT = 0, S_INT = 1, S_INTN = 2, S_FMT = 3, S_STAT = 4, S_MSG = 5, S_ADV = 6, S_SIZE = 7, &
    S_REC = 8, S_POS = 9, S_FILE = 10, S_STATUS = 11, S_ACTION = 12, S_ACCESS = 13, S_FORM = 14, S_POSIT = 15, &
    S_RECL = 16, S_NEWU = 17, S_EXIST = 18, S_OPENED = 19, S_NUMBER = 20, S_NAMED = 21, S_NAME = 22, S_FSIZE = 23, &
    S_FPOS = 24, S_NEXTR = 25, S_LIST = 26, S_QRECL = 27
  ! errors
  integer, parameter :: E_EOF = 1, E_EOR = 2, E_VALUE = 3, E_OVER = 4, E_FMT = 5, E_TYPE = 6, E_NOFILE = 7, &
    E_EXISTS = 8, E_OPEN = 9, E_OPT = 10, E_ACTION = 11, E_CONFL = 12, E_UNIT = 13, E_WRITE = 14, E_SHORT = 15, &
    E_LONG = 16, E_MISS = 17, E_NODATA = 18
  integer, parameter :: CODES(18) = [-1, -2, 5010, 5011, 5006, 5006, 2, 17, 13, 5002, 5007, 5001, 5005, 5000, 5016, &
                                     5015, 5003, 5006]
  character(len=52), parameter :: MESSAGES(18) = [character(len=52) :: &
    'end of file', 'end of record', 'invalid value in the input', 'integer overflow in the input', &
    'error in the format', 'data type and edit descriptor do not match', 'file not found', 'file exists already', &
    'cannot open the file', 'invalid value of a specifier', 'unit is not connected for this direction of transfer', &
    'statement does not fit the way the unit is connected', 'unit is not connected', 'write error, disk full?', &
    'record is too short', 'record is longer than recl', 'a specifier is missing', 'format without data edit descriptor']

  integer, parameter :: LIST = 0, FORMATTED = 1, UNFORMATTED = 2
  integer, parameter :: MAXDEPTH = 20
  type :: stmt_t
    type(stmt_t), pointer :: outer => null()
    integer :: line = 0
    integer :: err = 0                     ! number of the first error
    logical :: has(0:27) = .false.
    integer(wp) :: a(0:27) = 0, b(0:27) = 0
    logical :: long(0:27) = .false.        ! the variable has the type integer(8)
    integer :: kind = LIST
    logical :: input = .false., advance = .true.
    type(unit_t), pointer :: u => null()
    integer :: count = 0                   ! elements still to come of an internal unit
    integer(wp) :: address = 0, stride = 0
    integer :: left = 0                    ! left tab limit
    integer :: nchar = 0                   ! characters read
    logical :: short = .false.             ! the record was too short for an item
    logical :: after_text = .false.        ! list-directed output: no blank between strings
    ! --- format
    character(len=:), pointer :: fmt => null()
    integer :: fp = 1                      ! next character
    integer :: depth = 0, start(MAXDEPTH) = 0, times(MAXDEPTH) = 0
    integer :: again = 0, again_times = 0  ! where to go on when the format is used again
    integer :: rep = 0                     ! repetitions left of the data edit descriptor
    character(len=1) :: typ = ' '          ! its type: N is EN, S is ES
    integer :: w = 0, d = 0, e = 0
    integer :: scale = 0
    logical :: tail = .false., used = .false., plus = .false.
    ! --- list-directed input
    integer :: lrep = 0, lpos = 0
    logical :: lnull = .false., comma_due = .false., slash = .false.
  end type stmt_t

  type(unit_t), pointer :: units => null(), screen => null()
  type(stmt_t), pointer :: st => null()    ! the current statement
  integer :: newunits = -10
  logical :: dying = .false.
  type(decimal) :: dec

contains

  ! ---------------------------------------------------------------- errors
  subroutine io_error(k)                   ! without iostat= the program ends here
    integer, intent(in) :: k
    character(len=12) :: number
    character(len=:), pointer :: file
    if (st%err /= 0) return
    st%err = k
    if (st%has(S_STAT) .or. dying) return
    dying = .true.
    call rt_flush()
    call os_message('Runtime error: ' // trim(MESSAGES(k)))
    if (st%has(S_UNIT)) then
      call int_text(int(st%a(S_UNIT)), number)
      call os_message(', unit ' // trim(number))
    end if
    if (st%has(S_FILE)) then
      file => text(S_FILE)
      call os_message(', file ' // trim(file))
    end if
    if (st%line /= 0) then
      call int_text(st%line, number)
      call os_message(' at line ' // trim(number))
    end if
    call os_message(newline(1:nl))
    call os_traceback()
    call rt_closeall()
    call os_exit(2)
  end subroutine io_error

  subroutine int_text(k, s)                ! left-justified
    integer, intent(in) :: k
    character(len=*), intent(out) :: s
    integer :: i, n
    character(len=12) :: t
    i = 12
    n = -abs(k)
    do
      t(i:i) = achar(48 - mod(n, 10))
      n = n / 10
      if (n == 0) exit
      i = i - 1
    end do
    if (k < 0) then
      i = i - 1
      t(i:i) = '-'
    end if
    s = t(i:12)
  end subroutine int_text

  ! ---------------------------------------------------------------- specifiers
  function text(k) result(p)
    integer, intent(in) :: k
    character(len=:), pointer :: p
    call text_at(p, st%a(k), st%b(k))
  end function text

  subroutine set_int(k, v)                 ! a variable given by the statement
    integer, intent(in) :: k, v
    integer, pointer :: p
    if (.not. st%has(k)) return
    call int_at(p, st%a(k))
    p = v
  end subroutine set_int

  subroutine set_long(k, v)                ! -1 if the variable is too small
    integer, intent(in) :: k
    integer(wp), intent(in) :: v
    integer, pointer :: p
    integer(8) :: v8
    integer :: w(2)
    if (.not. st%has(k)) return
    if (.not. st%long(k)) then
      call set_int(k, int(merge(v, -1_wp, v <= huge(1))))
      return
    end if
    v8 = v
    w = transfer(v8, w)
    call int_at(p, st%a(k))
    p = w(1)
    call int_at(p, st%a(k) + 4)
    p = w(2)
  end subroutine set_long

  subroutine set_text(k, s)
    integer, intent(in) :: k
    character(len=*), intent(in) :: s
    if (.not. st%has(k)) return
    call assign_text(st%a(k), st%b(k), s)
  end subroutine set_text

  ! the variable at the address a with the length n gets the text s. n = -1: character(len=:), allocatable; its
  ! address and length are at a
  subroutine assign_text(a, n, s)
    integer(wp), intent(in) :: a, n
    character(len=*), intent(in) :: s
    character(len=:), pointer :: p
    integer(wp), pointer :: d(:)
    if (n >= 0) then
      call text_at(p, a, n)
    else
      call words_at(d, a, 2)
      if (d(1) /= 0) call os_freemem(d(1))
      d(1) = os_getmem(len(s, kind=wp))
      if (d(1) == 0) return
      d(2) = len(s)
      call text_at(p, d(1), d(2))
    end if
    p = s
  end subroutine assign_text

  ! number of the value of a specifier in a list of words, 1 if it is absent; 0: error
  integer function keyword(k, words) result(i)
    integer, intent(in) :: k
    character(len=*), intent(in) :: words(:)
    character(len=12) :: v
    character(len=:), pointer :: p
    integer :: j
    i = 1
    if (.not. st%has(k)) return
    p => text(k)
    j = len_trim(p)
    if (j <= len(v)) then
      v = p(1:j)
      do j = 1, len(v)
        v(j:j) = upper(v(j:j))
      end do
      do i = 1, size(words)
        if (words(i) == v) return
      end do
    end if
    i = 0
    call io_error(E_OPT)
  end function keyword

  ! ---------------------------------------------------------------- units
  subroutine rt_ioinit()
    if (os_linux()) then
      newline = achar(10)
      nl = 1
    end if
    call standard_unit(0, 2)
    call standard_unit(5, 0)
    call standard_unit(6, 1)
    screen => units
  end subroutine rt_ioinit

  subroutine standard_unit(number, k)
    integer, intent(in) :: number, k
    type(unit_t), pointer :: u
    allocate (u)
    u%number = number
    u%handle = os_standard(k)
    u%standard = .true.
    u%can_read = k == 0
    u%can_write = k > 0
    u%terminal = os_terminal(u%handle) .or. k == 2
    call make_room(u, 1)
    u%next => units
    units => u
  end subroutine standard_unit

  function find_unit(number) result(u)
    integer, intent(in) :: number
    type(unit_t), pointer :: u
    u => units
    do while (associated(u))
      if (u%number == number) return
      u => u%next
    end do
  end function find_unit

  subroutine need_buffer(u)
    type(unit_t), intent(inout) :: u
    if (.not. allocated(u%buf)) allocate (character(len=BUFSIZE) :: u%buf)
  end subroutine need_buffer

  recursive subroutine send(u, s)          ! s to the buffer
    type(unit_t), intent(inout) :: u
    character(len=*), intent(in) :: s
    integer :: i, n
    if (len(s) == 0) return
    call need_buffer(u)
    i = 0
    do while (i < len(s))
      n = min(len(s) - i, BUFSIZE - u%bpos)
      u%buf(u%bpos+1:u%bpos+n) = s(i+1:i+n)
      u%bpos = u%bpos + n
      i = i + n
      u%dirty = .true.
      if (u%bpos == BUFSIZE) call flush_unit(u)
    end do
  end subroutine send

  recursive subroutine flush_unit(u)
    type(unit_t), intent(inout) :: u
    integer :: n
    if (u%mode /= WRITING .or. u%bpos == 0) return
    n = u%bpos
    u%bpos = 0
    if (os_write(u%handle, u%buf(1:n)) < n .and. .not. u%standard) call io_error(E_WRITE)
  end subroutine flush_unit

  subroutine send_partial(u)               ! what an unfinished statement has written so far
    type(unit_t), intent(inout) :: u
    integer :: n
    if (u%mode /= WRITING .or. u%rlen == 0) return
    n = u%rlen
    u%rlen = 0
    u%rpos = 0
    call send(u, u%rec(1:n))
  end subroutine send_partial

  recursive subroutine rt_flush()          ! standard output
    if (.not. associated(screen)) return
    call send_partial(screen)
    call flush_unit(screen)
  end subroutine rt_flush

  subroutine reset(u)
    type(unit_t), intent(inout) :: u
    u%bpos = 0
    u%blen = 0
    u%mode = IDLE
    u%have = .false.
    u%rlen = 0
    u%rpos = 0
    u%dirty = .false.
    u%part = .false.
    u%at_end = .false.
  end subroutine reset

  subroutine leave_mode(u)                 ! a sequential file ends behind the last record written
    type(unit_t), intent(inout) :: u
    if (u%mode == WRITING) then
      call send_partial(u)
      if (.not. u%standard .and. u%part) call send(u, newline(1:nl))
      call flush_unit(u)
      if (u%dirty .and. .not. (u%standard .or. u%stream .or. u%direct)) call os_truncate(u%handle)
    end if
    call reset(u)
  end subroutine leave_mode

  subroutine start_writing(u)
    type(unit_t), intent(inout) :: u
    integer(wp) :: pos
    if (u%mode == WRITING) return
    if (u%bpos /= u%blen .and. .not. u%standard) pos = os_seek(u%handle, int(u%bpos - u%blen, kind=wp), 1)
    call reset(u)
    u%mode = WRITING
  end subroutine start_writing

  subroutine start_reading(u)
    type(unit_t), intent(inout) :: u
    if (u%mode == READING) return
    call leave_mode(u)
    u%mode = READING
  end subroutine start_reading

  logical function fill(u)                 ! false at the end of the file
    type(unit_t), intent(inout) :: u
    if (u%standard) call rt_flush()
    call need_buffer(u)
    u%bpos = 0
    u%blen = os_read(u%handle, u%buf)
    if (u%blen > 0 .and. u%terminal) then
      if (u%buf(1:1) == achar(26)) u%blen = 0              ! control-Z
    end if
    fill = u%blen > 0
  end function fill

  integer function receive(u, s) result(i)                ! bytes read
    type(unit_t), intent(inout) :: u
    character(len=*), intent(inout) :: s
    integer :: n
    i = 0
    do while (i < len(s))
      n = min(len(s) - i, u%blen - u%bpos)
      if (n == 0) then
        if (.not. fill(u)) return
        cycle
      end if
      s(i+1:i+n) = u%buf(u%bpos+1:u%bpos+n)
      u%bpos = u%bpos + n
      i = i + n
    end do
  end function receive

  integer(wp) function position_of(u)
    type(unit_t), intent(in) :: u
    position_of = os_seek(u%handle, 0_wp, 1) + u%bpos
    if (u%mode == READING) position_of = position_of - u%blen
  end function position_of

  subroutine go_to(u, position)
    type(unit_t), intent(inout) :: u
    integer(wp), intent(in) :: position
    integer(wp) :: p
    call leave_mode(u)
    p = os_seek(u%handle, position, 0)
  end subroutine go_to

  integer(wp) function size_of(u)          ! does not move
    type(unit_t), intent(inout) :: u
    integer(wp) :: here, p
    call flush_unit(u)
    here = os_seek(u%handle, 0_wp, 1)
    size_of = os_seek(u%handle, 0_wp, 2)
    p = os_seek(u%handle, here, 0)
  end function size_of

  subroutine make_room(u, n)               ! for n bytes in the record; keeps what is there
    type(unit_t), intent(inout) :: u
    integer, intent(in) :: n
    character(len=:), pointer :: p
    integer :: m
    m = 128
    if (associated(u%rec)) m = len(u%rec)
    if (associated(u%rec) .and. n <= m) return
    allocate (character(len=max(n, 2 * m)) :: p)
    if (associated(u%rec)) then
      if (u%rlen > 0) p(1:u%rlen) = u%rec(1:u%rlen)
      deallocate (u%rec)
    end if
    u%rec => p
  end subroutine make_room

  subroutine close_unit(u, delete)
    type(unit_t), pointer, intent(inout) :: u
    logical, intent(in) :: delete
    type(unit_t), pointer :: q
    call leave_mode(u)
    if (associated(units, u)) then
      units => u%next
    else
      q => units
      do while (.not. associated(q%next, u))
        q => q%next
      end do
      q%next => u%next
    end if
    if (.not. u%standard) then
      call os_close(u%handle)
      if (delete .or. u%scratch) call os_delete(u%name)
      deallocate (u%rec)
      deallocate (u)
    end if
  end subroutine close_unit

  subroutine rt_closeall()                 ! end of the program
    type(unit_t), pointer :: u
    dying = .true.
    u => units
    do while (associated(u))
      if (u%scratch) then
        call os_close(u%handle)
        call os_delete(u%name)
      else
        call leave_mode(u)
      end if
      u => u%next
    end do
  end subroutine rt_closeall

  ! ---------------------------------------------------------------- records
  subroutine put(s)                        ! at the current position
    character(len=*), intent(in) :: s
    type(unit_t), pointer :: u
    integer :: n
    n = len(s)
    if (n <= 0) return
    u => st%u
    if (u%rpos + n > len(u%rec)) then
      if (u%internal) then
        call io_error(E_EOR)
        n = len(u%rec) - u%rpos
        if (n <= 0) return
      else
        call make_room(u, u%rpos + n)
      end if
    end if
    if (u%rpos > u%rlen) u%rec(u%rlen+1:u%rpos) = ' '
    u%rec(u%rpos+1:u%rpos+n) = s(1:n)
    u%rpos = u%rpos + n
    u%rlen = max(u%rlen, u%rpos)
  end subroutine put

  subroutine fill_with(c, n)               ! n times c
    character(len=1), intent(in) :: c
    integer, intent(in) :: n
    integer :: i
    character(len=32) :: s
    if (n <= 0) return
    do i = 1, min(n, 32)
      s(i:i) = c
    end do
    do i = 1, n / 32
      call put(s)
    end do
    if (mod(n, 32) > 0) call put(s(1:mod(n, 32)))
  end subroutine fill_with

  logical function next_record()           ! false: error or end of file
    if (st%input) then
      next_record = read_record()
    else
      next_record = end_record()
    end if
  end function next_record

  logical function end_record() result(ok) ! finish the record being written
    type(unit_t), pointer :: u
    u => st%u
    ok = .true.
    if (u%internal) then
      ok = next_element()
      if (ok) u%rec = ' '
      return
    end if
    if (u%direct) then
      if (u%rlen > u%recl) then
        call io_error(E_LONG)
      else
        call make_room(u, u%recl)
        if (u%unformatted) then
          u%rec(u%rlen+1:u%recl) = repeat(NUL, u%recl - u%rlen)
        else
          u%rec(u%rlen+1:u%recl) = ' '
        end if
        call send(u, u%rec(1:u%recl))
        u%nrec = u%nrec + 1
      end if
    else
      call send(u, u%rec(1:u%rlen))
      call send(u, newline(1:nl))
      u%part = .false.
    end if
    u%rlen = 0
    u%rpos = 0
  end function end_record

  logical function next_element()          ! of an internal unit
    type(unit_t), pointer :: u
    u => st%u
    u%rpos = 0
    u%rlen = 0
    st%count = st%count - 1
    next_element = st%count >= 0
    if (next_element) then
      st%address = st%address + st%stride
      call text_at(u%rec, st%address, st%b(S_INT))
    else
      st%count = 0
      call io_error(E_EOF)
    end if
  end function next_element

  logical function read_record() result(ok)
    type(unit_t), pointer :: u
    integer :: n, m
    u => st%u
    if (u%internal) then
      ok = next_element()
      if (ok) u%rlen = len(u%rec)
      return
    end if
    call start_reading(u)
    u%rlen = 0
    u%rpos = 0
    u%have = .true.
    if (u%direct) then
      call make_room(u, u%recl)
      u%rlen = receive(u, u%rec(1:u%recl))
      u%nrec = u%nrec + 1
      ok = u%rlen > 0
    else
      do
        if (u%bpos == u%blen) then
          ok = fill(u)
          if (.not. ok) then
            ok = u%rlen > 0                ! last line without a line end
            exit
          end if
        end if
        n = index(u%buf(u%bpos+1:u%blen), achar(10))
        m = n - 1
        if (n == 0) then
          n = u%blen - u%bpos
          m = n
          ok = .false.
        else
          ok = .true.
        end if
        if (m > 0) then
          call make_room(u, u%rlen + m)
          u%rec(u%rlen+1:u%rlen+m) = u%buf(u%bpos+1:u%bpos+m)
          u%rlen = u%rlen + m
        end if
        u%bpos = u%bpos + n
        if (ok) then
          if (u%rlen > 0) then
            if (u%rec(u%rlen:u%rlen) == achar(13)) u%rlen = u%rlen - 1
          end if
          exit
        end if
      end do
    end if
    if (.not. ok) call end_of_file(u)
  end function read_record

  subroutine end_of_file(u)
    type(unit_t), intent(inout) :: u
    u%have = .false.
    u%at_end = .true.
    call io_error(E_EOF)
  end subroutine end_of_file

  ! ---------------------------------------------------------------- statements
  subroutine rt_ionew(line)
    integer, intent(in) :: line
    type(stmt_t), pointer :: s
    allocate (s)
    s%outer => st
    s%line = line
    st => s
  end subroutine rt_ionew

  subroutine finish_statement()            ! iostat=, iomsg=
    type(stmt_t), pointer :: s
    if (st%has(S_STAT)) then
      if (st%err == 0) then
        call set_int(S_STAT, 0)
      else
        call set_int(S_STAT, CODES(st%err))
        call set_text(S_MSG, trim(MESSAGES(st%err)))
      end if
    end if
    if (associated(st%u)) then
      if (st%u%internal) deallocate (st%u)
    end if
    s => st
    st => s%outer
    deallocate (s)
  end subroutine finish_statement

  subroutine rt_ioset(k0, a, b)            ! + 32 for a variable with the type integer(8)
    integer, intent(in) :: k0
    integer(wp), intent(in) :: a, b
    integer :: k
    k = iand(k0, 31)
    st%long(k) = k0 > 31
    st%has(k) = .true.
    st%a(k) = a
    st%b(k) = b
  end subroutine rt_ioset

  subroutine rt_pbegin()                   ! print *
    call rt_ionew(0)
    call rt_ioset(S_UNIT, 6_wp, 0_wp)
    call rt_ioset(S_LIST, 0_wp, 0_wp)
    call begin_transfer(.false.)
  end subroutine rt_pbegin

  subroutine rt_iogo(op)
    integer, intent(in) :: op
    select case (op)
    case (0)
      call begin_transfer(.false.)
      return
    case (1)
      call begin_transfer(.true.)
      return
    case (2)
      call do_open()
    case (3)
      call do_close()
    case (4)
      call do_inquire()
    case (5)
      call do_rewind()
    case (6)
      call do_backspace()
    case (7)
      call do_endfile()
    case (8)
      call do_flush()
    end select
    call finish_statement()
  end subroutine rt_iogo

  subroutine begin_transfer(input)
    logical, intent(in) :: input
    integer :: k
    st%input = input
    st%kind = UNFORMATTED
    if (st%has(S_LIST)) st%kind = LIST
    if (st%has(S_FMT)) st%kind = FORMATTED
    if (st%has(S_ADV)) then
      k = keyword(S_ADV, ['YES', 'NO '])
      st%advance = k /= 2
    end if
    if (st%has(S_INT)) then
      if (.not. begin_internal()) return
    else
      if (.not. begin_external()) return
      if (st%kind == UNFORMATTED) return
    end if
    st%left = st%u%rpos
    if (st%kind /= FORMATTED) return
    st%fmt => text(S_FMT)
    if (fmt_char() /= '(') then
      call io_error(E_FMT)
      return
    end if
    st%again = st%fp
    st%depth = 1
  end subroutine begin_transfer

  logical function begin_internal() result(ok)
    type(unit_t), pointer :: u
    ok = .true.
    allocate (u)
    st%u => u
    u%internal = .true.
    st%address = st%a(S_INT)
    u%rec => text(S_INT)
    if (st%has(S_INTN)) then
      st%stride = st%b(S_INTN)
      st%count = int(st%a(S_INTN)) - 1
      if (st%count < 0) then
        call io_error(E_EOF)
        ok = .false.
        return
      end if
    end if
    if (st%input) then
      u%rlen = len(u%rec)
    else
      u%rec = ' '
    end if
  end function begin_internal

  logical function begin_external() result(ok)
    type(unit_t), pointer :: u
    integer :: n
    character(len=4) :: mark
    ok = .false.
    u => find_unit(int(st%a(S_UNIT)))
    if (.not. associated(u)) then
      call open_default(u)
      if (.not. associated(u)) return
    end if
    st%u => u
    if (.not. merge(u%can_read, u%can_write, st%input)) then
      call io_error(E_ACTION)
      return
    end if
    if ((st%kind == UNFORMATTED) .neqv. u%unformatted) then
      call io_error(E_CONFL)
      return
    end if
    if (u%direct) then
      if (.not. st%has(S_REC)) then
        call io_error(E_MISS)
        return
      end if
      u%nrec = int(st%a(S_REC)) - 1
      call go_to(u, (st%a(S_REC) - 1) * u%recl)
    else
      if (st%has(S_REC) .or. (st%has(S_POS) .and. .not. u%stream)) then
        call io_error(E_CONFL)
        return
      end if
      if (st%has(S_POS)) call go_to(u, st%a(S_POS) - 1)
    end if
    ok = .true.
    if (.not. st%input) then
      call start_writing(u)
      call send_partial(u)                 ! of an outer statement
    else if (.not. u%have) then
      if (st%kind /= UNFORMATTED) then
        ok = read_record()
        return
      end if
      call start_reading(u)
      if (u%stream) return
      if (u%direct) then
        ok = read_record()
        return
      end if
      ok = .false.                         ! unformatted record: length, data, length
      if (receive(u, mark) < 4) then
        call end_of_file(u)
        return
      end if
      n = transfer(mark, n)
      call make_room(u, n)
      u%rpos = 0
      u%rlen = n
      if (receive(u, u%rec(1:n)) < n) then
        call io_error(E_SHORT)
        return
      end if
      n = receive(u, mark)
      ok = .true.
    end if
  end function begin_external

  subroutine rt_pend()                     ! end of the list
    type(unit_t), pointer :: u
    integer :: n
    logical :: ok
    character(len=4) :: mark
    if (st%err == 0 .and. st%kind == FORMATTED) then
      st%tail = .true.
      ok = next_edit()
    end if
    u => st%u
    call set_int(S_SIZE, st%nchar)
    if (.not. associated(u)) then
      continue
    else if (st%err /= 0) then
      if (.not. u%internal) then
        u%have = .false.
        u%rlen = 0
        u%rpos = 0
      end if
    else if (st%input) then
      u%have = .not. st%advance
    else if (u%internal) then
      continue
    else if (st%kind == UNFORMATTED) then
      if (u%direct) then
        ok = end_record()
      else if (.not. u%stream) then
        mark = transfer(u%rlen, mark)
        call send(u, mark)
        call send(u, u%rec(1:u%rlen))
        call send(u, mark)
        u%rlen = 0
        u%rpos = 0
      end if
    else
      if (st%advance) then
        ok = end_record()
      else
        n = max(0, u%rpos - u%rlen)        ! blanks still to come
        call send_partial(u)
        u%rpos = n
        u%part = .true.
      end if
      if (u%terminal) call flush_unit(u)
    end if
    call finish_statement()
  end subroutine rt_pend

  ! ---------------------------------------------------------------- open, close, ...
  function default_name(number) result(name)
    integer, intent(in) :: number
    character(len=:), allocatable :: name
    character(len=12) :: s
    call int_text(number, s)
    name = 'fort.' // trim(s) // NUL
  end function default_name

  subroutine open_default(u)               ! a unit used without open
    type(unit_t), pointer, intent(out) :: u
    if (st%a(S_UNIT) < 0) then
      call io_error(E_UNIT)
    else
      call open_file(u, int(st%a(S_UNIT)), default_name(int(st%a(S_UNIT))), 5, 4)
      if (associated(u)) u%unformatted = st%kind == UNFORMATTED
    end if
  end subroutine open_default

  subroutine do_open()
    type(unit_t), pointer :: u
    character(len=:), allocatable :: name
    character(len=:), pointer :: p
    integer :: number, access, form, status, action, position, i
    integer(wp) :: q
    if (st%has(S_NEWU)) then
      newunits = newunits - 1
      number = newunits
    else if (st%has(S_UNIT)) then
      number = int(st%a(S_UNIT))
    else
      call io_error(E_MISS)
      return
    end if
    u => find_unit(number)
    if (associated(u)) then
      if (.not. st%has(S_FILE)) return     ! already connected: only the modes would change
      call close_unit(u, .false.)
    end if
    access = keyword(S_ACCESS, ['SEQUENTIAL', 'DIRECT    ', 'STREAM    '])
    form = keyword(S_FORM, ['FORMATTED  ', 'UNFORMATTED'])
    if (.not. st%has(S_FORM) .and. access > 1) form = 2
    if (access == 2) then
      if (.not. st%has(S_RECL)) then
        call io_error(E_MISS)
      else if (st%a(S_RECL) <= 0) then
        call io_error(E_MISS)
      end if
    end if
    status = keyword(S_STATUS, ['OLD    ', 'NEW    ', 'REPLACE', 'SCRATCH', 'UNKNOWN'])
    if (.not. st%has(S_STATUS)) status = 5
    action = keyword(S_ACTION, ['READ     ', 'WRITE    ', 'READWRITE'])
    if (.not. st%has(S_ACTION)) action = 4
    position = keyword(S_POSIT, ['ASIS  ', 'REWIND', 'APPEND'])
    if (st%err /= 0) return
    if (st%has(S_FILE)) then
      p => text(S_FILE)
      name = trim(p) // NUL
    else if (status == 4) then
      name = 'DF900000.TMP' // NUL
      do while (os_exists(name))           ! the first free name
        i = 8
        do while (name(i:i) == '9')
          name(i:i) = '0'
          i = i - 1
        end do
        name(i:i) = achar(iachar(name(i:i)) + 1)
      end do
    else
      name = default_name(number)
    end if
    call open_file(u, number, name, status, action)
    if (.not. associated(u)) return
    u%unformatted = form == 2
    u%direct = access == 2
    u%stream = access == 3
    if (st%has(S_RECL)) u%recl = int(st%a(S_RECL))
    if (position == 3) q = os_seek(u%handle, 0_wp, 2)
    call set_int(S_NEWU, number)
  end subroutine do_open

  ! status: 1 old, 2 new, 3 replace, 4 scratch, 5 unknown; action: 1 read, 2 write, 3 both, 4 not given
  subroutine open_file(u, number, name, status, action)
    type(unit_t), pointer, intent(out) :: u
    integer, intent(in) :: number, status, action
    character(len=*), intent(in) :: name
    integer :: h, mode
    logical :: create
    create = status == 3 .or. status == 4
    if (.not. create) then
      if (os_exists(name)) then
        if (status == 2) call io_error(E_EXISTS)
      else
        if (status == 1) call io_error(E_NOFILE)
        create = .true.
      end if
      if (st%err /= 0) return
    end if
    mode = action
    if (create) then
      h = os_open(name, 2, 1)
      if (action == 4) mode = 3
    else if (action < 4) then
      h = os_open(name, action - 1, 0)
    else
      mode = 3                             ! read and write, only read, only write
      h = os_open(name, 2, 0)
      if (h == -1) then
        mode = 1
        h = os_open(name, 0, 0)
      end if
      if (h == -1) then
        mode = 2
        h = os_open(name, 1, 0)
      end if
    end if
    if (h == -1) then
      call io_error(E_OPEN)
      return
    end if
    allocate (u)
    u%number = number
    u%handle = h
    u%can_read = mode /= 2
    u%can_write = mode /= 1
    u%scratch = status == 4
    u%name = name
    call make_room(u, 1)
    u%next => units
    units => u
  end subroutine open_file

  subroutine do_close()
    type(unit_t), pointer :: u
    integer :: k
    k = keyword(S_STATUS, ['KEEP  ', 'DELETE'])
    if (st%err /= 0) return
    u => find_unit(int(st%a(S_UNIT)))
    if (.not. associated(u)) return
    if (.not. u%standard) then
      call close_unit(u, k == 2)
    else if (u%mode == WRITING) then
      call send_partial(u)
      call flush_unit(u)
    end if
  end subroutine do_close

  function positionable() result(u)        ! for rewind, backspace, endfile
    type(unit_t), pointer :: u
    u => find_unit(int(st%a(S_UNIT)))
    if (.not. associated(u)) return        ! unconnected: nothing to do
    if (u%standard .or. u%direct) then
      call io_error(E_CONFL)
      nullify (u)
    end if
  end function positionable

  subroutine do_rewind()
    type(unit_t), pointer :: u
    u => positionable()
    if (associated(u)) call go_to(u, 0_wp)
  end subroutine do_rewind

  subroutine do_endfile()
    type(unit_t), pointer :: u
    u => positionable()
    if (.not. associated(u)) return
    call start_writing(u)
    u%dirty = .true.
    call leave_mode(u)
  end subroutine do_endfile

  subroutine do_flush()
    type(unit_t), pointer :: u
    if (st%has(S_UNIT)) then
      u => find_unit(int(st%a(S_UNIT)))
      if (associated(u)) call flush_unit(u)
    else
      u => units
      do while (associated(u))
        call flush_unit(u)
        u => u%next
      end do
    end if
  end subroutine do_flush

  subroutine do_backspace()
    type(unit_t), pointer :: u
    integer(wp) :: p, q
    integer :: n
    logical :: first
    character(len=4) :: mark
    u => positionable()
    if (.not. associated(u)) return
    if (u%at_end) then                     ! only back over the end of the file
      call reset(u)
      return
    end if
    if (u%mode == WRITING) call leave_mode(u)
    p = position_of(u)
    call reset(u)
    q = os_seek(u%handle, p, 0)
    if (p == 0) return
    if (u%unformatted) then                ! the length is behind the record
      call go_to(u, p - 4)
      n = os_read(u%handle, mark)
      n = transfer(mark, n)
      call go_to(u, max(0_wp, p - n - 8))
      return
    end if
    call need_buffer(u)
    first = .true.
    do while (p > 0)                       ! look for the line end before the record
      n = int(min(p, int(BUFSIZE, kind=wp)))
      p = p - n
      call go_to(u, p)
      n = os_read(u%handle, u%buf(1:n))
      if (first .and. n > 0) then          ! the end of the record itself
        if (u%buf(n:n) == achar(10)) n = n - 1
      end if
      first = .false.
      do while (n > 0)
        if (u%buf(n:n) == achar(10)) exit
        n = n - 1
      end do
      if (n > 0) exit
    end do
    if (p == 0 .and. n <= 0) n = 0
    call go_to(u, p + n)
  end subroutine do_backspace

  subroutine do_inquire()
    type(unit_t), pointer :: u
    character(len=:), pointer :: p
    character(len=:), allocatable :: name
    logical :: exists, there
    integer :: h, k
    integer(wp) :: n
    exists = .false.
    if (st%has(S_FILE)) then               ! by file: is it connected?
      p => text(S_FILE)
      name = trim(p) // NUL
      exists = os_exists(name)
      u => units
      do while (associated(u))
        if (allocated(u%name)) then
          if (same_name(u%name, name)) exit
        end if
        u => u%next
      end do
    else
      u => find_unit(int(st%a(S_UNIT)))
      exists = st%a(S_UNIT) >= 0 .or. associated(u)
    end if
    there = associated(u)
    call set_int(S_EXIST, merge(1, 0, exists))
    call set_int(S_OPENED, merge(1, 0, there))
    if (there) then
      call set_int(S_NUMBER, u%number)
      call set_int(S_NAMED, merge(1, 0, allocated(u%name)))
      if (allocated(u%name)) call set_text(S_NAME, u%name(1:len(u%name)-1))
    else
      call set_int(S_NUMBER, -1)
      call set_int(S_NAMED, 0)
    end if
    if (st%has(S_FSIZE)) then
      n = -1
      if (there) then
        if (.not. u%standard) n = size_of(u)
      else if (exists .and. st%has(S_FILE)) then           ! open it for a moment
        h = os_open(name, 0, 0)
        if (h /= -1) then
          n = os_seek(h, 0_wp, 2)
          call os_close(h)
        end if
      end if
      call set_long(S_FSIZE, n)
    end if
    if (st%has(S_FPOS)) then
      n = 0
      if (there) then
        if (u%stream) n = position_of(u) + 1
      end if
      call set_long(S_FPOS, n)
    end if
    k = 0
    if (there) k = u%nrec + 1
    call set_long(S_NEXTR, int(k, kind=wp))
    k = -1
    if (there) k = merge(u%recl, 1073741824, u%direct)
    call set_long(S_QRECL, int(k, kind=wp))
    if (.not. there) then
      call set_text(S_ACCESS, 'UNDEFINED')
      call set_text(S_FORM, 'UNDEFINED')
      call set_text(S_ACTION, 'UNDEFINED')
      return
    end if
    if (u%direct) then
      call set_text(S_ACCESS, 'DIRECT')
    else if (u%stream) then
      call set_text(S_ACCESS, 'STREAM')
    else
      call set_text(S_ACCESS, 'SEQUENTIAL')
    end if
    if (u%unformatted) call set_text(S_FORM, 'UNFORMATTED')
    if (.not. u%unformatted) call set_text(S_FORM, 'FORMATTED')
    if (.not. u%can_write) then
      call set_text(S_ACTION, 'READ')
    else if (.not. u%can_read) then
      call set_text(S_ACTION, 'WRITE')
    else
      call set_text(S_ACTION, 'READWRITE')
    end if
  end subroutine do_inquire

  logical function same_name(a, b)
    character(len=*), intent(in) :: a, b
    integer :: i
    same_name = len(a) == len(b)
    do i = 1, len(a)
      if (.not. same_name) return
      same_name = upper(a(i:i)) == upper(b(i:i))
    end do
  end function same_name

  ! ---------------------------------------------------------------- format
  character(len=1) function fmt_char()     ! the next one that is not blank, in upper case, or 0
    do while (st%fp <= len(st%fmt))
      fmt_char = st%fmt(st%fp:st%fp)
      st%fp = st%fp + 1
      if (fmt_char == ' ') cycle
      if (fmt_char >= 'a') fmt_char = upper(fmt_char)
      return
    end do
    fmt_char = NUL
  end function fmt_char

  logical function fmt_number(k)           ! unsigned
    integer, intent(out) :: k
    integer :: save
    character(len=1) :: c
    k = 0
    fmt_number = .false.
    do
      save = st%fp
      c = fmt_char()
      if (c < '0' .or. c > '9') exit
      k = 10 * k + iachar(c) - 48
      fmt_number = .true.
    end do
    st%fp = save
  end function fmt_number

  logical function fmt_next_is(c)          ! then it is skipped
    character(len=1), intent(in) :: c
    integer :: save
    save = st%fp
    fmt_next_is = fmt_char() == c
    if (.not. fmt_next_is) st%fp = save
  end function fmt_next_is

  ! advances to the next data edit descriptor and obeys the others. false: error or, at the end of
  ! the list, nothing more to do
  logical function next_edit() result(ok)
    character(len=1) :: c, sign
    integer :: n, k
    logical :: number, more
    ok = .false.
    if (st%rep > 0) then
      if (st%tail) return
      st%rep = st%rep - 1
      ok = .true.
      return
    end if
    do while (st%err == 0)
      c = fmt_char()
      select case (c)
      case (',')
        cycle
      case (')')
        if (.not. close_group()) return
        cycle
      case (':')
        if (st%tail) return
        cycle
      case ("'", '"')
        call literal(c)
        cycle
      end select
      n = 1
      number = .false.
      if (c == '*') then                   ! *( ... )
        if (.not. fmt_next_is('(')) exit
        if (.not. open_group(-1)) exit
        cycle
      end if
      sign = ' '
      if (c == '+' .or. c == '-') then
        sign = c
        c = fmt_char()
      end if
      if (c >= '0' .and. c <= '9') then
        st%fp = st%fp - 1
        number = fmt_number(n)
        c = fmt_char()
      end if
      if (sign /= ' ' .and. (.not. number .or. c /= 'P')) exit
      select case (c)
      case ('(')
        if (.not. open_group(n)) exit
      case ('/')
        do k = 1, max(n, 1)
          if (.not. next_record()) return
        end do
      case ('X')
        st%u%rpos = st%u%rpos + n
      case ('P')
        st%scale = n
        if (sign == '-') st%scale = -n
      case ('T')
        if (number) exit
        if (fmt_next_is('L')) then
          if (.not. fmt_number(n)) exit
          st%u%rpos = max(st%u%rpos - n, st%left)
        else if (fmt_next_is('R')) then
          if (.not. fmt_number(n)) exit
          st%u%rpos = st%u%rpos + n
        else
          if (.not. fmt_number(n)) exit
          if (n < 1) exit
          st%u%rpos = st%left + n - 1
        end if
      case ('S')
        st%plus = fmt_next_is('P')
        if (.not. st%plus) more = fmt_next_is('S')
      case ('R')
        if (.not. fmt_next_is('N')) exit   ! only the default rounding to nearest
      case default
        if (c == 'B') then
          if (fmt_next_is('N')) cycle
        else if (c == 'D') then
          if (fmt_next_is('P')) cycle
        end if
        if (index('IFEGALDBOZ', c) == 0) exit
        if (st%tail) return
        if (.not. data_edit(c, n)) exit
        ok = .true.
        return
      end select
    end do
    call io_error(E_FMT)
  end function next_edit

  logical function data_edit(c, n) result(ok)
    character(len=1), intent(in) :: c
    integer, intent(in) :: n
    ok = .false.
    st%used = .true.
    st%typ = c
    if (c == 'E') then
      if (fmt_next_is('N')) then
        st%typ = 'N'
      else if (fmt_next_is('S')) then
        st%typ = 'S'
      end if
    end if
    st%d = -1
    st%e = -1
    if (.not. fmt_number(st%w)) then
      if (c /= 'A' .and. c /= 'L') return
      st%w = merge(-1, 1, c == 'A')
    end if
    if (fmt_next_is('.')) then
      if (.not. fmt_number(st%d)) return
      if (c /= 'I') then
        if (fmt_next_is('E')) then
          if (.not. fmt_number(st%e)) return
        end if
      end if
    else if (c == 'F' .or. c == 'E' .or. c == 'D') then
      return
    end if
    if (n < 1) return
    st%rep = n - 1
    ok = .true.
  end function data_edit

  subroutine literal(quote)
    character(len=1), intent(in) :: quote
    integer :: i
    if (.not. st%input) then
      do
        i = st%fp
        do while (i <= len(st%fmt))
          if (st%fmt(i:i) == quote) exit
          i = i + 1
        end do
        if (i > len(st%fmt)) exit
        call put(st%fmt(st%fp:i-1))
        st%fp = i + 1
        if (st%fp > len(st%fmt)) return
        if (st%fmt(st%fp:st%fp) /= quote) return
        call put(quote)
        st%fp = st%fp + 1
      end do
    end if
    call io_error(E_FMT)
  end subroutine literal

  logical function open_group(n)           ! n = -1: *(
    integer, intent(in) :: n
    open_group = .false.
    if (st%depth >= MAXDEPTH .or. n == 0) return
    open_group = .true.
    st%depth = st%depth + 1
    st%start(st%depth) = st%fp
    st%times(st%depth) = n
    if (st%depth == 2) then
      st%again = st%fp
      st%again_times = n
    end if
  end function open_group

  logical function close_group()           ! false: stop here
    integer :: k
    close_group = .false.
    k = st%depth
    if (k > 1) then
      close_group = .true.
      if (st%times(k) < 0) then
        if (.not. st%used) call io_error(E_NODATA)
        st%used = .false.
        st%fp = st%start(k)
      else
        st%times(k) = st%times(k) - 1
        if (st%times(k) == 0) then
          st%depth = k - 1
        else
          st%fp = st%start(k)
        end if
      end if
      return
    end if
    if (st%tail) return                    ! the end of the format
    if (.not. st%used) then
      call io_error(E_NODATA)
      return
    end if
    st%used = .false.
    if (.not. next_record()) return
    close_group = .true.
    st%fp = st%again
    if (st%again_times /= 0) then
      st%depth = 2
      st%start(2) = st%again
      st%times(2) = st%again_times
    end if
  end function close_group

  ! ---------------------------------------------------------------- output items
  ! is there something to do? formatted: finds the edit descriptor, which must be one of types
  logical function item(types) result(ok)
    character(len=*), intent(in) :: types
    ok = .false.
    if (st%err /= 0) return
    if (st%kind == FORMATTED) then
      if (.not. next_edit()) return
      if (index(types, st%typ) == 0) then
        call io_error(E_TYPE)
        return
      end if
    end if
    ok = .true.
  end function item

  subroutine raw(s)                        ! unformatted
    character(len=*), intent(in) :: s
    if (st%u%stream) then
      call send(st%u, s)
    else
      call put(s)
    end if
  end subroutine raw

  subroutine rt_pstr(s)
    character(len=*), intent(in) :: s
    integer :: n
    if (.not. item('AG')) return
    n = max(len(s), 0)
    select case (st%kind)
    case (UNFORMATTED)
      call raw(s(1:n))
    case (LIST)
      if (.not. st%after_text) call put(' ')
      st%after_text = .true.
      call put(s(1:n))
    case (FORMATTED)
      if (st%w > 0) then
        call fill_with(' ', st%w - n)
        n = min(n, st%w)
      end if
      call put(s(1:n))
    end select
  end subroutine rt_pstr

  subroutine separate()                    ! before a non-character item
    st%after_text = .false.
    call put(' ')
  end subroutine separate

  subroutine rt_plog(v)
    integer, intent(in) :: v
    character(len=4) :: bytes
    if (.not. item('LG')) return
    select case (st%kind)
    case (UNFORMATTED)
      bytes = transfer(v, bytes)
      call raw(bytes)
      return
    case (LIST)
      call separate()
    case (FORMATTED)
      call fill_with(' ', st%w - 1)
    end select
    call put(merge('T', 'F', v /= 0))
  end subroutine rt_plog

  subroutine rt_pint(v)
    integer, intent(in) :: v
    character(len=12) :: s
    character(len=4) :: bytes
    if (.not. item('IGBOZ')) return
    select case (st%kind)
    case (UNFORMATTED)
      bytes = transfer(v, bytes)
      call raw(bytes)
    case (LIST)
      call int_text(v, s)
      call separate()
      call fill_with(' ', 11 - len_trim(s))
      call put(trim(s))
    case (FORMATTED)
      if (st%typ == 'I' .or. st%typ == 'G') then
        call int_text(v, s)
        call edit_int(trim(s))
      else
        call edit_bits([v, 0])
      end if
    end select
  end subroutine rt_pint

  subroutine rt_plong(v)
    integer(8), intent(in) :: v
    character(len=20) :: s
    character(len=8) :: bytes
    integer :: w(2)
    if (.not. item('IGBOZ')) return
    if (st%kind == UNFORMATTED) then
      bytes = transfer(v, bytes)
      call raw(bytes)
    else if (st%kind == FORMATTED .and. index('BOZ', st%typ) > 0) then
      w = transfer(v, w)
      call edit_bits(w)
    else
      call long_text(v, s)
      if (st%kind == LIST) then
        call separate()
        call fill_with(' ', 20 - len_trim(s))
        call put(trim(s))
      else
        call edit_int(trim(s))
      end if
    end if
  end subroutine rt_plong

  subroutine long_text(v, s)               ! left-justified
    integer(8), intent(in) :: v
    character(len=20), intent(out) :: s
    integer(8) :: q, r
    integer :: k, i, part
    character(len=20) :: t
    q = v
    if (q > 0) q = -q
    i = 20
    do                                     ! nine digits at a time
      r = q / 1000000000_8
      part = int(r * 1000000000_8 - q)
      q = r
      do k = 1, 9
        t(i:i) = achar(48 + mod(part, 10))
        part = part / 10
        i = i - 1
        if (part == 0 .and. q == 0) exit
      end do
      if (q == 0) exit
    end do
    if (v < 0) then
      t(i:i) = '-'
      i = i - 1
    end if
    s = t(i+1:20)
  end subroutine long_text

  subroutine edit_int(s)                   ! I and G; s: the number with its sign if it is negative
    character(len=*), intent(in) :: s
    character(len=1) :: sign
    integer :: first
    sign = NUL
    if (st%plus) sign = '+'
    first = 1
    if (s(1:1) == '-') then
      sign = '-'
      first = 2
    end if
    if (st%typ == 'G') st%d = -1
    call put_digits(sign, s(first:), s == '0')
  end subroutine edit_int

  subroutine edit_bits(w)                  ! B, O and Z
    integer, intent(in) :: w(2)
    character(len=64) :: s
    integer :: v(2), n, i, k
    n = 1
    if (st%typ == 'O') n = 3
    if (st%typ == 'Z') n = 4
    v = w
    i = 64
    do
      k = iand(v(1), ishft(1, n) - 1)
      s(i:i) = achar(merge(48, 55, k < 10) + k)
      v(1) = ior(ishft(v(1), -n), ishft(v(2), 32 - n))
      v(2) = ishft(v(2), -n)
      if (v(1) == 0 .and. v(2) == 0) exit
      i = i - 1
    end do
    call put_digits(NUL, s(i:64), i == 64 .and. s(64:64) == '0')
  end subroutine edit_bits

  subroutine put_digits(sign, s, zero)
    character(len=1), intent(in) :: sign
    character(len=*), intent(in) :: s
    logical, intent(in) :: zero
    integer :: extra, n
    if (zero .and. st%d == 0) then         ! Iw.0 shows zero as blanks
      call fill_with(' ', merge(1, st%w, st%w == 0))
      return
    end if
    extra = max(0, st%d - len(s))
    n = extra + len(s)
    if (sign /= NUL) n = n + 1
    if (st%w > 0) then
      if (n > st%w) then
        call fill_with('*', st%w)
        return
      end if
      call fill_with(' ', st%w - n)
    end if
    if (sign /= NUL) call put(sign)
    call fill_with('0', extra)
    call put(s)
  end subroutine put_digits

  subroutine rt_pr4(x)
    real(8), intent(in) :: x
    call put_real(x, 9, 2)
  end subroutine rt_pr4

  subroutine rt_pr8(x)
    real(8), intent(in) :: x
    call put_real(x, 17, 3)
  end subroutine rt_pr8

  subroutine put_real(x, nd, ew)           ! significant digits and exponent digits of its kind
    real(8), intent(in) :: x
    integer, intent(in) :: nd, ew
    character(len=8) :: bytes8
    character(len=4) :: bytes4
    character(len=40) :: s
    integer :: n
    if (.not. item('FEDSNG')) return
    select case (st%kind)
    case (UNFORMATTED)
      if (nd == 17) then
        bytes8 = transfer(x, bytes8)
        call raw(bytes8)
      else
        bytes4 = transfer(real(x), bytes4)
        call raw(bytes4)
      end if
    case (LIST)
      call separate()
      call real_text(x, nd, ew, .false., s, n)
      call fill_with(' ', nd + ew + 5 - n)
      call put(s(1:n))
    case (FORMATTED)
      call edit_real(x, nd, ew)
    end select
  end subroutine put_real

  integer function class_of(x)             ! 0 finite, 1 infinite, 2 NaN
    real(8), intent(in) :: x
    integer :: w(2)
    w = transfer(x, w)
    class_of = 0
    if (iand(w(2), 2146435072) /= 2146435072) return
    class_of = 2
    if (w(1) == 0 .and. iand(w(2), 1048575) == 0) class_of = 1
  end function class_of

  logical function negative(x)             ! the sign bit
    real(8), intent(in) :: x
    integer :: w(2)
    w = transfer(x, w)
    negative = w(2) < 0
  end function negative

  ! as in list-directed output, with trailing blanks in place of an exponent
  subroutine real_text(x, nd, ew, longer, s, n)
    real(8), intent(in) :: x
    integer, intent(in) :: nd, ew
    logical, intent(in) :: longer          ! E form with one more digit
    character(len=*), intent(out) :: s
    integer, intent(out) :: n
    integer :: k, e, decimals
    n = 0
    s = ' '
    if (negative(x) .and. class_of(x) < 2) call add('-')
    select case (class_of(x))
    case (1)
      s(n+1:) = 'Infinity'
      n = n + 8
      return
    case (2)
      s = 'NaN'
      n = 3
      return
    end select
    call to_decimal(x, dec)
    call round_decimal(dec, nd)
    if (dec%n == 0) dec%e = 0
    if (dec%e >= 0 .and. dec%e <= nd) then
      decimals = nd - dec%e
      if (dec%n == 0) decimals = nd - 1
      if (dec%e == 0) call add('0')
      call add_digits(0, dec%e)
      call add('.')
      call add_digits(dec%e, decimals)
      n = n + ew + 2
      return
    end if
    if (longer) then
      call to_decimal(x, dec)
      call round_decimal(dec, nd + 1)
    end if
    call add_digits(0, 1)
    call add('.')
    call add_digits(1, merge(nd, nd - 1, longer))
    call add('E')
    e = dec%e - 1
    call add(merge('-', '+', e < 0))
    e = abs(e)
    do k = ew, 1, -1
      s(n+k:n+k) = achar(48 + mod(e, 10))
      e = e / 10
    end do
    n = n + ew
  contains
    subroutine add(c)
      character(len=1), intent(in) :: c
      n = n + 1
      s(n:n) = c
    end subroutine add
    subroutine add_digits(from, count)
      integer, intent(in) :: from, count
      integer :: i
      do i = from, from + count - 1
        call add(digit_of(dec, i))
      end do
    end subroutine add_digits
  end subroutine real_text

  subroutine edit_real(x, nd, ew)
    real(8), intent(in) :: x
    integer, intent(in) :: nd, ew
    character(len=1) :: sign
    character(len=40) :: s
    integer :: n, d, e
    sign = NUL
    if (st%plus) sign = '+'
    if (negative(x)) sign = '-'
    if (class_of(x) /= 0) then
      call edit_special(sign, class_of(x) == 2)
      return
    end if
    if (st%typ == 'F') then
      call to_decimal(x, dec)
      dec%e = dec%e + st%scale
      call round_decimal(dec, dec%e + st%d)
      call put_fixed(sign, st%w, st%d, 0)
      return
    else if (st%typ /= 'G') then
      call put_exp(x, sign, st%w, st%d, st%e)
      return
    end if
    if (st%d <= 0 .and. st%w == 0 .and. st%d /= 0) then    ! G0
      call real_text(x, nd, ew, .false., s, n)
      if (dec%e < 0 .or. dec%e > nd) then
        call put_exp(x, sign, st%w, nd, 0)
      else
        call put(trim(s))
      end if
      return
    end if
    d = st%d
    if (d < 0) then
      call io_error(E_FMT)
      return
    end if
    if (d == 0) then
      d = 1
      st%d = 1
    end if
    call to_decimal(x, dec)
    n = d - 1                              ! decimals
    if (dec%n > 0) then
      call round_decimal(dec, d)
      n = d - dec%e
      if (n < 0 .or. dec%e < 0) then
        e = st%e
        if (st%w == 0 .and. e < 0) e = 0
        call put_exp(x, sign, st%w, d, e)
        return
      end if
    end if
    if (st%w == 0) then
      call put_fixed(sign, 0, n, 0)
    else
      e = 4                                ! blanks in place of the exponent
      if (st%e >= 0) e = st%e + 2
      if (st%w <= e) then
        call fill_with('*', st%w)
      else
        call put_fixed(sign, st%w - e, n, e)
      end if
    end if
  end subroutine edit_real

  subroutine edit_special(sign, nan)       ! Infinity and NaN
    character(len=1), intent(in) :: sign
    logical, intent(in) :: nan
    character(len=8) :: s
    character(len=1) :: c
    integer :: n
    c = sign
    n = 3
    if (nan) then
      s = 'NaN'
      c = NUL
    else
      s = 'Infinity'
      if (st%w > 8 .or. (st%w == 8 .and. c == NUL)) n = 8  ! the long form if there is room
    end if
    if (st%w > 0) then
      if (c == '+' .and. n + 1 > st%w) c = NUL             ! the plus sign may be left out
      if (n + merge(0, 1, c == NUL) > st%w) then
        call fill_with('*', st%w)
        return
      end if
      call fill_with(' ', st%w - n - merge(0, 1, c == NUL))
    end if
    if (c /= NUL) call put(c)
    call put(s(1:n))
  end subroutine edit_special

  ! chooses the blanks in front; width counts all but an optional zero. false: stars were written
  logical function put_front(sign, w, width, zero, needed) result(ok)
    character(len=1), intent(in) :: sign
    integer, intent(in) :: w, width
    logical, intent(inout) :: zero         ! a zero in front of the point?
    logical, intent(in) :: needed          ! it cannot be left out
    integer :: n
    ok = .true.
    n = width
    if (sign /= NUL) n = n + 1
    if (zero) n = n + 1
    if (st%w > 0) then
      if (n > w .and. zero .and. .not. needed) then
        zero = .false.
        n = n - 1
      end if
      if (n > w) then
        call fill_with('*', st%w)
        ok = .false.
        return
      end if
      call fill_with(' ', w - n)
    end if
    if (sign /= NUL) call put(sign)
    if (zero) call put('0')
  end function put_front

  subroutine put_dec(from, count)          ! digits of dec
    integer, intent(in) :: from, count
    character(len=40) :: s
    integer :: i, n
    n = 0
    do i = from, from + count - 1
      n = n + 1
      s(n:n) = digit_of(dec, i)
      if (n == len(s)) then
        call put(s)
        n = 0
      end if
    end do
    call put(s(1:n))
  end subroutine put_dec

  subroutine put_fixed(sign, w, d, blanks) ! dec with d decimals
    character(len=1), intent(in) :: sign
    integer, intent(in) :: w, d, blanks
    integer :: n
    logical :: zero
    if (dec%n == 0) dec%e = 0
    n = max(dec%e, 0)                      ! digits before the point
    zero = n == 0
    if (st%w == 0 .and. d > 0 .and. st%typ == 'F') zero = .false.
    if (.not. put_front(sign, w, n + d + 1, zero, d == 0)) return
    call put_dec(0, n)
    call put('.')
    call put_dec(dec%e, d)
    call fill_with(' ', blanks)
  end subroutine put_fixed

  subroutine put_exp(x, sign, w, d, e)     ! E, D, ES, EN and G
    real(8), intent(in) :: x
    character(len=1), intent(in) :: sign
    integer, intent(in) :: w, d, e
    integer :: before, decimals, keep, k, n, i, old
    character(len=24) :: s
    logical :: zero
    call to_decimal(x, dec)
    decimals = d
    select case (st%typ)
    case ('N')
      call engineering(before)
      old = dec%e
      call round_decimal(dec, before + d)
      if (dec%e /= old) call engineering(before)
    case ('S')
      before = 1
      call round_decimal(dec, d + 1)
    case default
      before = st%scale
      if (before <= 0) then                ! 0.00ddd
        keep = max(d + before, 0)
      else                                 ! that many digits before the point
        keep = d + 1
        decimals = d - before + 1
        if (decimals < 0) then
          call fill_with('*', st%w)
          return
        end if
      end if
      call round_decimal(dec, keep)
    end select
    k = 0
    if (dec%n > 0) k = dec%e - before
    ! --- exponent
    s(1:1) = merge('D', 'E', st%typ == 'D')
    i = 2
    n = e
    if (e < 0) then                        ! not given: E+dd or +ddd
      n = 2
      if (abs(k) > 99) then
        n = 3
        i = 1
      end if
    else if (e == 0) then                  ! as many digits as necessary
      n = 1
      if (abs(k) > 9) n = 2
      if (abs(k) > 99) n = 3
    end if
    s(i:i) = merge('-', '+', k < 0)
    k = abs(k)
    n = min(n, 20)
    do keep = i + n, i + 1, -1
      s(keep:keep) = achar(48 + mod(k, 10))
      k = k / 10
    end do
    if (k /= 0) then                       ! does not fit
      call fill_with('*', st%w)
      return
    end if
    n = i + n
    zero = before <= 0
    if (.not. put_front(sign, w, max(before, 0) + decimals + 1 + n, zero, .false.)) return
    call put_dec(0, before)
    call put('.')
    call put_dec(before, decimals)
    call put(s(1:n))
  contains
    subroutine engineering(k)              ! digits before the point
      integer, intent(out) :: k
      k = 1
      if (dec%n > 0) k = 1 + modulo(dec%e - 1, 3)
    end subroutine engineering
  end subroutine put_exp

  ! complex numbers: list-directed (re,im), otherwise two reals
  subroutine rt_pcpx(address, size)        ! size: bytes of a part
    integer(wp), intent(in) :: address
    integer, intent(in) :: size
    character(len=40) :: s
    character(len=80) :: t
    integer :: n, m, k, nd, ew
    if (st%err /= 0) return
    nd = merge(17, 9, size == 8)
    ew = merge(3, 2, size == 8)
    if (st%kind /= LIST) then
      call put_real(part(0), nd, ew)
      call put_real(part(1), nd, ew)
      return
    end if
    call separate()
    t = '('
    m = 1
    do k = 0, 1
      call real_text(part(k), nd, ew, .true., s, n)
      n = len_trim(s)
      t(m+1:m+n) = s(1:n)
      m = m + n + 1
      t(m:m) = merge(',', ')', k == 0)
    end do
    call fill_with(' ', 2 * (nd + ew) + 13 - m)
    call put(t(1:m))
  contains
    real(8) function part(k)
      integer, intent(in) :: k
      real(4), pointer :: p4
      real(8), pointer :: p8
      if (size == 8) then
        call double_at(p8, address + 8 * k)
        part = p8
      else
        call real_at(p4, address + 4 * k)
        part = p4
      end if
    end function part
  end subroutine rt_pcpx

  ! ---------------------------------------------------------------- input items
  subroutine field(first, n)               ! the next w characters: n of them exist, from first on
    integer, intent(out) :: first, n
    type(unit_t), pointer :: u
    u => st%u
    first = u%rpos + 1
    n = max(0, u%rlen - u%rpos)
    u%rpos = u%rpos + st%w
    if (n >= st%w) then
      n = st%w
    else if (.not. st%advance) then
      st%short = .true.
    end if
    st%nchar = st%nchar + n
  end subroutine field

  subroutine check_short()
    if (st%short) call io_error(E_EOR)
  end subroutine check_short

  logical function number_field(first, n) result(ok)      ! a comma ends it early
    integer, intent(out) :: first, n
    integer :: k
    ok = st%w > 0
    first = 1
    n = 0
    if (.not. ok) then
      call io_error(E_FMT)
      return
    end if
    call field(first, n)
    if (n == 0) return
    k = index(st%u%rec(first:first+n-1), ',')
    if (k == 0) return
    st%short = .false.
    st%u%rpos = first + k - 1
    n = k - 1
  end function number_field

  logical function raw_in(s) result(ok)    ! unformatted
    character(len=*), intent(inout) :: s
    type(unit_t), pointer :: u
    integer :: n
    u => st%u
    n = len(s)
    if (u%stream) then
      ok = receive(u, s) == n
      if (.not. ok) call io_error(E_EOF)
    else
      u%rpos = u%rpos + n
      ok = u%rpos <= u%rlen
      if (ok .and. n > 0) s = u%rec(u%rpos-n+1:u%rpos)
      if (.not. ok) call io_error(E_SHORT)
    end if
  end function raw_in

  ! the text of the next value; false: the item keeps its value
  logical function value_text(first, n, types) result(ok)
    integer, intent(out) :: first, n
    character(len=*), intent(in) :: types
    first = 1
    n = 0
    ok = item(types)
    if (.not. ok) return
    if (st%kind == LIST) then
      ok = next_value()
      if (ok) call token(first, n)
    else if (types == 'LG') then
      call field(first, n)
    else
      ok = number_field(first, n)
    end if
  end function value_text

  subroutine rt_rint(v)
    integer, intent(inout) :: v
    integer(8) :: k
    integer :: w(2), first, n
    character(len=4) :: bytes
    if (st%kind == UNFORMATTED .and. st%err == 0) then
      if (raw_in(bytes)) v = transfer(bytes, v)
      return
    end if
    if (.not. value_text(first, n, 'IGBOZ')) return
    if (.not. short_int(st%u%rec(first:first+n-1), v)) then
      if (.not. to_long(st%u%rec(first:first+n-1), .false., k)) return
      w = transfer(k, w)
      v = w(1)
    end if
    call check_short()
  end subroutine rt_rint

  logical function short_int(s, v) result(ok)              ! the usual case: up to 9 decimal digits
    character(len=*), intent(in) :: s
    integer, intent(inout) :: v
    integer :: i, k, n
    logical :: minus
    ok = .false.
    if (st%kind == FORMATTED) then
      if (st%typ /= 'I' .and. st%typ /= 'G') return
    end if
    i = 1
    do while (i <= len(s))
      if (s(i:i) /= ' ') exit
      i = i + 1
    end do
    if (i > len(s)) return
    minus = s(i:i) == '-'
    if (minus .or. s(i:i) == '+') i = i + 1
    n = len(s) + 1 - i
    if (n < 1 .or. n > 9) return
    k = 0
    do i = i, len(s)
      if (s(i:i) < '0' .or. s(i:i) > '9') return
      k = 10 * k + iachar(s(i:i)) - 48
    end do
    v = merge(-k, k, minus)
    ok = .true.
  end function short_int

  subroutine rt_rlong(v)
    integer(8), intent(inout) :: v
    integer(8) :: k
    integer :: first, n
    character(len=8) :: bytes
    if (st%kind == UNFORMATTED .and. st%err == 0) then
      if (raw_in(bytes)) v = transfer(bytes, v)
      return
    end if
    if (.not. value_text(first, n, 'IGBOZ')) return
    if (.not. to_long(st%u%rec(first:first+n-1), .true., k)) return
    v = k
    call check_short()
  end subroutine rt_rlong

  ! blanks are ignored, an empty field is zero; the value must fit into 32 or 64 bits
  logical function to_long(s, long, v) result(ok)
    character(len=*), intent(in) :: s
    logical, intent(in) :: long
    integer(8), intent(out) :: v
    integer :: i, k, base, digits
    integer(8) :: limit
    logical :: minus, signed
    character(len=1) :: c
    ok = .false.
    v = 0
    base = 10
    if (st%kind == FORMATTED) then
      if (st%typ == 'B') base = 2
      if (st%typ == 'O') base = 8
      if (st%typ == 'Z') base = 16
    end if
    minus = .false.
    signed = .false.
    digits = 0
    ! v is counted down: there are more negative numbers
    limit = -huge(limit) - 1
    if (.not. long) limit = -4294967295_8                  ! all bits
    if (.not. long .and. base == 10) limit = -2147483648_8
    do i = 1, len(s)
      c = upper(s(i:i))
      if (c == ' ' .or. c == TAB) cycle
      if (c == '+' .or. c == '-') then
        if (signed .or. digits > 0) exit
        signed = .true.
        minus = c == '-'
        cycle
      end if
      k = iachar(c) - 48
      if (k > 9) k = k - 7
      if (k > 9 .and. c < 'A') exit
      if (k < 0 .or. k >= base) exit
      digits = digits + 1
      if (long .and. base /= 10) then                      ! bits
        if (lost_bits(v, base)) then
          call io_error(E_OVER)
          return
        end if
        v = v * base + k
      else
        if (v < (limit + k) / base) then
          call io_error(E_OVER)
          return
        end if
        v = v * base - k
      end if
    end do
    if (i <= len(s) .or. (signed .and. digits == 0)) then
      call io_error(E_VALUE)
      return
    end if
    ok = .true.
    if (long .and. base /= 10) then
      if (minus) v = -v
    else if (.not. minus) then
      if (base == 10 .and. v == limit) then
        call io_error(E_OVER)
        ok = .false.
      else
        v = -v
      end if
    end if
  end function to_long

  logical function lost_bits(v, base)      ! v * base does not fit into 64 bits
    integer(8), intent(in) :: v
    integer, intent(in) :: base
    integer :: w(2)
    w = transfer(v, w)
    select case (base)
    case (2)
      lost_bits = ishft(w(2), -31) /= 0
    case (8)
      lost_bits = ishft(w(2), -29) /= 0
    case default
      lost_bits = ishft(w(2), -28) /= 0
    end select
  end function lost_bits

  subroutine rt_rlog(v)
    integer, intent(inout) :: v
    integer :: first, n, i
    character(len=4) :: bytes
    character(len=1) :: c
    if (st%kind == UNFORMATTED .and. st%err == 0) then
      if (raw_in(bytes)) v = transfer(bytes, v)
      return
    end if
    if (.not. value_text(first, n, 'LG')) return
    c = 'F'                                ! an empty field
    do i = first, first + n - 1
      c = upper(st%u%rec(i:i))
      if (c /= ' ') exit
      c = 'F'
    end do
    if (c == '.') then
      c = ' '
      if (i < first + n - 1) c = upper(st%u%rec(i+1:i+1))
    end if
    if (c /= 'F' .and. c /= 'T') then
      call io_error(E_VALUE)
      return
    end if
    v = merge(1, 0, c == 'T')
    call check_short()
  end subroutine rt_rlog

  logical function real_value(single, w) result(ok)
    logical, intent(in) :: single
    integer, intent(out) :: w(2)
    integer :: first, n
    w = 0
    ok = value_text(first, n, 'FEDSNG')
    if (.not. ok) return
    if (st%kind == LIST) then
      call text_to_real(st%u%rec(first:first+n-1), 0, 0, single, w, ok)
    else
      call text_to_real(st%u%rec(first:first+n-1), max(st%d, 0), st%scale, single, w, ok)
    end if
    if (.not. ok) call io_error(E_VALUE)
  end function real_value

  subroutine rt_rr4(v)
    integer, intent(inout) :: v            ! the bits
    integer :: w(2)
    character(len=4) :: bytes
    if (st%kind == UNFORMATTED .and. st%err == 0) then
      if (raw_in(bytes)) v = transfer(bytes, v)
      return
    end if
    if (.not. real_value(.true., w)) return
    v = w(1)
    call check_short()
  end subroutine rt_rr4

  subroutine rt_rr8(v)
    integer, intent(inout) :: v(2)
    integer :: w(2)
    character(len=8) :: bytes
    if (st%kind == UNFORMATTED .and. st%err == 0) then
      if (raw_in(bytes)) v = transfer(bytes, v)
      return
    end if
    if (.not. real_value(.false., w)) return
    v = w
    call check_short()
  end subroutine rt_rr8

  subroutine rt_rcpx(address, size)
    integer(wp), intent(in) :: address
    integer, intent(in) :: size
    integer, pointer :: p
    type(unit_t), pointer :: u
    integer :: k, n, w(2)
    logical :: ok
    if (st%err /= 0) return
    if (st%kind /= LIST) then
      do k = 0, 1
        call int_at(p, address + size * k)
        if (size == 8) call read_double(p)
        if (size /= 8) call rt_rr4(p)
      end do
      return
    end if
    if (.not. next_value()) return
    u => st%u
    ok = u%rec(u%rpos+1:u%rpos+1) == '('
    do k = 0, 1
      if (.not. ok) exit
      u%rpos = u%rpos + 1
      n = index(u%rec(u%rpos+1:u%rlen), merge(',', ')', k == 0))
      ok = n > 0
      if (.not. ok) exit
      call text_to_real(u%rec(u%rpos+1:u%rpos+n-1), 0, 0, size /= 8, w, ok)
      if (.not. ok) exit
      call int_at(p, address + size * k)
      p = w(1)
      if (size == 8) then
        call int_at(p, address + size * k + 4)
        p = w(2)
      end if
      u%rpos = u%rpos + n - 1
    end do
    if (.not. ok) call io_error(E_VALUE)
    if (ok) u%rpos = u%rpos + 1
  contains
    subroutine read_double(p)
      integer, pointer, intent(in) :: p
      integer, pointer :: q
      integer :: v(2)
      call int_at(q, address + size * k + 4)
      v = [p, q]
      call rt_rr8(v)
      p = v(1)
      q = v(2)
    end subroutine read_double
  end subroutine rt_rcpx

  subroutine rt_rstr(s)
    character(len=*), intent(inout) :: s
    type(unit_t), pointer :: u
    integer :: first, n, skip
    logical :: ok
    if (st%err /= 0) return
    u => st%u
    select case (st%kind)
    case (UNFORMATTED)
      ok = raw_in(s)
    case (LIST)
      if (.not. next_value()) return
      if (u%rec(u%rpos+1:u%rpos+1) == "'" .or. u%rec(u%rpos+1:u%rpos+1) == '"') then
        call quoted(s)
      else
        call token(first, n)
        s = u%rec(first:first+n-1)
      end if
    case (FORMATTED)
      if (.not. item('AG')) return
      if (st%w > 0) then
        call field(first, n)
        skip = max(0, st%w - len(s))       ! wider than the variable: the last characters
        n = max(0, n - skip)
        s = u%rec(first+skip:first+skip+n-1)
      else
        st%w = len(s)
        call field(first, n)
        st%w = -1                          ! for a repeated descriptor
        s = u%rec(first:first+n-1)
      end if
      call check_short()
    end select
  end subroutine rt_rstr

  subroutine quoted(s)                     ! possibly over several records
    character(len=*), intent(inout) :: s
    type(unit_t), pointer :: u
    character(len=1) :: quote, c
    integer :: n
    u => st%u
    quote = u%rec(u%rpos+1:u%rpos+1)
    u%rpos = u%rpos + 1
    n = 0
    do
      if (u%rpos >= u%rlen) then
        if (.not. read_record()) return
        cycle
      end if
      u%rpos = u%rpos + 1
      c = u%rec(u%rpos:u%rpos)
      if (c == quote) then
        if (u%rpos >= u%rlen) exit
        if (u%rec(u%rpos+1:u%rpos+1) /= quote) exit
        u%rpos = u%rpos + 1
      end if
      if (n < len(s)) then
        n = n + 1
        s(n:n) = c
      end if
    end do
    if (n < len(s)) s(n+1:) = ' '
  end subroutine quoted

  ! list-directed input: position on the next value; false: the item keeps its value
  logical function next_value() result(ok)
    type(unit_t), pointer :: u
    integer :: i, k
    character(len=1) :: c
    ok = .false.
    if (st%slash) return
    u => st%u
    if (st%lrep > 0) then
      st%lrep = st%lrep - 1
      if (st%lnull) return
      u%rpos = st%lpos
      ok = .true.
      return
    end if
    do
      if (u%rpos >= u%rlen) then
        if (.not. read_record()) return
        cycle
      end if
      c = u%rec(u%rpos+1:u%rpos+1)
      if (c == ' ' .or. c == TAB) then
        u%rpos = u%rpos + 1
      else if (c == ',') then
        u%rpos = u%rpos + 1
        if (.not. st%comma_due) return
        st%comma_due = .false.
      else
        exit
      end if
    end do
    if (c == '/') then
      st%slash = .true.
      return
    end if
    st%comma_due = .true.
    st%lpos = u%rpos
    ok = .true.
    i = u%rpos + 1                         ! r*value ?
    k = 0
    do while (i <= u%rlen .and. k < 100000000)
      c = u%rec(i:i)
      if (c == '*' .and. k > 0) then
        st%lrep = k - 1
        u%rpos = i
        st%lpos = i
        st%lnull = separator(i + 1)
        ok = .not. st%lnull
        return
      end if
      if (c < '0' .or. c > '9') return
      k = 10 * k + iachar(c) - 48
      i = i + 1
    end do
  end function next_value

  logical function separator(i)            ! at position i of the record, or its end
    integer, intent(in) :: i
    character(len=1) :: c
    separator = i > st%u%rlen
    if (separator) return
    c = st%u%rec(i:i)
    separator = c == ' ' .or. c == ',' .or. c == '/' .or. c == TAB
  end function separator

  subroutine token(first, n)               ! the value at the current position
    integer, intent(out) :: first, n
    first = st%u%rpos + 1
    n = 0
    do while (.not. separator(first + n))
      n = n + 1
    end do
    st%u%rpos = st%u%rpos + n
  end subroutine token
end module r_io
