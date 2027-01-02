! A place for text on the screen of the M5Stack CoreP4X, 60 columns and 15 lines, that shows the same as the serial port; the
! keyboard of the computer that is connected; and two windows above it for programs that draw.
!
!   call console_start(ok)                     ! screen, touch, and the tasks that take care of them
!   call say('text');  call say('text', more=.true.)       ! more: the line is not complete
!   call read_line('>', line, ended)          ! the other tasks go on meanwhile; do not use read(*,*)
!   canvas(1:240, 1:240, w) = ...; call show(w)            ! window w
!
! All these can be called by all tasks. Nothing here holds a semaphore while it works, so a task can always be stopped.
! The shapes of the characters: font8x8 by Daniel Hepper after the VGA fonts of IBM, public domain.
! enfor -esp32p4 -o program samples/corep4x.f90 samples/interrupts.f90 samples/tasks.f90 samples/console.f90 program.f90
module console
  use corep4x
  use interrupts
  use tasks
  implicit none
  private
  public :: set_prompt, take_window, free_window, window_of, console_start, key_waiting, say, read_line, clear_console, show, clear_window, set_light, canvas, SIDE, WINDOWS, &
    finger_count, finger_at, finger_news, FIRST_TASK, console_errors

  integer, parameter :: COLUMNS = 60, LINES = 15, SIDE = 240, WINDOWS = 2
  integer, parameter :: PAPER = int(z'0A1018'), INK = int(z'B8F0B8'), EDGE = int(z'406080')
  integer, parameter :: USB = int(z'500D2000')
  integer, parameter :: FIRST_TASK = 3                           ! the first two belong to the console
  integer, allocatable :: image(:,:), canvas(:,:,:)
  character(len=COLUMNS) :: text(LINES), shown(LINES)
  integer :: window_of(0:16) = 0               ! task -> window
  integer :: row = 1, column = 1, changed = 1, seen_column = 0, seen_row = 1
  logical :: asking = .false.                  ! the last line is a prompt: what others say takes its place
  character(len=60) :: question = ' '
  logical :: keys = .false.                    ! every key comes at once and we show it; otherwise lines, shown by the other side
  integer, parameter :: LONGEST = 100, REMEMBERED = 20
  character(len=LONGEST) :: typed = ' ', old_lines(REMEMBERED) = ' '
  integer :: typed_n = 0, typed_at = 0         ! its length, and how many characters are in front of the cursor
  integer :: visible = 0                       ! so many characters are in the last line of the serial port
  integer :: finger_count = 0, finger_at(2, 5) = 0, finger_news = 0, console_errors = 0
  integer :: dots(8, 32:126)
  type(semaphore) :: report, bus
  character(len=16), parameter :: SHAPES(32:126) = [character(len=16) :: &
    '0000000000000000', '183C3C1818001800', '3636000000000000', '36367F367F363600', '0C3E031E301F0C00', '006333180C666300', &
    '1C361C6E3B336E00', '0606030000000000', '180C0606060C1800', '060C1818180C0600', '00663CFF3C660000', '000C0C3F0C0C0000', &
    '00000000000C0C06', '0000003F00000000', '00000000000C0C00', '6030180C06030100', '3E63737B6F673E00', '0C0E0C0C0C0C3F00', &
    '1E33301C06333F00', '1E33301C30331E00', '383C36337F307800', '3F031F3030331E00', '1C06031F33331E00', '3F3330180C0C0C00', &
    '1E33331E33331E00', '1E33333E30180E00', '000C0C00000C0C00', '000C0C00000C0C06', '180C0603060C1800', '00003F00003F0000', &
    '060C1830180C0600', '1E3330180C000C00', '3E637B7B7B031E00', '0C1E33333F333300', '3F66663E66663F00', '3C66030303663C00', &
    '1F36666666361F00', '7F46161E16467F00', '7F46161E16060F00', '3C66030373667C00', '3333333F33333300', '1E0C0C0C0C0C1E00', &
    '7830303033331E00', '6766361E36666700', '0F06060646667F00', '63777F7F6B636300', '63676F7B73636300', '1C36636363361C00', &
    '3F66663E06060F00', '1E3333333B1E3800', '3F66663E36666700', '1E33070E38331E00', '3F2D0C0C0C0C1E00', '3333333333333F00', &
    '33333333331E0C00', '6363636B7F776300', '6363361C1C366300', '3333331E0C0C1E00', '7F6331184C667F00', '1E06060606061E00', &
    '03060C1830604000', '1E18181818181E00', '081C366300000000', '00000000000000FF', '0C0C180000000000', '00001E303E336E00', &
    '0706063E66663B00', '00001E3303331E00', '3830303E33336E00', '00001E333F031E00', '1C36060F06060F00', '00006E33333E301F', &
    '0706366E66666700', '0C000E0C0C0C1E00', '300030303033331E', '070666361E366700', '0E0C0C0C0C0C1E00', '0000337F7F6B6300', &
    '00001F3333333300', '00001E3333331E00', '00003B66663E060F', '00006E33333E3078', '00003B6E66060F00', '00003E031E301F00', &
    '080C3E0C0C2C1800', '0000333333336E00', '00003333331E0C00', '0000636B7F7F3600', '000063361C366300', '00003333333E301F', &
    '00003F190C263F00', '380C0C070C0C3800', '1818180018181800', '070C0C380C0C0700', '6E3B000000000000']

contains

  subroutine console_start(ok)
    logical, intent(out) :: ok
    integer :: k, j, n, points(2, 5)
    character(len=16) :: shape
    call screen_start(ok)
    if (.not. ok) return
    n = touches(points)                        ! wakes the chip up
    do k = 32, 126
      shape = SHAPES(k)
      do j = 1, 8
        read(shape(2*j-1:2*j), '(z2)') dots(j, k)
      end do
    end do
    allocate(image(WIDTH, HEIGHT), canvas(SIDE, SIDE, WINDOWS))
    canvas = 0
    image = PAPER
    text = ' '
    shown = ' '
    do k = 1, WINDOWS
      call clear_window(k)
    end do
    call post(bus)
    ok = start_task(display) == 1 .and. start_task(fingers) == 2
    if (n >= 0) call on_pin(touched, 1, FALLING)
  end subroutine console_start

  ! ---- text
  subroutine say(line, more)
    character(len=*), intent(in) :: line
    logical, intent(in), optional :: more
    logical :: part
    character(len=COLUMNS) :: now
    integer :: n, at, old
    part = .false.
    if (present(more)) part = more
    if (asking .and. this_task() /= 0 .and. .not. part) then
      ! in place of the prompt and what is typed just now, that come again below
      call interrupts_off()
      call input_line(now, n, at)
      old = visible
      visible = n
      text(row) = ' '
      column = 1
      call put(line, .true.)
      text(row) = now(1:n)
      column = at + 1
      call interrupts_on()
      write(*, '(3a,/,2a)', advance='no') achar(13), line, repeat(' ', max(0, old - len(line))), now(1:n), repeat(achar(8), n - at)
    else if (part) then
      write(*, '(a)', advance='no') line
      call put(line, .false.)
    else
      write(*, '(a)') line
      call put(line, .true.)
    end if
  end subroutine say

  subroutine put(line, complete)               ! only on the screen
    character(len=*), intent(in) :: line
    logical, intent(in) :: complete
    integer :: k
    call interrupts_off()                      ! short: the task `display` draws the letters
    do k = 1, len(line)
      if (column > COLUMNS) call new_line()
      text(row)(column:column) = line(k:k)
      column = column + 1
    end do
    if (complete) call new_line()
    changed = changed + 1
    call interrupts_on()
  end subroutine put

  subroutine new_line()
    integer :: k
    column = 1
    if (row < LINES) then
      row = row + 1
    else
      do k = 1, LINES - 1
        text(k) = text(k+1)
      end do
      text(LINES) = ' '
    end if
  end subroutine new_line

  ! ---- the line that is being typed
  subroutine input_line(line, n, at)           ! how it looks now: n characters, the cursor is behind the first `at` ones
    character(len=COLUMNS), intent(out) :: line
    integer, intent(out) :: n, at
    integer :: q, skip
    q = len_trim(question) + 1
    skip = max(0, q + typed_at - (COLUMNS - 1))                  ! a long one: the part around the cursor
    skip = min(skip, q + typed_n)
    line = ' '
    line = trim_front(trim(question) // ' ' // typed, skip)
    n = min(q + typed_n - skip, COLUMNS - 1)
    at = q + typed_at - skip
  end subroutine input_line

  function trim_front(line, n) result(rest)
    character(len=*), intent(in) :: line
    integer, intent(in) :: n
    character(len=COLUMNS) :: rest
    rest = line(n+1:)
  end function trim_front

  subroutine show_input()
    character(len=COLUMNS) :: now
    integer :: n, at, old
    call interrupts_off()
    call input_line(now, n, at)
    old = max(visible - n, 0)
    visible = n
    text(row) = now(1:n)
    column = at + 1
    changed = changed + 1
    call interrupts_on()
    write(*, '(4a)', advance='no') achar(13), now(1:n), repeat(' ', old), repeat(achar(8), old + n - at)
  end subroutine show_input

  subroutine set_prompt(new)                   ! from now on, also if read_line is waiting
    character(len=*), intent(in) :: new
    question = new
    if (asking) call show_input()
  end subroutine set_prompt

  subroutine clear_console()
    integer :: k
    call interrupts_off()
    do k = 1, LINES
      text(k) = ' '
    end do
    row = 1
    column = 1
    changed = changed + 1
    call interrupts_on()
  end subroutine clear_console

  integer function next_key()                  ! of the serial port; 256 and more: up, down, right, left, home, end, delete
    integer :: c, k
    next_key = one_byte()
    if (next_key /= 27) return
    c = one_byte()                             ! escape, [ or O, perhaps a number, a letter or ~
    if (c /= 91 .and. c /= 79) return
    k = 0
    do
      c = one_byte()
      if (c < 48 .or. c > 57) exit
      k = 10 * k + c - 48
    end do
    next_key = 0
    if (c >= 65 .and. c <= 68) next_key = 256 + c - 65
    if (c == 72) next_key = 260
    if (c == 70) next_key = 261
    if (c == 126 .and. k == 3) next_key = 262
  end function next_key

  integer function one_byte()
    do while (.not. btest(peek(USB + 4), 2))
      call sleep_ms(15)
    end do
    one_byte = iand(peek(USB), 255)
  end function one_byte

  ! tools/p4run.py sends every key as soon as it has understood character 5; other programs a line after Enter
  subroutine read_line(prompt, line, ended)
    character(len=*), intent(in) :: prompt
    character(len=*), intent(out) :: line
    logical, intent(out) :: ended
    integer :: c, back, k
    line = ' '
    ended = .false.
    if (question == ' ') then                  ! the first time
      question = prompt
      write(*, '(a)', advance='no') achar(5)
    end if
    typed = ' '
    typed_n = 0
    typed_at = 0
    visible = 0
    back = 0                                   ! 1: the last line before, 2: the one before that ...
    asking = .true.
    call show_input()
    do
      c = next_key()
      select case (c)
      case (6)
        keys = .true.
      case (4)                                 ! ctrl-D
        ended = .true.
        exit
      case (10, 13)
        exit
      case (8, 127)
        if (typed_at > 0) then
          typed = typed(1:typed_at-1) // typed(typed_at+1:)
          typed_at = typed_at - 1
          typed_n = typed_n - 1
        end if
      case (262)                               ! delete
        if (typed_at < typed_n) then
          typed = typed(1:typed_at) // typed(typed_at+2:)
          typed_n = typed_n - 1
        end if
      case (21)                                ! ctrl-U: everything
        typed = ' '
        typed_n = 0
        typed_at = 0
      case (1, 260)
        typed_at = 0
      case (5, 261)
        if (keys) typed_at = typed_n
      case (258)
        typed_at = min(typed_n, typed_at + 1)
      case (259)
        typed_at = max(0, typed_at - 1)
      case (256, 257)                          ! older and newer lines
        back = min(max(0, back + merge(1, -1, c == 256)), REMEMBERED)
        if (back > 0) then
          if (old_lines(back) == ' ') back = back - 1
        end if
        typed = ' '
        if (back > 0) typed = old_lines(back)
        typed_n = len_trim(typed)
        typed_at = typed_n
      case (32:126)
        if (typed_n < LONGEST) then
          typed = typed(1:typed_at) // achar(c) // typed(typed_at+1:)
          typed_n = typed_n + 1
          typed_at = typed_at + 1
        end if
      end select
      if (keys .and. .not. btest(peek(USB + 4), 2)) call show_input()       ! nothing more just now
    end do
    if (.not. keys) then                       ! the other side has shown it already
      call interrupts_off()
      text(row) = trim(question) // ' ' // typed
      call interrupts_on()
    else
      typed_at = typed_n
      call show_input()
    end if
    line = typed
    if (typed /= ' ' .and. typed /= old_lines(1)) then
      do k = REMEMBERED, 2, -1
        old_lines(k) = old_lines(k-1)
      end do
      old_lines(1) = typed
    end if
    asking = .false.
    typed_n = 0
    typed_at = 0
    typed = ' '
    if (keys) write(*, *)
    call put('', .true.)
  end subroutine read_line

  logical function key_waiting()               ! has somebody typed something?
    key_waiting = btest(peek(USB + 4), 2)
  end function key_waiting

  subroutine draw_letter(c, i, j, marked)
    character(len=1), intent(in) :: c
    integer, intent(in) :: i, j
    logical, intent(in) :: marked              ! the cursor
    integer :: x, y, k, b, code
    code = iachar(c)
    if (code < 32 .or. code > 126) code = 63
    do y = 0, 15
      b = dots(y / 2 + 1, code)
      if (marked .and. y > 13) b = 255
      do x = 0, 7
        k = PAPER
        if (btest(b, x)) k = INK
        image(8 * i - 7 + x, SIDE + 16 * j - 15 + y) = k
      end do
    end do
  end subroutine draw_letter

  ! ---- windows
  subroutine show(w)                           ! what is in canvas(:, :, w)
    integer, intent(in) :: w
    integer :: j, x0
    x0 = SIDE * (w - 1)
    do j = 2, SIDE - 1
      image(x0+2:x0+SIDE-1, j) = canvas(2:SIDE-1, j, w)
    end do
    changed = changed + 1
  end subroutine show

  integer function take_window(id)             ! for this task; 0: none is free
    integer, intent(in) :: id
    integer :: w
    call interrupts_off()
    take_window = window_of(id)
    do w = 1, WINDOWS
      if (take_window == 0 .and. all(window_of /= w)) take_window = w
    end do
    window_of(id) = take_window
    call interrupts_on()
  end function take_window

  subroutine free_window(id)
    integer, intent(in) :: id
    if (window_of(id) == 0) return
    call clear_window(window_of(id))
    window_of(id) = 0
  end subroutine free_window

  subroutine clear_window(w)
    integer, intent(in) :: w
    canvas(:, :, w) = 0
    call show(w)
    image(SIDE*(w-1)+1:SIDE*w, [1, SIDE]) = EDGE
    image([SIDE * (w - 1) + 1, SIDE * w], 1:SIDE) = EDGE
  end subroutine clear_window

  subroutine display()                         ! task 1
    integer :: seen, i, j, r, c
    character(len=COLUMNS) :: line
    seen = 0
    do
      if (current(changed) /= seen) then
        seen = current(changed)
        r = current(row)
        c = current(column)
        if (r /= seen_row .or. c /= seen_column) then            ! the cursor has moved: draw what was below it
          if (seen_column >= 1 .and. seen_column <= COLUMNS) shown(seen_row)(seen_column:seen_column) = achar(0)
        end if
        do j = 1, LINES
          line = text(j)
          if (line == shown(j)) cycle
          do i = 1, COLUMNS
            if (line(i:i) /= shown(j)(i:i)) call draw_letter(line(i:i), i, j, .false.)
          end do
          shown(j) = line
        end do
        if (c <= COLUMNS) call draw_letter(text(r)(c:c), c, r, .true.)
        seen_row = r
        seen_column = c
        call screen_show(image)
      end if
      call sleep_ms(30)
    end do
  end subroutine display

  ! ---- touch
  subroutine touched()                         ! an interrupt
    call post(report)
  end subroutine touched

  subroutine fingers()                         ! task 2: only it talks with the touch chip
    integer :: points(2, 5), n
    do
      call wait(report)
      call wait(bus)
      n = touches(points)
      call post(bus)
      if (n < 0) console_errors = console_errors + 1
      call interrupts_off()
      finger_count = max(0, n)
      finger_at = points
      finger_news = finger_news + 1
      call interrupts_on()
    end do
  end subroutine fingers

  subroutine set_light(percent)
    integer, intent(in) :: percent
    call wait(bus)
    call backlight(percent)
    call post(bus)
  end subroutine set_light
end module console
