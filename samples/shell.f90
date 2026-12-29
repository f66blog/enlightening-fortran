! A small operating system for the M5Stack CoreP4X in Fortran: a shell that starts programs as tasks, lists and stops them.
! Two programs can have a window; as many others as there are tasks run without one. It can read a microSD card (FAT32).
! Type commands where p4run.py runs.
!
! enfor -esp32p4 -o shell samples/corep4x.f90 samples/interrupts.f90 samples/tasks.f90 samples/console.f90 \
!        samples/sdcard.f90 samples/apps.f90 samples/shell.f90
! python tools/p4run.py shell
module programs
  use console
  use tasks
  use interrupts, only: current, interrupts_off, interrupts_on
  implicit none
contains
  integer function my_window()
    my_window = window_of(this_task())
  end function my_window

  subroutine dot(w, px, py, h, color)          ! a square with the middle px, py; only what is in the window
    integer, intent(in) :: w, h, color
    real, intent(in) :: px, py
    integer :: i, j
    i = int(px)
    j = int(py)
    canvas(max(1, i-h):min(SIDE, i+h), max(1, j-h):min(SIDE, j+h), w) = color
  end subroutine dot

  subroutine mandel()
    integer :: w, i, j, k, step
    real :: x, y, a, b, t, width, px
    w = my_window()
    width = 3.2
    do
      px = width / SIDE
      do step = 1, 4                           ! every fourth line first
        do j = step, SIDE, 4
          do i = 1, SIDE
            a = -0.7436439 + (i - 120) * px
            b = 0.1318259 + (j - 120) * px
            x = 0
            y = 0
            do k = 1, 120
              t = x * x - y * y + a
              y = 2 * x * y + b
              x = t
              if (x * x + y * y > 4) exit
            end do
            canvas(i, j, w) = 0
            if (k <= 120) canvas(i, j, w) = ior(ishft(iand(k * 9, 255), 16), ior(ishft(iand(k * 5, 255), 8), &
                                                iand(k * 17 + 60, 255)))
          end do
        end do
        call show(w)
      end do
      call sleep_ms(1000)
      width = width * 0.6
      if (width < 0.002) width = 3.2
    end do
  end subroutine mandel

  subroutine life()
    integer, parameter :: N = 58
    integer :: cell(0:N+1, 0:N+1), next(N, N), w, i, j, c, round
    real :: r
    w = my_window()
    do
      cell = 0
      do j = 1, N
        do i = 1, N
          call random_number(r)
          if (r < 0.3) cell(i, j) = 1
        end do
      end do
      do round = 1, 400
        cell(0, :) = cell(N, :)
        cell(N+1, :) = cell(1, :)
        cell(:, 0) = cell(:, N)
        cell(:, N+1) = cell(:, 1)
        do j = 1, N
          do i = 1, N
            c = sum(cell(i-1:i+1, j-1:j+1)) - cell(i, j)
            next(i, j) = 0
            if (c == 3 .or. (c == 2 .and. cell(i, j) == 1)) next(i, j) = 1
            c = int(z'10241C')
            if (next(i, j) == 1) c = int(z'70F0A0')
            canvas(1+4*i:3+4*i, 1+4*j:3+4*j, w) = c
          end do
        end do
        cell(1:N, 1:N) = next
        call show(w)
        call sleep_ms(100)
      end do
    end do
  end subroutine life

  subroutine clock()
    integer :: w, ms, k
    real :: a
    w = my_window()
    do
      ms = milliseconds()
      canvas(:, :, w) = int(z'181420')
      do k = 0, 11
        a = k * 0.52359878
        call dot(w, 120 + 105 * sin(a), 120 - 105 * cos(a), 3, int(z'8080A0'))
      end do
      call hand(w, ms / 3600000.0, 60, 4, int(z'FF7050'))        ! once around in an hour
      call hand(w, mod(ms, 3600000) / 60000.0, 90, 2, int(z'FFD060'))      ! in a minute
      call show(w)
      call sleep_ms(100)
    end do
  end subroutine clock

  subroutine hand(w, turns, length, h, color)
    real, intent(in) :: turns
    integer, intent(in) :: w, length, h, color
    integer :: k
    real :: a
    a = 6.2831853 * (turns - int(turns))
    do k = 0, length, 2
      call dot(w, 120 + k * sin(a), 120 - k * cos(a), h, color)
    end do
  end subroutine hand

  subroutine balls()
    integer, parameter :: N = 12, COLORS(4) = [int(z'FF6050'), int(z'50C0FF'), int(z'FFD050'), int(z'70E080')]
    real :: x(N), y(N), u(N), v(N)
    integer :: w, k, j, h
    w = my_window()
    do k = 1, N
      call random_number(x(k))
      call random_number(y(k))
      call random_number(u(k))
    end do
    x = 20 + 200 * x
    y = 20 + 100 * y
    u = 4 * u - 2
    v = 0
    do
      canvas(:, :, w) = int(z'101828')
      do k = 1, N
        v(k) = v(k) + 0.15
        x(k) = x(k) + u(k)
        y(k) = y(k) + v(k)
        if (x(k) < 11 .or. x(k) > SIDE - 11) u(k) = -u(k)
        x(k) = min(max(x(k), 11.0), SIDE - 11.0)
        if (y(k) > SIDE - 11) then
          y(k) = SIDE - 11
          v(k) = -abs(v(k))
        end if
        do j = -9, 9
          h = int(sqrt(90.0 - j * j))
          canvas(int(x(k))-h:int(x(k))+h, int(y(k)) + j, w) = COLORS(mod(k, 4) + 1)
        end do
      end do
      call show(w)
      call sleep_ms(30)
    end do
  end subroutine balls

  subroutine draw()                            ! fingers in the window; the edge at the bottom clears it
    integer, parameter :: COLORS(5) = [int(z'FF6060'), int(z'60FF60'), int(z'6090FF'), int(z'FFE060'), int(z'FF70FF')]
    integer :: w, news, n, p(2, 5), k, x
    w = my_window()
    news = current(finger_news)
    do
      if (current(finger_news) /= news) then
        call interrupts_off()
        news = finger_news
        n = finger_count
        p = finger_at
        call interrupts_on()
        do k = 1, n
          x = p(1, k) - SIDE * (w - 1)
          if (x < 1 .or. x > SIDE .or. p(2, k) > SIDE) cycle
          if (p(2, k) > SIDE - 12) canvas(:, :, w) = 0
          call dot(w, real(x), real(p(2, k)), 4, COLORS(k))
        end do
        if (n > 0) call show(w)
      end if
      call sleep_ms(10)
    end do
  end subroutine draw

  subroutine primes()                          ! without a window; it ends by itself
    integer :: n, k, count
    character(len=60) :: line
    count = 1
    do n = 3, 2000001, 2
      do k = 3, n, 2
        if (k * k > n) exit
        if (mod(n, k) == 0) exit
      end do
      if (k * k > n) count = count + 1
      if (mod(n, 200000) == 1) then
        write(line, '(a,i0,a,i0)') 'primes up to ', n - 1, ': ', count
        call say(trim(line))
      end if
    end do
  end subroutine primes
end module programs

program shell
  use console
  use tasks
  use interrupts, only: interrupts_off, interrupts_on
  use programs
  use corep4x, only: peek, delay
  use sdcard
  use apps
  implicit none
  abstract interface
    subroutine work()
    end subroutine work
  end interface
  type :: entry_t
    character(len=8) :: name
    character(len=44) :: about
    logical :: window
    procedure(work), pointer, nopass :: job => null()
  end type entry_t
  integer, parameter :: MOST = 16, FIRST_PROGRAM = FIRST_TASK + 1    ! the first three tasks belong to the system
  type(entry_t) :: table(7)
  integer :: ntable = 0, what(0:MOST) = 0, before(0:MOST) = 0, idle_before = 0, time_before = 0, second_before = 0, k
  logical :: two
  character(len=200) :: line
  character(len=100) :: rest
  character(len=12) :: verb
  logical :: ok, ended, card = .false.
  character(len=2000) :: orders = ' '          ! lines of the file /startup.txt that are still to do
  character(len=100) :: here = '/'
  call console_start(ok)
  if (ok) call apps_start(ok)
  do while (.not. ok)                          ! again and again: perhaps somebody connects a computer later
    write(*, '(a)') 'the screen or the tasks do not work'
    call delay(2000000)
  end do
  call add('mandel', 'the Mandelbrot set, closer and closer', .true., mandel)
  call add('life', 'the game of life', .true., life)
  call add('clock', 'minutes and seconds since the start', .true., clock)
  call add('balls', 'they jump', .true., balls)
  call add('draw', 'with the fingers', .true., draw)
  call add('primes', 'counts them, only text', .false., primes)
  call second_core(two)
  call say('enfor on the ESP32-P4, no operating system but this.')
  if (.not. two) call say('The second core does not answer: all programs share the first one.')
  write(line, '(a,i0,2a)') 'The processor has ', peek(int(z'4FF50BB0')), ' MHz', &
    trim(merge('; started from the flash memory.', '.                               ', peek(int(z'4FF50BB4')) /= 0))
  call say(trim(line))
  call read_orders()
  call say('Type help and Enter.')
  do
    k = index(orders, achar(10))
    if (k > 0) then
      line = orders(1:k-1)
      orders = orders(k+1:)
      ended = .false.
      call say(PROMPT // ' ' // trim(line))
    else
      call read_line(PROMPT, line, ended)
    end if
    if (ended) exit
    if (reader > 0 .and. line(1:1) /= '!') then                  ! a program is waiting for it; ! in front: for the shell
      call give_line(line)
      cycle
    end if
    if (line(1:1) == '!') line = line(2:)
    call tidy()
    line = adjustl(line)
    k = index(line, ' ')
    verb = line(1:k-1)
    rest = adjustl(line(k:))
    select case (verb)
    case (' ')
    case ('help')
      call help()
    case ('run')
      call run(rest)
    case ('ps')
      call list()
    case ('kill')
      call kill(rest)
    case ('stop')
      call pause(rest, .true.)
    case ('cont')
      call pause(rest, .false.)
    case ('card')
      call wait(card_lock)
      card = .false.
      call post(card_lock)
      if (with_card()) then
        write(line, '(a,i0,3a)') trim(card_label) // ': ', card_mb, ' MB, read ', &
          trim(merge('with the SPI unit', 'by hand          ', card_fast))
        call say(trim(line))
      end if
    case ('ls')
      if (with_card()) call files(rest)
    case ('cd')
      if (with_card()) call go(rest)
    case ('cat')
      if (with_card()) call show_file(rest)
    case ('rm')
      if (with_card()) call change_card(1, rest)
    case ('mkdir')
      if (with_card()) call change_card(2, rest)
    case ('cp')
      if (with_card()) call copy(rest)
    case ('clear')
      call clear_console()
    case ('light')
      k = number(rest, 10)
      if (k >= 0 .and. k <= 100) call set_light(max(k, 1))
      if (k < 0 .or. k > 100) call say('light: a number from 0 to 100')
    case ('sleep')
      k = number(rest, 10)
      if (k > 0) call sleep_ms(1000 * min(k, 3600))
    case ('peek')
      k = number(rest, 16)
      if (iand(k, 3) /= 0 .or. rest == ' ') then
        call say('peek: an address in hexadecimal digits, a multiple of 4')
      else if (.not. (ishft(k, -25) == int(z'24') .or. ishft(k, -20) == int(z'500') .or. &
                      (k >= int(z'4FF40000') .and. k < int(z'4FFC0000')))) then
        call say('peek: 48000000-49FFFFFF, 4FF40000-4FFBFFFF, 50000000-500FFFFF')
      else
        write(line, '(z8.8,a,z8.8)') k, ': ', peek(k)
        call say(trim(line))
      end if
    case ('exit')
      exit
    case default
      if (any(table(1:ntable)%name == verb)) then
        call run(verb)
      else
        call run_from_card(verb, trim(rest))
      end if
    end select
  end do
  call say('good bye')

contains

  subroutine add(name, about, window, job)
    character(len=*), intent(in) :: name, about
    logical, intent(in) :: window
    procedure(work) :: job
    ntable = ntable + 1
    table(ntable)%name = name
    table(ntable)%about = about
    table(ntable)%window = window
    table(ntable)%job => job
  end subroutine add

  integer function number(text, base)          ! -1: there is none
    character(len=*), intent(in) :: text
    integer, intent(in) :: base
    integer :: ios
    if (base == 16) read(text, '(z20)', iostat=ios) number
    if (base == 10) read(text, *, iostat=ios) number
    if (ios /= 0) number = -1
  end function number

  subroutine read_orders()                     ! what the shell does at first: the commands in /startup.txt, if it is there
    character(len=60) :: message
    type(card_file) :: f
    integer, allocatable :: words(:)
    integer :: n, k, c
    call wait(card_lock)
    call card_start(card, message)
    if (card) then
      call open_card_file('/startup.txt', f, ok)
      if (ok .and. f%bytes > 0 .and. f%bytes < len(orders)) then
        allocate(words((f%bytes + 511) / 512 * 128))
        call read_card(f, words, n)
        c = 0
        do k = 1, n
          c = iand(ishft(words((k + 3) / 4), -8 * mod(k - 1, 4)), 255)
          if (c == 13) c = 32
          orders(k:k) = achar(c)
        end do
        if (n > 0 .and. c /= 10) orders(n+1:n+1) = achar(10)
      end if
    end if
    call post(card_lock)
  end subroutine read_orders

  subroutine help()
    integer :: k
    call say('ps  stop NUMBER  cont NUMBER  kill NUMBER  sleep SECONDS')
    call say('ls  cd DIRECTORY  cat FILE  cp FILE NEW  rm FILE  mkdir NAME')
    call say('card (after a change of the card)')
    call say('While a program waits for a line: ! in front of a command')
    call say('/startup.txt of the card: commands for the start')
    call say('clear  light 0-100  peek ADDRESS  exit  NAME.app of the card')
    do k = 1, ntable
      call say('  ' // table(k)%name // trim(table(k)%about))
    end do
  end subroutine help

  subroutine tidy()                            ! the windows of programs that have ended
    integer :: k
    do k = FIRST_PROGRAM, MOST
      if (is_app(main_of(k)) .and. task_state(k) == BROKEN) then
        call say(trim(app_name(main_of(k))) // ': its stack was too small, it has ended')
        call end_app(main_of(k))
      end if
      if (what(k) == 0 .or. task_runs(k)) cycle
      call free_window(k)
      what(k) = 0
    end do
  end subroutine tidy

  subroutine run(name)
    character(len=*), intent(in) :: name
    integer :: k, w, id
    do k = 1, ntable
      if (table(k)%name == name) exit
    end do
    if (k > ntable) then
      call say('what is ' // trim(name) // '? help shows what there is')
      return
    end if
    w = 0
    if (table(k)%window) then
      do w = 1, WINDOWS
        if (all(window_of /= w)) exit
      end do
      if (w > WINDOWS) then
        call say('there is no free window: kill a program first, see ps')
        return
      end if
    end if
    call interrupts_off()                      ! it must not start before its window is known
    id = start_task(table(k)%job, stack=65536)
    if (id > 0) then
      what(id) = k
      window_of(id) = w
      before(id) = 0
    end if
    call interrupts_on()
    if (id == 0) then
      call say('there are too many tasks')
    else
      write(line, '(a,i0,a)') 'task ', id, ': ' // trim(name)
      call say(trim(line))
    end if
  end subroutine run

  subroutine list()                            ! the share of the processor since the last list
    character(len=8), parameter :: STATES(0:5) = [character(len=8) :: 'ended', 'ready', 'sleeps', 'waits', 'stopped', 'broken']
    character(len=8) :: name
    integer :: k, now, all_ms
    now = milliseconds()
    all_ms = max(1, now - time_before)
    call say(' id name     state    time(s)  load core')
    do k = 0, MOST
      if (.not. task_runs(k)) cycle
      select case (k)
      case (0)
        name = 'shell'
      case (1)
        name = 'display'
      case (2)
        name = 'fingers'
      case default
        name = '?'
        if (what(k) > 0) name = table(what(k))%name
        if (is_app(k)) name = app_name(k)
        if (main_of(k) /= k) write(name, '(a,i0)') '  and ', main_of(k)            ! its second thread
      case (3)
        name = 'serve'
      end select
      if (task_ms(k) < before(k)) before(k) = 0          ! another one with the same number
      write(line, '(i3,1x,a8,1x,a8,f8.1,i5,a,i5)') k, name, STATES(task_state(k)), task_ms(k) / 1000.0, &
        nint(100.0 * (task_ms(k) - before(k)) / all_ms), '%', core_of(k)
      before(k) = task_ms(k)
      call say(trim(line))
    end do
    write(line, '(a,f0.1,2(a,i0),a)') 'running for ', now / 1000.0, ' s, idle ', &
      nint(100.0 * (idle_ms() - idle_before) / all_ms), '% and ', nint(100.0 * (idle_second_ms() - second_before) / all_ms), '%'
    second_before = idle_second_ms()
    call say(trim(line))
    idle_before = idle_ms()
    time_before = now
  end subroutine list

  subroutine kill(text)
    character(len=*), intent(in) :: text
    integer :: id
    id = number(text, 10)
    if (id < FIRST_PROGRAM .or. id > MOST) then
      call say('kill: the number of a program, see ps')
    else if (.not. task_runs(id)) then
      call say('there is no such task')
    else
      if (is_app(main_of(id))) then
        call end_app(main_of(id))
      else
        call stop_task(id)
      end if
      call tidy()
      call say('killed')
    end if
  end subroutine kill

  subroutine pause(text, stopping)
    character(len=*), intent(in) :: text
    logical, intent(in) :: stopping
    integer :: id
    id = number(text, 10)
    if (id < FIRST_PROGRAM .or. id > MOST) then
      call say('stop, cont: the number of a program, see ps')
    else if (.not. task_runs(id)) then
      call say('there is no such task')
    else if (stopping) then
      if (twin_of(id) > 0) call pause_task(twin_of(id))
      call pause_task(id)
    else
      if (twin_of(id) > 0) call resume_task(twin_of(id))
      call resume_task(id)
    end if
  end subroutine pause

  subroutine run_from_card(name, arguments)
    character(len=*), intent(in) :: name, arguments
    character(len=60) :: message
    integer :: id, k
    logical :: ok
    type(card_file) :: f
    character(len=100) :: path
    if (.not. with_card()) return
    do k = 1, 3                                ! here, then in the directory /bin, then in the root
      path = trim(path_of(name))
      if (k == 2) path = '/bin/' // name
      if (k == 3) path = '/' // name
      if (index(name, '.') == 0) path = trim(path) // '.app'
      call wait(card_lock)
      call open_card_file(path, f, ok)
      call post(card_lock)
      if (ok) exit
    end do
    if (.not. ok) then
      call say('what is ' // trim(name) // '? help shows what there is')
      return
    end if
    call start_app(path, arguments, here, id, message)
    if (id == 0) then
      call say(trim(message))
    else
      before(id) = 0
      write(line, '(a,i0,a)') 'task ', id, ': ' // trim(app_name(id))
      call say(trim(line))
    end if
  end subroutine run_from_card

  ! ---- the card
  logical function with_card()                 ! looks for it when it is needed for the first time
    character(len=60) :: message
    if (.not. card) then
      call wait(card_lock)
      call card_start(card, message)
      call post(card_lock)
      if (.not. card) call say(trim(message))
      here = '/'
    end if
    with_card = card
  end function with_card

  function path_of(name) result(path)
    character(len=*), intent(in) :: name
    character(len=100) :: path
    path = name
    if (name(1:1) /= '/') path = trim(here) // '/' // name
  end function path_of

  subroutine files(name)
    character(len=*), intent(in) :: name
    type(card_directory) :: d
    type(card_file) :: f
    logical :: ok
    integer :: n
    call wait(card_lock)
    call open_directory(path_of(name), d, ok)
    if (.not. ok) call say('there is no such directory')
    n = 0
    do while (ok)
      if (.not. next_entry(d, f)) exit
      n = n + 1
      if (f%directory) then
        write(line, '(12x,3a)') '  ', trim(f%name), '/'
      else
        write(line, '(i12,2a)') f%bytes, '  ', trim(f%name)
      end if
      call say(trim(line))
      if (key_waiting()) exit                  ! Enter ends it
    end do
    call post(card_lock)
    if (.not. ok) return
    write(line, '(i0,a)') n, ' entries'
    call say(trim(line))
  end subroutine files

  subroutine go(name)
    character(len=*), intent(in) :: name
    type(card_directory) :: d
    logical :: ok
    character(len=100) :: new
    integer :: k
    new = path_of(name)
    call wait(card_lock)
    call open_directory(new, d, ok)
    call post(card_lock)
    if (.not. ok) then
      call say('there is no such directory')
      return
    end if
    do                                         ! /a/b/.. becomes /a
      k = index(trim(new) // '/', '/../')
      if (k == 0) exit
      new = new(1:index(new(1:max(k-1, 1)), '/', back=.true.)) // new(k+4:)
    end do
    do
      k = index(new, '//')
      if (k == 0) exit
      new = new(1:k) // new(k+2:)
    end do
    k = len_trim(new)
    if (k > 1 .and. new(k:k) == '/') new(k:) = ' '
    here = new
    call say(trim(here))
  end subroutine go

  subroutine change_card(what, name)
    integer, intent(in) :: what
    character(len=*), intent(in) :: name
    character(len=60) :: message
    logical :: ok
    if (name == ' ') then
      call say('the name is missing')
      return
    end if
    call wait(card_lock)
    if (what == 1) call delete_card_file(path_of(name), ok, message)
    if (what == 2) call make_directory(path_of(name), ok, message)
    call post(card_lock)
    if (.not. ok) call say(trim(message))
  end subroutine change_card

  subroutine copy(names)                       ! one blank between them
    character(len=*), intent(in) :: names
    type(card_file) :: f
    integer, allocatable :: words(:)
    character(len=60) :: message
    character(len=100) :: to
    integer :: k, n, ios
    logical :: ok
    k = index(names, ' ')
    to = adjustl(names(k:))
    if (to == ' ') then
      call say('cp FILE NEW')
      return
    end if
    call wait(card_lock)
    call open_card_file(path_of(names(1:k-1)), f, ok)
    message = 'there is no such file'
    if (ok) then
      allocate(words((f%bytes + 511) / 512 * 128), stat=ios)
      ok = ios == 0 .and. f%bytes >= 0
      message = 'the file is too large'
    end if
    if (ok) then
      call read_card(f, words, n)
      ok = n == f%bytes
      message = 'the card cannot be read'
    end if
    if (ok) call save_card_file(path_of(to), words, n, ok, message)
    call post(card_lock)
    if (.not. ok) call say(trim(message))
  end subroutine copy

  subroutine show_file(name)
    character(len=*), intent(in) :: name
    integer, parameter :: ROOM = 300
    type(card_file) :: f
    integer :: words(1024), n, k, c, used
    character(len=ROOM) :: text
    logical :: ok
    call wait(card_lock)
    call open_card_file(path_of(name), f, ok)
    call post(card_lock)
    if (.not. ok) then
      call say('there is no such file')
      return
    end if
    used = 0
    do
      call wait(card_lock)
      call read_card(f, words, n)
      call post(card_lock)
      if (n < 0) call say('the card cannot be read')
      if (n <= 0) exit
      do k = 0, n - 1
        c = iand(ishft(words(k / 4 + 1), -8 * mod(k, 4)), 255)
        if (c == 10 .or. used == ROOM) then
          call say(text(1:used))
          used = 0
          if (key_waiting()) return            ! Enter ends it
        end if
        if (c == 9) c = 32
        if (c < 32 .or. c == 127) cycle
        used = used + 1
        text(used:used) = achar(c)
      end do
    end do
    if (used > 0) call say(text(1:used))
  end subroutine show_file
end program shell
