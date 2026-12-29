! Programs from the microSD card as tasks of the shell on the M5Stack CoreP4X. They are made with enfor -app, see app.f90.
!
! Every program has 2 MB of its own: code, variables, what it allocates, its own runtime library, and the stack at the end.
! So the system can interrupt it everywhere and end it at any time, and nothing remains. It never calls the system: it asks
! with the words in its task, and `serve`, a task of the system, does what it wants and answers. After an invalid access to
! memory or a division by zero only this program ends. The second core of the chip runs these programs, too. (There is no protection: a program that writes to a wrong address can
! still destroy what belongs to others.)
module apps
  use corep4x, only: peek, poke, change
  use tasks
  use interrupts, only: interrupts_off, interrupts_on
  use console
  use sdcard
  use iso_c_binding, only: c_ptr, c_f_pointer, c_loc, c_null_ptr
  implicit none
  private
  public :: apps_start, reader, give_line, PROMPT, start_app, end_app, is_app, main_of, app_name, card_lock

  integer, parameter :: MOST_APPS = 6, MOST = 16, ROOM = 2097152, STACK = 131072
  integer, parameter :: APPS_FROM = int(z'4FF50B94'), MADE_FOR = int(z'5A000000')
  integer, parameter :: CACHE = int(z'3FF10000')
  integer, parameter :: APP_WRITE = 2, APP_EXIT = 3, APP_SIZE = 4, APP_LOAD = 5, APP_WINDOW = 6, APP_SHOW = 7, &
    APP_FINGERS = 8, APP_SAVE = 9, APP_READ = 10, APP_DELETE = 11, APP_THREAD = 14

  character(len=*), parameter :: PROMPT = '>'
  integer :: reader = 0                        ! the task that waits for a line of the keyboard
  integer, pointer :: space(:)
  integer :: first_place = 0
  integer :: task_in(MOST_APPS) = 0            ! which task uses this place
  character(len=64) :: app_name(0:MOST) = ' '
  character(len=100) :: home(0:MOST) = '/'     ! the directory where its files are looked for
  character(len=300) :: part(0:MOST) = ' '     ! what it has written without the end of the line
  integer :: part_len(0:MOST) = 0
  type(semaphore) :: working                   ! held while a request is being answered
  type(semaphore) :: card_lock                 ! only one uses the card

contains

  subroutine apps_start(ok)
    logical, intent(out) :: ok
    integer :: ios
    call post(working)
    call post(card_lock)
    allocate(space((MOST_APPS + 1) * (ROOM / 4)), stat=ios)
    ok = ios == 0
    if (.not. ok) return
    first_place = iand(address_in(space(1)) + ROOM - 1, -ROOM)    ! app.f90 finds its place by rounding down
    call poke(APPS_FROM + 4, first_place + MOST_APPS * ROOM)
    call poke(APPS_FROM, first_place)
    ok = start_task(serve, stack=32768) > 0
  end subroutine apps_start

  integer function address_in(x)
    integer, target, intent(in) :: x
    type(c_ptr), target :: p
    integer, pointer :: word
    p = c_loc(x)
    call c_f_pointer(c_loc(p), word)
    address_in = word
  end function address_in

  integer function address_of_calls(id)
    integer, intent(in) :: id
    integer, pointer :: w(:)
    w => words_of(id)
    address_of_calls = address_in(w(1))
  end function address_of_calls

  function words_at(at, n) result(w)
    integer, intent(in) :: at, n
    integer, pointer :: w(:), word
    type(c_ptr), target :: p
    p = c_null_ptr
    call c_f_pointer(c_loc(p), word)
    word = at
    call c_f_pointer(p, w, [n])
  end function words_at

  integer function byte_at(at)
    integer, intent(in) :: at
    byte_at = iand(ishft(peek(iand(at, -4)), -8 * iand(at, 3)), 255)
  end function byte_at

  logical function is_app(id)
    integer, intent(in) :: id
    is_app = any(task_in == id)
  end function is_app

  integer function main_of(id)                 ! the first thread of this program; other tasks: themselves
    integer, intent(in) :: id
    main_of = id
    if (.not. is_app(id) .and. twin_of(id) > 0) main_of = twin_of(id)
  end function main_of

  ! ---- the start
  subroutine entry()                           ! a stand-in: the context is changed before it runs, see tasks.f90
  end subroutine entry

  subroutine start_app(path, arguments, directory, id, message)
    character(len=*), intent(in) :: path, arguments, directory
    integer, intent(out) :: id                 ! 0: see message
    character(len=*), intent(out) :: message
    type(card_file) :: f
    integer, allocatable :: file(:)
    integer, pointer :: to(:)
    integer :: n, k, place, base, delta, w, s, v, head(16)
    logical :: ok
    id = 0
    message = 'there is no such program'
    call wait(card_lock)
    call open_card_file(path, f, ok)
    if (ok) then
      message = 'this file is not a program made with enfor -app'
      ok = f%bytes >= 64 .and. f%bytes < 2 * ROOM
    end if
    if (ok) then
      allocate(file((f%bytes + 511) / 512 * 128), stat=n)
      ok = n == 0
      if (.not. ok) message = 'not enough memory'
    end if
    if (ok) then
      call read_card(f, file, n)
      ok = n == f%bytes
      if (.not. ok) message = 'the card cannot be read'
    end if
    call post(card_lock)
    if (.not. ok) return
    head = file(1:16)
    message = 'this file is not a program made with enfor -app'
    if (head(1) /= int(z'30394644')) return    ! DF90APP1: older ones, only for the first core
    if (head(2) /= int(z'32505041') .and. head(2) /= int(z'31505041')) return
    if (f%bytes < 64 + head(8) + head(10) + 4 * head(11)) return
    message = 'the program needs too much memory'
    if (head(3) > ROOM - STACK - 65536) return
    message = 'there are too many programs'
    do place = 1, MOST_APPS
      if (task_in(place) == 0) exit
    end do
    if (place > MOST_APPS) return
    base = first_place + (place - 1) * ROOM
    to => words_at(base, ROOM / 4)
    to(1:1024) = 0
    n = 16
    to(head(7)/4+1:(head(7)+head(8))/4) = file(n+1:n+head(8)/4)
    n = n + head(8) / 4
    to(head(9)/4+1:(head(9)+head(10))/4) = file(n+1:n+head(10)/4)
    n = n + head(10) / 4
    delta = base - MADE_FOR
    do k = 1, head(11)                         ! the addresses in it
      w = file(n + k) / 4 + 1
      s = 8 * mod(file(n + k), 4)
      if (s == 0) then
        to(w) = sum32(to(w), delta)
      else
        v = sum32(ior(ishft(to(w), -s), ishft(to(w+1), 32 - s)), delta)
        to(w) = ior(iand(to(w), ishft(-1, s - 32)), ishft(v, s))
        to(w+1) = ior(iand(to(w+1), ishft(-1, s)), ishft(v, s - 32))
      end if
    end do
    deallocate(file)
    to(1) = base + head(5)                     ! after an error it goes on there, see trap_c
    to(head(6)/4+4) = base + ROOM - STACK      ! the end of its memory
    do k = 1, min(len_trim(arguments), 1000)
      w = (15 + k) / 4 + 1
      to(w) = ior(to(w), ishft(iachar(arguments(k:k)), 8 * mod(15 + k, 4)))
    end do
    call new_code(base, head(9) + head(10))
    call interrupts_off()
    id = start_task(entry, stack=STACK, at=base + ROOM - STACK, first=base + head(4), any_core=head(2) == int(z'32505041'))
    if (id > 0) then
      to(3) = address_of_calls(id)               ! where it writes its requests
      task_in(place) = id
      app_name(id) = f%name
      k = index(f%name, '.', back=.true.)
      if (k > 1) app_name(id) = f%name(1:k-1)
      home(id) = directory
      part_len(id) = 0
    end if
    call interrupts_on()
  end subroutine start_app

  integer function sum32(a, b)                 ! without overflow
    integer, intent(in) :: a, b
    integer :: low
    low = iand(a, 65535) + iand(b, 65535)
    sum32 = ior(ishft(ishft(a, -16) + ishft(b, -16) + ishft(low, -16), 16), iand(low, 65535))
  end function sum32

  subroutine new_code(from, bytes)             ! from the cache for data to the memory; the one for code forgets
    integer, intent(in) :: from, bytes
    integer :: k
    call poke(CACHE + int(z'A0'), from)
    call poke(CACHE + int(z'A4'), iand(bytes + 63, -64))
    call poke(CACHE + int(z'9C'), int(z'10'))
    call change(CACHE + int(z'98'), int(z'1E0'), 0)
    call change(CACHE + int(z'98'), 0, 4)
    do k = 1, 1000000
      if (btest(peek(CACHE + int(z'98')), 4)) exit
    end do
    call poke(CACHE + int(z'A0'), 0)
    call poke(CACHE + int(z'A4'), 0)
    call poke(CACHE + int(z'9C'), 3)
    call change(CACHE + int(z'98'), 0, 1)
    do k = 1, 1000000
      if (btest(peek(CACHE + int(z'98')), 4)) exit
    end do
  end subroutine new_code

  ! ---- the end
  subroutine end_app(id)                       ! by force, or to clean up
    integer, intent(in) :: id
    call wait(working)                         ! not while a request is being answered
    call remove(id)
    call post(working)
  end subroutine end_app

  subroutine remove(id)
    integer, intent(in) :: id
    integer :: k
    if (twin_of(id) > 0) call stop_task(twin_of(id))
    call stop_task(id)
    if (reader == id) then
      reader = 0
      call set_prompt(PROMPT)
    end if
    call flush_part(id)
    call free_window(id)
    do k = 1, MOST_APPS
      if (task_in(k) == id) task_in(k) = 0
    end do
  end subroutine remove

  ! ---- the requests
  subroutine flush_part(id)
    integer, intent(in) :: id
    if (part_len(id) > 0) call say(part(id)(1:part_len(id)))
    part_len(id) = 0
  end subroutine flush_part

  subroutine serve()                           ! a task of the system
    integer :: id, who                         ! the program, the thread that asks
    integer, pointer :: w(:)
    do
      call next_request(who, w)
      call wait(working)
      id = main_of(who)
      if (.not. is_app(id) .or. .not. task_runs(who) .or. w(1) == 0) then
        call post(working)
        cycle
      end if
      select case (w(1))
      case (APP_WRITE)
        call write_text(id, w(2), w(3))
      case (APP_EXIT)
        call say_end(id, w)
        call remove(id)
        call post(working)
        cycle
      case (APP_SIZE)
        w(2) = size_of(id, w(2), w(3))
      case (APP_LOAD)
        call load(id, w)
      case (APP_SAVE)
        call save(id, w)
      case (APP_DELETE)
        call delete(id, w)
      case (APP_WINDOW)
        w(2) = take_window(id)
        if (w(2) > 0) w(2) = address_in(canvas(1, 1, w(2)))
      case (APP_SHOW)
        if (window_of(id) > 0) call show(window_of(id))
      case (APP_FINGERS)
        call where_are_they(id, w)
      case (APP_READ)                          ! the next line that is typed, see give_line
        if (reader == 0 .and. who == id) then
          reader = id
          call set_prompt(prompt_of(id))
          call put_off(id)
          call post(working)
          cycle
        end if
        w(2) = 0                               ! somebody else waits already: the end of the input
      case (APP_THREAD)                        ! the second thread for do concurrent, see lib/f_par.f90
        w(2) = start_twin(id, w(2), w(3), w(4), w(5))
        if (w(2) > 0) w(2) = address_of_calls(w(2))
      case default
        w(2) = -38
      end select
      call answer(who)
      call post(working)
    end do
  end subroutine serve

  function prompt_of(id) result(p)             ! what it has written without the end of the line
    integer, intent(in) :: id
    character(len=60) :: p
    integer :: n
    n = part_len(id)
    p = trim(app_name(id)) // '?'
    if (n > 0) p = part(id)(max(1, n-58):n)
    part_len(id) = 0
  end function prompt_of

  subroutine give_line(line)                   ! to the program that waits for it
    character(len=*), intent(in) :: line
    integer, pointer :: w(:)
    integer :: k, n, at, s, c, id
    call wait(working)
    id = reader
    if (id > 0) then
      reader = 0
      call set_prompt(PROMPT)
      w => words_of(id)
      n = min(len_trim(line) + 1, w(3))
      do k = 1, n
        c = 10
        if (k < n) c = iachar(line(k:k))
        at = w(2) + k - 1
        s = 8 * iand(at, 3)
        call change(iand(at, -4), ishft(255, s), ishft(c, s))
      end do
      w(2) = n
      call answer(id)
    end if
    call post(working)
  end subroutine give_line

  subroutine write_text(id, at, n)
    integer, intent(in) :: id, at, n
    integer :: k, c
    do k = 0, n - 1
      c = byte_at(at + k)
      if (c == 10 .or. part_len(id) == len(part)) then
        call say(part(id)(1:part_len(id)))
        part_len(id) = 0
      end if
      if (c == 9) c = 32
      if (c < 32) cycle
      part_len(id) = part_len(id) + 1
      part(id)(part_len(id):part_len(id)) = achar(c)
    end do
  end subroutine write_text

  subroutine say_end(id, w)
    integer, intent(in) :: id, w(:)
    character(len=120) :: line
    call flush_part(id)
    if (w(10) /= 0) then                       ! written by trap_c
      select case (w(10))
      case (100)
        write(line, '(2a)') trim(app_name(id)), ': integer division by zero or overflow'
      case default
        write(line, '(2a,i0,a,z8.8,a,z8.8)') trim(app_name(id)), ': invalid memory access (', w(10), '), address ', w(12), &
          ' at ', w(11)
      end select
      call say(trim(line))
    else if (w(2) /= 0) then
      write(line, '(2a,i0)') trim(app_name(id)), ' has ended with code ', w(2)
      call say(trim(line))
    end if
  end subroutine say_end

  function name_at(id, at, n) result(name)     ! a name of a file in the memory of the program
    integer, intent(in) :: id, at, n
    character(len=300) :: name
    integer :: k, first
    name = home(id)
    first = len_trim(name) + 1
    name(first:first) = '/'
    if (n > 0) then
      if (byte_at(at) == iachar('/')) then
        first = 0
        name = ' '
      end if
    end if
    do k = 1, min(n, len(name) - first)
      name(first+k:first+k) = achar(byte_at(at + k - 1))
    end do
  end function name_at

  integer function size_of(id, at, n)          ! -1: there is no such file
    integer, intent(in) :: id, at, n
    type(card_file) :: f
    logical :: ok
    size_of = -1
    call wait(card_lock)
    call open_card_file(trim(name_at(id, at, n)), f, ok)
    call post(card_lock)
    if (ok .and. f%bytes >= 0) size_of = f%bytes
  end function size_of

  subroutine load(id, w)                       ! the whole file; there is room for complete sectors
    integer, intent(in) :: id
    integer, intent(inout) :: w(:)
    type(card_file) :: f
    integer, pointer :: to(:)
    integer :: n
    logical :: ok
    call wait(card_lock)
    call open_card_file(trim(name_at(id, w(2), w(3))), f, ok)
    n = -1
    if (ok) then
      to => words_at(w(4), (w(5) + 511) / 512 * 128)
      call read_card(f, to, n)
    end if
    call post(card_lock)
    w(2) = n
  end subroutine load

  subroutine save(id, w)                       ! after close, see rt/bare32.c
    integer, intent(in) :: id
    integer, intent(inout) :: w(:)
    integer, pointer :: from(:)
    logical :: ok
    character(len=300) :: name
    character(len=60) :: message
    name = name_at(id, w(2), w(3))
    from => words_at(w(4), (w(5) + 511) / 512 * 128)
    call wait(card_lock)
    call save_card_file(trim(name), from, w(5), ok, message)
    call post(card_lock)
    if (.not. ok) call say(trim(app_name(id)) // ': ' // trim(name) // ' is not saved, ' // trim(message))
    w(2) = merge(0, -1, ok)
  end subroutine save

  subroutine delete(id, w)
    integer, intent(in) :: id
    integer, intent(inout) :: w(:)
    logical :: ok
    character(len=60) :: message
    call wait(card_lock)
    call delete_card_file(trim(name_at(id, w(2), w(3))), ok, message)
    call post(card_lock)
    w(2) = merge(0, -1, ok)
  end subroutine delete

  subroutine where_are_they(id, w)
    integer, intent(in) :: id
    integer, intent(inout) :: w(:)
    integer :: k, n, p(2, 5), total, x
    call interrupts_off()
    total = finger_count
    p = finger_at
    call interrupts_on()
    n = 0
    do k = 1, total
      x = p(1, k) - SIDE * (window_of(id) - 1)
      if (window_of(id) == 0 .or. x < 1 .or. x > SIDE .or. p(2, k) < 1 .or. p(2, k) > SIDE) cycle
      n = n + 1
      w(2 * n + 1) = x
      w(2 * n + 2) = p(2, k)
    end do
    w(2) = n
  end subroutine where_are_they
end module apps
