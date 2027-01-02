! f_par.f90 - for programs translated with -parallel: the threads. mkrt puts this text into m_blob, like that of f_gpu.f90.
! The compiler calls run_parallel for a do concurrent construct (m_par). The iterations are divided into parts,
! whose number does not depend on the number of processors, so that the results of reductions do not either. Every part
! executes the ordinary code of the loop in a copy of the frame of the procedure; rt/par64.asm does this.
!@ run_parallel
module enfor_parallel
  use c_kinds
  use iso_c_binding, only: c_ptr, c_funptr, c_loc, c_funloc, c_f_pointer, c_f_procpointer, c_null_char
  implicit none
  private
  public :: run_parallel
  integer, parameter :: wp = c_int64_t, MOST_PARTS = 128, MOST_THREADS = 64
  real(8), parameter :: SHORT = 2.0d-5                     ! seconds of work that make it worthwhile to wake up a thread
  integer(wp), target :: pool(0:7) = [0, 0, 0, 0, 0, 0, 8064, 0]             ! see par64.asm; 8064: usual state of SSE
  integer(wp), parameter :: MOST_WORDS = 16777216          ! for the arrays in reduce, all the parts together
  integer(wp) :: frequency = 0
  integer :: nthread = 0                                   ! 0: not known yet; with this one
  logical :: busy = .false.
  abstract interface
    subroutine run_i(loop, limit) bind(c)
      import :: c_int, wp
      integer(wp), intent(inout) :: loop(*)
      integer(c_int), value :: limit
    end subroutine run_i
  end interface
  abstract interface
    integer(wp) function room_i(loop) bind(c)
      import :: wp
      integer(wp), intent(in) :: loop(*)
    end function room_i
  end interface
  interface
    function CreateThread(attributes, stack, start, parameter, flags, id) bind(c, name='CreateThread') result(handle)
      import :: c_int, wp
      integer(wp), value :: attributes, stack, start
      integer(wp), intent(inout) :: parameter(*)
      integer(c_int), value :: flags
      integer(wp), value :: id
      integer(wp) :: handle
    end function CreateThread
    function CreateSemaphoreA(attributes, first, most, name) bind(c, name='CreateSemaphoreA') result(handle)
      import :: c_int, wp
      integer(wp), value :: attributes, name
      integer(c_int), value :: first, most
      integer(wp) :: handle
    end function CreateSemaphoreA
    function CreateEventA(attributes, manual, first, name) bind(c, name='CreateEventA') result(handle)
      import :: c_int, wp
      integer(wp), value :: attributes, name
      integer(c_int), value :: manual, first
      integer(wp) :: handle
    end function CreateEventA
    function ReleaseSemaphore(handle, n, old) bind(c, name='ReleaseSemaphore') result(r)
      import :: c_int, wp
      integer(wp), value :: handle, old
      integer(c_int), value :: n
      integer(c_int) :: r
    end function ReleaseSemaphore
    function WaitForSingleObject(handle, milliseconds) bind(c, name='WaitForSingleObject') result(r)
      import :: c_int, wp
      integer(wp), value :: handle
      integer(c_int), value :: milliseconds
      integer(c_int) :: r
    end function WaitForSingleObject
    function GetModuleHandleA(name) bind(c, name='GetModuleHandleA') result(handle)
      import :: c_char, wp
      character(kind=c_char), intent(in) :: name(*)
      integer(wp) :: handle
    end function GetModuleHandleA
    function GetProcAddress(handle, name) bind(c, name='GetProcAddress') result(address)
      import :: c_char, wp
      integer(wp), value :: handle
      character(kind=c_char), intent(in) :: name(*)
      integer(wp) :: address
    end function GetProcAddress
    function GetActiveProcessorCount(group) bind(c, name='GetActiveProcessorCount') result(n)
      import :: c_int
      integer(c_int), value :: group
      integer(c_int) :: n
    end function GetActiveProcessorCount
    function GetEnvironmentVariableA(name, value, size) bind(c, name='GetEnvironmentVariableA') result(n)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: name(*)
      character(kind=c_char), intent(out) :: value(*)
      integer(c_int), value :: size
      integer(c_int) :: n
    end function GetEnvironmentVariableA
    subroutine os_clock(count, rate)       ! services of the runtime library
      import :: wp
      integer(wp), intent(out) :: count, rate
    end subroutine os_clock
    integer(wp) function os_syscall(number, a, b, c, d, e, f)                ! Linux
      import :: wp
      integer(wp), intent(in) :: number, a, b, c, d, e, f
    end function os_syscall
    integer(wp) function os_address(s)
      import :: wp
      character(len=*), intent(in) :: s
    end function os_address
  end interface
  abstract interface                       ! of rt/par64.asm for Linux
    subroutine take_i(counter) bind(c)
      import :: c_int
      integer(c_int), intent(inout) :: counter
    end subroutine take_i
    subroutine give_i(counter, n) bind(c)
      import :: c_int
      integer(c_int), intent(inout) :: counter
      integer(c_int), value :: n
    end subroutine give_i
    integer(wp) function spawn_i(parameter, storage, bytes) bind(c)
      import :: wp
      integer(wp), intent(inout) :: parameter(*)
      integer(wp), value :: storage, bytes
    end function spawn_i
  end interface
  integer(c_int), target :: work = 0, ready = 0            ! semaphores
  ! ---- programs of the shell on the ESP32-P4: a second thread, which the system runs as another task (samples/tasks.f90). It
  ! gets the loop if it comes before the first one has done all the parts; the first one only waits if it is inside
  abstract interface
    integer function add_i(n, change)      ! returns the value before
      integer, intent(inout) :: n
      integer, intent(in) :: change
    end function add_i
    subroutine run_there_i(loop, limit)
      import :: wp
      integer(wp), intent(inout) :: loop(*)
      integer, intent(in) :: limit
    end subroutine run_there_i
  end interface
  integer, parameter :: ROOM_OF_APP = 2097152, STACK_BYTES = 131072, CLOSED = 1000, TURNS = 1500
  integer, parameter :: APP_PARK = 12, APP_WAKE = 13, APP_THREAD = 14
  integer(c_int), target :: inside = -CLOSED, news = 0, asleep = 0, waits = 0, second_words = 0
  integer, parameter :: STACK_ONE = 65536                  ! ESP32-S31: without a system; the second core only looks for work
  integer :: stack_low = 0
  integer(c_int), allocatable, target :: second(:)         ! 1024 bytes for the registers, its stack
  procedure(add_i), pointer :: add => null()
  procedure(run_there_i), pointer :: run_there => null()
  procedure(take_i), pointer :: take => null()
  procedure(give_i), pointer :: give => null()
contains
  ! loop: see par64.asm; v: values of the reductions, how: their operators (as in m_stmt) and types: 1 integer(4) or
  ! logical, 2 real(4), 3 integer(8), 4 real(8), 5 complex(4), 6 complex(8); + 16 * rank. For the arrays loop(11) is the address
  ! of a list with 3 words for each: address of the descriptor, address for the descriptor of the copies, place of a copy in the
  ! values of a part. loop(12): guess of the work of an iteration. code_at: where the code of par64.asm is
  subroutine run_parallel(loop, code_at, red, how, v)
    integer(wp), intent(inout), target :: loop(0:*)
    integer(wp), intent(in) :: code_at
    integer, intent(in) :: red, how(2, *)
    integer(wp), intent(inout) :: v(2, *)
    integer(wp), allocatable, target :: values(:, :)
    integer(wp) :: t0, t1
    integer(wp), pointer :: list(:, :)
    integer(wp) :: words, elements(8)
    integer :: parts, helpers, i, k, narray
    integer(wp) :: most
    real(8) :: rest
    procedure(run_i), pointer :: run
    procedure(room_i), pointer :: room
    nullify(run)
    if ($ONE) then
      if (stack_low == 0) stack_low = int(os_syscall(1016_wp, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp))
      most = min(int(number_of(c_loc(loop))) - stack_low - 8192, 45056)
    else if ($APP) then
      most = min(iand(int(number_of(c_loc(loop))), ROOM_OF_APP - 1) - (ROOM_OF_APP - STACK_BYTES) - 32768, 65536)
    else
      call c_f_procpointer(code_of(code_at + 32), room)
      most = min(room(loop), 1048576_wp)
    end if
    if (loop(5) - loop(3) > most) then     ! a large frame: do it without copies
      loop(0) = -1
      return
    end if
    parts = int(min(loop(2), int(MOST_PARTS, kind=wp)))
    words = max(2 * red, 1)                ! two words for each value: complex(8)
    narray = count(how(2, 1:red) >= 16)
    if (narray > 0) then
      call c_f_pointer(pointer_of(loop(11)), list, [3, narray])
      k = 0
      do i = 1, red
        if (how(2, i) < 16) cycle
        k = k + 1
        call make_model(list(1, k), list(2, k), how(2, i), elements(i))
        words = (words + 7) / 8 * 8 + 8    ! the threads do not write to the same line of the cache
        list(3, k) = 8 * words
        words = words + (elements(i) * bytes_of(how(2, i)) + 7) / 8
      end do
      parts = int(min(int(parts, kind=wp), MOST_WORDS / words, loop(2) * loop(12) / (4 * words)))
      if (parts < 2) then                  ! more work for the copies than for the loop
        loop(0) = -1
        return
      end if
    end if
    loop(0) = 0
    loop(1) = parts
    loop(8) = words
    allocate(values(words, parts))
    k = 0
    do i = 1, red
      if (how(2, i) < 16) cycle
      k = k + 1
      call neutral_values(values, list(3, k) / 8 + 1, elements(i), how(1, i), mod(how(2, i), 16))
    end do
    loop(7) = number_of(c_loc(values))
    if ($APP) then
      call c_f_procpointer(code_of(code_at + 16), run_there)
    else
      call c_f_procpointer(code_of(code_at + 16), run)
    end if
    if (busy) then                         ! inside of another construct: this thread alone
      call execute(huge(1))
    else
      busy = .true.
      if (nthread == 0) then
        if (index(compiler_options(), '-fast') > 0) pool(6) = 40896       ! subnormal numbers are 0, as in the first thread
        call start_pool(code_at)
      end if
      call os_clock(t0, frequency)
      call execute(1)                      ! the first part shows how much work it is
      call os_clock(t1, frequency)
      rest = real(t1 - t0, kind=8) / real(frequency, kind=8) * (parts - 1)
      helpers = min(nthread - 1, parts - 1, int(min(rest / SHORT, 1.0d6)))
      if (helpers > 0) then
        pool(2) = number_of(c_loc(loop))
        pool(3) = helpers
        call wake(helpers)
        call execute(huge(1))
        call wait_for_all()
      else
        call execute(huge(1))
      end if
      busy = .false.
    end if
    k = 0
    do i = 1, red
      if (how(2, i) < 16) then
        call combine(values(2*i-1:2*i, :), how(1, i), how(2, i), v(:, i))
      else
        k = k + 1
        call combine_arrays(values, list(3, k) / 8 + 1, elements(i), list(1, k), how(1, i), how(2, i))
      end if
    end do

  contains

    subroutine execute(limit)
      integer, intent(in) :: limit
      if ($APP) then
        call run_there(loop, limit)
      else
        call run(loop, limit)
      end if
    end subroutine execute
  end subroutine run_parallel

  subroutine wake(helpers)
    integer, intent(in) :: helpers
    integer(c_int) :: r
    if ($APP) then
      r = add(inside, CLOSED)              ! 0 or more: the loop is open
      r = add(news, 1)
      if ($ONE) return
      if (now(asleep) /= 0) call ask(now(first_words()), APP_WAKE)
    else if ($LINUX) then
      call give(work, helpers)
    else
      r = ReleaseSemaphore(pool(0), helpers, 0_wp)
    end if
  end subroutine wake

  subroutine wait_for_all()
    integer(c_int) :: r
    integer :: k
    integer(wp) :: error
    if ($APP) then
      if (add(inside, -CLOSED) == 0) return
      k = 0
      do while (now(inside) /= -CLOSED)
        k = k + 1
        if (k < TURNS) cycle
        k = 0
        if ($ONE) then                     ! does not come back if there was an error
          error = os_syscall(1015_wp, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp)
          cycle
        end if
        r = add(waits, 1)
        if (now(inside) /= -CLOSED) call ask(now(first_words()), APP_PARK)
        r = add(waits, -1)
      end do
    else if ($LINUX) then
      call take(ready)
    else
      r = WaitForSingleObject(pool(4), -1)
    end if
  end subroutine wait_for_all

  subroutine start_pool(code_at)
    integer(wp), intent(in) :: code_at
    if ($APP) then
      call start_second(code_at)
    else if ($LINUX) then
      call start_linux(code_at)
    else
      call start_windows(code_at)
    end if
  end subroutine start_pool

  integer function now(n)                  ! another thread changes it
    integer(c_int), intent(in) :: n
    now = n
  end function now

  function word_at(at) result(w)
    integer, intent(in) :: at
    integer(c_int), pointer :: w
    call c_f_pointer(pointer_of(int(at, kind=wp)), w)
  end function word_at

  function first_words() result(w)         ! the address of the words for the requests of the first thread, see samples/app.f90
    integer(c_int), pointer :: w
    w => word_at(iand(int(number_of(c_loc(inside))), -ROOM_OF_APP) + 8)
  end function first_words

  subroutine ask(at, number, a, b, c, d)   ! the system; like `request` in rt/bare32.c
    integer, intent(in) :: at, number
    integer, intent(in), optional :: a, b, c, d
    integer(c_int), pointer :: w, interrupt                ! no statement here may use the string stack: it belongs to the first thread
    w => word_at(at + 4)
    if (present(a)) w = a
    w => word_at(at + 8)
    if (present(b)) w = b
    w => word_at(at + 12)
    if (present(c)) w = c
    w => word_at(at + 16)
    if (present(d)) w = d
    interrupt => word_at(int(z'500E5010'))
    w => word_at(at)
    w = number
    interrupt = 1                          ! from here on this thread can be stopped until it is woken up:
    do while (now(w) /= 0)                 ! nothing that needs memory, whose lock the other one would miss
    end do
  end subroutine ask

  subroutine start_second(code_at)
    integer(wp), intent(in) :: code_at
    integer(c_int), pointer :: w(:)
    integer :: ios, at
    call c_f_procpointer(code_of(code_at + 64), add)
    nthread = 1
    if ($ONE) then
      allocate(second(STACK_ONE / 4), stat=ios)
      if (ios /= 0) return
      if (os_syscall(1014_wp, int(function_at(c_funloc(worker)), kind=wp), number_of(c_loc(second)), &
                     int(STACK_ONE, kind=wp), 0_wp, 0_wp, 0_wp) == 1) then
        nthread = 2
      else
        deallocate(second)
      end if
      return
    end if
    allocate(second(256 + STACK_BYTES / 4 + 4), stat=ios)
    if (ios /= 0) return
    second(1:80) = 0
    at = iand(int(number_of(c_loc(second))) + 15, -16)
    call c_f_pointer(pointer_of(int(now(first_words()), kind=wp)), w, [5])
    call ask(now(first_words()), APP_THREAD, function_at(c_funloc(worker)), at, at + 1024, STACK_BYTES)
    if (w(2) <= 0) then                    ! there is no second core, or the shell is an older one
      deallocate(second)
      return
    end if
    nthread = 2
    second_words = w(2)
  end subroutine start_second

  integer function function_at(p)
    type(c_funptr), intent(in) :: p
    integer(wp) :: a(1)
    a = transfer([p], a)
    function_at = int(a(1))
  end function function_at

  subroutine worker() bind(c)              ! the second thread; it never ends
    integer :: seen, k, r
    if (.not. $ONE) then
      do while (now(second_words) == 0)
      end do
    end if
    seen = 0
    do
      k = 0
      do while (now(news) == seen)
        k = k + 1
        if (k < TURNS) cycle
        k = 0
        if ($ONE) cycle
        r = add(asleep, 1)
        if (now(news) == seen) call ask(now(second_words), APP_PARK)
        r = add(asleep, -1)
      end do
      seen = now(news)
      if (add(inside, 1) >= 0) call run_second()
      if (add(inside, -1) == 1 - CLOSED) then
        if (now(waits) /= 0) call ask(now(second_words), APP_WAKE)
      end if
    end do
  end subroutine worker

  subroutine run_second()
    integer(wp), pointer :: loop(:)
    call c_f_pointer(pointer_of(pool(2)), loop, [16])
    call run_there(loop, huge(1))
  end subroutine run_second

  subroutine start_linux(code_at)
    integer(wp), intent(in) :: code_at
    procedure(spawn_i), pointer :: spawn
    character(len=:), allocatable :: text
    integer(wp), pointer :: stack
    integer(wp) :: h, n, bytes, at
    integer :: i, k, number
    call c_f_procpointer(code_of(code_at + 64), take)
    call c_f_procpointer(code_of(code_at + 80), give)
    call c_f_procpointer(code_of(code_at + 96), spawn)
    allocate(character(len=131072) :: text)
    n = os_syscall(204_wp, 0_wp, 1024_wp, os_address(text), 0_wp, 0_wp, 0_wp)                  ! sched_getaffinity
    nthread = 0
    do i = 1, int(n)
      nthread = nthread + popcnt(iachar(text(i:i)))
    end do
    nthread = max(1, min(nthread, MOST_THREADS))
    h = os_syscall(2_wp, os_address('/proc/self/environ' // c_null_char), 0_wp, 0_wp, 0_wp, 0_wp, 0_wp)
    text(1:1) = c_null_char
    k = 1
    do while (h >= 0 .and. k < len(text))
      n = os_syscall(0_wp, h, os_address(text) + k, int(len(text) - k, kind=wp), 0_wp, 0_wp, 0_wp)
      if (n <= 0) exit
      k = k + int(n)
    end do
    if (h >= 0) n = os_syscall(3_wp, h, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp)
    i = index(text(1:k), c_null_char // 'ENFOR_THREADS=')
    if (i > 0) then
      number = 0
      do i = i + 15, k
        if (text(i:i) < '0' .or. text(i:i) > '9' .or. number > 1000) exit
        number = 10 * number + iachar(text(i:i)) - 48
      end do
      if (number > 0) nthread = min(number, MOST_THREADS)
    end if
    pool(0) = number_of(c_loc(work))
    pool(1) = code_at + 64
    pool(4) = number_of(c_loc(ready))
    pool(5) = code_at + 80
    at = os_syscall(1000_wp, 4198408_wp, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp)       ! macOS (rt/mac64.c): where this place is now
    if (at <= 0) at = 4198408_wp                           ! Linux has no such call
    call c_f_pointer(pointer_of(at), stack)                ! option -stack, see rt/rtx64.asm
    bytes = 1048576 + stack + 131072 + 65536
    do i = 2, nthread
      at = os_syscall(9_wp, 0_wp, bytes, 3_wp, 147490_wp, -1_wp, 0_wp)       ! mmap like in rt/linux.asm
      if (at > 0) then
        n = os_syscall(10_wp, at, 1048576_wp, 0_wp, 0_wp, 0_wp, 0_wp)
        n = spawn(pool, at, bytes)
      end if
      if (at < 0 .or. n < 0) then
        nthread = i - 1
        exit
      end if
    end do
  end subroutine start_linux

  subroutine start_windows(code_at)
    integer(wp), intent(in) :: code_at
    integer(wp) :: dll, id
    integer(c_int) :: n
    integer :: i
    character(kind=c_char) :: text(8)
    nthread = min(GetActiveProcessorCount(65535), MOST_THREADS)
    n = GetEnvironmentVariableA('ENFOR_THREADS' // c_null_char, text, 8)
    if (n > 0 .and. n < 8) then            ! set ENFOR_THREADS=4
      id = 0
      do i = 1, n
        if (text(i) >= '0' .and. text(i) <= '9') id = 10 * id + iachar(text(i)) - 48
      end do
      if (id > 0) nthread = int(min(id, int(MOST_THREADS, kind=wp)))
    end if
    dll = GetModuleHandleA('kernel32.dll' // c_null_char)
    pool(0) = CreateSemaphoreA(0_wp, 0, MOST_THREADS, 0_wp)
    pool(1) = GetProcAddress(dll, 'WaitForSingleObject' // c_null_char)
    pool(4) = CreateEventA(0_wp, 0, 0, 0_wp)
    pool(5) = GetProcAddress(dll, 'SetEvent' // c_null_char)
    do i = 2, nthread
      if (CreateThread(0_wp, 65536_wp, code_at, pool, 0, 0_wp) == 0) then
        nthread = i - 1
        exit
      end if
    end do
  end subroutine start_windows

  pure integer function bytes_of(code)     ! size of a value
    integer, intent(in) :: code
    integer, parameter :: BYTES(6) = [4, 4, 8, 8, 8, 16]
    bytes_of = BYTES(mod(code, 16))
  end function bytes_of

  subroutine combine(a, op, kind_of, v)    ! in the order of the parts
    integer(wp), intent(in) :: a(:, :)
    integer, intent(in) :: op, kind_of
    integer(wp), intent(inout) :: v(2)
    complex(8) :: z
    complex :: c
    real(8) :: x, y
    real :: s, t
    integer(wp) :: m, n
    integer :: i
    select case (kind_of)
    case (4)
      x = transfer(v(1), x)
      do i = 1, size(a, dim=2)
        y = transfer(a(1, i), y)
        select case (op)
        case (1)
          x = x + y
        case (2)
          x = x * y
        case (3)
          x = max(x, y)
        case default
          x = min(x, y)
        end select
      end do
      v(1) = transfer(x, v(1))
    case (2)
      s = transfer(low_half(v(1)), s)
      do i = 1, size(a, dim=2)
        t = transfer(low_half(a(1, i)), t)
        select case (op)
        case (1)
          s = s + t
        case (2)
          s = s * t
        case (3)
          s = max(s, t)
        case default
          s = min(s, t)
        end select
      end do
      v(1) = transfer(s, 0)
    case (5)
      c = transfer(v(1), c)
      do i = 1, size(a, dim=2)
        if (op == 1) then
          c = c + transfer(a(1, i), c)
        else
          c = c * transfer(a(1, i), c)
        end if
      end do
      v(1) = transfer(c, v(1))
    case (6)
      z = transfer(v, z)
      do i = 1, size(a, dim=2)
        if (op == 1) then
          z = z + transfer(a(:, i), z)
        else
          z = z * transfer(a(:, i), z)
        end if
      end do
      v = transfer(z, v)
    case default
      m = v(1)
      if (kind_of == 1) m = low_half(v(1))
      do i = 1, size(a, dim=2)
        n = a(1, i)
        if (kind_of == 1) n = low_half(a(1, i))
        select case (op)
        case (1)
          m = m + n
        case (2)
          m = m * n
        case (3)
          m = max(m, n)
        case (4)
          m = min(m, n)
        case (5, 8)
          m = iand(m, n)
        case (6, 9)
          m = ior(m, n)
        case (10)
          m = ieor(ieor(m, n), 1_wp)
        case default
          m = ieor(m, n)
        end select
        if (kind_of == 1) m = low_half(m)  ! like integer(4)
      end do
      v(1) = m
    end select
  end subroutine combine

  ! ------------------------------------------------ arrays
  ! descriptor: address, address of the element with the subscripts 0, then lower bound, extent and stride in bytes for
  ! each dimension. The model is that of a contiguous copy at the address 0
  subroutine make_model(from, to, code, n)
    integer(wp), intent(in) :: from, to
    integer, intent(in) :: code
    integer(wp), intent(out) :: n
    integer(wp), pointer :: d(:), m(:)
    integer :: rank, k, bytes
    rank = code / 16
    bytes = bytes_of(code)
    call c_f_pointer(pointer_of(from), d, [2 + 3 * rank])
    call c_f_pointer(pointer_of(to), m, [2 + 3 * rank])
    n = 1
    m(1) = 0
    m(2) = 0
    do k = 1, rank
      m(3*k) = d(3*k)
      m(3*k+1) = d(3*k+1)
      m(3*k+2) = n * bytes
      m(2) = m(2) - m(3*k) * m(3*k+2)
      n = n * max(d(3*k+1), 0_wp)
    end do
  end subroutine make_model

  subroutine neutral_values(values, at, n, op, kind_of)
    integer(wp), intent(inout), target :: values(:, :)
    integer(wp), intent(in) :: at, n
    integer, intent(in) :: op, kind_of
    real(8), pointer :: x(:)
    real, pointer :: s(:)
    integer(wp), pointer :: j(:)
    integer, pointer :: i(:)
    complex(8), pointer :: z(:)
    complex, pointer :: c(:)
    integer :: k
    if (n == 0) return
    do k = 1, size(values, dim=2)
      associate (p => c_loc(values(at, k)))
        select case (kind_of)
        case (4)
          call c_f_pointer(p, x, [n])
          select case (op)
          case (1)
            x = -0.0d0
          case (2)
            x = 1
          case (3)
            x = transfer(-4503599627370496_wp, 0.0d0)      ! - infinity
          case default
            x = transfer(9218868437227405312_wp, 0.0d0)
          end select
        case (2)
          call c_f_pointer(p, s, [n])
          select case (op)
          case (1)
            s = -0.0
          case (2)
            s = 1
          case (3)
            s = transfer(-8388608, 0.0)
          case default
            s = transfer(2139095040, 0.0)
          end select
        case (5)
          call c_f_pointer(p, c, [n])
          c = cmplx(-0.0, -0.0)
          if (op == 2) c = 1
        case (6)
          call c_f_pointer(p, z, [n])
          z = cmplx(-0.0d0, -0.0d0, kind=8)
          if (op == 2) z = 1
        case (3)
          call c_f_pointer(p, j, [n])
          select case (op)
          case (2)
            j = 1
          case (3)
            j = -huge(j) - 1
          case (4)
            j = huge(j)
          case (5)
            j = -1
          case default
            j = 0
          end select
        case default
          call c_f_pointer(p, i, [n])
          select case (op)
          case (2, 8, 10)
            i = 1
          case (3)
            i = -huge(i) - 1
          case (4)
            i = huge(i)
          case (5)
            i = -1
          case default
            i = 0
          end select
        end select
      end associate
    end do
  end subroutine neutral_values

  ! array = array op part 1 op part 2 ...
  subroutine combine_arrays(values, at, n, desc, op, code)
    integer(wp), intent(inout), target :: values(:, :)
    integer(wp), intent(in) :: at, n, desc
    integer, intent(in) :: op, code
    integer(wp), pointer :: d(:)
    integer(wp) :: place, index(15), k, first
    integer(wp), pointer :: long
    integer, pointer :: short, a(:)
    complex(8), pointer :: z, y
    integer :: rank, bytes, r, turn
    if (n == 0) return
    rank = code / 16
    bytes = bytes_of(code)
    call c_f_pointer(pointer_of(desc), d, [2 + 3 * rank])
    first = number_of(c_loc(values(at, 1)))
    do turn = 1, 2                         ! into part 1; after that part 1 is the result
      if (turn == 2) then
        do r = 2, size(values, dim=2)
          call fold(first, number_of(c_loc(values(at, r))), n, op, mod(code, 16))
        end do
      end if
      index = 0
      place = d(1)
      do k = 0, n - 1                      ! the elements of the array can lie apart
        if (bytes == 16) then
          if (turn == 1) then
            call fold(first + 16 * k, place, 1_wp, op, mod(code, 16))
          else
            call c_f_pointer(pointer_of(place), z)
            call c_f_pointer(pointer_of(first + 16 * k), y)
            z = y
          end if
        else if (bytes == 8) then
          call c_f_pointer(pointer_of(place), long)
          if (turn == 1) then
            call fold(first + 8 * k, place, 1_wp, op, mod(code, 16))
          else
            long = values(at + k, 1)
          end if
        else
          call c_f_pointer(pointer_of(place), short)
          if (turn == 1) then
            call fold(first + 4 * k, place, 1_wp, op, mod(code, 16))
          else
            call c_f_pointer(pointer_of(first + 4 * k), a, [1])
            short = a(1)
          end if
        end if
        do r = 1, rank
          index(r) = index(r) + 1
          place = place + d(3*r+2)
          if (index(r) < d(3*r+1)) exit
          place = place - index(r) * d(3*r+2)
          index(r) = 0
        end do
      end do
    end do
  end subroutine combine_arrays

  ! a = a op b for n elements at the addresses a and b
  subroutine fold(a, b, n, op, code)
    integer(wp), intent(in) :: a, b, n
    integer, intent(in) :: op, code
    real(8), pointer :: x(:), y(:)
    real, pointer :: s(:), t(:)
    integer(wp), pointer :: j(:), k(:)
    integer, pointer :: i(:), l(:)
    complex(8), pointer :: z(:), w(:)
    complex, pointer :: c(:), d(:)
    integer(wp) :: p, q
    integer :: e, m
    p = a
    q = b
    m = int(n)
    select case (mod(code, 16))
    case (4)
      call c_f_pointer(pointer_of(p), x, [n])
      call c_f_pointer(pointer_of(q), y, [n])
      select case (op)
      case (1)
        do e = 1, m
          x(e) = x(e) + y(e)
        end do
      case (2)
        do e = 1, m
          x(e) = x(e) * y(e)
        end do
      case (3)
        do e = 1, m
          x(e) = max(x(e), y(e))
        end do
      case default
        do e = 1, m
          x(e) = min(x(e), y(e))
        end do
      end select
    case (2)
      call c_f_pointer(pointer_of(p), s, [n])
      call c_f_pointer(pointer_of(q), t, [n])
      select case (op)
      case (1)
        do e = 1, m
          s(e) = s(e) + t(e)
        end do
      case (2)
        do e = 1, m
          s(e) = s(e) * t(e)
        end do
      case (3)
        do e = 1, m
          s(e) = max(s(e), t(e))
        end do
      case default
        do e = 1, m
          s(e) = min(s(e), t(e))
        end do
      end select
    case (5)
      call c_f_pointer(pointer_of(p), c, [n])
      call c_f_pointer(pointer_of(q), d, [n])
      do e = 1, m
        if (op == 1) c(e) = c(e) + d(e)
        if (op == 2) c(e) = c(e) * d(e)
      end do
    case (6)
      call c_f_pointer(pointer_of(p), z, [n])
      call c_f_pointer(pointer_of(q), w, [n])
      do e = 1, m
        if (op == 1) z(e) = z(e) + w(e)
        if (op == 2) z(e) = z(e) * w(e)
      end do
    case (3)
      call c_f_pointer(pointer_of(p), j, [n])
      call c_f_pointer(pointer_of(q), k, [n])
      do e = 1, m
        select case (op)
        case (1)
          j(e) = j(e) + k(e)
        case (2)
          j(e) = j(e) * k(e)
        case (3)
          j(e) = max(j(e), k(e))
        case (4)
          j(e) = min(j(e), k(e))
        case (5)
          j(e) = iand(j(e), k(e))
        case (6)
          j(e) = ior(j(e), k(e))
        case default
          j(e) = ieor(j(e), k(e))
        end select
      end do
    case default
      call c_f_pointer(pointer_of(p), i, [n])
      call c_f_pointer(pointer_of(q), l, [n])
      if (op == 1) then
        do e = 1, m
          i(e) = i(e) + l(e)
        end do
        return
      end if
      do e = 1, m
        select case (op)
        case (2)
          i(e) = i(e) * l(e)
        case (3)
          i(e) = max(i(e), l(e))
        case (4)
          i(e) = min(i(e), l(e))
        case (5, 8)
          i(e) = iand(i(e), l(e))
        case (6, 9)
          i(e) = ior(i(e), l(e))
        case (10)
          i(e) = ieor(ieor(i(e), l(e)), 1)
        case default
          i(e) = ieor(i(e), l(e))
        end select
      end do
    end select
  end subroutine fold

  pure type(c_ptr) function pointer_of(a)
    integer(wp), intent(in) :: a
    type(c_ptr) :: p(1)
    p = transfer([a], p)
    pointer_of = p(1)
  end function pointer_of

  pure integer function low_half(v)
    integer(wp), intent(in) :: v
    integer :: w(2)
    w = transfer(v, w)
    low_half = w(1)
  end function low_half

  pure integer(wp) function number_of(p)
    type(c_ptr), intent(in) :: p
    number_of = transfer(p, number_of)
  end function number_of

  type(c_funptr) function code_of(a)
    integer(wp), intent(in) :: a
    type(c_funptr) :: p(1)
    p = transfer([a], p)
    code_of = p(1)
  end function code_of
end module enfor_parallel
