! Tasks on the ESP32-P4 without an operating system: several procedures in Fortran run at the same time, as it seems. The
! timer interrupts the one that is running and goes on with the next one, up to 1000 times in a second.
!
!   use tasks
!   id = start_task(blink)                     ! subroutine blink() is a task of its own from now on
!   call sleep_ms(20)                          ! the others run meanwhile
!   call wait_for_task(id)                     ! until it returns
!   call stop_task(id)                         ! or by force
!   call pause_task(id);  call resume_task(id)
!   type(semaphore) :: full
!   call post(full);  call wait(full)          ! wait: until somebody else has called post; also from interrupts
!
! enfor -esp32p4 -o program samples/interrupts.f90 samples/tasks.f90 program.f90
!
! The main program is a task, too; at its end everything ends. Every task has its own stack. All use the same variables of
! modules: put interrupts_off and interrupts_on around what must not be interrupted, or use semaphores, and read what others
! change with `current`. allocate, texts, read and write may be used everywhere: the change to another task waits until the
! library or the statement is ready. So a line is always written as a whole, but a long matmul or a read from the keyboard
! stops the others. The stack of a task is only checked 1000 times in a second: give enough to one with large local arrays.
!
! The second core (call second_core(ok)) only runs programs with their own memory, see apps.f90; they are on this core when it
! is free. All decisions are made here, by the first core: it gives the second one a context and interrupts it. So nothing
! here is ever changed by both at the same time.
!
! How it works: rt/bare32.c saves all registers when an interrupt comes; `choose` tells it whose registers it shall load.
module tasks
  use iso_c_binding, only: c_ptr, c_funptr, c_f_pointer, c_funloc, c_loc, c_null_ptr
  use interrupts
  implicit none
  private
  public :: second_core, core_of, idle_second_ms, words_of, next_request, answer, put_off, APP_SLEEP, BROKEN, start_task, &
    start_twin, twin_of, sleep_ms, give_way, wait_for_task, this_task, semaphore, post, wait, milliseconds, idle_ms, &
    stop_task, pause_task, resume_task, PAUSED, task_runs, task_ms, UNUSED, READY, ASLEEP, WAITING, task_state

  integer, parameter :: MOST = 16, IDLE = MOST + 1               ! task 0 is the main program
  integer, parameter :: SLICE = 10                               ! milliseconds until it is somebody else's turn
  integer, parameter :: UNUSED = 0, READY = 1, ASLEEP = 2, WAITING = 3, PAUSED = 4
  integer, parameter :: BROKEN = 5                               ! of a program with its own memory: its stack was too small
  integer, parameter :: APP_SLEEP = 1, APP_PARK = 12, APP_WAKE = 13, ASKS = -2, LATER = -3, PARKED = -4     ! see rt/bare32.c, `request`; both wait for the answer
  integer, parameter :: CALL_AT = int(z'4FF50B90')
  integer, parameter :: GUARD = int(z'5AFE5AFE')
  integer, parameter :: TIMER = int(z'500E2000'), REQUEST = int(z'500E5010')
  integer, parameter :: NEXT = int(z'4FF50B80'), NOW_AT = NEXT + 4, CAN = NEXT + 8, SP_AT = NEXT + 12   ! struct state in rt/bare32.c
  integer, parameter :: TICK_LINE = 16, CHANGE_LINE = 19

  abstract interface
    subroutine work()
    end subroutine work
  end interface

  type :: task_t
    integer :: context(133) = 0                                  ! struct context in rt/bare32.c
    integer :: state = UNUSED, until = 0, on = 0, low = 0, ms = 0
    procedure(work), pointer, nopass :: job => null()
    integer, pointer :: stack(:) => null()
    logical :: own = .true.                                      ! the stack was allocated here
    logical :: app = .false.                                     ! a program with its own memory, see apps.f90
    integer :: calls(16) = 0                                     ! its requests
    logical :: any_core = .false.                                ! also for the second core
    integer :: twin = 0                                          ! the other thread of the same program, see lib/f_par.f90
    logical :: awake = .false.                                   ! APP_WAKE came before APP_PARK
  end type task_t
  type :: semaphore
    integer :: count = 0
  end type semaphore
  type(task_t), target :: t(0:IDLE)
  type(semaphore), target :: requests

  integer, target :: me = 0, clock = 0, micro = 0, idle_clock = 0
  integer :: period = 0, used = 0, urgent = -1, nothing = 0
  logical :: want = .false., started = .false.
  integer, parameter :: ONE_START = NEXT + 32, ONE_PAGE = NEXT + 36, ONE_NEXT = NEXT + 40, ONE_NOW = NEXT + 44
  integer, parameter :: REQUEST_ONE = int(z'500E5014')
  integer, target :: one = -1, idle_one = 0    ! the task there, -1: none
  integer :: one_idle = 0, one_used = 0        ! the context of the loop that does nothing there
  logical :: one_on = .false.
  integer, allocatable :: one_memory(:)

contains

  function pointer_to(at) result(r)            ! without transfer, which asks for memory: not possible in an interrupt
    integer, intent(in) :: at
    integer, pointer :: r, word
    type(c_ptr), target :: p
    p = c_null_ptr
    call c_f_pointer(c_loc(p), word)
    word = at
    call c_f_pointer(p, r)
  end function pointer_to

  integer function peek(at)
    integer, intent(in) :: at
    integer, pointer :: r
    r => pointer_to(at)
    peek = r
  end function peek

  subroutine poke(at, value)
    integer, intent(in) :: at, value
    integer, pointer :: r
    r => pointer_to(at)
    r = value
  end subroutine poke

  integer function place(x)                    ! the address of a variable
    integer, target, intent(in) :: x
    integer, pointer :: word
    type(c_ptr), target :: p
    p = c_loc(x)
    call c_f_pointer(c_loc(p), word)
    place = word
  end function place

  integer function place_of(entry)
    type(c_funptr), target, intent(in) :: entry
    integer, pointer :: word
    call c_f_pointer(c_loc(entry), word)
    place_of = word
  end function place_of

  ! ---- the timer, unit 1 of three
  subroutine set_period(us)
    integer, intent(in) :: us
    period = us
    call poke(TIMER, ibclr(peek(TIMER), 23))
    call poke(TIMER + int(z'38'), 16 * us)
    call poke(TIMER + int(z'54'), 1)
    call poke(TIMER + int(z'38'), ibset(16 * us, 30))
    call poke(TIMER, ibset(peek(TIMER), 23))
  end subroutine set_period

  subroutine tick_entry() bind(c)
    integer :: k
    call poke(TIMER + int(z'6C'), 2)
    nothing = peek(TIMER + int(z'70'))         ! it has arrived
    micro = micro + period
    if (micro >= 1000) then
      micro = micro - 1000
      clock = clock + 1
      used = used + 1
      t(me)%ms = t(me)%ms + 1
      if (me == IDLE) idle_clock = idle_clock + 1
      do k = 0, MOST
        if (t(k)%state /= ASLEEP) cycle
        if (clock - t(k)%until < 0) cycle
        t(k)%state = READY
        if (t(k)%app .and. t(k)%calls(1) == APP_SLEEP) t(k)%calls(1) = 0
        urgent = k
        want = .true.
      end do
      if (used >= SLICE) want = .true.
      if (one_on) then
        one_used = one_used + 1
        if (.not. one_free()) then
          t(one)%ms = t(one)%ms + 1
          if (t(one)%stack(1) /= GUARD) t(one)%state = BROKEN
        else
          idle_one = idle_one + 1
        end if
        call choose_one()
        if (one_free() .and. t(me)%any_core) want = .true.       ! it can move there
      end if
    end if
    if (me > 0) then                           ! is there room left on its stack?
      if (t(me)%stack(1) /= GUARD .or. peek(SP_AT) - t(me)%low < 1024) then
        if (.not. t(me)%app) then
          call poke(NEXT, 1)
          return
        end if
        t(me)%state = BROKEN                   ! only this one ends, see task_state
        want = .true.
      end if
    end if
    if (want) call choose()
  end subroutine tick_entry

  subroutine change_entry() bind(c)            ! somebody wrote to REQUEST
    integer :: k, n
    call poke(REQUEST, 0)
    nothing = peek(REQUEST)
    do n = 1, MOST                             ! whose request is it? It may come from the other core
      if (.not. t(n)%app .or. t(n)%calls(1) == 0 .or. t(n)%state /= READY) cycle
      if (t(n)%calls(1) == APP_SLEEP) then
        t(n)%until = clock + t(n)%calls(2) + 1
        t(n)%state = ASLEEP                    ! the word becomes 0 when it wakes up
      else if (t(n)%calls(1) == APP_PARK) then ! until the other thread wakes it up
        if (t(n)%awake) then
          t(n)%calls(1) = 0
        else
          t(n)%state = WAITING
          t(n)%on = PARKED
        end if
        t(n)%awake = .false.
      else if (t(n)%calls(1) == APP_WAKE) then
        k = t(n)%twin
        if (k > 0) then
          if (t(k)%state == WAITING .and. t(k)%on == PARKED) then
            t(k)%calls(1) = 0
            t(k)%on = 0
            t(k)%state = READY
            urgent = k
          else
            t(k)%awake = .true.
          end if
        end if
        t(n)%calls(1) = 0
      else                                     ! the others are for a task that calls next_request
        t(n)%state = WAITING
        t(n)%on = ASKS
        requests%count = requests%count + 1
        do k = 0, MOST
          if (t(k)%state /= WAITING .or. t(k)%on /= place(requests%count)) cycle
          t(k)%state = READY
          urgent = k
          exit
        end do
      end if
    end do
    if (one_on) call choose_one()
    want = .true.
    call choose()
  end subroutine change_entry

  ! ---- the second core
  logical function one_free()                  ! nobody is there, or somebody who waits
    one_free = .true.
    if (one >= 0) one_free = t(one)%state /= READY
  end function one_free

  subroutine choose_one()
    integer :: k, j
    logical :: free
    free = one_free()
    if (.not. free .and. one_used < SLICE) return
    do k = 1, MOST                             ! somebody else who is ready and not on the first core just now
      j = mod(max(one, 0) + k, MOST + 1)
      if (j /= me .and. j /= one .and. t(j)%any_core .and. t(j)%state == READY) exit
    end do
    one_used = 0
    if (k <= MOST) then
      call give_one(j)
    else if (one >= 0) then                    ! who sleeps or waits can stay there, who has ended cannot
      if (all(t(one)%state /= [READY, ASLEEP, WAITING])) call give_one(-1)
    end if
  end subroutine choose_one

  subroutine give_one(n)                       ! returns when the task that was there is saved
    integer, intent(in) :: n
    integer :: context, k
    context = one_idle
    if (n >= 0) context = place(t(n)%context(1))
    call poke(ONE_NEXT, context)
    call poke(REQUEST_ONE, 1)
    do k = 1, 10000000
      if (peek(ONE_NOW) == context) exit
    end do
    one = n
    one_used = 0
  end subroutine give_one

  subroutine second_core(ok)                   ! wakes it up; without it everything runs on the first one
    logical, intent(out) :: ok
    integer :: k
    ok = one_on
    if (ok .or. .not. started) return
    allocate(one_memory(1024 + 4))
    one_memory = 0
    call poke(ONE_NOW, 0)
    call poke(ONE_PAGE, iand(place(one_memory(1)) + 15, -16))
    call poke(ONE_START, 1)                    ! the next interrupt does it, see rt/bare32.c
    do k = 1, 20
      call sleep_ms(5)
      one_idle = peek(ONE_NOW)
      if (one_idle /= 0) exit
    end do
    one_on = one_idle /= 0
    ok = one_on
  end subroutine second_core

  integer function core_of(id)                 ! 1 or 2
    integer, intent(in) :: id
    core_of = merge(2, 1, current(one) == id)
  end function core_of

  integer function idle_second_ms()
    idle_second_ms = current(idle_one)
  end function idle_second_ms

  logical function not_here(k)                 ! the first core cannot take this one or leaves it to the other one
    integer, intent(in) :: k
    not_here = k == one
    if (one_on .and. t(k)%any_core) not_here = not_here .or. one_free()
  end function not_here

  subroutine choose()
    integer :: k, n, j
    if (peek(CAN) == 0) then                   ! in the library: ask again soon
      if (period /= 50) call set_period(50)
      return
    end if
    if (period /= 1000) call set_period(1000)
    want = .false.
    used = 0
    n = -1
    if (urgent >= 0) then
      if (t(urgent)%state == READY .and. .not. not_here(urgent)) n = urgent
    end if
    urgent = -1
    do k = 1, MOST + 1
      if (n >= 0) exit
      j = mod(min(me, MOST) + k, MOST + 1)
      if (t(j)%state == READY .and. .not. not_here(j)) n = j
    end do
    if (n < 0) n = IDLE
    if (n == me) return
    call poke(NOW_AT, place(t(me)%context(1)))
    call poke(NEXT, place(t(n)%context(1)))
    call poke(CALL_AT, place(t(n)%calls(1)))
    me = n
  end subroutine choose

  ! ---- the life of a task
  subroutine task_entry() bind(c)              ! every task starts here, with its own stack
    integer :: k
    k = current(me)
    call t(k)%job()
    call interrupts_off()
    t(k)%state = UNUSED
    do k = 0, MOST
      if (t(k)%state == WAITING .and. t(k)%on == -1) t(k)%state = READY
    end do
    call interrupts_on()
    do
      call poke(REQUEST, 1)
    end do
  end subroutine task_entry

  subroutine rest()                            ! when nobody has anything to do
    do
      nothing = 0
    end do
  end subroutine rest

  subroutine prepare(k, job, stack, at)
    integer, intent(in) :: k, stack            ! stack: bytes
    integer, intent(in), optional :: at        ! the address, otherwise it is allocated
    procedure(work) :: job
    integer :: top
    if (.not. t(k)%own) nullify(t(k)%stack)
    if (associated(t(k)%stack)) then
      if (size(t(k)%stack) < stack / 4 .or. present(at)) deallocate(t(k)%stack)
    end if
    t(k)%own = .not. present(at)
    t(k)%app = present(at)
    t(k)%any_core = .false.
    t(k)%twin = 0
    t(k)%awake = .false.
    t(k)%on = 0
    t(k)%calls = 0
    if (present(at)) call c_f_pointer(address(at), t(k)%stack, [stack / 4])
    if (.not. associated(t(k)%stack)) allocate(t(k)%stack(stack / 4))
    t(k)%stack(1) = GUARD
    t(k)%low = place(t(k)%stack(1))
    top = iand(t(k)%low + 4 * size(t(k)%stack), -16)
    t(k)%job => job
    t(k)%context(1:130) = 0                    ! behind: its place for texts, the next one can use it
    t(k)%context(1 + 2) = top - 64
    t(k)%context(1 + 3) = int(z'4FF50800')
    t(k)%context(129) = place_of(c_funloc(task_entry))
  end subroutine prepare

  type(c_ptr) function address(at)
    integer, intent(in) :: at
    type(c_ptr), target :: p
    integer, pointer :: word
    p = c_null_ptr
    call c_f_pointer(c_loc(p), word)
    word = at
    address = p
  end function address

  integer function start_task(job, stack, at, first, any_core) result(k)   ! 0: there are too many
    procedure(work) :: job
    integer, intent(in), optional :: stack     ! bytes, otherwise 16384
    integer, intent(in), optional :: at        ! its address: then this is a program with its own memory, see apps.f90,
    integer, intent(in), optional :: first     ! that starts at this address
    logical, intent(in), optional :: any_core  ! and can run on the second core, too
    integer :: n
    n = 16384
    if (present(stack)) n = max(stack, 4096)
    if (.not. started) then
      started = .true.
      t(0)%state = READY
      call prepare(IDLE, rest, 4096)
      call set_period(1000)
      call poke(TIMER + int(z'6C'), 2)
      call poke(TIMER + int(z'64'), ior(peek(TIMER + int(z'64')), 2))
      call connect_interrupt(CHANGE_LINE, int(z'13C'), c_funloc(change_entry))
      call connect_interrupt(TICK_LINE, int(z'D8'), c_funloc(tick_entry))
    end if
    call interrupts_off()
    do k = 1, MOST
      if (t(k)%state == UNUSED) exit
    end do
    if (k <= MOST) then
      call prepare(k, job, n, at)
      if (present(first)) t(k)%context(129) = first
      if (present(any_core)) t(k)%any_core = any_core
      t(k)%ms = 0
      t(k)%state = READY
    else
      k = 0
    end if
    call interrupts_on()
  end function start_task

  integer function start_twin(id, first, registers, stack, bytes) result(k)     ! a second thread of a program with its own memory
    integer, intent(in) :: id, first, registers, stack, bytes                  ! 0: it is not possible or not useful
    integer :: words
    k = 0
    if (.not. one_on .or. t(id)%twin /= 0) return
    call interrupts_off()
    k = start_task(rest, stack=bytes, at=stack, first=first, any_core=.true.)   ! rest: never runs
    if (k > 0) then
      words = place(t(k)%calls(1))
      t(k)%context(1 + 3) = registers
      call poke(registers + 256, words)        ! struct own in rt/bare32.c
      t(k)%twin = id
      t(id)%twin = k
    end if
    call interrupts_on()
  end function start_twin

  integer function twin_of(id)                 ! 0: none
    integer, intent(in) :: id
    twin_of = 0
    if (id >= 0 .and. id <= MOST) twin_of = t(id)%twin
  end function twin_of

  subroutine stop_task(id)                     ! from outside: it does not go on, wherever it is (never in the library or while the
    integer, intent(in) :: id                  ! interrupts are off). What it has allocated is lost, its semaphores stay as they are
    integer :: k
    if (id < 1 .or. id > MOST) return
    call interrupts_off()
    t(id)%state = UNUSED
    if (t(id)%twin > 0) t(t(id)%twin)%twin = 0
    t(id)%twin = 0
    if (id == one) call give_one(-1)           ! its memory may have another use soon
    do k = 0, MOST
      if (t(k)%state == WAITING .and. t(k)%on == -1) t(k)%state = READY
    end do
    call interrupts_on()
    if (id == current(me)) call stay(id)
  end subroutine stop_task

  subroutine pause_task(id)
    integer, intent(in) :: id
    if (id < 1 .or. id > MOST) return
    call interrupts_off()
    if (t(id)%state /= UNUSED) t(id)%state = PAUSED
    if (id == one) call give_one(-1)
    call interrupts_on()
    if (id == current(me)) call stay(id)
  end subroutine pause_task

  subroutine resume_task(id)                   ! what it slept or waited for is asked again, a sleep has ended
    integer, intent(in) :: id
    integer :: k
    if (id < 1 .or. id > MOST) return
    call interrupts_off()
    if (t(id)%state == PAUSED) then
      t(id)%state = READY
      if (t(id)%app .and. t(id)%calls(1) == APP_SLEEP) t(id)%calls(1) = 0
      if (t(id)%app .and. t(id)%on == LATER .and. t(id)%calls(1) /= 0) then
        t(id)%state = WAITING
      else if (t(id)%app .and. t(id)%on == ASKS .and. t(id)%calls(1) /= 0) then     ! its request is still open
        t(id)%state = WAITING
        requests%count = requests%count + 1
        do k = 0, MOST
          if (t(k)%state == WAITING .and. t(k)%on == place(requests%count)) t(k)%state = READY
        end do
      else if (t(id)%app .and. t(id)%on == PARKED) then    ! it looks again
        t(id)%calls(1) = 0
        t(id)%on = 0
      else if (t(id)%app .and. t(id)%calls(1) /= 0) then   ! nobody has seen it yet
        call poke(REQUEST, 1)
      end if
    end if
    call interrupts_on()
  end subroutine resume_task

  integer function task_state(id)              ! UNUSED, READY, ASLEEP, WAITING or PAUSED
    integer, intent(in) :: id
    task_state = UNUSED
    if (id >= 0 .and. id <= MOST) task_state = current(t(id)%state)
  end function task_state

  ! ---- requests of programs with their own memory
  subroutine next_request(id, calls)           ! waits for one; calls: its words, the number is the first one
    integer, intent(out) :: id
    integer, pointer, intent(out) :: calls(:)
    do
      call wait(requests)
      do id = 1, MOST
        if (t(id)%app .and. current(t(id)%state) == WAITING .and. t(id)%on == ASKS) then
          calls => t(id)%calls
          return
        end if
      end do                                   ! none: somebody has stopped it meanwhile
    end do
  end subroutine next_request

  function words_of(id) result(calls)          ! of the request that was put off
    integer, intent(in) :: id
    integer, pointer :: calls(:)
    calls => t(id)%calls
  end function words_of

  subroutine put_off(id)                       ! the answer to the request that was just returned comes later
    integer, intent(in) :: id
    t(id)%on = LATER
  end subroutine put_off

  subroutine answer(id)                        ! the results are in the words: it goes on
    integer, intent(in) :: id
    call interrupts_off()
    t(id)%calls(1) = 0
    t(id)%on = 0
    if (t(id)%state == WAITING) t(id)%state = READY
    call interrupts_on()
  end subroutine answer

  logical function task_runs(id)
    integer, intent(in) :: id
    task_runs = task_state(id) /= UNUSED
  end function task_runs

  integer function task_ms(id)                 ! so long it has used the processor
    integer, intent(in) :: id
    task_ms = 0
    if (id >= 0 .and. id <= MOST) task_ms = current(t(id)%ms)
  end function task_ms

  integer function this_task()                 ! 0: the main program
    this_task = current(me)
  end function this_task

  integer function milliseconds()              ! since the first task was started
    milliseconds = current(clock)
  end function milliseconds

  integer function idle_ms()                   ! so long nobody had anything to do
    idle_ms = current(idle_clock)
  end function idle_ms

  subroutine give_way()                        ! somebody else's turn
    call poke(REQUEST, 1)
    nothing = peek(REQUEST)
  end subroutine give_way

  subroutine stay(k)                           ! until somebody makes task k ready
    integer, intent(in) :: k
    call give_way()
    do while (peek(place(t(k)%state)) /= READY)
    end do
  end subroutine stay

  subroutine sleep_ms(ms)
    integer, intent(in) :: ms
    integer :: k
    if (.not. started) return
    k = current(me)
    call interrupts_off()
    t(k)%until = clock + ms + 1                ! the present millisecond does not count
    t(k)%state = ASLEEP
    call interrupts_on()
    call stay(k)
  end subroutine sleep_ms

  subroutine wait_for_task(id)
    integer, intent(in) :: id
    integer :: k
    if (id < 1 .or. id > MOST) return
    k = current(me)
    do
      call interrupts_off()
      if (t(id)%state == UNUSED) exit
      t(k)%on = -1
      t(k)%state = WAITING
      call interrupts_on()
      call stay(k)
    end do
    call interrupts_on()
  end subroutine wait_for_task

  subroutine wait(s)
    type(semaphore), target, intent(inout) :: s
    integer :: k
    k = current(me)
    do
      call interrupts_off()
      if (s%count > 0) exit
      t(k)%on = place(s%count)
      t(k)%state = WAITING
      call interrupts_on()
      call stay(k)
    end do
    s%count = s%count - 1
    call interrupts_on()
  end subroutine wait

  subroutine post(s)
    type(semaphore), target, intent(inout) :: s
    integer :: k
    call interrupts_off()
    s%count = s%count + 1
    do k = 0, MOST
      if (t(k)%state /= WAITING .or. t(k)%on /= place(s%count)) cycle
      t(k)%state = READY
      urgent = k
      call poke(REQUEST, 1)
      exit
    end do
    call interrupts_on()
  end subroutine post
end module tasks
