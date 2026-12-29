! Interrupts of the ESP32-P4 without an operating system: a procedure in Fortran is called at certain times or when a pin
! changes, whatever the program is doing at the moment.
!
!   use interrupts
!   call on_timer(tick, 1000)                  ! subroutine tick() every 1000 microseconds
!   call on_pin(touched, 1, FALLING)           ! subroutine touched() when pin 1 goes from high to low
!   call interrupts_off(); ...; call interrupts_on()       ! around variables that are used on both sides
!
! enfor -esp32p4 -o program samples/interrupts.f90 program.f90
!
! What such a procedure may do: calculate, change variables of modules, use registers (peek, poke). It must be short and must
! not use read, write, allocate, functions with arrays as results, transfer or longer texts, because the program may be in the
! middle of the same. A second interrupt waits until the first procedure is ready. The program must not keep a variable that a
! procedure changes in a loop without anything else: ask for it with a function, see `current`.
!
! rt/bare32.c: all registers are saved, then the procedure works on the stack of the program, below what is in use there.
module interrupts
  use iso_c_binding, only: c_ptr, c_funptr, c_f_pointer, c_funloc, c_loc, c_null_ptr
  implicit none
  private
  public :: on_timer, on_pin, connect_interrupt, interrupts_off, interrupts_on, current, RISING, FALLING, BOTH_EDGES

  integer, parameter :: RISING = 1, FALLING = 2, BOTH_EDGES = 3
  integer, parameter :: HANDLERS = int(z'4FF50C00')              ! table of the addresses, see struct state in rt/bare32.c
  integer, parameter :: CLIC = int(z'20801000'), ROUTES = int(z'500D6000'), TIMER = int(z'500E2000')
  integer, parameter :: GPIO = int(z'500E0000'), IOMUX = int(z'500E1000')
  integer, parameter :: TIMER_LINE = 17, PIN_LINE = 18           ! numbers of the processor; 16 to 47 are free; tasks.f90: 16, 19
  integer, parameter :: ALLOWED = int(z'3FC00100')               ! machine mode, level 1, on; the request stays until it is answered

  abstract interface
    subroutine handler()
    end subroutine handler
  end interface
  procedure(handler), pointer :: timer_job => null()
  type :: job_t
    procedure(handler), pointer, nopass :: job => null()
  end type job_t
  type(job_t) :: pin_jobs(0:31)
  integer :: lines_on = 0, depth = 0, last_state = 0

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

  integer function current(x)                  ! the value of a variable now, from memory
    integer, intent(in) :: x
    current = x
  end function current

  ! ---- what the processor calls
  subroutine timer_entry() bind(c)
    call poke(TIMER + int(z'6C'), 1)           ! answered; reading makes sure that it has arrived there
    last_state = peek(TIMER + int(z'70'))
    call timer_job()
  end subroutine timer_entry

  subroutine pin_entry() bind(c)
    integer :: which, k
    which = peek(GPIO + int(z'44'))
    call poke(GPIO + int(z'4C'), which)
    do k = 0, 31
      if (btest(which, k)) then
        if (associated(pin_jobs(k)%job)) call pin_jobs(k)%job()
      end if
    end do
  end subroutine pin_entry

  subroutine connect_interrupt(line, source, entry)      ! source: its place in the interrupt matrix
    integer, intent(in) :: line, source
    type(c_funptr), target, intent(in) :: entry
    integer, pointer :: address
    call c_f_pointer(c_loc(entry), address)
    call poke(HANDLERS + 4 * line, address)
    call poke(ROUTES + source, line)
    lines_on = ibset(lines_on, line - 16)
    if (depth == 0) call poke(CLIC + 4 * line, ALLOWED)
  end subroutine connect_interrupt

  subroutine on_timer(job, microseconds)       ! up to 4 seconds
    procedure(handler) :: job
    integer, intent(in) :: microseconds
    call poke(TIMER + int(z'64'), iand(peek(TIMER + int(z'64')), not(1)))
    call poke(TIMER, ibclr(peek(TIMER), 24))
    timer_job => job
    call poke(TIMER + int(z'34'), 16 * microseconds)              ! 16 MHz
    call poke(TIMER + int(z'50'), 1)
    call poke(TIMER + int(z'34'), ibset(16 * microseconds, 30))   ! again and again
    call poke(TIMER, ibset(peek(TIMER), 24))
    call poke(TIMER + int(z'6C'), 1)
    call poke(TIMER + int(z'64'), ior(peek(TIMER + int(z'64')), 1))
    call connect_interrupt(TIMER_LINE, int(z'D4'), c_funloc(timer_entry))
  end subroutine on_timer

  subroutine on_pin(job, pin, edge)            ! pins 0 to 31; the pin becomes an input
    procedure(handler) :: job
    integer, intent(in) :: pin, edge
    call poke(GPIO + int(z'28'), ibset(0, pin))
    call poke(IOMUX + 4 + 4 * pin, int(z'1B00'))                  ! GPIO, input on, resistor on
    pin_jobs(pin)%job => job
    call poke(GPIO + int(z'4C'), ibset(0, pin))
    call poke(GPIO + int(z'74') + 4 * pin, edge * 128 + 8192)
    call connect_interrupt(PIN_LINE, int(z'128'), c_funloc(pin_entry))
  end subroutine on_pin

  subroutine interrupts_off()                  ! for all tasks, too: nobody else runs until interrupts_on
    integer :: k
    logical :: still
    do                                         ! line 16 is the last one: it brings a task back that is interrupted here
      still = .false.
      do k = 31, 0, -1
        if (btest(lines_on, k)) call poke(CLIC + 64 + 4 * k, ibclr(ALLOWED, 8))
      end do
      do k = 0, 31                             ! another task may have switched them on again meanwhile
        if (btest(lines_on, k)) still = still .or. btest(peek(CLIC + 64 + 4 * k), 8)
      end do
      if (.not. still) exit
    end do
    depth = depth + 1
  end subroutine interrupts_off

  subroutine interrupts_on()
    integer :: k
    depth = max(0, depth - 1)
    if (depth > 0) return
    do k = 0, 31
      if (btest(lines_on, k)) call poke(CLIC + 64 + 4 * k, ALLOWED)
    end do
  end subroutine interrupts_on
end module interrupts
