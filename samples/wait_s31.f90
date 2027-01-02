! Finds out why the USB connection of an ESP32-S31 is lost: shows the watchdogs, then the seconds for 5 minutes, without input.
!   enfor -esp32s31 samples/wait_s31.f90 -o wait_s31        python tools/p4run.py wait_s31
program wait_s31
  use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_loc, c_f_pointer
  implicit none
  integer, parameter :: LP_WDT = int(z'20801000'), TIMER0 = int(z'20580048'), TIMER1 = int(z'20581048')
  integer :: from, now, rate, last, seconds
  print '(a,4(1x,z8.8))', 'watchdogs:', peek(LP_WDT), peek(LP_WDT + 28), peek(TIMER0), peek(TIMER1)
  call system_clock(from, rate)
  last = -1
  do
    call system_clock(now)
    seconds = (now - from) / rate
    if (seconds == last) cycle
    last = seconds
    print '(i0,a)', seconds, ' s'
    if (seconds >= 300) exit
  end do
contains
  integer function peek(at)
    integer, intent(in) :: at
    integer, pointer :: r
    r => pointer_to(at)
    peek = r
  end function peek
  function pointer_to(at) result(r)            ! without transfer, which asks for memory: not possible in an interrupt
    integer, intent(in) :: at
    integer, pointer :: r, word
    type(c_ptr), target :: p
    p = c_null_ptr
    call c_f_pointer(c_loc(p), word)
    word = at
    call c_f_pointer(p, r)
  end function pointer_to
end program wait_s31
