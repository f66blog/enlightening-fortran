! Tasks on the ESP32-P4: five of them calculate, use memory and texts, write and wait for each other.
! enfor -esp32p4 -o tasks-test samples/interrupts.f90 samples/tasks.f90 samples/tasks_test.f90
module jobs
  use tasks
  use interrupts
  implicit none
  type(semaphore) :: full, empty, bell
  integer :: box(0:7) = 0, total = 0, shared = 0, wrong = 0, rings = 0
  real(8) :: sums(2) = 0
contains
  subroutine calculate()                       ! real(8) without hardware: most of the time in the library
    real(8) :: s
    integer :: k
    s = 0
    do k = 1, 400000
      s = s + 1.0d0 / real(k, kind=8)**2
    end do
    sums(1) = s
  end subroutine calculate

  subroutine texts()                           ! memory and temporary texts, always different ones
    character(len=:), allocatable :: line
    integer, allocatable :: a(:)
    integer :: k
    do k = 1, 20000
      line = repeat(achar(65 + mod(k, 26)), mod(k, 50) + 1) // digits(k) // trim('x  ')
      allocate(a(mod(k * 7, 300) + 1))
      a = k
      if (len(line) /= mod(k, 50) + 2 + len_trim(digits(k)) .or. any(a /= k)) wrong = wrong + 1
      if (line(1:1) /= achar(65 + mod(k, 26))) wrong = wrong + 1
      deallocate(a)
    end do
  end subroutine texts

  function digits(k) result(d)
    integer, intent(in) :: k
    character(len=:), allocatable :: d
    character(len=12) :: number
    write(number, '(i0)') k
    d = trim(number)
  end function digits

  subroutine count_up()                        ! two of them, the same variable
    integer :: k
    do k = 1, 100000
      call interrupts_off()
      shared = shared + 1
      call interrupts_on()
    end do
  end subroutine count_up

  subroutine producer()
    integer :: k
    do k = 1, 2000
      call wait(empty)
      box(mod(k, 8)) = k
      call post(full)
    end do
  end subroutine producer

  subroutine ring()                            ! an interrupt
    call post(bell)
  end subroutine ring

  subroutine listener()
    integer :: k
    do k = 1, 100
      call wait(bell)
      rings = rings + 1
    end do
  end subroutine listener

  subroutine writer()
    integer :: k
    do k = 1, 5
      write(*, '(a,i0,a,i0,a)') 'task ', this_task(), ' writes line ', k, ' and sleeps'
      call sleep_ms(100)
    end do
  end subroutine writer
end module jobs

program tasks_test
  use jobs
  implicit none
  integer :: id(9), k, t0, t1, i0
  do k = 1, 8
    call post(empty)
  end do
  id(1) = start_task(calculate)
  id(2) = start_task(texts)
  id(3) = start_task(count_up)
  id(4) = start_task(count_up)
  id(5) = start_task(producer)
  id(6) = start_task(listener)
  id(7) = start_task(writer)
  id(8) = start_task(writer)
  call on_timer(ring, 5000)
  write(*, '(a,8(1x,i0))') 'started:', id(1:8)
  do k = 1, 2000
    call wait(full)
    total = total + box(mod(k, 8))
    call post(empty)
  end do
  write(*, '(a,i0,a)') 'the producer is ready, total ', total, ' (should be 2001000)'
  do k = 1, 8
    call wait_for_task(id(k))
  end do
  write(*, '(a,f14.12)') 'sum of 1/k**2 with 400000 terms: ', sums(1)
  write(*, '(a,i0,a)') 'counted by two: ', current(shared), ' (should be 200000)'
  write(*, '(a,i0,a,i0)') 'rings of the interrupt: ', current(rings), ', wrong texts: ', wrong
  t0 = milliseconds()
  i0 = idle_ms()
  do k = 1, 20
    call sleep_ms(50)
  end do
  t1 = milliseconds()
  write(*, '(a,i0,a,i0)') '20 times 50 ms: ', t1 - t0, ' ms, of them idle: ', idle_ms() - i0
end program tasks_test
