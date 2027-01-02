! ESP32-S31: the memory outside the chip.  enfor -esp32s31 psram_s31.f90 -o psram_s31
! What does not fit into the internal memory (allocate, static arrays with more than 64 KB, -stack) goes there by itself.
! This program shows what was found at the start, writes and reads everything and measures the speed.
program psram_s31
  use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_loc, c_f_pointer
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer, parameter :: STATE = int(z'2F010800'), OUTSIDE = int(z'50000000')
  integer, allocatable, target :: all_of_it(:)
  real, allocatable, target :: small(:), large(:)
  integer, target :: big(100000)                        ! static and too large: outside, too
  integer :: k, n, errors, turn
  integer(int64) :: t0, t1, rate
  real :: s

  call system_clock(count_rate=rate)
  write(*,'(a,i0,a)') 'processor     ', word(STATE + int(z'3B0')), ' MHz'
  write(*,'(a,i0,a)') 'memory clock  ', word(STATE + int(z'130')), ' MHz, 8 lines, both edges'
  write(*,'(a,i0,a)') 'size          ', (word(STATE + int(z'154')) - OUTSIDE) / 1024, ' KB'
  write(*,'(a,z8.8)') 'static array  ', place(c_loc(big(1)))

  allocate(small(10000))                        ! this one is inside
  n = 14 * 262144 - 16                          ! 14 MB with what the library needs
  allocate(all_of_it(n))
  write(*,'(a,z8.8)') 'allocated     ', place(c_loc(all_of_it(1)))
  errors = 0
  do turn = 1, 2
    do k = 1, n
      all_of_it(k) = ieor(k * 40503, turn * 1431655765)
    end do
    do k = 1, n
      if (all_of_it(k) /= ieor(k * 40503, turn * 1431655765)) errors = errors + 1
    end do
    write(*,'(a,i0,a,i0)') 'test ', turn, ' of 14 MB: errors ', errors
  end do
  do k = 1, size(big)
    big(k) = k
  end do
  if (sum(big) /= 705082704) print *, 'the static array is wrong', sum(big)

  call system_clock(t0)
  s = 0
  do k = 1, n, 16
    all_of_it(k) = k
  end do
  call system_clock(t1)
  write(*,'(a,f7.1,a)') 'write one word per line  ', 14.680064 / seconds(t0, t1), ' MB/s of lines'
  call system_clock(t0)
  errors = 0
  do k = 1, n, 16
    errors = errors + all_of_it(k)
  end do
  call system_clock(t1)
  write(*,'(a,f7.1,a,i0)') 'read one word per line   ', 14.680064 / seconds(t0, t1), ' MB/s of lines, sum ', errors
  deallocate(all_of_it)

  allocate(large(1000000))
  small = 1.0
  large = 1.0
  write(*,'(a,z8.8,1x,z8.8)') 'arrays at     ', place(c_loc(small(1))), place(c_loc(large(1)))
  call system_clock(t0)
  s = 0
  do turn = 1, 100
    do k = 1, size(small)
      s = s + small(k)
    end do
  end do
  call system_clock(t1)
  write(*,'(a,f8.4,a,f10.1)') 'sum of 1000000 real, inside   ', seconds(t0, t1), ' s ', s
  call system_clock(t0)
  s = 0
  do k = 1, size(large)
    s = s + large(k)
  end do
  call system_clock(t1)
  write(*,'(a,f8.4,a,f10.1)') 'sum of 1000000 real, outside  ', seconds(t0, t1), ' s ', s
contains
  integer function word(at)
    integer, intent(in) :: at
    integer, pointer :: here, there
    type(c_ptr), target :: p
    p = c_null_ptr
    call c_f_pointer(c_loc(p), here)
    here = at
    call c_f_pointer(p, there)
    word = there
  end function word
  integer function place(at)
    type(c_ptr), intent(in) :: at
    integer, pointer :: here
    type(c_ptr), target :: p
    p = at
    call c_f_pointer(c_loc(p), here)
    place = here
  end function place
  real function seconds(a, b)
    integer(int64), intent(in) :: a, b
    seconds = max(real(b - a), 1.0) / real(rate)
  end function seconds
end program psram_s31
