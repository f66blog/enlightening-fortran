! The clock of the ESP32-S31 before and after the start, and the time for the same picture with real(8) and real(4).
!   enfor -esp32s31 samples/clock_s31.f90 -o clock_s31        python tools/p4run.py clock_s31
program clock_s31
  use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_loc, c_f_pointer
  use, intrinsic :: iso_fortran_env, only: real32, real64, int64
  implicit none
  integer, parameter :: STATE = int(z'2F010800')           ! struct state in rt/bare32.c
  integer(int64) :: t(4), rate
  integer :: soft, hard
  print '(a,i0,a)', 'clock from the ROM: ', peek(STATE + int(z'3B8')), ' MHz'
  print '(a,i0,a)', 'clock now:          ', peek(STATE + int(z'3B0')), ' MHz'
  print '(a,4(1x,z8.8))', 'source, voltage, PLL:', peek(int(z'20587000')), peek(int(z'20704034')), peek(int(z'20587174')), &
        peek(int(z'2070104C'))
  call system_clock(t(1), rate)
  soft = picture8()
  call system_clock(t(2))
  call system_clock(t(3))
  hard = picture4()
  call system_clock(t(4))
  print '(a,f9.4,a,i0,a)', 'real(8), software: ', seconds(1), ' s (', soft, ' steps)'
  print '(a,f9.4,a,i0,a)', 'real(4), FPU:      ', seconds(3), ' s (', hard, ' steps)'
contains
  real(real64) function seconds(k)
    integer, intent(in) :: k
    seconds = real(t(k+1) - t(k), kind=real64) / real(rate, kind=real64)
  end function seconds
  integer function picture8() result(steps)
    complex(real64) :: z, c
    integer :: i, j, k
    steps = 0
    do j = -10, 10
      do i = 1, 64
        c = cmplx(-2.2_real64 + 0.05_real64 * i, 0.11_real64 * j, kind=real64)
        z = 0
        do k = 1, 60
          z = z * z + c
          steps = steps + 1
          if (real(z)**2 + aimag(z)**2 > 4) exit
        end do
      end do
    end do
  end function picture8
  integer function picture4() result(steps)
    complex(real32) :: z, c
    integer :: i, j, k
    steps = 0
    do j = -10, 10
      do i = 1, 64
        c = cmplx(-2.2_real32 + 0.05_real32 * i, 0.11_real32 * j, kind=real32)
        z = 0
        do k = 1, 60
          z = z * z + c
          steps = steps + 1
          if (real(z)**2 + aimag(z)**2 > 4) exit
        end do
      end do
    end do
  end function picture4
  function pointer_to(at) result(r)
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
end program clock_s31
