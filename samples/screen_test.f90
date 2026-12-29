! Starts the screen of the M5Stack CoreP4X step by step and says what happens.
! enfor -esp32p4 -o screen-steps samples/corep4x.f90 samples/screen_test.f90       python tools/p4run.py screen-steps
program screen_test
  use corep4x
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer, allocatable :: image(:,:)
  logical :: ok
  write(*, '(a)') '1. power and light: the screen should glow'
  call screen_step(STEP_POWER, ok, .true.)
  write(*, '(a,l1)') 'power: ', ok
  if (.not. ok) stop 1
  write(*, '(a)') '2. the panel: color bars'
  call screen_step(STEP_PANEL, ok, .true.)
  write(*, '(a,l1)') 'panel: ', ok
  if (.not. ok) stop 2
  call delay(3000000)
  allocate(image(WIDTH, HEIGHT))
  write(*, '(a)') '3. a red disk'
  call disk()
  write(*, '(a)') '4. moving'
  call moving()

contains

  subroutine disk()                            ! for 4 seconds
    integer :: x, y
    do y = 1, HEIGHT
      do x = 1, WIDTH
        image(x, y) = merge(int(z'FF0000'), int(z'000040'), (x - 240)**2 + (y - 240)**2 < 150**2)
      end do
    end do
    call screen_step(STEP_PICTURE, ok, .true.)
    call screen_show(image)
    call delay(4000000)
  end subroutine disk

  subroutine moving()
    integer :: x, y, k, r2
    integer(int64) :: t0, t1, rate
    do k = 1, 100
      do y = 1, HEIGHT
        do x = 1, WIDTH
          r2 = (x - 240)**2 + (y - 240)**2
          if (r2 < 200**2) then
            image(x, y) = iand(x + 4 * k, 255) * 65536 + iand(y, 255) * 256 + iand(r2 / 64 - 4 * k, 255)
          else
            image(x, y) = int(z'102040')
          end if
        end do
      end do
      if (k == 1) call system_clock(t0, rate)
      call screen_show(image)
    end do
    call system_clock(t1)
    write(*, '(a,f0.1)') 'pictures per second: ', 99 / (real(t1 - t0) / real(rate))
    call picture_state()
  end subroutine moving
end program screen_test
