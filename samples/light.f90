! The light of the Metalio E-Ink4 Plus: cold and warm white, mixed. See eink4.f90.
!   enfor -esp32s31 -o light samples/eink4.f90 samples/light.f90        python tools/p4run.py light
program light_test
  use eink4, only: paper_start, paper_light, paper_error
  implicit none
  integer :: b, w, k, ios
  logical :: ok
  character(len=40) :: text
  print '(a)', 'light, version 1'
  call paper_start(ok)
  if (.not. ok) call give_up()

  print '(a)', 'from dark to bright, both colors'
  do k = 0, 100, 2
    call show(k, 50)
  end do
  print '(a)', 'from cold to warm and back'
  do k = 50, 0, -1
    call show(100, k)
  end do
  do k = 0, 100
    call show(100, k)
  end do
  do k = 100, 50, -1
    call show(100, k)
  end do
  do k = 100, 40, -2
    call show(k, 50)
  end do

  do
    print '(a)', 'brightness and warmth, 0 to 100, for example: 40 80   (empty: end, the light goes off)'
    read(*, '(a)', iostat=ios) text
    if (ios /= 0 .or. text == ' ') exit
    read(text, *, iostat=ios) b, w
    if (ios /= 0) cycle
    call paper_light(b, w, ok)
    if (.not. ok) call give_up()
  end do
  call paper_light(0, 50, ok)
  if (.not. ok) call give_up()
  print '(a)', 'dark again'
contains
  subroutine show(brightness, warmth)
    integer, intent(in) :: brightness, warmth
    integer :: t0, t, rate
    call paper_light(brightness, warmth, ok)
    if (.not. ok) call give_up()
    call system_clock(t0, rate)
    do
      call system_clock(t)
      if (t - t0 >= rate / 40) exit
    end do
  end subroutine show
  subroutine give_up()
    print '(a)', trim(paper_error)
    stop 1
  end subroutine give_up
end program light_test
