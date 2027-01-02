! A picture for the e-paper of the Metalio E-Ink4 Plus: a frame, text, the 16 levels, the Mandelbrot set. See eink4.f90.
!   enfor -esp32s31 -parallel -o paper samples/eink4.f90 samples/paper.f90        python tools/p4run.py paper
program paper
  use eink4
  implicit none
  integer, allocatable :: image(:,:)
  integer :: i, j, k
  logical :: ok
  print '(a)', 'paper, version 10 (16 real tones)'
  allocate(image(WIDTH, HEIGHT))
  image = 15
  call paper_start(ok)
  if (.not. ok) then
    print '(a)', trim(paper_error)
    stop 1
  end if

  image(10:WIDTH-9, 10:12) = 0                 ! a frame; the case covers the outermost pixels
  image(10:WIDTH-9, HEIGHT-11:HEIGHT-9) = 0
  image(10:12, 10:HEIGHT-9) = 0
  image(WIDTH-11:WIDTH-9, 10:HEIGHT-9) = 0
  call paper_text(image, 30, 40, 'Enlightening', 6, 0)
  call paper_text(image, 30, 100, 'Fortran', 6, 0)
  call paper_text(image, 30, 170, 'ESP32-S31, 2 cores, no library', 2, 0)

  do k = 0, 15                                 ! the levels
    i = 30 + 39 * k
    image(i:i+38, 210:289) = k
    call paper_text(image, i + 4, 296, achar(48 + k / 10) // achar(48 + mod(k, 10)), 2, 0)
  end do
  image(30:653, 208:209) = 0
  image(30:653, 290:291) = 0

  do concurrent (j = 1:800, i = 1:624)
    image(30 + i - 1, 330 + j - 1) = shade(-0.75 + (j - 400.5) * 0.0035, (i - 312.5) * 0.0035)
  end do
  call paper_text(image, 30, 1150, 'print *, "hello, paper"', 3, 0)

  print '(a)', 'the picture is ready; the paper will change for some seconds'
  call paper_show(image, ok)
  call paper_report()
  if (.not. ok) then
    print '(a)', trim(paper_error)
    stop 1
  end if
  print '(a)', 'done: it stays without power'
contains
  pure integer function shade(x, y)
    real, intent(in) :: x, y
    real :: u, v, w
    integer :: n
    u = 0
    v = 0
    do n = 0, 199
      w = u * u - v * v + x
      v = 2 * u * v + y
      u = w
      if (u * u + v * v > 16) exit
    end do
    shade = 0
    if (n < 200) shade = 15 - mod(n, 14)
  end function shade
end program paper
