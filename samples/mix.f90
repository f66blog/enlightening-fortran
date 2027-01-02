! A chart for the e-paper of the Metalio E-Ink4 Plus: how light is a mixture of two neighboring tones? Upper half: the tones of
! version 8, lower half: tones that all begin with 15 frames to white. Row k: tone k, 1/4, 1/2, 3/4 of the pixels k+1, tone k+1.
!   enfor -esp32s31 -parallel -o mix samples/eink4.f90 samples/mix.f90        python tools/p4run.py mix
program mix
  use eink4
  implicit none
  integer, parameter :: CLEAN = 15, BEFORE = 16, A = 15, B = 8, C = 3, D = 4
  integer, parameter :: FRAMES = 2 * CLEAN + BEFORE + A + B + C + D
  integer, parameter :: ORDER(0:3, 0:3) = reshape([0, 8, 2, 10, 12, 4, 14, 6, 3, 11, 1, 9, 15, 7, 13, 5], [4, 4])
  ! to white, to black, to white, 1: the first two without a pause, to black at the end
  integer, parameter :: PUSHES(5, 0:31) = reshape([ &
    0,0,0,1,0,  13,7,0,1,0,  14,4,0,1,0,  14,3,0,1,0,  7,2,0,1,0,  12,2,0,1,0,  15,3,1,0,0,  15,1,0,0,0, &
    5,1,0,1,0,  7,1,0,1,0,  12,1,0,1,0,  15,3,2,0,0,  15,1,1,0,0,  15,8,3,0,0,  15,1,2,0,0,  15,0,0,1,0, &
    15,8,0,0,4,  15,7,0,1,0,  15,4,0,1,0,  15,3,0,1,0,  15,5,1,0,0,  15,2,0,1,0,  15,3,1,0,0,  15,1,0,0,0, &
    15,2,1,0,0,  15,1,0,1,0,  15,5,2,0,0,  15,3,2,0,0,  15,1,1,0,0,  15,8,3,0,0,  15,1,2,0,0,  15,0,0,1,0], [5, 32])
  integer, allocatable :: image(:,:)
  integer :: wave(FRAMES, 0:31), p(5), n, at, row, k, m, x, y, x0, y0
  logical :: ok
  character(len=2) :: text
  print '(a)', 'mix, version 1'
  wave = 0
  wave(1:CLEAN, :) = 1
  wave(CLEAN+1:2*CLEAN, :) = -1
  do n = 0, 31
    p = PUSHES(:, n)
    at = 2 * CLEAN + BEFORE
    wave(at-(p(1)-p(2)+p(3)-p(5))+1:at, n) = -1
    at = at + A
    wave(at-p(1)+1:at, n) = 1
    if (p(4) == 0) at = at + B - p(2)
    wave(at+1:at+p(2), n) = -1
    at = 2 * CLEAN + BEFORE + A + B
    wave(at+1:at+p(3), n) = 1
    at = at + C
    wave(at+1:at+p(5), n) = -1
  end do
  allocate(image(WIDTH, HEIGHT))
  image = 15
  call paper_start(ok)
  if (.not. ok) call give_up()
  image(14:37, 14:37) = 0                      ! the corners
  image(WIDTH-36:WIDTH-13, 14:37) = 0
  image(14:37, HEIGHT-36:HEIGHT-13) = 0
  image(WIDTH-36:WIDTH-13, HEIGHT-36:HEIGHT-13) = 0
  do row = 0, 29
    k = mod(row, 15)
    n = k + 16 * (row / 15)
    y0 = 45 + 37 * row + 10 * (row / 15)
    write(text, '(i0)') k
    call paper_text(image, 34, y0 + 7, trim(text), 2, 0)
    do m = 0, 4
      x0 = 76 + 112 * m
      do y = y0, y0 + 28
        do x = x0, x0 + 99
          image(x, y) = merge(n + 1, n, ORDER(mod(x, 4), mod(y, 4)) < 4 * m)
        end do
      end do
    end do
  end do
  print '(a)', 'the chart is ready; the paper will change for some seconds'
  call paper_drive(image, wave, ok)
  call paper_report()
  if (.not. ok) call give_up()
  print '(a)', 'done: now the photo'
contains
  subroutine give_up()
    print '(a)', trim(paper_error)
    stop 1
  end subroutine give_up
end program mix
