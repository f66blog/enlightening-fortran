! A chart to find real gray tones for the e-paper of the Metalio E-Ink4 Plus. Take a photo of it: straight from above, all four
! black corners in it, even light, no flash and no front light. See paper_drive in eink4.f90.
!   enfor -esp32s31 -parallel -o tones samples/eink4.f90 samples/tones.f90        python tools/p4run.py tones
! Upper part: from black, "row" frames to white, then "column" frames back to black.
! Lower part: from white, "column" frames to black, then "row" frames back to white.
program tones
  use eink4
  implicit none
  integer, parameter :: CLEAN = 15, BEFORE = 25, A_MOST = 15, B_MOST = 8, C_MOST = 10
  integer, parameter :: FRAMES = 2 * CLEAN + BEFORE + A_MOST + B_MOST + C_MOST
  integer, parameter :: BLACK = 0, WHITE = 1, KINDS = 2 + 15 * 8 + 11 * 8
  integer, allocatable :: image(:,:), wave(:,:)
  integer :: a, b, c, n
  logical :: ok
  print '(a)', 'tones, version 1'
  allocate(image(WIDTH, HEIGHT), wave(FRAMES, 0:KINDS-1))
  wave = 0
  call sequence(BLACK, 0, 0, 0, .true.)
  call sequence(WHITE, 15, 0, 0, .true.)
  image = WHITE
  call paper_start(ok)
  if (.not. ok) call give_up()

  image(14:37, 14:37) = BLACK                  ! the corners
  image(WIDTH-36:WIDTH-13, 14:37) = BLACK
  image(14:37, HEIGHT-36:HEIGHT-13) = BLACK
  image(WIDTH-36:WIDTH-13, HEIGHT-36:HEIGHT-13) = BLACK
  n = WHITE
  do b = 0, 7
    call number(94 + 72 * b, 38, b)
    do a = 1, 15
      n = n + 1
      if (b <= a) then
        call sequence(n, a, b, 0, .true.)
      else
        call sequence(n, 0, 0, 0, .true.)      ! black, to compare
      end if
      image(76 + 72 * b:135 + 72 * b, 16 + 42 * a:47 + 42 * a) = n
    end do
  end do
  do a = 1, 15
    call number(40, 24 + 42 * a, a)
  end do
  do b = 1, 8
    call number(22 + 72 * b, 692, b)
    do c = 0, 10
      n = n + 1
      call sequence(n, 15, b, c, .false.)
      image(4 + 72 * b:63 + 72 * b, 712 + 42 * c:743 + 42 * c) = n
    end do
  end do
  do c = 0, 10
    call number(40, 720 + 42 * c, c)
  end do

  print '(a)', 'the chart is ready; the paper will change for some seconds'
  call paper_drive(image, wave, ok)
  call paper_report()
  if (.not. ok) call give_up()
  print '(a)', 'done: now the photo'
contains
  ! white, black, black for the balance, then a to white, b to black, c to white; without a pause between a and b (early) or
  ! between b and c
  subroutine sequence(n, a, b, c, early)
    integer, intent(in) :: n, a, b, c
    logical, intent(in) :: early
    integer :: at
    wave(1:CLEAN, n) = 1
    wave(CLEAN+1:2*CLEAN, n) = -1
    at = 2 * CLEAN + BEFORE
    wave(at-(a-b+c)+1:at, n) = -1
    at = at + A_MOST
    wave(at-a+1:at, n) = 1
    if (early) then
      wave(at+1:at+b, n) = -1
    else
      wave(at+B_MOST-b+1:at+B_MOST, n) = -1
    end if
    at = at + B_MOST
    wave(at+1:at+c, n) = 1
  end subroutine sequence
  subroutine number(x, y, k)
    integer, intent(in) :: x, y, k
    character(len=2) :: text
    write(text, '(i0)') k
    call paper_text(image, x, y, trim(text), 2, BLACK)
  end subroutine number
  subroutine give_up()
    print '(a)', trim(paper_error)
    stop 1
  end subroutine give_up
end program tones
