! Quick changes on the e-paper of the Metalio E-Ink4 Plus: typing, a counter, the game of life, then your own lines. Only the
! pixels that change are moved, only black and white. See paper_fast in eink4.f90.
!   enfor -esp32s31 -parallel -o fast samples/eink4.f90 samples/fast.f90        python tools/p4run.py fast
program fast
  use eink4
  implicit none
  integer, parameter :: CELLS = 48, CELL = 12, LEFT = 55, TOP = 353, GENERATIONS = 60
  integer, parameter :: LINE1 = 961, LINES = 6         ! for your lines, 32 pixels each: 961 = 30 * 32 + 1, whole words
  character(len=*), parameter :: MESSAGE = 'e-paper can be fast'
  integer, allocatable :: image(:,:)
  logical :: world(0:CELLS+1, 0:CELLS+1), next(CELLS, CELLS)
  integer :: i, j, k, n, t0, t1, rate, seed, ios
  logical :: ok
  character(len=40) :: text
  print '(a)', 'fast, version 3'
  allocate(image(WIDTH, HEIGHT))
  image = 15
  call paper_start(ok)
  if (.not. ok) call give_up()
  call paper_text(image, 30, 34, 'Enlightening Fortran', 3, 0)
  image(LEFT-5:LEFT+CELLS*CELL+4, TOP-5:TOP+CELLS*CELL+4) = 0
  image(LEFT-2:LEFT+CELLS*CELL+1, TOP-2:TOP+CELLS*CELL+1) = 15
  call clean()

  call paper_power(.true., ok)                 ! from here on nothing is printed until the voltages are off again
  if (.not. ok) call give_up()
  call system_clock(t0, rate)
  do k = 1, len(MESSAGE)
    call paper_text(image, 30 + 32 * (k - 1), 97, MESSAGE(k:k), 4, 0)
    call paper_fast(image, 30 + 32 * (k - 1), 97, 61 + 32 * (k - 1), 128, ok)
    if (.not. ok) exit
  end do
  call system_clock(t1)
  call paper_power(.false., ok)
  if (.not. ok) call give_up()
  call tell('a character', len(MESSAGE))

  call paper_power(.true., ok)
  if (.not. ok) call give_up()
  call system_clock(t0)
  do k = 0, 50
    write(text, '(i3)') k
    image(200:487, 193:288) = 15
    call paper_text(image, 200, 193, text(1:3), 12, 0)
    call paper_fast(image, 200, 193, 487, 288, ok)
    if (.not. ok) exit
  end do
  call system_clock(t1)
  call paper_power(.false., ok)
  if (.not. ok) call give_up()
  call tell('a number', 51)

  seed = 12345
  world = .false.
  do j = 1, CELLS
    do i = 1, CELLS
      seed = iand(seed * 1103515245 + 12345, huge(0))
      world(i, j) = mod(seed / 65536, 4) == 0
    end do
  end do
  call paper_power(.true., ok)
  if (.not. ok) call give_up()
  call system_clock(t0)
  do k = 1, GENERATIONS
    do j = 1, CELLS
      do i = 1, CELLS
        image(LEFT+(i-1)*CELL:LEFT+i*CELL-2, TOP+(j-1)*CELL:TOP+j*CELL-2) = merge(0, 15, world(i, j))
      end do
    end do
    call paper_fast(image, LEFT, TOP, LEFT + CELLS * CELL - 1, TOP + CELLS * CELL - 1, ok)
    if (.not. ok) exit
    do j = 1, CELLS
      do i = 1, CELLS
        n = count(world(i-1:i+1, j-1:j+1))
        next(i, j) = n == 3 .or. n == 4 .and. world(i, j)
      end do
    end do
    world(1:CELLS, 1:CELLS) = next
  end do
  call system_clock(t1)
  call paper_power(.false., ok)
  if (.not. ok) call give_up()
  call tell('a generation', GENERATIONS)

  k = 0
  do
    print '(a)', 'a line for the paper, up to 38 characters   (end: everything becomes clean)'
    read(*, '(a)', iostat=ios) text
    if (ios /= 0 .or. text == 'end') exit
    n = LINE1 + 32 * mod(k, LINES)
    image(1:WIDTH, n:n+31) = 15
    call paper_text(image, 30, n + 8, trim(text), 2, 0)
    call system_clock(t0)
    call paper_fast(image, 1, n, WIDTH, n + 31, ok)
    call system_clock(t1)
    if (.not. ok) call give_up()
    call tell('the line, with switching on and off', 1)
    k = k + 1
  end do
  call clean()
  call paper_report()
  print '(a)', 'done: it stays without power'
contains
  subroutine clean()
    call paper_show(image, ok)
    if (.not. ok) call give_up()
  end subroutine clean
  subroutine tell(what, n)
    character(len=*), intent(in) :: what
    integer, intent(in) :: n
    print '(2a,i0,a)', what, ': ', nint(real(t1 - t0) / rate * 1000 / n), ' ms'
  end subroutine tell
  subroutine give_up()
    print '(a)', trim(paper_error)
    stop 1
  end subroutine give_up
end program fast
