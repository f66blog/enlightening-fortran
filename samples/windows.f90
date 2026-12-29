! Four windows on the screen of the M5Stack CoreP4X, each the work of a task of its own: a Mandelbrot set that is calculated
! again and again, the game of life, a clock with the load of the processor, and a place to draw with the fingers. The main
! program only shows the picture. Nobody waits for anybody.
! enfor -esp32p4 -o windows samples/corep4x.f90 samples/interrupts.f90 samples/tasks.f90 samples/windows.f90
! After 60 seconds without a finger the program ends.
module panes
  use corep4x
  use interrupts
  use tasks
  implicit none
  integer, parameter :: HALF = 240, FRAME = int(z'506080')
  integer, allocatable :: image(:,:)
  type(semaphore) :: finger                    ! the touch chip has something to say
  type(semaphore) :: brush                     ! only who has it may clear and draw the clock, or show the picture
  integer :: last_touch = 0, rounds(4) = 0
contains
  subroutine border(x0, y0)                    ! of the window with this corner
    integer, intent(in) :: x0, y0
    image(x0:x0+HALF-1, [y0, y0 + HALF - 1]) = FRAME
    image([x0, x0 + HALF - 1], y0:y0+HALF-1) = FRAME
  end subroutine border

  ! ---- on the left, above
  subroutine mandelbrot()
    integer :: i, j, k, step
    real :: x, y, a, b, t, width, px
    width = 3.2
    do
      px = width / HALF
      do step = 1, 2                           ! every second line first
        do j = step + 1, HALF - 1, 2
          do i = 2, HALF - 1
            a = -0.7436439 + (i - 120) * px
            b = 0.1318259 + (j - 120) * px
            x = 0
            y = 0
            do k = 1, 100
              t = x * x - y * y + a
              y = 2 * x * y + b
              x = t
              if (x * x + y * y > 4) exit
            end do
            image(i, j) = 0
            if (k <= 100) image(i, j) = ior(ishft(iand(k * 9, 255), 16), ior(ishft(iand(k * 5, 255), 8), iand(k * 17 + 60, 255)))
          end do
        end do
      end do
      rounds(1) = rounds(1) + 1
      call sleep_ms(500)
      width = width * 0.6
      if (width < 0.002) width = 3.2
    end do
  end subroutine mandelbrot

  ! ---- on the right, above
  subroutine life()
    integer, parameter :: N = 58
    integer :: cell(0:N+1, 0:N+1), next(N, N), i, j, c, round
    real :: r(N, N)
    do
      call random_number(r)
      cell = 0
      cell(1:N, 1:N) = merge(1, 0, r < 0.3)
      do round = 1, 400
        cell(0, :) = cell(N, :)
        cell(N+1, :) = cell(1, :)
        cell(:, 0) = cell(:, N)
        cell(:, N+1) = cell(:, 1)
        do j = 1, N
          do i = 1, N
            c = sum(cell(i-1:i+1, j-1:j+1)) - cell(i, j)
            next(i, j) = merge(1, 0, c == 3 .or. (c == 2 .and. cell(i, j) == 1))
          end do
        end do
        cell(1:N, 1:N) = next
        do j = 1, N
          do i = 1, N
            image(HALF+1+4*i:HALF+3+4*i, 1+4*j:3+4*j) = merge(int(z'70F0A0'), int(z'10241C'), next(i, j) == 1)
          end do
        end do
        rounds(2) = rounds(2) + 1
        call sleep_ms(100)
      end do
    end do
  end subroutine life

  ! ---- on the left, below: the time since the start, and how much the processor has to do
  subroutine clock()
    integer :: ms, k, before, idle, load
    real :: a
    before = milliseconds()
    idle = idle_ms()
    load = 0
    do
      call wait(brush)
      ms = milliseconds()
      image(2:HALF-1, HALF+2:2*HALF-1) = int(z'181420')
      do k = 0, 11
        a = k * 0.52359878
        call dot(120 + 92 * sin(a), 352 - 92 * cos(a), 2, int(z'8080A0'))
      end do
      call hand(ms / 60000.0, 80, 2, int(z'FFD060'))        ! once around in a minute
      call hand(ms / 1000.0, 60, 1, int(z'60C0FF'))         ! in a second
      if (ms - before >= 500) then
        load = 100 - 100 * (idle_ms() - idle) / (ms - before)
        idle = idle_ms()
        before = ms
      end if
      image(20:219, 462:470) = int(z'303048')
      if (load > 0) image(20:min(219, 19+2*load), 462:470) = int(z'FF7050')
      call post(brush)
      rounds(3) = rounds(3) + 1
      call sleep_ms(40)
    end do
  end subroutine clock

  subroutine hand(turns, length, h, color)
    real, intent(in) :: turns
    integer, intent(in) :: length, h, color
    integer :: k
    real :: a
    a = 6.2831853 * (turns - int(turns))
    do k = 0, length, 3
      call dot(120 + k * sin(a), 352 - k * cos(a), h, color)
    end do
  end subroutine hand

  subroutine dot(px, py, h, color)
    real, intent(in) :: px, py
    integer, intent(in) :: h, color
    image(int(px)-h:int(px)+h, int(py)-h:int(py)+h) = color
  end subroutine dot

  ! ---- on the right, below: fingers draw, the colours fade slowly
  subroutine touched()                         ! an interrupt
    call post(finger)
  end subroutine touched

  subroutine draw()
    integer, parameter :: COLORS(5) = [int(z'FF6060'), int(z'60FF60'), int(z'6090FF'), int(z'FFE060'), int(z'FF70FF')]
    integer :: points(2, 5), n, k, x, y
    do
      call wait(finger)
      n = touches(points)
      if (n > 0) last_touch = milliseconds()
      do k = 1, n
        x = min(max(points(1, k), HALF + 8), 2 * HALF - 7)
        y = min(max(points(2, k), HALF + 8), 2 * HALF - 7)
        if (abs(x - points(1, k)) + abs(y - points(2, k)) > 30) cycle       ! that was another window
        call dot(real(x), real(y), 5, COLORS(k))
      end do
      rounds(4) = rounds(4) + 1
    end do
  end subroutine draw

  subroutine fade()
    integer :: i, j
    do
      do j = HALF + 2, 2 * HALF - 1
        do i = HALF + 2, 2 * HALF - 1
          if (image(i, j) /= 0) image(i, j) = ishft(iand(image(i, j), int(z'FEFEFE')), -1)
        end do
        if (mod(j, 8) == 0) call sleep_ms(20)
      end do
      call sleep_ms(400)
    end do
  end subroutine fade
end module panes

program windows
  use panes
  implicit none
  integer :: id(5), points(2, 5), n, pictures, ms
  logical :: ok
  call screen_start(ok)
  if (.not. ok) stop 'the screen does not work: try screen_test.f90'
  n = touches(points)                          ! wakes the chip up
  if (n < 0) stop 'the touch chip does not answer'
  allocate(image(WIDTH, HEIGHT))
  image = 0
  call border(1, 1)
  call border(HALF + 1, 1)
  call border(1, HALF + 1)
  call border(HALF + 1, HALF + 1)
  call post(brush)
  id(1) = start_task(mandelbrot)
  id(2) = start_task(life, stack=65536)
  id(3) = start_task(clock)
  id(4) = start_task(draw)
  id(5) = start_task(fade)
  if (any(id == 0)) stop 'no task'
  call on_pin(touched, 1, FALLING)
  pictures = 0
  do
    call wait(brush)
    call screen_show(image)
    call post(brush)
    pictures = pictures + 1
    ms = milliseconds()
    if (ms - current(last_touch) > 60000) exit
    call sleep_ms(30)
  end do
  write(*, '(a,f0.1)') 'pictures per second: ', pictures / (ms / 1000.0)
  write(*, '(a,4(1x,i0))') 'rounds of the Mandelbrot set, the game, the clock, touches:', rounds
end program windows
