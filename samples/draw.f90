! Drawing with a finger on the e-paper of the Metalio E-Ink4 Plus. The marks below the paper: clean, light, end. See eink4.f90.
!   enfor -esp32s31 -parallel -o draw samples/eink4.f90 samples/draw.f90        python tools/p4run.py draw
program draw
  use eink4
  implicit none
  integer, parameter :: PEN = 3                ! radius
  integer, allocatable :: image(:,:)
  integer :: x, y, x0, y0, key, old_key, t, t_last, t0, rate, strokes, pieces, slowest, left, top, right, bottom, cleaned
  real :: total
  logical :: ok, down, was_down, on, light_on
  print '(a)', 'draw, version 5'
  allocate(image(WIDTH, HEIGHT))
  call paper_start(ok)
  if (ok) call paper_touch_start(ok)
  if (.not. ok) call give_up()
  call clean()
  print '(a)', 'draw with a finger; the marks below the paper: clean, light, end'

  x = 0
  y = 0
  down = .false.
  was_down = .false.
  on = .false.
  light_on = .false.
  old_key = 0
  strokes = 0
  pieces = 0
  slowest = 0
  total = 0
  cleaned = 0
  call system_clock(t_last, rate)
  do
    call paper_touch(x, y, down, key)
    call system_clock(t)
    if (down) then
      t0 = t
      if (.not. was_down) then
        x0 = x
        y0 = y
        strokes = strokes + 1
      end if
      if (.not. on) then
        call paper_power(.true., ok)           ! nothing is printed while it is on
        if (.not. ok) call give_up()
        on = .true.
        call system_clock(t0)
      end if
      if (.not. was_down .or. x /= x0 .or. y /= y0) then
        call stroke(x0, y0, x, y)
        call paper_fast(image, min(x0, x) - PEN, min(y0, y) - PEN, max(x0, x) + PEN, max(y0, y) + PEN, ok)
        if (.not. ok) exit
        x0 = x
        y0 = y
        call system_clock(t)
        pieces = pieces + 1
        total = total + real(t - t0) / rate * 1000
        slowest = max(slowest, nint(real(t - t0) / rate * 1000))
      end if
      t_last = t
    else if (on .and. t - t_last > 2 * rate) then
      call paper_power(.false., ok)
      on = .false.
      if (.not. ok) exit
    end if
    was_down = down
    if (key /= old_key) then
      if (key == 1) then
        call system_clock(t0)
        if (.not. on) call paper_power(.true., ok)
        if (.not. ok) exit
        on = .true.
        call wipe()                            ! at once: the drawing is gone, except for a faint trace
        if (.not. ok) exit
        call system_clock(t)
        cleaned = nint(real(t - t0) / rate * 1000)
        call paper_power(.false., ok)
        on = .false.
        if (.not. ok) exit
        call clean()                           ! then the whole paper once to black and white
      end if
      if (key == 2) then
        light_on = .not. light_on
        call paper_light(merge(40, 0, light_on), 50, ok)
      end if
      if (key == 3) exit
      call system_clock(t_last)
    end if
    old_key = key
    if (.not. on .and. t - t_last > 300 * rate) exit                   ! nobody is there
  end do

  if (on) call paper_power(.false., ok)
  if (.not. ok) call give_up()
  call paper_light(0, 50, ok)
  print '(a,i0,a,i0,a,i0,a)', 'strokes: ', strokes, ', pieces: ', pieces, ', the slowest: ', slowest, ' ms'
  if (cleaned > 0) print '(a,i0,a)', 'the last clean: ', cleaned, ' ms'
  if (pieces > 0) print '(a,i0,a)', 'on average: ', nint(total / pieces), ' ms'
  call system_clock(t0)
  call paper_show(image, ok)                   ! the same drawing, clean
  if (.not. ok) call give_up()
  call system_clock(t)
  print '(a,i0,a)', 'the clean picture: ', nint(real(t - t0) / rate * 1000), ' ms'
  call paper_report()
  print '(a)', 'done: it stays without power'
contains
  subroutine page()                            ! what is always there
    call paper_text(image, 30, 34, 'Enlightening Fortran', 3, 0)
    image(30:WIDTH-29, 70:71) = 0
    call paper_text(image, 40, 1188, 'clean', 2, 0)
    call paper_text(image, 420, 1188, 'light', 2, 0)
    call paper_text(image, 590, 1188, 'end', 2, 0)
  end subroutine page

  subroutine clean()                           ! slow, but it removes everything
    image = 15
    call page()
    call nothing()
    call paper_show(image, ok)
    if (.not. ok) call give_up()
  end subroutine clean

  subroutine wipe()                            ! quick: only what was drawn becomes white; clean does the rest
    if (left > right) return
    image(left:right, top:bottom) = 15
    call page()
    call paper_fast(image, left, top, right, bottom, ok)
    call nothing()
  end subroutine wipe

  subroutine nothing()                         ! the part with drawings is empty
    left = WIDTH
    right = 1
    top = HEIGHT
    bottom = 1
  end subroutine nothing

  subroutine stroke(xa, ya, xb, yb)            ! a round pen along a straight line
    integer, intent(in) :: xa, ya, xb, yb
    integer :: k, n, x, y, i, j
    left = max(1, min(left, min(xa, xb) - PEN))
    right = min(WIDTH, max(right, max(xa, xb) + PEN))
    top = max(1, min(top, min(ya, yb) - PEN))
    bottom = min(HEIGHT, max(bottom, max(ya, yb) + PEN))
    n = max(1, abs(xb - xa), abs(yb - ya))
    do k = 0, n
      x = xa + nint(real(xb - xa) * k / n)
      y = ya + nint(real(yb - ya) * k / n)
      do j = max(1, y - PEN), min(HEIGHT, y + PEN)
        do i = max(1, x - PEN), min(WIDTH, x + PEN)
          if ((i - x)**2 + (j - y)**2 <= PEN**2 + 1) image(i, j) = 0
        end do
      end do
    end do
  end subroutine stroke

  subroutine give_up()
    print '(a)', trim(paper_error)
    stop 1
  end subroutine give_up
end program draw
