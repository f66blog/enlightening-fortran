! A program for the shell of the CoreP4X (samples/shell.f90): stars come nearer; a finger steers.
! enfor -app -o stars.app samples/app.f90 samples/stars.f90         then copy stars.app to the card and type: stars 300
program stars
  use app
  implicit none
  integer, pointer :: canvas(:,:)
  real, allocatable :: x(:), y(:), z(:)
  integer :: n, k, i, j, h, c, points(2, 5), fingers_now, ios
  real :: cx, cy
  character(len=20) :: text
  n = 200
  call get_command_argument(1, text)
  if (text /= ' ') read(text, *, iostat=ios) n
  n = min(max(n, 1), 5000)
  call open_window(canvas)
  if (.not. associated(canvas)) stop 'no free window'
  allocate(x(n), y(n), z(n))
  call random_number(x)
  call random_number(y)
  call random_number(z)
  x = 2 * x - 1
  y = 2 * y - 1
  cx = 120
  cy = 120
  write(*, '(i0,a)') n, ' stars'
  do
    call fingers(points, fingers_now)
    if (fingers_now > 0) then
      cx = cx + 0.1 * (points(1, 1) - cx)
      cy = cy + 0.1 * (points(2, 1) - cy)
    end if
    canvas = int(z'000008')
    do k = 1, n
      z(k) = z(k) - 0.01
      if (z(k) < 0.02) z(k) = 1
      i = int(cx + 60 * x(k) / z(k))
      j = int(cy + 60 * y(k) / z(k))
      h = merge(1, 0, z(k) < 0.3)
      if (i < 2 .or. i > 238 .or. j < 2 .or. j > 238) cycle
      c = int(255 * (1 - z(k)))
      canvas(i:i+h, j:j+h) = c * 65536 + c * 256 + min(255, c + 40)
    end do
    call show_window()
    call sleep_ms(30)
  end do
end program stars
