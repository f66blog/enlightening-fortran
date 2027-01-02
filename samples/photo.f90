! Like a photo, for the e-paper of the Metalio E-Ink4 Plus: three balls, calculated by following the light backwards. Below: a
! smooth gray wedge and the 16 tones. See eink4.f90.
!   enfor -esp32s31 -parallel -o photo samples/eink4.f90 samples/photo.f90        python tools/p4run.py photo
program photo
  use eink4
  implicit none
  integer, parameter :: BALLS = 3
  real, parameter :: CX(BALLS) = [-0.95, 0.75, -0.05], CY(BALLS) = [1.0, 0.7, 0.35], CZ(BALLS) = [5.2, 4.3, 3.1]
  real, parameter :: MIRROR(BALLS) = [0.75, 0.10, 0.35], COLOR(BALLS) = [0.9, 0.75, 0.35]
  real, parameter :: SX = -0.5298, SY = 0.7417, SZ = -0.4112            ! the direction of the sun
  integer, parameter :: BOTTOM = 1000
  real, allocatable :: bright(:,:)
  integer, allocatable :: image(:,:)
  integer :: x, y, k, t0, t1, rate
  logical :: ok
  print '(a)', 'photo, version 5'
  allocate(bright(WIDTH, HEIGHT), image(WIDTH, HEIGHT))
  call paper_start(ok)
  if (.not. ok) call give_up()
  print '(a)', 'calculating the picture ...'
  call system_clock(t0, rate)
  bright = 1
  do concurrent (y = 1:BOTTOM, x = 1:WIDTH)
    bright(x, y) = darker((ray(x - 0.25, y - 0.25) + ray(x + 0.25, y - 0.25) &
      + ray(x - 0.25, y + 0.25) + ray(x + 0.25, y + 0.25)) / 4)
  end do
  do x = 30, 653                               ! equal steps for the eye
    bright(x, 1030:1079) = ((x - 30) / 623.0)**2.4
  end do
  call paper_gray(bright, image)
  call system_clock(t1)
  print '(a,f0.2,a)', 'time: ', real(t1 - t0) / rate, ' s'
  do k = 0, 15
    image(30+39*k:68+39*k, 1090:1139) = k
    call paper_text(image, 41 + 39 * k, 1148, achar(merge(48, 55, k < 10) + k), 2, 0)
  end do
  call paper_text(image, 30, 1175, 'Enlightening Fortran', 2, 0)

  print '(a)', 'the picture is ready; the paper will change for some seconds'
  call paper_show(image, ok)
  call paper_report()
  if (.not. ok) call give_up()
  print '(a)', 'done: it stays without power'
contains
  pure real function darker(b)                 ! only +, *, / and sqrt are calculated by the processor itself: real(8), that
    real, intent(in) :: b                      ! exp and ** need inside, is slow here
    darker = b * sqrt(b)
  end function darker

  pure real function ray(px, py)               ! how bright is what this point of the picture shows?
    real, intent(in) :: px, py
    real :: ox, oy, oz, dx, dy, dz, nx, ny, nz, t, s, b, part, c, sun, m
    integer :: bounce, hit, k
    ox = 0
    oy = 1.5
    oz = -1.5
    dx = (px - WIDTH / 2) / 900
    dy = (430 - py) / 900
    dz = 1
    s = 1 / sqrt(dx * dx + dy * dy + dz * dz)
    dx = dx * s
    dy = dy * s
    dz = dz * s
    ray = 0
    part = 1
    do bounce = 1, 5
      call nearest(ox, oy, oz, dx, dy, dz, t, hit)
      if (hit < 0) then                        ! the sky, dark above; the sun in a mirror
        s = dx * SX + dy * SY + dz * SZ
        if (s > 0.95) then
          do k = 1, 8                          ! s**256
            s = s * s
          end do
        else
          s = 0
        end if
        ray = ray + part * min(1.0, 0.85 - 0.75 * sqrt(max(0.0, dy)) + s)
        return
      end if
      ox = ox + t * dx
      oy = oy + t * dy
      oz = oz + t * dz
      if (hit == 0) then                       ! the floor, less contrast far away
        nx = 0
        ny = 1
        nz = 0
        c = merge(0.85, 0.12, mod(floor(ox * 1.25) + floor(oz * 1.25), 2) == 0)
        b = 1 / (1 + 0.004 * (ox * ox + oz * oz))
        c = c * b + 0.6 * (1 - b)
        m = 0.12
      else
        nx = (ox - CX(hit)) / CY(hit)
        ny = (oy - CY(hit)) / CY(hit)
        nz = (oz - CZ(hit)) / CY(hit)
        c = COLOR(hit)
        m = MIRROR(hit)
      end if
      ox = ox + 0.002 * nx
      oy = oy + 0.002 * ny
      oz = oz + 0.002 * nz
      sun = nx * SX + ny * SY + nz * SZ
      if (sun > 0) then
        call nearest(ox, oy, oz, SX, SY, SZ, t, hit)
        if (hit > 0) sun = 0
      end if
      b = 0.12 + 0.13 * ny + 0.85 * max(0.0, sun)
      ray = ray + part * (1 - m) * c * b
      part = part * m
      if (part < 0.01) return
      s = 2 * (dx * nx + dy * ny + dz * nz)
      dx = dx - s * nx
      dy = dy - s * ny
      dz = dz - s * nz
    end do
  end function ray

  pure subroutine nearest(ox, oy, oz, dx, dy, dz, t, hit)      ! hit: a ball, 0 the floor, -1 nothing
    real, intent(in) :: ox, oy, oz, dx, dy, dz
    real, intent(out) :: t
    integer, intent(out) :: hit
    real :: ax, ay, az, b, d
    integer :: k
    t = 1.0e9
    hit = -1
    if (dy < -1.0e-4) then
      t = -oy / dy
      hit = 0
    end if
    do k = 1, BALLS                            ! a ball stands on the floor: its radius is CY
      ax = CX(k) - ox
      ay = CY(k) - oy
      az = CZ(k) - oz
      b = ax * dx + ay * dy + az * dz
      if (b <= 0) cycle
      d = CY(k)**2 - (ax * ax + ay * ay + az * az - b * b)
      if (d <= 0) cycle
      d = b - sqrt(d)
      if (d > 0 .and. d < t) then
        t = d
        hit = k
      end if
    end do
  end subroutine nearest

  subroutine give_up()
    print '(a)', trim(paper_error)
    stop 1
  end subroutine give_up
end program photo
