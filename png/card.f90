! The picture of the page: a punched card with light behind it. The holes are those of the IBM 029 for the statement in CARD.
!   enfor png/card.f90 -o card        writes card.ppm (1200 x 630)
program card
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none
  integer, parameter :: dp = real64
  integer, parameter :: W = 1200, H = 630, COLUMNS = 80
  character(len=*), parameter :: TEXT = "      PRINT *, 'ENLIGHTENING FORTRAN: RENAME THIS PICTURE TO .HTML'"
  character(len=*), parameter :: TITLE = 'ENLIGHTENING FORTRAN'
  character(len=*), parameter :: KNOWN = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789*,:.'' '
  ! 5 x 7 points for each of KNOWN, a row is a number with 5 bits
  integer, parameter :: FONT(7, 42) = reshape([ &
    14,17,17,31,17,17,17, 30,17,17,30,17,17,30, 14,17,16,16,16,17,14, 30,17,17,17,17,17,30, 31,16,16,30,16,16,31, &
    31,16,16,30,16,16,16, 14,17,16,23,17,17,15, 17,17,17,31,17,17,17, 14, 4, 4, 4, 4, 4,14,  7, 2, 2, 2, 2,18,12, &
    17,18,20,24,20,18,17, 16,16,16,16,16,16,31, 17,27,21,21,17,17,17, 17,17,25,21,19,17,17, 14,17,17,17,17,17,14, &
    30,17,17,30,16,16,16, 14,17,17,17,21,18,13, 30,17,17,30,20,18,17, 15,16,16,14, 1, 1,30, 31, 4, 4, 4, 4, 4, 4, &
    17,17,17,17,17,17,14, 17,17,17,17,17,10, 4, 17,17,17,21,21,21,10, 17,17,10, 4,10,17,17, 17,17,17,10, 4, 4, 4, &
    31, 1, 2, 4, 8,16,31, 14,17,19,21,25,17,14,  4,12, 4, 4, 4, 4,14, 14,17, 1, 2, 4, 8,31, 31, 2, 4, 2, 1,17,14, &
     2, 6,10,18,31, 2, 2, 31,16,30, 1, 1,17,14,  6, 8,16,30,17,17,14, 31, 1, 2, 4, 8, 8, 8, 14,17,17,14,17,17,14, &
    14,17,17,15, 1, 2,12,  0, 4,21,14,21, 4, 0,  0, 0, 0, 0,12, 4, 8,  0,12,12, 0,12,12, 0,  0, 0, 0, 0, 0,12,12, &
    12, 4, 8, 0, 0, 0, 0,  0, 0, 0, 0, 0, 0, 0], shape=[7, 42])
  real(dp), parameter :: LEFT = 60, RIGHT = 1140, TOP = 176, BOTTOM = 590             ! the card
  real(dp), parameter :: FIRST = LEFT + 26, WIDE = (RIGHT - LEFT - 52) / COLUMNS, ROW1 = TOP + 62, STEP = 28.6_dp
  real(dp), parameter :: SUNX = 600, SUNY = 330
  logical :: hole(COLUMNS, 12)
  real(dp) :: colour(3, W, H)
  character(len=1) :: bytes(3, W, H)
  integer :: u, k

  hole = .false.
  do k = 1, len(TEXT)
    call punch(TEXT(k:k), hole(k, :))
  end do
  do concurrent (integer :: i = 1:W, j = 1:H)
    colour(:, i, j) = point(real(i, kind=dp), real(j, kind=dp), hole)
  end do
  do concurrent (integer :: c = 1:3, i = 1:W, j = 1:H)
    bytes(c, i, j) = achar(nint(255 * min(1.0_dp, max(0.0_dp, colour(c, i, j)))))
  end do
  open(newunit=u, file='card.ppm', access='stream', form='unformatted', status='replace', action='write')
  write(u) 'P6 1200 630 255' // new_line('a')
  write(u) bytes
  close(u)

contains

  subroutine punch(c, rows)                      ! rows: 12, 11, 0, 1 ... 9
    character(len=1), intent(in) :: c
    logical, intent(inout) :: rows(12)
    integer :: n
    n = index(KNOWN, c)
    select case (n)
    case (1:9)                                   ! A to I
      rows([1, 3 + n]) = .true.
    case (10:18)
      rows([2, 3 + n - 9]) = .true.
    case (19:26)                                 ! S to Z begin with 2
      rows([3, 3 + n - 17]) = .true.
    case (27:36)
      rows(3 + n - 27) = .true.
    case (37)                                    ! *
      rows([2, 7, 11]) = .true.
    case (38)                                    ! ,
      rows([3, 6, 11]) = .true.
    case (39)                                    ! :
      rows([5, 11]) = .true.
    case (40)                                    ! .
      rows([1, 6, 11]) = .true.
    case (41)                                    ! '
      rows([8, 11]) = .true.
    end select
  end subroutine punch

  pure function letter(s, x, y, size) result(ink)          ! is there a point of the text s? size: of one point
    character(len=*), intent(in) :: s
    real(dp), intent(in) :: x, y, size
    logical :: ink
    integer :: n, i, j
    ink = .false.
    if (x < 0 .or. y < 0) return
    n = int(x / (6 * size)) + 1
    i = int(x / size) - 6 * (n - 1)
    j = int(y / size) + 1
    if (n > len(s) .or. i > 4 .or. j > 7) return
    ink = btest(FONT(j, index(KNOWN, s(n:n))), 4 - i)
  end function letter

  pure function through(x, y, hole) result(light)          ! 1 in a hole, 0 where the card is, with soft edges
    real(dp), intent(in) :: x, y
    logical, intent(in) :: hole(:,:)
    real(dp) :: light, dx, dy
    integer :: c, r
    light = 0
    c = floor((x - FIRST) / WIDE) + 1
    r = floor((y - ROW1) / STEP + 0.5_dp) + 1
    if (c < 1 .or. c > COLUMNS .or. r < 1 .or. r > 12) return
    if (.not. hole(c, r)) return
    dx = abs(x - (FIRST + (c - 0.5_dp) * WIDE))
    dy = abs(y - (ROW1 + (r - 1) * STEP))
    light = min(1.0_dp, max(0.0_dp, 4.4_dp - dx)) * min(1.0_dp, max(0.0_dp, 10.5_dp - dy))
  end function through

  pure function point(x, y, hole) result(rgb)
    real(dp), intent(in) :: x, y
    logical, intent(in) :: hole(:,:)
    real(dp) :: rgb(3), rays, t, far, edge, shine, px, py
    integer :: k, c, r
    far = hypot(x - SUNX, (y - SUNY) * 1.3_dp)
    rgb = [0.035_dp, 0.075_dp, 0.060_dp] * (1.25_dp - far / 900)
    edge = min(x - LEFT, RIGHT - x, y - TOP, BOTTOM - y, (x - LEFT + y - TOP - 44) / sqrt(2.0_dp))
    if (edge > 0) then                           ! the card, light shines through a little
      shine = 0.30_dp + 0.34_dp * exp(-(far / 420)**2)
      rgb = shine * [0.95_dp, 0.76_dp, 0.42_dp]
      if (edge < 1.6_dp) rgb = 1.5_dp * rgb
      c = floor((x - FIRST) / WIDE) + 1
      if (letter(TEXT, (x - FIRST - (c - 1) * WIDE - 1.6_dp) + (c - 1) * 12.0_dp, y - TOP - 18, 2.0_dp) .and. &
          x - FIRST - (c - 1) * WIDE > 1.6_dp .and. c >= 1) rgb = 0.22_dp * rgb
      do r = 3, 12                               ! the printed digits
        if (c < 1 .or. c > COLUMNS) exit
        px = x - (FIRST + (c - 0.5_dp) * WIDE) + 2.5_dp
        py = y - (ROW1 + (r - 1) * STEP) + 3.5_dp
        if (px >= 0 .and. px < 5 .and. py >= 0 .and. py < 7) then
          if (letter(achar(45 + r), px, py, 1.0_dp)) rgb = 0.62_dp * rgb
        end if
      end do
    end if
    t = through(x, y, hole)
    rgb = rgb * (1 - t) + t * [1.0_dp, 0.97_dp, 0.84_dp]
    rays = 0                                     ! light in the dust: on the way to the lamp, how much of it are holes?
    do k = 1, 150
      t = 1 - 0.0062_dp * (k - 0.5_dp)
      rays = rays + through(SUNX + (x - SUNX) * t, SUNY + (y - SUNY) * t, hole) * 0.985_dp**k
    end do
    rgb = rgb + rays / 26 * [1.0_dp, 0.80_dp, 0.45_dp]
    if (letter(TITLE, x - 60, y - 70, 9.0_dp)) then
      px = modulo(x - 60, 9.0_dp) - 4.5_dp
      py = modulo(y - 70, 9.0_dp) - 4.5_dp
      t = min(1.0_dp, max(0.0_dp, 4.4_dp - hypot(px, py)))
      rgb = rgb * (1 - t) + t * [1.0_dp, 0.90_dp, 0.62_dp]
    end if
  end function point
end program card
