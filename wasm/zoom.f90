! 指やマウスで拡大できるマンデルブロ集合。画像の範囲は標準入力から読みます
!zoom
! GPU（WebGPU）には倍精度がないので、real(4) を2つ組にして約14桁で計算します。
! 計算の順序を変えない enfor だから、普通の Fortran でこう書けます。
module pairs
  implicit none
  integer, parameter :: dp = selected_real_kind(15)
  type :: pair
    real :: hi = 0, lo = 0
  end type pair
  interface operator(+)
    module procedure add
  end interface
  interface operator(*)
    module procedure multiply
  end interface
contains
  elemental type(pair) function to_pair(x)
    real(dp), intent(in) :: x
    to_pair%hi = real(x)
    to_pair%lo = real(x - to_pair%hi)
  end function to_pair

  pure type(pair) function add(a, b) result(c)
    type(pair), intent(in) :: a, b
    real :: s, t, e
    s = a%hi + b%hi
    t = s - a%hi
    e = (a%hi - (s - t)) + (b%hi - t)          ! 丸めで失われた分
    e = e + (a%lo + b%lo)
    c%hi = s + e
    c%lo = e - (c%hi - s)
  end function add

  pure type(pair) function multiply(a, b) result(c)
    type(pair), intent(in) :: a, b
    real :: p, e, ah, al, bh, bl
    p = a%hi * 4097                            ! 12ビットずつに分ける
    ah = p - (p - a%hi)
    al = a%hi - ah
    p = b%hi * 4097
    bh = p - (p - b%hi)
    bl = b%hi - bh
    p = a%hi * b%hi
    e = ((ah * bh - p) + ah * bl + al * bh) + al * bl
    e = e + (a%hi * b%lo + a%lo * b%hi)
    c%hi = p + e
    c%lo = e - (c%hi - p)
  end function multiply
end module pairs

program zoom
  use pairs
  implicit none
  integer, parameter :: W = 960, H = 640
  integer, allocatable :: steps(:, :)
  character(len=1), allocatable :: image(:, :, :)
  real(dp) :: cx, cy, width, d
  type(pair) :: left, top, dx, dy
  integer :: limit, u, i, j
  integer(kind=8) :: t0, t1, rate
  read (*, *) cx, cy, width                    ! 中心と横幅
  d = width / W
  limit = int(200 + 250 * log10(3.2_dp / min(width, 3.2_dp)))
  left = to_pair(cx - d * W / 2)
  top = to_pair(cy + d * H / 2)
  dx = to_pair(d)
  dy = to_pair(-d)
  allocate (steps(W, H), image(3, W, H))
  call system_clock(t0, rate)
  do concurrent (integer :: i = 1:W, j = 1:H)
    block
      type(pair) :: x, y, a, b, xx, yy, xy
      integer :: k
      a = left + dx * pair(real(i), 0.0)
      b = top + dy * pair(real(j), 0.0)
      x = a
      y = b
      do k = 1, limit
        xx = x * x
        yy = y * y
        if (xx%hi + yy%hi > 16) exit
        xy = x * y
        yy = pair(-yy%hi, -yy%lo)
        x = (xx + yy) + a
        y = (xy + xy) + b
      end do
      steps(i, j) = merge(0, k, k > limit)
    end block
  end do
  call system_clock(t1)
  do j = 1, H
    do i = 1, W
      image(:, i, j) = colour(steps(i, j))
    end do
  end do
  open (newunit=u, file='zoom.ppm', access='stream', form='unformatted', status='replace', action='write')
  write (u) 'P6 960 640 255' // achar(10)
  write (u) image
  close (u)
  print '(a, es10.3, a, i0, a, f7.1, a)', 'width ', width, '   steps ', limit, '   do concurrent ', &
    1000 * real(t1 - t0, kind=dp) / rate, ' ms'
contains
  pure function colour(k) result(c)
    integer, intent(in) :: k
    character(len=1) :: c(3)
    real :: t
    c = achar(0)
    if (k == 0) return
    t = 0.35 * sqrt(real(k))
    c = achar(int(127.5 + 127.5 * cos(3.2 + t + [0.0, 0.6, 1.2])))
  end function colour
end program zoom
