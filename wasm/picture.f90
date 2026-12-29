! マンデルブロ集合を画像ファイル mandel.ppm に書きます
module palette
  implicit none
  integer, parameter :: dp = selected_real_kind(15)
contains
  pure function colour(t) result(rgb)          ! 0 <= t <= 1
    real(dp), intent(in) :: t
    integer :: rgb(3)
    rgb = nint(127.5_dp + 127.5_dp * cos(3.0_dp + 14 * t**0.4_dp + [0.0_dp, 0.6_dp, 1.0_dp]))
  end function colour
end module palette

program picture
  use palette
  implicit none
  integer, parameter :: W = 640, H = 420, LIMIT = 500
  integer :: image(3, W, H), u
  image = 0
  do concurrent (integer :: i = 1:W, j = 1:H)
    block
      complex(dp) :: z, c
      integer :: k
      c = cmplx(-0.7436_dp + (i - W / 2) * 1.2e-5_dp, 0.1318_dp + (j - H / 2) * 1.2e-5_dp, kind=dp)
      z = 0
      do k = 1, LIMIT
        z = z * z + c
        if (z%re**2 + z%im**2 > 4) exit
      end do
      if (k <= LIMIT) image(:, i, j) = colour(real(k, kind=dp) / LIMIT)
    end block
  end do
  open (newunit=u, file='mandel.ppm', status='replace', action='write')
  write (u, '(a)') 'P3'
  write (u, '(i0, 1x, i0, /, i0)') W, H, 255
  write (u, '(12(i0, 1x))') image
  close (u)
  print '(a, i0, a, i0)', 'mandel.ppm: ', W, ' x ', H
end program picture
