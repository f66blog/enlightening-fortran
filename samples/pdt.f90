! パラメータ付き派生型：種別、大きさ、袖の幅を型に書く
module grids
  implicit none
  integer, parameter :: sp = kind(1.0), dp = kind(1d0)
  type :: grid(k, n, m, h)
    integer, kind :: k = dp                ! kind: 翻訳時に決まる。値が違えば別の型
    integer, len :: n, m                   ! len: 実行時に決まる。内側の点の数
    integer, len :: h = 1                  ! 袖（境界の外側）の幅
    real(k) :: u(1-h:n+h, 1-h:m+h) = 0     ! 袖の付いた配列
    character(len=n) :: line = ' '         ! 文字列の長さにも使える
  end type grid
contains
  ! 引数の長さは * 。結果の大きさが引数と同じことは、宣言を見れば分かる
  function smoothed(g) result(r)
    type(grid(dp, *, *, *)), intent(in) :: g
    type(grid(dp, g%n, g%m, g%h)) :: r
    integer :: i, j
    r%u = g%u
    do concurrent (j = 1:g%m, i = 1:g%n)
      r%u(i, j) = (g%u(i-1, j) + g%u(i+1, j) + g%u(i, j-1) + g%u(i, j+1)) / 4
    end do
  end function smoothed

  ! 2028年の草案の総称手続きと組み合わせると、種別ごとの手続きを1つにまとめて書ける
  generic subroutine describe(g)
    type(grid([sp, dp], *, *, *)), intent(in) :: g
    print '(4(a, i0))', 'real(', g%k, '), 内側 ', g%n, ' x ', g%m, ', 袖を入れた要素の数 ', size(g%u)
  end subroutine describe
end module grids

program pdt
  use grids
  implicit none
  type(grid(n=:, m=:, h=:)), allocatable :: g
  type(grid(sp, 100, 50, 2)) :: single
  character(len=*), parameter :: shade = ' .:-=+*#%@'
  integer :: i, j, k
  call describe(single)
  allocate (grid(n=48, m=12, h=1) :: g)    ! 外側の1回で、中の u と line もできる
  call describe(g)

  ! 上の辺だけ熱い板の温度
  g%u(:, 0) = 100
  do i = 1, 300
    g = smoothed(g)
  end do
  do j = 1, g%m
    do i = 1, g%n
      k = min(9, int(g%u(i, j) / 10)) + 1
      g%line(i:i) = shade(k:k)
    end do
    print '(a)', g%line
  end do
end program pdt
