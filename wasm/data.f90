! 手元のファイルを読み、計算した結果を別のファイルに書く
! data.txt は「データファイル」の欄にある。自分のファイルを加えて、file= の名前を変えてもよい
program smooth
  implicit none
  integer, parameter :: HALF = 2           ! 前後2点ずつ、5点の移動平均
  real, allocatable :: x(:), y(:), s(:)
  character(len=80) :: line
  integer :: u, ios, n, i

  open (newunit=u, file='data.txt', status='old', action='read', iostat=ios)
  if (ios /= 0) error stop 'data.txt がありません'
  n = 0
  do                                       ! 行数を数える（#で始まる行は注釈）
    read (u, '(a)', iostat=ios) line
    if (ios /= 0) exit
    if (line /= ' ' .and. line(1:1) /= '#') n = n + 1
  end do
  allocate (x(n), y(n), s(n))
  rewind (u)
  i = 0
  do while (i < n)
    read (u, '(a)') line
    if (line == ' ' .or. line(1:1) == '#') cycle
    i = i + 1
    read (line, *) x(i), y(i)
  end do
  close (u)

  do i = 1, n
    associate (a => max(1, i - HALF), b => min(n, i + HALF))
      s(i) = sum(y(a:b)) / (b - a + 1)
    end associate
  end do

  open (newunit=u, file='smooth.csv', status='replace', action='write')
  write (u, '(a)') 'x,y,smoothed'
  do i = 1, n
    write (u, '(g0.6, 2(",", g0.6))') x(i), y(i), s(i)
  end do
  close (u)
  print '(i0, a)', n, '点を平滑化して smooth.csv に書きました'
  print '(a, f0.4, a, f0.4)', '平均 ', sum(y) / n, '、最大 ', maxval(y)
end program smooth
