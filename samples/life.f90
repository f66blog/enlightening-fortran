! Conway's game of life on a torus, written with array expressions
module life_mod
  implicit none
contains
  ! number of living neighbours, from shifted copies of the board
  function neighbours(a) result(c)
    integer, intent(in) :: a(:,:)
    integer :: c(size(a, dim=1), size(a, dim=2))
    integer :: up(size(a, dim=1)), down(size(a, dim=1)), left(size(a, dim=2)), right(size(a, dim=2)), i, n, m
    n = size(a, dim=1)
    m = size(a, dim=2)
    up = [n, (i, i = 1, n - 1)]
    down = [(i, i = 2, n), 1]
    left = [m, (i, i = 1, m - 1)]
    right = [(i, i = 2, m), 1]
    c = a(up, :) + a(down, :) + a(:, left) + a(:, right) &
      + a(up, left) + a(up, right) + a(down, left) + a(down, right)
  end function neighbours

  subroutine show(a, step)
    integer, intent(in) :: a(:,:), step
    integer :: i
    character(len=1) :: line(size(a, dim=2))
    print *, 'step', step, ' living', sum(a)
    do i = 1, size(a, dim=1)
      line = '.'
      where (a(i, :) == 1) line = '#'
      print *, line
    end do
  end subroutine show
end module life_mod

program life
  use life_mod
  implicit none
  integer :: board(8, 24), c(8, 24), k
  board = 0
  board(1:3, 1:3) = reshape([0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 3])   ! glider
  board(5, 14:16) = 1                                                ! blinker
  do k = 0, 12
    if (mod(k, 4) == 0) call show(board, k)
    c = neighbours(board)
    where (c == 3)
      board = 1
    elsewhere (c /= 2)
      board = 0
    end where
  end do
end program life
