! x108: do concurrent with more iterations than one dispatch of the GPU can have (65535 groups): one less, just as many,
! one more, twice as many and one more. Compares itself with ordinary loops. enfor -gpu-always x108_split.f90
module split
  implicit none
  integer, parameter :: MOST = 65535 * 64                  ! one index
  integer, parameter :: MOST_REDUCE = 65535 * 4096         ! with reduce: up to 64 times as many in a group
  integer, parameter :: MOST2 = 65535 * 8                  ! the last one of two indices
  integer, parameter :: GUARD = -77
  integer :: bad = 0
contains
  subroutine check(ok, name, n)
    logical, intent(in) :: ok
    character(len=*), intent(in) :: name
    integer, intent(in) :: n
    if (ok) return
    bad = bad + 1
    write (*, '(3a,i0)') 'wrong: ', name, ' ', n
  end subroutine check

  subroutine plain(n)
    integer, intent(in) :: n
    real, allocatable :: a(:), b(:), c(:)
    integer, allocatable :: k(:), m(:)
    integer :: i, r, wrong
    allocate (a(n), b(n), c(n + 100), k(0:n + 99), m(-5:2 * n + 5))
    call random_number(a)
    call random_number(b)
    do r = 1, 3                                            ! the later ones know the speed
      c = GUARD
      do concurrent (i = 1:n)
        c(i) = a(i) + b(i)
      end do
      wrong = 0
      do i = 1, n
        if (c(i) /= a(i) + b(i)) wrong = wrong + 1
      end do
      call check(wrong == 0 .and. all(c(n+1:) == GUARD), 'addition', n)
    end do
    k = GUARD
    do concurrent (i = 0:n - 1)                            ! every value depends on its index
      k(i) = ieor(i, 21) + r
    end do
    wrong = 0
    do i = 0, n - 1
      if (k(i) /= ieor(i, 21) + r) wrong = wrong + 1
    end do
    call check(wrong == 0 .and. all(k(n:) == GUARD), 'indices from 0', n)
    m = GUARD
    do concurrent (i = 2 * n - 3:-1:-2)                    ! n iterations
      m(i) = i
    end do
    wrong = 0
    do i = -5, 2 * n + 5
      if (i >= -1 .and. i <= 2 * n - 3 .and. modulo(i, 2) == 1) then
        if (m(i) /= i) wrong = wrong + 1
      else
        if (m(i) /= GUARD) wrong = wrong + 1
      end if
    end do
    call check(wrong == 0, 'steps of -2', n)
  end subroutine plain

  ! so much work that not everything is started together in the first run
  subroutine heavy(n)
    integer, intent(in) :: n
    integer, allocatable :: k(:)
    integer :: i, r, wrong
    allocate (k(n + 10))
    do r = 1, 4
      k = GUARD
      do concurrent (i = 1:n)
        block
          integer :: j, s
          s = i
          do j = 1, 40
            s = ieor(s * 5 + j, ishft(s, -7))
          end do
          k(i) = s
        end block
      end do
      wrong = 0
      do i = 1, n, 97
        if (k(i) /= mixed(i)) wrong = wrong + 1
      end do
      do i = max(1, MOST - 200), min(n, MOST + 200)
        if (k(i) /= mixed(i)) wrong = wrong + 1
      end do
      call check(wrong == 0 .and. k(n) == mixed(n) .and. all(k(n+1:) == GUARD), 'much work', n)
    end do
  end subroutine heavy

  pure integer function mixed(i) result(s)
    integer, intent(in) :: i
    integer :: j
    s = i
    do j = 1, 40
      s = ieor(s * 5 + j, ishft(s, -7))
    end do
  end function mixed

  ! scalars in reduce, and a large array that is changed by atomic operations of all parts
  subroutine reduced(n)
    integer, intent(in) :: n
    integer, allocatable :: k(:), h(:), h0(:)
    integer :: i, r, s, x, big, small, s0, x0, big0, small0
    real :: t, t0
    allocate (k(n), h(0:999), h0(0:999))
    do i = 1, n
      k(i) = iand(i * 7 + ishft(i, -5), 1023)
    end do
    do r = 1, 3
      s = 5
      x = 0
      t = 1
      big = -1
      small = 5000
      do concurrent (i = 1:n) reduce(+:s, t) reduce(ieor:x) reduce(max:big) reduce(min:small)
        s = s + iand(k(i), 15)
        x = ieor(x, k(i) + i)
        if (i > n - 3) t = t + 1                           ! exact, although it is real
        big = max(big, ieor(i, 3))
        small = min(small, k(i) + 2)
      end do
      s0 = 5
      x0 = 0
      t0 = 1
      big0 = -1
      small0 = 5000
      do i = 1, n
        s0 = s0 + iand(k(i), 15)
        x0 = ieor(x0, k(i) + i)
        if (i > n - 3) t0 = t0 + 1
        big0 = max(big0, ieor(i, 3))
        small0 = min(small0, k(i) + 2)
      end do
      call check(s == s0 .and. x == x0 .and. t == t0 .and. big == big0 .and. small == small0, 'reduce', n)
      h = 3
      h0 = 3
      do concurrent (i = 1:n) reduce(+:h)
        h(mod(k(i), 1000)) = h(mod(k(i), 1000)) + 1
      end do
      do i = 1, n
        h0(mod(k(i), 1000)) = h0(mod(k(i), 1000)) + 1
      end do
      call check(all(h == h0), 'reduce with an array', n)
    end do
  end subroutine reduced

  subroutine reduced_only(n)                               ! no arrays: the limit of reduce is far away
    integer, intent(in) :: n
    integer :: i, r, s, x, s0, x0
    s0 = 0
    x0 = 0
    do i = 1, n
      s0 = s0 + iand(i, 3)
      x0 = ieor(x0, i)
    end do
    do r = 1, 2
      s = 0
      x = 0
      do concurrent (i = 1:n) reduce(+:s) reduce(ieor:x)
        s = s + iand(i, 3)
        x = ieor(x, i)
      end do
      call check(s == s0 .and. x == x0, 'reduce without arrays', n)
    end do
  end subroutine reduced_only

  subroutine two(n)
    integer, intent(in) :: n
    integer, allocatable :: k(:, :)
    integer :: i, j, r, wrong
    allocate (k(4, n + 3))
    do r = 1, 3
      k = GUARD
      do concurrent (i = 1:3, j = 1:n)
        k(i, j) = 4 * j + i + r
      end do
      wrong = 0
      do j = 1, n
        do i = 1, 3
          if (k(i, j) /= 4 * j + i + r) wrong = wrong + 1
        end do
        if (k(4, j) /= GUARD) wrong = wrong + 1
      end do
      call check(wrong == 0 .and. all(k(:, n+1:) == GUARD), 'two indices', n)
    end do
  end subroutine two
end module split

program x108
  use split
  implicit none
  integer, parameter :: d(4) = [-1, 0, 1, 1], f(4) = [1, 1, 1, 2]
  integer :: i
  do i = 1, 4
    call plain(f(i) * MOST + d(i))
    call heavy(f(i) * MOST + d(i))
    call reduced(f(i) * MOST + d(i))
    call reduced_only(f(i) * MOST + d(i))
    call reduced_only(f(i) * MOST_REDUCE + d(i))
    call two(f(i) * MOST2 + d(i))
  end do
  if (bad == 0) write (*, '(a)') 'all ok'
  if (bad > 0) error stop 1
end program x108
