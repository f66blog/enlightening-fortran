! x112_parts.f90 - loops that are divided for the GPU: nobody knows how long the inner loops are, and the iterations need
! very different times. Every iteration must be executed exactly once, in the first run and in later ones
program x112_parts
  implicit none
  integer, parameter :: n = 100003, n2 = 301, n3 = 67
  integer, allocatable :: m(:), a(:), b(:, :), c(:, :, :)
  integer :: turn, i, total, right, most, bad
  allocate (m(n), a(n), b(n2, n2), c(n3, n3, n3))
  a = 0
  b = 0
  c = 0
  bad = 0
  do turn = 1, 4
    do i = 1, n                                            ! the heavy iterations are at another place every time
      m(i) = mod(i, 7)
      if (i / (n / 4 + 1) == turn - 1) m(i) = 200 + mod(i, 7)
    end do
    do concurrent (integer :: k = 1:n)
      block
        integer :: j, s
        s = 0
        do j = 1, m(k)
          s = s + ieor(j, k)
        end do
        a(k) = a(k) + s + 1
      end block
    end do
    do concurrent (integer :: k = 1:n2, l = 1:n2)
      block
        integer :: j
        do j = 1, m(l)
          b(k, l) = b(k, l) + k + j
        end do
      end block
    end do
    do concurrent (integer :: k = 1:n3, l = 1:n3, p = 1:n3)
      block
        integer :: j
        do j = 1, m(p) + 1
          c(k, l, p) = c(k, l, p) + k * l + j
        end do
      end block
    end do
    total = 0
    most = 0
    do concurrent (integer :: k = 1:n) reduce(+:total) reduce(max:most)
      block
        integer :: j, s
        s = 0
        do j = 1, m(k)
          s = s + iand(j + k, 15)
        end do
        total = total + s
        most = max(most, s)
      end block
    end do
    right = 0
    i = 0
    call check_sum(right, i)
    if (total /= right .or. most /= i) bad = bad + 1
    if (total /= right .or. most /= i) print *, 'reduce, turn', turn, total, right, most, i
  end do
  call check_arrays()
  if (bad == 0) print '(a)', 'ok'
  if (bad /= 0) error stop 'wrong'
contains
  subroutine check_sum(sum, most)
    integer, intent(inout) :: sum, most
    integer :: k, j, s
    do k = 1, n
      s = 0
      do j = 1, m(k)
        s = s + iand(j + k, 15)
      end do
      sum = sum + s
      most = max(most, s)
    end do
  end subroutine check_sum

  subroutine check_arrays()                                ! the same with ordinary loops
    integer :: t, k, l, p, j, steps, s
    integer, allocatable :: x(:), y(:, :), z(:, :, :)
    allocate (x(n), y(n2, n2), z(n3, n3, n3))
    x = 0
    y = 0
    z = 0
    do t = 1, 4
      do k = 1, n
        s = 0
        steps = work(k, t)
        do j = 1, steps
          s = s + ieor(j, k)
        end do
        x(k) = x(k) + s + 1
      end do
      do l = 1, n2
        steps = work(l, t)
        do k = 1, n2
          y(k, l) = y(k, l) + steps * k + steps * (steps + 1) / 2
        end do
      end do
      do p = 1, n3
        steps = work(p, t) + 1
        do l = 1, n3
          do k = 1, n3
            z(k, l, p) = z(k, l, p) + steps * k * l + steps * (steps + 1) / 2
          end do
        end do
      end do
    end do
    if (any(x /= a)) print *, 'one index', count(x /= a)
    if (any(y /= b)) print *, 'two indices', count(y /= b)
    if (any(z /= c)) print *, 'three indices', count(z /= c)
    if (any(x /= a) .or. any(y /= b) .or. any(z /= c)) bad = bad + 1
  end subroutine check_arrays

  integer function work(i, t)
    integer, intent(in) :: i, t
    work = mod(i, 7)
    if (i / (n / 4 + 1) == t - 1) work = 200 + mod(i, 7)
  end function work
end program x112_parts
