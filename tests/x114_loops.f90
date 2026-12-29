! x114_loops.f90 - do loops whose variable goes beyond the smallest or largest integer after the last iteration, with steps
! that are only known at run time or not 1; and loops with a negative step that is only known at run time (Intel's driver,
! 32.0.101.7095, left them after one iteration); and sums of a constant number of terms. Compares itself with the numbers of
! iterations and the sums of the variable. enfor -gpu-always x114_loops.f90
program x114_loops
  implicit none
  integer, parameter :: n = 12, many = 64
  integer, allocatable :: a(:, :), s(:, :)
  integer :: p(4), i, k, bad, one, m1, m3, low, r(6, many)
  integer, parameter :: right(6) = [5, 5, 5, 4, 0, 5]
  real :: x(1024), q(5, many)
  integer, parameter :: want(n) = [5, 4, 5, 5, 3, 3, 3, 3, 0, 1, 5, 300]
  allocate (a(n, many), s(n, many))
  p = [-huge(1) - 1, huge(1), 1, 2]                        ! the compiler does not know them
  a = -1
  s = -1
  do concurrent (i = 1:many, k = 1:n)
    block
      integer :: l, c, t, low, big, one, two
      low = p(1)
      big = p(2)
      one = p(3)
      two = p(4)
      c = 0
      t = 0
      select case (k)
      case (1)
        do l = low + 4, low, -one
          c = c + 1
          t = t + (l - low)
        end do
      case (2)
        do l = low + 4, low + 1, -one
          c = c + 1
          t = t + (l - low)
        end do
      case (3)
        do l = low + 4, low, -1
          c = c + 1
          t = t + (l - low)
        end do
      case (4)
        do l = big - 4, big, one
          c = c + 1
          t = t + (big - l)
        end do
      case (5)
        do l = low + 5, low, -two
          c = c + 1
          t = t + (l - low)
        end do
      case (6)
        do l = big - 5, big, two
          c = c + 1
          t = t + (big - l)
        end do
      case (7)
        do l = low + 5, low, -2
          c = c + 1
          t = t + (l - low)
        end do
      case (8)
        do l = big - 5, big, 2
          c = c + 1
          t = t + (big - l)
        end do
      case (9)
        do l = low, big, -two
          c = c + 1
        end do
      case (10)
        do l = big, big, two
          c = c + 1
          if (c == 2) exit
        end do
      case (11)
        do l = 14, 10, -one
          c = c + 1
          t = t + l
        end do
      case (12)
        do l = low + 599, low, -two
          c = c + 1
          t = t + (l - low)
        end do
      end select
      a(k, i) = c
      s(k, i) = t
    end block
  end do
  bad = 0
  do k = 1, n
    if (all(a(k, :) == want(k)) .and. all(s(k, :) == sums(k))) cycle
    bad = bad + 1
    write (*, '(4(a,i0))') 'loop ', k, ': ', a(k, 1), ' iterations, sum ', s(k, 1), ', right are ', want(k)
  end do
  call more()
  if (bad > 0) error stop 1
  write (*, '(a)') 'all ok'
contains
  subroutine more()                                        ! the steps are variables of the program
    one = p(3)
    m1 = -one
    m3 = -3 * one
    low = p(1)
    r = -1
    do concurrent (i = 1:many)
      block
        integer :: l, c(6)
        c = 0
        do l = 4 * one, 0, m1
          c(1) = c(1) + 1
        end do
        do l = low + 4 * one, low, m1
          c(2) = c(2) + 1
        end do
        do l = -huge(1) - 1 + 4 * one, -huge(1) - 1, m1
          c(3) = c(3) + 1
        end do
        do l = i + 10, i, m3
          c(4) = c(4) + 1
        end do
        do l = i, i + 1, m1
          c(5) = c(5) + 1
        end do
        do l = i, i + 4, one
          c(6) = c(6) + 1
        end do
        r(:, i) = c
      end block
    end do
    do k = 1, 6
      if (all(r(k, :) == right(k))) cycle
      bad = bad + 1
      write (*, '(3(a,i0))') 'step of the program ', k, ': ', r(k, 1), ' iterations, right are ', right(k)
    end do
    x = [(real(mod(k, 7)), k = 1, 1024)]
    do concurrent (i = 1:many)
      block
        integer :: l
        real :: s
        s = i
        do l = 1, 1024
          s = s + x(l)
        end do
        q(1, i) = s
        s = i
        do l = 257, 768
          s = s + x(l)
        end do
        q(2, i) = s
        s = i
        do l = 1, 256
          s = s + x(l)
        end do
        q(3, i) = s
        s = i
        do l = 1, 1023
          s = s + x(l)
        end do
        q(4, i) = s
        s = i
        do l = 0, 511
          s = s + x(l + 1) * l
        end do
        q(5, i) = s
      end block
    end do
    do i = 1, many
      if (all(q(:, i) == i + [sum(x), sum(x(257:768)), sum(x(1:256)), sum(x(1:1023)), &
        sum([(x(k + 1) * k, k = 0, 511)])])) cycle
      bad = bad + 1
      write (*, '(a,i0,5f12.2)') 'sums, i = ', i, q(:, i)
      exit
    end do
  end subroutine more

  pure integer function sums(k)
    integer, intent(in) :: k
    integer, parameter :: v(n) = [10, 10, 10, 10, 9, 9, 9, 9, 0, 0, 60, 90000]
    sums = v(k)
  end function sums
end program x114_loops
