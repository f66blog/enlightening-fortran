! do loops with extreme bounds and sections with negative steps; the first number must be 0
program x86_gpu
  implicit none
  integer, parameter :: BIG = huge(1)
  integer :: i, n, bad, b(3, 40), r(7, 40), q(3), s(40), m1, one
  integer :: want(7) = [3, 3, 2, 2, 4, 0, 5]
  bad = 0
  one = 1
  m1 = -1
  n = 2000000000
  b = reshape([(i, i = 1, 120)], [3, 40])
  do concurrent (i = 1:40)
    block
      integer :: l, k(7), step
      k = 0
      do l = -2000000000, 100000000, 1000000000
        k(1) = k(1) + 1
      end do
      step = -1000000000 * one
      do l = 100000000, -n, step
        k(2) = k(2) + 1
      end do
      do l = n, -n, -n
        k(3) = k(3) + 1
        if (k(3) == 2) exit
      end do
      do l = 2147483640, 2147483644, 3
        k(4) = k(4) + 1
      end do
      do l = BIG - 3, BIG
        k(5) = k(5) + 1
      end do
      do l = i, i - 1
        k(6) = k(6) + 1
      end do
      do l = -BIG - 1 + 4 * one, -BIG - 1, m1
        k(7) = k(7) + 1
      end do
      r(:, i) = k
      s(i) = sum(b(:1:-1, i)) + 1000 * size(b(::m1, i)) + sum(b(3::-1, i)) + 10000 * count(b(:2:-1, i) > 0)
    end block
  end do
  do i = 1, 40
    bad = bad + count(r(:, i) /= want) + merge(0, 1, s(i) == b(1, i) + b(3, i))
  end do
  q = [1, 2, 3]
  q(:1:-1) = 7
  if (any(q /= [7, 2, 3])) bad = bad + 100
  q(:1:-1) = q(3)
  if (any(q /= [3, 2, 3])) bad = bad + 100
  q(::-1) = 0
  if (any(q /= [3, 2, 3])) bad = bad + 100
  print *, bad, r(:, 7), s(3)
end program x86_gpu
