! matmul gives the same bits as three loops (without -fast); expected output: different           0
program p
  implicit none
  integer, parameter :: ms(8) = [1, 5, 12, 23, 96, 97, 200, 385], ns(5) = [1, 3, 4, 7, 26], ks(5) = [1, 9, 100, 192, 400]
  real(8), allocatable :: a(:,:), b(:,:), c(:,:), d(:,:)
  real(4), allocatable :: x(:,:), y(:,:), z(:,:), w(:,:)
  integer :: i, j, k, m, n, bad
  bad = 0
  do i = 1, size(ms)
    do j = 1, size(ns)
      do k = 1, size(ks)
        m = ms(i)
        n = ns(j)
        allocate (a(m, ks(k)), b(ks(k), n), c(m, n), d(m, n))
        call random_number(a)
        call random_number(b)
        a = a - 0.4d0
        x = real(a)
        y = real(b)
        c = matmul(a, b)
        z = matmul(x, y)
        call loops()
        if (any(abs(c - d) > 0)) bad = bad + 1
        if (any(abs(z - w) > 0)) bad = bad + 1
        c = transpose(matmul(transpose(b), transpose(a)))
        if (any(abs(c - d) > 0)) bad = bad + 1
        c = matmul(a(m:1:-1, ks(k):1:-1), b(ks(k):1:-1, :))
        a = a(m:1:-1, ks(k):1:-1)
        b = b(ks(k):1:-1, :)
        call loops()
        if (any(abs(c - d) > 0)) bad = bad + 1
        deallocate (a, b, c, d)
      end do
    end do
  end do
  print *, 'different', bad
contains
  subroutine loops()
    integer :: p, q, r
    real(8) :: s
    real(4) :: t
    w = z
    do q = 1, size(b, dim=2)
      do p = 1, size(a, dim=1)
        s = 0
        t = 0
        do r = 1, size(b, dim=1)
          s = s + a(p, r) * b(r, q)
          t = t + x(p, r) * y(r, q)
        end do
        d(p, q) = s
        w(p, q) = t
      end do
    end do
  end subroutine
end program
