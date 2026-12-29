! linear equations by Gaussian elimination, with allocatable and assumed-shape arrays
module gauss
  use, intrinsic :: iso_fortran_env, only: dp => real64
  implicit none
  private
  public :: dp, solve
contains
  subroutine solve(a, b, x, ok)
    real(dp), intent(in) :: a(:,:), b(:)
    real(dp), allocatable, intent(out) :: x(:)
    logical, intent(out) :: ok
    real(dp) :: w(size(a, dim=1), size(a, dim=1) + 1), t   ! automatic work array
    integer :: n, i, j, k, p
    n = size(a, dim=1)
    do i = 1, n
      do j = 1, n
        w(i, j) = a(i, j)
      end do
      w(i, n + 1) = b(i)
    end do
    ok = .false.
    do k = 1, n
      p = k
      do i = k + 1, n
        if (abs(w(i, k)) > abs(w(p, k))) p = i
      end do
      if (abs(w(p, k)) < 1.0e-12_dp) return
      do j = k, n + 1
        t = w(k, j)
        w(k, j) = w(p, j)
        w(p, j) = t
      end do
      do i = k + 1, n
        t = w(i, k) / w(k, k)
        do j = k, n + 1
          w(i, j) = w(i, j) - t * w(k, j)
        end do
      end do
    end do
    allocate(x(n))
    do i = n, 1, -1
      t = w(i, n + 1)
      do j = i + 1, n
        t = t - w(i, j) * x(j)
      end do
      x(i) = t / w(i, i)
    end do
    ok = .true.
  end subroutine solve
end module gauss

program main
  use gauss
  implicit none
  real(dp), allocatable :: a(:,:), b(:), x(:)
  integer :: n, i, j
  logical :: ok
  do n = 2, 8, 3
    allocate(a(n, n), b(n))
    do j = 1, n
      do i = 1, n
        a(i, j) = 1.0_dp / (i + j - 1)      ! Hilbert matrix
      end do
    end do
    do i = 1, n
      b(i) = 0
      do j = 1, n
        b(i) = b(i) + a(i, j)               ! exact solution: all ones
      end do
    end do
    call solve(a, b, x, ok)
    print *, 'n =', n, ok
    print *, x
    deallocate(a, b)
  end do
end program main
