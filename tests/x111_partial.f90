! x111: with -fast, sums in loops of a kernel are divided into partial sums of 256 terms. All terms are small integers, so
! that every order gives the same result; the last part looks at the rounding errors. enfor -gpu-always -fast x111_partial.f90
module sums
  use, intrinsic :: iso_fortran_env, only: compiler_options
  implicit none
  integer, parameter :: lengths(14) = [0, 1, 2, 255, 256, 257, 511, 512, 513, 767, 768, 769, 1000, 5000]
  integer, parameter :: kinds = 14
  integer :: bad = 0
  real, allocatable :: w(:)
contains
  pure real function total(n)                              ! a function with such a loop
    integer, intent(in) :: n
    integer :: j
    total = 3
    do j = 1, n
      total = total + w(j)
    end do
  end function total

  pure subroutine one(i, n, r)                             ! used by the CPU and by the GPU
    integer, intent(in) :: i, n
    real, intent(out) :: r(kinds)
    real :: s, t, u, v
    integer :: j, k, m
    s = 1; t = 2; u = 0
    do j = 1, n                                            ! three sums, one is a difference
      s = s + w(j) * i
      t = t - w(j)
      if (mod(j, 3) == 0) u = u + 1
    end do
    r(1) = s; r(2) = t; r(3) = u
    s = 0
    do j = i, i + n - 1                                    ! other bounds and steps
      s = s + w(j)
    end do
    r(4) = s + 100 * (j - i)                               ! the loop variable afterwards
    s = 0
    do j = n, 1, -1
      s = s + w(j) * mod(j, 5)
    end do
    r(5) = s + j
    s = 0
    m = 1 + mod(i, 3)
    do j = -5, n, m
      s = s + mod(j + 5, 7)
    end do
    r(6) = s + j
    s = 5
    do j = 1, n                                            ! cycle
      if (mod(j, 4) == 1) cycle
      s = s + w(j)
      if (mod(j, 4) == 2) cycle
      s = s - 1
    end do
    r(7) = s
    s = 0
    do j = 1, n                                            ! exit: not divided
      if (j > 300 + i) exit
      s = s + w(j)
    end do
    r(8) = s + j
    s = 0
    do j = 1, n / 10                                       ! loops inside of loops, both with updates
      s = s + 1
      do k = 1, 300 + mod(i, 5)
        s = s + w(k)
      end do
      do k = 1, 3
        s = s + k
      end do
    end do
    r(9) = s
    s = 0; t = 0
    do j = 1, n                                            ! t is read: only s can be divided
      t = t + 1
      s = s + mod(t, 8.0)
    end do
    r(10) = s + t
    s = 1; v = 0
    do j = 1, n                                            ! not a sum
      s = 3 - s + w(j)
      v = v + 2
      if (j == 200) v = 7
    end do
    r(11) = s + v
    r(12) = total(n)
    s = 0
    do k = 1, 4                                            ! the end depends on the outer loop, a sum behind if
      do j = k, n, 1
        if (mod(j, 3) /= 0) s = s - w(j) + total(mod(j, 4))
      end do
      s = s + 1000
    end do
    r(13) = s
    s = 0
    do j = 1, n                                            ! a variable with the same name in a block
      block
        real :: s
        s = 1
        s = s + w(j)
      end block
      s = s + 2
    end do
    r(14) = s
  end subroutine one

  subroutine exact()
    integer, parameter :: ni = 150
    real, allocatable :: r(:, :, :)
    real :: x(kinds)
    integer :: i, l, k, ii, ll
    allocate (w(6000), r(kinds, 14, ni))
    do i = 1, size(w)
      w(i) = mod(i * 7, 11)
    end do
    do concurrent (ii = 1:ni, ll = 1:14)
      block
        real :: y(kinds)
        call one(ii, lengths(ll), y)
        r(:, ll, ii) = y
      end block
    end do
    do i = 1, ni
      do l = 1, 14
        call one(i, lengths(l), x)
        do k = 1, kinds
          if (r(k, l, i) == x(k)) cycle
          bad = bad + 1
          if (bad < 10) write (*, '(3(a,i0),2(a,g0))') 'wrong: sum ', k, ' of ', lengths(l), ' terms, i = ', i, ': ', &
            r(k, l, i), ' instead of ', x(k)
        end do
      end do
    end do
  end subroutine exact

  subroutine reduction()                                   ! the variable of reduce in an inner loop
    real, allocatable :: w(:, :)
    real :: s
    integer :: n, i
    allocate (w(700, 300))
    do n = 1, 300
      w(:, n) = mod(n, 4)
    end do
    s = 10
    do concurrent (i = 1:300) reduce(+:s)
      block
        integer :: j
        do j = 1, 700
          s = s + w(j, i)
        end do
      end block
    end do
    if (s /= 10 + 700 * 450) then
      bad = bad + 1
      write (*, '(a,g0)') 'wrong: reduce ', s
    end if
  end subroutine reduction

  subroutine errors(n)
    integer, intent(in) :: n
    real, allocatable :: w(:), r(:)
    real(8) :: e
    integer :: i
    allocate (w(n), r(100))
    call random_number(w)
    do concurrent (i = 1:100)
      block
        real :: s
        integer :: j
        s = 0
        do j = 1, n
          s = s + w(j)
        end do
        r(i) = s
      end block
    end do
    e = sum(real(w, kind=8))
    if (index(compiler_options(), '-fast') > 0 .and. abs(r(1) - e) > 20 * spacing(real(e))) then
      bad = bad + 1
      write (*, '(a,f0.1,a)') 'the error is ', abs(r(1) - e) / spacing(real(e)), ' units'
    end if
  end subroutine errors
end module sums

program x111
  use sums
  implicit none
  call exact()
  call reduction()
  call errors(500000)
  if (bad == 0) write (*, '(a)') 'all ok'
  if (bad > 0) error stop 1
end program x111
