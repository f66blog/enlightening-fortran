! x117_borrow.f90 - arrays that the GPU borrows (allocations from 1 MB on, with Metal) mixed with arrays that are copied
! (small ones, static ones); two parts of one allocation as two arguments; deallocate, allocate again, move_alloc and
! allocation on assignment, after which the GPU must not use the old memory. Compares itself with ordinary loops.
!   enfor -gpu-always x117_borrow.f90
module borrow
  implicit none
  integer, parameter :: N = 400000                         ! 1.6 MB: borrowed
  real :: fixed(1000) = 0                                  ! static: copied
  integer :: failed = 0, checks = 0
contains
  subroutine axpy(a, x, y)                                 ! x and y may be parts of the same array
    real, intent(in) :: a, x(:)
    real, intent(inout) :: y(:)
    integer :: i
    do concurrent (i = 1:size(y))
      y(i) = a * x(i) + y(i)
    end do
  end subroutine axpy

  subroutine mixed(big, small, out)                       ! big: borrowed, small and fixed: copied
    real, intent(in) :: big(:), small(:)
    real, intent(out) :: out(:)
    integer :: i
    do concurrent (i = 1:size(out))
      out(i) = big(i) + small(mod(i - 1, size(small)) + 1) * fixed(mod(i - 1, 1000) + 1)
    end do
  end subroutine mixed

  logical function same(x, y)              ! the same, or almost with -fast (multiplication and addition in one step)
    real, intent(in) :: x(:), y(:)
    same = size(x) == size(y)
    if (same) same = all(abs(x - y) <= 1e-5 * (1 + abs(y)))
  end function same

  subroutine check(ok, what)
    logical, intent(in) :: ok
    character(len=*), intent(in) :: what
    checks = checks + 1
    if (.not. ok) then
      failed = failed + 1
      write(*, '(2a)') 'wrong: ', what
    end if
  end subroutine check
end module borrow

program x117_borrow
  use borrow
  implicit none
  real, allocatable :: a(:), b(:), c(:), small(:), want(:)
  integer :: i, round
  do i = 1, 1000
    fixed(i) = real(mod(i, 13)) * 0.5
  end do
  ! --- two parts of the same allocation
  allocate(a(2 * N))
  do i = 1, 2 * N
    a(i) = real(mod(i, 1000)) * 0.25
  end do
  want = a
  want(N + 1:) = 1.5 * want(1:N) + want(N + 1:)
  call axpy(1.5, a(1:N), a(N + 1:))
  call check(same(a, want), 'two parts of one allocation')
  ! the other way round, every second element
  want = a
  want(1:2 * N:2) = -0.5 * want(2:2 * N:2) + want(1:2 * N:2)
  call axpy(-0.5, a(2:2 * N:2), a(1:2 * N:2))
  call check(same(a, want), 'every second element of one allocation')
  ! --- borrowed and copied together
  allocate(small(1000), b(N), c(N))
  do i = 1, 1000
    small(i) = real(i) / 8
  end do
  do i = 1, N
    b(i) = real(mod(i * 7, 101))
  end do
  call mixed(b, small, c)
  want = [(b(i) + small(mod(i - 1, 1000) + 1) * fixed(mod(i - 1, 1000) + 1), i = 1, N)]
  call check(same(c, want), 'borrowed and copied arrays')
  ! --- new memory: deallocate and allocate again, several times with other sizes
  do round = 1, 4
    deallocate(b)
    allocate(b(N + 4096 * round))
    do i = 1, size(b)
      b(i) = real(mod(i + round, 17))
    end do
    want = b
    want(1:N) = 2.0 * a(1:N) + want(1:N)
    call axpy(2.0, a(1:N), b(1:N))
    call check(same(b, want), 'allocated again')
  end do
  ! --- move_alloc: the same memory under another name
  call move_alloc(b, c)
  want = c
  want(1:N) = 3.0 * a(N + 1:2 * N) + want(1:N)
  call axpy(3.0, a(N + 1:2 * N), c(1:N))
  call check(same(c, want), 'after move_alloc')
  call check(.not. allocated(b), 'move_alloc: the old one is gone')
  ! --- allocation on assignment: c becomes longer, a gets new memory
  c = [c, c(1:N)]
  a = c(1:size(c) / 2) * 0.5
  want = c
  want(1:size(a)) = 4.0 * a + want(1:size(a))
  call axpy(4.0, a, c(1:size(a)))
  call check(same(c, want), 'after allocation on assignment')
  ! --- freed and allocated in turn, the old memory may come back
  do round = 1, 3
    deallocate(a)
    allocate(a(N))
    a = real(round)
    want = c
    want(1:N) = a * 0.25 + want(1:N)
    call axpy(0.25, a, c(1:N))
    call check(same(c, want), 'freed and allocated in turn')
  end do
  write(*, '(a,i0,a,i0)') 'checks: ', checks, '  failed: ', failed
end program x117_borrow
