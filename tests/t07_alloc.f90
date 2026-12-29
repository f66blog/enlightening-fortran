! allocatable, assumed-shape and automatic arrays
module work
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  real(dp), allocatable :: shared(:,:)
  integer, allocatable, protected :: log(:)
  integer :: nlog = 0
contains
  subroutine note(k)
    integer, intent(in) :: k
    integer, allocatable :: t(:)
    integer :: i
    if (.not. allocated(log)) allocate(log(2))
    if (nlog == size(log)) then
      allocate(t(2 * nlog))
      do i = 1, nlog
        t(i) = log(i)
      end do
      call move_alloc(t, log)
    end if
    nlog = nlog + 1
    log(nlog) = k
  end subroutine note
  pure real(dp) function total(a)
    real(dp), intent(in) :: a(:)
    integer :: i
    total = 0
    do i = 1, size(a)
      total = total + a(i)
    end do
  end function total
  subroutine mul(a, b, c)
    real(dp), intent(in) :: a(:,:), b(:,:)
    real(dp), intent(out) :: c(:,:)
    integer :: i, j, k
    real(dp) :: col(size(a, dim=1))
    do j = 1, size(b, dim=2)
      col = 0
      do k = 1, size(a, dim=2)
        do i = 1, size(a, dim=1)
          col(i) = col(i) + a(i, k) * b(k, j)
        end do
      end do
      do i = 1, size(col)
        c(i, j) = col(i)
      end do
    end do
  end subroutine mul
  subroutine bounds(x, y, k)
    integer, intent(in) :: k
    integer, intent(inout) :: x(0:), y(k:, -1:)
    print *, lbound(x, dim=1), ubound(x, dim=1), lbound(y, dim=1), ubound(y, dim=1), lbound(y, dim=2), ubound(y, dim=2), size(y)
    x(0) = -5
    y(k + 1, 0) = 77
    if (size(x) > 3) x(ubound(x, dim=1)) = 99
  end subroutine bounds
  subroutine make(a, n)
    integer, intent(in) :: n
    integer, allocatable, intent(out) :: a(:)
    integer :: i
    print *, allocated(a)
    allocate(a(-n:n))
    do i = -n, n
      a(i) = i * i
    end do
  end subroutine make
  recursive integer function sumtree(n) result(s)
    integer, intent(in) :: n
    integer :: w(n:2*n), i
    integer, allocatable :: h(:)
    do i = n, 2 * n
      w(i) = i
    end do
    s = 0
    if (n > 0) then
      allocate(h(n))
      h = n
      s = sumtree(n - 1) + h(n)
    end if
    do i = n, 2 * n
      s = s + w(i)
    end do
  end function sumtree
  subroutine names(list, n)
    character(len=*), intent(in) :: list(:)
    integer, intent(in) :: n
    integer :: i
    do i = 1, size(list)
      print *, '[', list(i), ']', len(list), list(i) == 'beta'
    end do
    print *, list
  end subroutine names
  subroutine forward(a, r)
    real(dp), intent(in) :: a(:)
    real(dp), intent(out) :: r
    r = total(a) + old_style(a, size(a))
  end subroutine forward
  real(dp) function old_style(a, n)
    integer, intent(in) :: n
    real(dp), intent(in) :: a(n)
    old_style = a(1) - a(n)
  end function old_style
  integer function nested(n) result(r)
    integer, intent(in) :: n
    integer, allocatable :: q(:)
    integer :: aut(n, 2)
    aut = 3
    allocate(q(0))
    call grow(n)
    r = size(q) + aut(n, 2) + aut(1, 1)
  contains
    subroutine grow(m)
      integer, intent(in) :: m
      deallocate(q)
      allocate(q(m + 1))
      q = 4
      aut(m, 2) = q(m + 1) * 100 + ubound(aut, dim=1)
      q(1) = lbound(q, dim=1)
    end subroutine grow
  end function nested
end module work

program t07
  use work
  implicit none
  real(dp), allocatable :: a(:,:), b(:,:), c(:,:), v(:)
  real, allocatable :: r4(:,:,:)
  integer, allocatable :: x(:), y(:,:), z(:)
  integer :: e(3,2), i, j, k, ierr, n
  logical, allocatable :: flags(:)
  character(len=5), allocatable :: s(:)
  real(dp) :: fixed(4), res
  print *, allocated(a), allocated(x)
  allocate(a(2,3), b(3,2), c(2,2))
  do j = 1, 3
    do i = 1, 2
      a(i,j) = i + 10 * j
      b(j,i) = i - j
    end do
  end do
  call mul(a, b, c)
  print *, c, size(a), size(a, dim=2), allocated(a)
  allocate(v(5), source=0.5_dp)
  v(3) = 7
  fixed = 1.25_dp
  print *, total(v), total(fixed), v
  call forward(v, res)
  print *, res, old_style(v, 3), old_style(v(3), 2)
  allocate(x(4), y(2,3), stat=ierr)
  x = 1
  y = 2
  e = 3
  print *, ierr
  call bounds(x, y, 5)
  call bounds(x, e, -2)
  print *, x
  print *, y
  print *, e
  allocate(x(3), stat=ierr)
  print *, ierr /= 0, size(x)
  call make(z, 3)
  print *, z, lbound(z, dim=1), ubound(z, dim=1)
  call make(z, 1)
  print *, z, size(z)
  x = z
  print *, x, lbound(x, dim=1), size(x)
  deallocate(z)
  print *, allocated(z)
  z = x
  z(0) = 42
  x = z
  print *, x, z(-1)
  deallocate(x, z, stat=ierr)
  print *, ierr
  deallocate(x, stat=ierr)
  print *, ierr /= 0
  do i = 1, 9
    call note(i * i)
  end do
  print *, size(log), (log(i), i = 1, nlog)
  print *, sumtree(12), nested(4), nested(1)
  allocate(r4(0:2, -1:1, 2:3))
  do k = 2, 3
    do j = -1, 1
      do i = 0, 2
        r4(i, j, k) = i + 0.1 * j + 100 * k
      end do
    end do
  end do
  print *, r4(1, 0, 3), r4(2, -1, 2), r4(0, 1, 3) - r4(0, 0, 2)
  print *, r4
  allocate(s(3))
  s(1) = 'alpha'
  s(2) = 'beta'
  s(3) = 'gamma ray'
  call names(s, 3)
  allocate(flags(2:4), source=.true.)
  flags(3) = .false.
  print *, flags, lbound(flags, dim=1)
  allocate(x(5:4))
  print *, size(x), lbound(x, dim=1), ubound(x, dim=1), x
  allocate(shared, source=a)
  shared(2, 2) = shared(2, 2) * 2
  print *, shared
  deallocate(shared)
  allocate(shared, mold=b)
  print *, size(shared, dim=1), size(shared, dim=2)
  ! many blocks of different size, freed in mixed order
  n = 0
  do i = 1, 200
    if (allocated(v)) deallocate(v)
    allocate(v(i * 37))
    v(i * 37) = i
    if (mod(i, 3) == 0) then
      if (allocated(b)) deallocate(b)
      allocate(b(i, i))
      b = i
      if (b(i, i) == v(i * 37)) n = n + 1
    end if
  end do
  print *, n, size(v), size(b)
  allocate(a(20000, 20000), stat=ierr)
  print *, ierr /= 0, size(a)
end program t07
