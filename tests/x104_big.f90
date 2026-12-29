! x104: arrays with a few elements and very large bounds
program x104_big
  implicit none
  integer, parameter :: i8 = selected_int_kind(18)
  integer, pointer :: a0(:,:)
  real(8), allocatable, target :: a1(:,:,:)
  real(8), allocatable, target :: a2(:,:,:)
  real(8), allocatable, target :: a3(:)
  integer(i8) :: a0_b = 1_i8
  integer(i8) :: a1_b = 2147483640_i8
  integer(i8) :: a2_b = (-5000000000_i8)
  integer(i8) :: a3_b = 1_i8
  real(8), pointer :: pr(:)
  integer, pointer :: pi(:)
  integer(i8), pointer :: pj(:)
  real(4), pointer :: ps(:)
  integer(i8) :: i, j, k
  allocate(a0(1_i8:9_i8, 0_i8:4_i8))
  allocate(a1(2147483640_i8:2147483647_i8, 1_i8:8_i8, 0_i8:4_i8))
  allocate(a2((-5000000000_i8):(-4999999995_i8), 1_i8:9_i8, 0_i8:4_i8))
  allocate(a3(1_i8:29_i8))
  forall (i = 1_i8:9_i8, j = 0_i8:4_i8) a0(i, j) = int(1 * (i - 1_i8) + 3 * (j - 0_i8) + 5)
  do k = 4_i8, 0_i8, -1
  do j = lbound(a1, dim=2, kind=i8), ubound(a1, dim=2, kind=i8)
  do i = 2147483647_i8, 2147483640_i8, -1
    a1(i, j, k) = real(1 * (i - 2147483640_i8) + 3 * (j - 1_i8) + 9 * (k - 0_i8) + 3, kind=8)
  end do
  end do
  end do
  do concurrent (i = (-5000000000_i8):(-4999999995_i8), j = 1_i8:9_i8, k = 0_i8:4_i8)
    a2(i, j, k) = real(1 * (i - (-5000000000_i8)) + 3 * (j - 1_i8) + 9 * (k - 0_i8) + 4, kind=8)
  end do
  do i = lbound(a3, dim=1, kind=i8), ubound(a3, dim=1, kind=i8)
    a3(i) = real(1 * (i - 1_i8) + 2, kind=8)
  end do
  call sub1r(a3, size(a3, dim=1, kind=i8), 99999999999_i8)
  write(*,*) 'a3', size(a3, kind=i8), sum(a3)
  do i = 29_i8, 1_i8, -1
    a3(i) = a3(i) * 1 + real(mod(i, 7_i8), kind=8)
  end do
  write(*,*) 'a3', size(a3), sum(a3)
  write(*,*) 's', size(a1(2147483645_i8, 6_i8, 4_i8:4_i8:-2)), a1(2147483645_i8, 6_i8, 4_i8:4_i8:-2)
  write(*,*) 'a1', size(a1, kind=i8), sum(a1)
  call sub1r(a3, size(a3, dim=1, kind=i8), 3000000000_i8)
  write(*,*) 'a3', shape(a3), sum(a3)
  call sub2i(a0, size(a0, dim=1, kind=i8), size(a0, dim=2, kind=i8), 3000000000_i8)
  write(*,*) 'a0', size(a0, kind=i8), sum(a0)
  pr => a3
  write(*,*) 'p', lbound(pr, kind=i8), sum(pr)
  pr((-2147483655_i8):) => a3(3_i8:)
  write(*,*) 'p', lbound(pr, kind=i8), ubound(pr, dim=1, kind=i8), sum(pr), pr(ubound(pr, dim=1, kind=i8))
  write(*,*) 'a3', lbound(a3, kind=i8), sum(a3)
  write(*,*) 'm', maxloc(a3), count(a3 > 3), maxval(a3)
  write(*,*) 'a3', shape(a3), sum(a3)
  write(*,*) 's', size(a0(7_i8, a0_b + 2_i8:a0_b + 1_i8:-1)), a0(7_i8, a0_b + 2_i8:a0_b + 1_i8:-1)
  write(*,*) 'a0', shape(a0), sum(a0)
contains
  subroutine sub1r(x, n1, b)
    integer(i8), intent(in) :: n1, b
    real(8), intent(inout) :: x(b:b + n1 - 1)
    integer(i8) :: i
    do i = b, b + n1 - 1
      x(i) = x(i) + real(i - b, kind=8)
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1), sum(x(b + 1:))
  end subroutine sub1r
  subroutine sub1i(x, n1, b)
    integer(i8), intent(in) :: n1, b
    integer, intent(inout) :: x(b:b + n1 - 1)
    integer(i8) :: i
    do i = b, b + n1 - 1
      x(i) = x(i) + int(i - b)
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1), sum(x(b + 1:))
  end subroutine sub1i
  subroutine sub1j(x, n1, b)
    integer(i8), intent(in) :: n1, b
    integer(i8), intent(inout) :: x(b:b + n1 - 1)
    integer(i8) :: i
    do i = b, b + n1 - 1
      x(i) = x(i) + i - b
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1), sum(x(b + 1:))
  end subroutine sub1j
  subroutine sub1s(x, n1, b)
    integer(i8), intent(in) :: n1, b
    real(4), intent(inout) :: x(b:b + n1 - 1)
    integer(i8) :: i
    do i = b, b + n1 - 1
      x(i) = x(i) + real(i - b)
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1), sum(x(b + 1:))
  end subroutine sub1s
  subroutine sub2r(x, n1, n2, b)
    integer(i8), intent(in) :: n1, n2, b
    real(8), intent(inout) :: x(b:b + n1 - 1, n2)
    integer(i8) :: i, j
    do j = 1, n2
    do i = b, b + n1 - 1
      x(i, j) = x(i, j) + real(i - b, kind=8)
    end do
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1, n2), sum(x(:, n2))
  end subroutine sub2r
  subroutine sub2i(x, n1, n2, b)
    integer(i8), intent(in) :: n1, n2, b
    integer, intent(inout) :: x(b:b + n1 - 1, n2)
    integer(i8) :: i, j
    do j = 1, n2
    do i = b, b + n1 - 1
      x(i, j) = x(i, j) + int(i - b)
    end do
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1, n2), sum(x(:, n2))
  end subroutine sub2i
  subroutine sub2j(x, n1, n2, b)
    integer(i8), intent(in) :: n1, n2, b
    integer(i8), intent(inout) :: x(b:b + n1 - 1, n2)
    integer(i8) :: i, j
    do j = 1, n2
    do i = b, b + n1 - 1
      x(i, j) = x(i, j) + i - b
    end do
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1, n2), sum(x(:, n2))
  end subroutine sub2j
  subroutine sub2s(x, n1, n2, b)
    integer(i8), intent(in) :: n1, n2, b
    real(4), intent(inout) :: x(b:b + n1 - 1, n2)
    integer(i8) :: i, j
    do j = 1, n2
    do i = b, b + n1 - 1
      x(i, j) = x(i, j) + real(i - b)
    end do
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1, n2), sum(x(:, n2))
  end subroutine sub2s
  subroutine sub3r(x, n1, n2, n3, b)
    integer(i8), intent(in) :: n1, n2, n3, b
    real(8), intent(inout) :: x(b:b + n1 - 1, n2, n3)
    integer(i8) :: i, j, k
    do k = 1, n3
    do j = 1, n2
    do i = b, b + n1 - 1
      x(i, j, k) = x(i, j, k) + real(i - b, kind=8)
    end do
    end do
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1, n2, n3), sum(x(:, n2, n3))
  end subroutine sub3r
  subroutine sub3i(x, n1, n2, n3, b)
    integer(i8), intent(in) :: n1, n2, n3, b
    integer, intent(inout) :: x(b:b + n1 - 1, n2, n3)
    integer(i8) :: i, j, k
    do k = 1, n3
    do j = 1, n2
    do i = b, b + n1 - 1
      x(i, j, k) = x(i, j, k) + int(i - b)
    end do
    end do
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1, n2, n3), sum(x(:, n2, n3))
  end subroutine sub3i
  subroutine sub3j(x, n1, n2, n3, b)
    integer(i8), intent(in) :: n1, n2, n3, b
    integer(i8), intent(inout) :: x(b:b + n1 - 1, n2, n3)
    integer(i8) :: i, j, k
    do k = 1, n3
    do j = 1, n2
    do i = b, b + n1 - 1
      x(i, j, k) = x(i, j, k) + i - b
    end do
    end do
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1, n2, n3), sum(x(:, n2, n3))
  end subroutine sub3j
  subroutine sub3s(x, n1, n2, n3, b)
    integer(i8), intent(in) :: n1, n2, n3, b
    real(4), intent(inout) :: x(b:b + n1 - 1, n2, n3)
    integer(i8) :: i, j, k
    do k = 1, n3
    do j = 1, n2
    do i = b, b + n1 - 1
      x(i, j, k) = x(i, j, k) + real(i - b)
    end do
    end do
    end do
    write(*,*) 'x', lbound(x, kind=i8), x(b + n1 - 1, n2, n3), sum(x(:, n2, n3))
  end subroutine sub3s
end program x104_big
