! f_webgpu.f90 - like the second part of f_gpu.f90, for programs translated with -wasm -gpu. The environment of the program
! (wasm/host.js) does the work with WebGPU; here are only the parameters and the parts of the memory that the arrays
! occupy. They are copied to one buffer of the GPU, those that change also back. The description desc and b: see f_gpu.f90
!@ run_on_webgpu
module enfor_webgpu
  use iso_c_binding, only: c_ptr, c_f_pointer, c_loc, c_int64_t
  implicit none
  private
  public :: run_on_webgpu
  integer, parameter :: wp = c_int64_t, MAXARR = 15, MAXPAR = 400
  integer :: state = 0                                     ! 1: there is a GPU, 2: there is none
  interface
    integer(wp) function os_syscall(number, a, b, c, d, e, f)
      import :: wp
      integer(wp), intent(in) :: number, a, b, c, d, e, f
    end function os_syscall
  end interface
contains
  logical function run_on_webgpu(desc, b) result(done)
    integer, intent(inout), target :: desc(*)
    integer(wp), intent(inout) :: b(*)
    real(8) :: work, one, w(100)
    integer :: i, k, n, base
    logical :: vague
    done = .false.
    vague = .false.
    one = 0
    w = 1
    do i = 1, desc(5)                                      ! the work of one iteration
      base = 10 + 3 * (i - 1)
      n = int(min(max(b(3 + i), -1_wp), 2000000000_wp))
      if (n < 0) then
        n = desc(base + 3)
        if (n > 1) vague = .true.                          ! a loop (1: a function)
      end if
      w(i) = n
      k = desc(base + 1)
      if (k > 0) w(i) = w(i) * w(k)
      one = one + w(i) * desc(base + 2)
    end do
    work = one
    do i = 1, desc(4)
      if (b(i) <= 0 .or. b(i) > 2147000000_wp) return
      work = work * b(i)
    end do
    if (work < 1000.0d0 * desc(9) .or. state == 2) return
    if (state == 0) state = merge(1, 2, os_syscall(1000_wp, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp) == 1)
    if (state == 1 .and. desc(1) == 0) then                ! translate the text in desc
      desc(1) = int(os_syscall(1001_wp, number_of(c_loc(desc(desc(3)))), 4_wp * desc(2), 0_wp, 0_wp, 0_wp, 0_wp))
      if (desc(1) == 0) desc(1) = -1
    end if
    if (state == 1 .and. desc(1) > 0) call go(desc, b, work, merge(2, merge(1, 0, one > 200), vague), done)
    if (.not. done .and. desc(9) == 0) write (0, '(a)') 'note: the CPU executes a do concurrent construct'
  end function run_on_webgpu

  integer(wp) function number_of(p)
    type(c_ptr), intent(in) :: p
    number_of = transfer(p, 0_wp)
  end function number_of

  type(c_ptr) function pointer_of(a)
    integer(wp), intent(in) :: a
    type(c_ptr) :: p(1)
    p = transfer([a], p)
    pointer_of = p(1)
  end function pointer_of

  subroutine go(desc, b, work, care, done)
    integer, intent(in) :: desc(*)
    integer(wp), intent(inout) :: b(*)
    real(8), intent(in) :: work
    integer, intent(in) :: care
    logical, intent(out) :: done
    integer(wp) :: lo(MAXARR), hi(MAXARR), at(MAXARR), origin(MAXARR), first, last, total, v
    integer(wp), pointer :: d(:)
    integer, target :: p(MAXPAR), how(2, 50)
    integer(wp), target :: request(12 + 4 * MAXARR), values(50)
    integer :: group(MAXARR), n, i, k, j, a, rank, scalars, arrays, red, m
    logical :: changed(MAXARR), again, close
    done = .false.
    n = desc(7)
    scalars = 10 + 3 * desc(5)
    arrays = scalars + desc(6)
    red = desc(10)
    p = 0
    ! --- which part of the memory does every array occupy?
    do i = 1, n
      a = arrays + 4 * (i - 1)
      rank = desc(a + 2)
      changed(i) = btest(desc(a + 3), 0)
      call c_f_pointer(pointer_of(b(3 + desc(5) + desc(6) + i)), d, [2 + 3 * rank])
      if (d(1) == 0 .or. iand(d(1), 3_wp) /= 0) return
      lo(i) = d(1)
      hi(i) = d(1)
      origin(i) = d(2)
      do k = 1, rank
        if (d(3 * k + 1) <= 0 .or. iand(d(3 * k + 2), 3_wp) /= 0) return
        v = (d(3 * k + 1) - 1) * d(3 * k + 2)
        lo(i) = lo(i) + min(v, 0_wp)
        hi(i) = hi(i) + max(v, 0_wp)
        p(desc(a + 1) + k + 1) = int(d(3 * k + 2) / 4)
      end do
      hi(i) = hi(i) + desc(a + 4)
    end do
    ! --- arrays that overlap are copied together
    total = 0
    group = 0
    m = 0
    do i = 1, n
      if (group(i) /= 0) cycle
      group(i) = i
      first = lo(i)
      last = hi(i)
      again = .true.
      do while (again)
        again = .false.
        do j = i + 1, n
          if (group(j) /= 0 .or. lo(j) >= last .or. hi(j) <= first) cycle
          group(j) = i
          first = min(first, lo(j))
          last = max(last, hi(j))
          changed(i) = changed(i) .or. changed(j)
          again = .true.
        end do
      end do
      lo(i) = first
      at(i) = total
      request(12+4*m+1:12+4*m+4) = [first, total, last - first, merge(1_wp, 0_wp, changed(i))]
      m = m + 1
      total = total + (last - first + 255) / 256 * 256
    end do
    if (total > 2147483000_wp) return
    ! --- parameters
    close = .true.
    do i = 1, 3
      p(i) = 1
      if (i <= desc(4)) p(i) = int(b(i))
    end do
    do i = 1, desc(6)
      v = iand(b(3 + desc(5) + i), 4294967295_wp)
      if (v > 2147483647_wp) v = v - 4294967296_wp
      p(desc(scalars + i) + 1) = int(v)
    end do
    do i = 1, n
      k = group(i)
      v = (origin(i) - lo(k) + at(k)) / 4                  ! element 0 of every dimension, in words
      if (abs(v) > 2147483000_wp) return
      a = arrays + 4 * (i - 1)
      p(desc(a + 1) + 1) = int(v)
      if (p(desc(a + 1) + 2) /= desc(a + 4) / 4) close = .false.
    end do
    a = 3 + desc(5) + desc(6) + n
    do i = 1, red
      how(:, i) = desc(arrays+4*n+2*i-1:arrays+4*n+2*i)
      values(i) = b(a + i)
    end do
    request(1:12) = [int(desc(1), kind=wp), number_of(c_loc(p)), int(desc(8), kind=wp), int(m, kind=wp), total, &
      merge(1_wp, 0_wp, close), int(desc(4), kind=wp), int(red, kind=wp), number_of(c_loc(how)), number_of(c_loc(values)), &
      int(min(work, 1.0d17), kind=wp), int(care, kind=wp)]
    done = os_syscall(1002_wp, number_of(c_loc(request)), 0_wp, 0_wp, 0_wp, 0_wp, 0_wp) == 1
    if (.not. done) return
    do i = 1, red
      b(a + i) = values(i)
    end do
  end subroutine go
end module enfor_webgpu
