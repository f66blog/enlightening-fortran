! x116_long.f90 - a do concurrent construct that needs long on the GPU: it must be divided into parts of about 0.1 s,
! because systems stop programs that occupy the GPU for seconds. Every iteration has a loop of another length, so the
! compiler cannot know the work. The results are compared with ordinary loops on the CPU (integers: the same bits).
!   enfor -gpu-always x116_long.f90; ENFOR_GPU_REPORT=1 ./x116_long [n] [length]      (defaults 20000 and 200)
program x116_long
  implicit none
  integer :: n, length, i, wrong
  integer, allocatable :: r(:), want(:)
  character(len=20) :: arg
  integer(8) :: t0, t1, t2, rate
  n = 20000
  length = 200
  if (command_argument_count() >= 1) then
    call get_command_argument(1, arg)
    read(arg, *) n
  end if
  if (command_argument_count() >= 2) then
    call get_command_argument(2, arg)
    read(arg, *) length
  end if
  allocate(r(n), want(n))
  call system_clock(t0, rate)
  do concurrent (i = 1:n)
    r(i) = mix(i, length + mod(i * 7, 3 * length))
  end do
  call system_clock(t1)
  do i = 1, n
    want(i) = mix(i, length + mod(i * 7, 3 * length))
  end do
  call system_clock(t2)
  wrong = count(r /= want)
  write(*, '(a,i0,a,i0,a)') 'long loops: ', n - wrong, ' of ', n, ' the same'
  write(0, '(a,f9.3,a,f9.3,a)') 'time: do concurrent ', real(t1 - t0, kind=8) / real(rate, kind=8), ' s, CPU ', &
    real(t2 - t1, kind=8) / real(rate, kind=8), ' s'
contains
  pure integer function mix(i, m) result(h)
    integer, intent(in) :: i, m
    integer :: k
    h = i
    do k = 1, m
      h = ieor(h * 69069 + 12345, ishft(h, -7))
    end do
  end function mix
end program x116_long
