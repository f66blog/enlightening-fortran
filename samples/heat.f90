program heat
  use heat_mod
  implicit none
  integer :: k, i
  call init(100.0_dp, 0.0_dp)
  do k = 1, 5
    call advance(200, 0.4_dp)
    print *, nstep, (real(u(i)), i = 0, n, 10)
  end do
end program heat
