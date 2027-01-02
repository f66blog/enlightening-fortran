! co_pi.f90 - coarrays: pi as an integral; every image adds its share, and co_sum puts them together.
!   enfor co_pi.f90
!   set ENFOR_IMAGES=8
!   co_pi
! The last digits depend on the number of images (and can depend on ENFOR_SEED), because the order of the additions does.
program co_pi
  implicit none
  integer, parameter :: STEPS = 1000000
  real(8) :: h, x, pi
  integer :: i
  h = 1d0 / STEPS
  pi = 0
  do i = this_image(), STEPS, num_images()           ! in turns, like dealing cards
    x = h * (i - 0.5d0)
    pi = pi + h * 4 / (1 + x**2)
  end do
  call co_sum(pi, result_image=1)
  if (this_image() == 1) print '(i0,a,f18.15)', num_images(), ' images: ', pi
end program co_pi
