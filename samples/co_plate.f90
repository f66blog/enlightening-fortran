! co_plate.f90 - coarrays: the temperature of a square plate whose left edge is kept at 100 degrees and whose other edges at 0.
! The images stand in a rectangle, px of them down and the others across; t[i,j] is the part of the image in row i, column j.
! The result is the same for every number of images for which the plate can be divided (1, 2, 3, 4, 6, 8, 9, 12, 16, 24):
!   enfor -check co_plate.f90
!   co_plate
program co_plate
  implicit none
  integer, parameter :: TOTAL = 24, STEPS = 300
  real, allocatable :: t(:,:)[:,:], new(:,:)
  real :: line(TOTAL)[*]                   ! one row of the plate, for the output
  integer :: px, py, nx, ny, step, i, j
  integer :: here(2), up, down, left, right          ! this image; its neighbours, 0: there is none
  px = int(sqrt(real(num_images())))
  do while (mod(num_images(), px) /= 0)
    px = px - 1
  end do
  py = num_images() / px
  nx = TOTAL / px
  ny = TOTAL / py
  if (nx * px /= TOTAL .or. ny * py /= TOTAL) error stop 'the plate cannot be divided', quiet=.true.
  allocate(t(0:nx+1, 0:ny+1)[px,*], source=0.0)
  allocate(new(nx, ny))
  here = this_image(t)
  i = here(1)
  j = here(2)
  up    = image_index(t, [i-1, j])
  down  = image_index(t, [i+1, j])
  left  = image_index(t, [i, j-1])
  right = image_index(t, [i, j+1])
  if (left == 0) t(:,0) = 100
  do step = 1, STEPS
    sync all
    if (up    > 0) t(0,1:ny)    = t(nx,1:ny)[i-1,j]
    if (down  > 0) t(nx+1,1:ny) = t(1,1:ny)[i+1,j]
    if (left  > 0) t(1:nx,0)    = t(1:nx,ny)[i,j-1]
    if (right > 0) t(1:nx,ny+1) = t(1:nx,1)[i,j+1]
    sync all
    new = 0.25 * (t(0:nx-1,1:ny) + t(2:nx+1,1:ny) + t(1:nx,0:ny-1) + t(1:nx,2:ny+1))
    t(1:nx,1:ny) = new
  end do
  ! the sixth row of the plate goes to image 1
  if ((i - 1) * nx < 6 .and. 6 <= i * nx) line((j-1)*ny+1:j*ny)[1] = t(6-(i-1)*nx,1:ny)
  sync all
  if (this_image() == 1) then
    print '(8f9.4)', line
  end if
  if (this_image() == num_images()) print '(a,i0,a,i0)', 'images: ', px, ' x ', py
end program co_plate
