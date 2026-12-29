! For programs that the shell of the M5Stack CoreP4X (samples/shell.f90) loads from the card and runs as a task:
!
!   enfor -app -o stars.app samples/app.f90 stars.f90        copy stars.app to the card, then type stars in the shell
!
! write(*,*) goes to the console, open, read and write use the files of the card (close or the end of the program saves them),
! get_command_argument gives what was typed behind the name. A program without a window does not need this module.
!
!   integer, pointer :: canvas(:,:)
!   call open_window(canvas)                   ! 240 x 240, colours RRGGBB; not associated: there is no free window
!   canvas(10:20, 10:20) = int(z'FF8000')
!   call show_window()                         ! what is in canvas now
!   call sleep_ms(30)                          ! the others work meanwhile
!   call fingers(points, n)                    ! where are they in the window? points(1:2, 1:n)
!
! How it works: the program writes a number and some words to a place that belongs to its task and causes an interrupt; the
! system answers there. See `request` in rt/bare32.c and samples/apps.f90.
module app
  use iso_c_binding, only: c_ptr, c_f_pointer, c_loc, c_null_ptr
  implicit none
  private
  public :: open_window, show_window, sleep_ms, fingers
  integer, parameter :: ROOM = 2097152, INTERRUPT = int(z'500E5010')
  integer, parameter :: APP_SLEEP = 1, APP_WINDOW = 6, APP_SHOW = 7, APP_FINGERS = 8

contains

  function pointer_to(at) result(r)
    integer, intent(in) :: at
    integer, pointer :: r(:), word
    type(c_ptr), target :: p
    p = c_null_ptr
    call c_f_pointer(c_loc(p), word)
    word = at
    call c_f_pointer(p, r, [16])
  end function pointer_to

  integer function state(x)
    integer, intent(in) :: x
    state = x
  end function state

  subroutine request(number, a, words)
    integer, intent(in) :: number, a
    integer, intent(out), optional :: words(:) ! the answer
    integer, pointer :: start(:), w(:), interrupt_now(:), word
    type(c_ptr), target :: p
    p = c_loc(p)                               ! an address in the memory of this program; it starts at a multiple of 2 MB
    call c_f_pointer(c_loc(p), word)
    start => pointer_to(iand(word, -ROOM))
    interrupt_now => pointer_to(INTERRUPT)
    w => pointer_to(start(3))
    w(2) = a
    w(1) = number
    interrupt_now(1) = 1
    do while (state(w(1)) /= 0)
    end do
    if (present(words)) words = w(2:size(words)+1)
  end subroutine request

  subroutine open_window(canvas)
    integer, pointer, intent(out) :: canvas(:,:)
    integer :: r(1)
    type(c_ptr), target :: p
    integer, pointer :: word
    nullify(canvas)
    call request(APP_WINDOW, 0, r)
    if (r(1) == 0) return
    p = c_null_ptr
    call c_f_pointer(c_loc(p), word)
    word = r(1)
    call c_f_pointer(p, canvas, [240, 240])
  end subroutine open_window

  subroutine show_window()
    call request(APP_SHOW, 0)
  end subroutine show_window

  subroutine sleep_ms(ms)
    integer, intent(in) :: ms
    call request(APP_SLEEP, ms)
  end subroutine sleep_ms

  subroutine fingers(points, n)
    integer, intent(out) :: points(2, 5), n
    integer :: r(11)
    call request(APP_FINGERS, 0, r)
    n = r(1)
    points = reshape(r(2:11), [2, 5])
  end subroutine fingers
end module app
