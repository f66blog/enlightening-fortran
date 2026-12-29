! window.f90 - a window with the Mandelbrot set: functions of Windows by bind(c), and a procedure that Windows calls
!   enfor -avx2 window.f90 user32.dll gdi32.dll
! left button: zoom in at this place, right button: zoom out, Esc: the end
module windows
  use, intrinsic :: iso_c_binding
  implicit none
  type, bind(c) :: point_t
    integer(c_long) :: x, y
  end type point_t
  type, bind(c) :: rect_t
    integer(c_long) :: left, top, right, bottom
  end type rect_t
  type, bind(c) :: msg_t
    type(c_ptr) :: hwnd
    integer(c_int) :: message
    integer(c_intptr_t) :: wparam, lparam
    integer(c_long) :: time
    type(point_t) :: pt
  end type msg_t
  type, bind(c) :: wndclass_t
    integer(c_int) :: style = 0
    type(c_funptr) :: wndproc = c_null_funptr
    integer(c_int) :: clsextra = 0, wndextra = 0
    type(c_ptr) :: instance = c_null_ptr, icon = c_null_ptr, cursor = c_null_ptr, background = c_null_ptr, &
      menuname = c_null_ptr, classname = c_null_ptr
  end type wndclass_t
  type, bind(c) :: paint_t
    type(c_ptr) :: hdc
    integer(c_int) :: erase
    type(rect_t) :: paint
    integer(c_int) :: restore, update
    character(kind=c_char) :: reserved(32)
  end type paint_t
  type, bind(c) :: bitmap_t                                ! BITMAPINFOHEADER
    integer(c_int) :: size = 40, width = 0, height = 0
    integer(c_int) :: planes_bits = 1 + 32 * 65536         ! two numbers of 16 bits: 1 plane, 32 bits
    integer(c_int) :: compression = 0, imagesize = 0, xppm = 0, yppm = 0, used = 0, important = 0
  end type bitmap_t
  integer(c_int), parameter :: WM_DESTROY = 2, WM_SIZE = 5, WM_PAINT = 15, WM_KEYDOWN = 256, WM_LBUTTONDOWN = 513, &
    WM_RBUTTONDOWN = 516
  integer(c_int), parameter :: WS_OVERLAPPEDWINDOW = 13565952, CW_USEDEFAULT = -huge(1_c_int) - 1, SW_SHOW = 5
  interface
    function GetModuleHandle(name) bind(c, name='GetModuleHandleA') result(h)
      import :: c_ptr
      type(c_ptr), value :: name
      type(c_ptr) :: h
    end function GetModuleHandle
    function LoadCursor(instance, name) bind(c, name='LoadCursorA') result(h)
      import :: c_ptr, c_intptr_t
      type(c_ptr), value :: instance
      integer(c_intptr_t), value :: name
      type(c_ptr) :: h
    end function LoadCursor
    function RegisterClass(class) bind(c, name='RegisterClassA') result(r)
      import :: wndclass_t, c_int
      type(wndclass_t), intent(in) :: class
      integer(c_int) :: r
    end function RegisterClass
    function CreateWindowEx(exstyle, class, title, style, x, y, w, h, parent, menu, instance, param) &
        bind(c, name='CreateWindowExA') result(hwnd)
      import :: c_int, c_char, c_ptr
      integer(c_int), value :: exstyle, style, x, y, w, h
      character(kind=c_char), intent(in) :: class(*), title(*)
      type(c_ptr), value :: parent, menu, instance, param
      type(c_ptr) :: hwnd
    end function CreateWindowEx
    function ShowWindow(hwnd, how) bind(c, name='ShowWindow') result(r)
      import :: c_int, c_ptr
      type(c_ptr), value :: hwnd
      integer(c_int), value :: how
      integer(c_int) :: r
    end function ShowWindow
    function DestroyWindow(hwnd) bind(c, name='DestroyWindow') result(r)
      import :: c_int, c_ptr
      type(c_ptr), value :: hwnd
      integer(c_int) :: r
    end function DestroyWindow
    function GetMessage(msg, hwnd, first, last) bind(c, name='GetMessageA') result(r)
      import :: msg_t, c_int, c_ptr
      type(msg_t), intent(out) :: msg
      type(c_ptr), value :: hwnd
      integer(c_int), value :: first, last
      integer(c_int) :: r
    end function GetMessage
    function DispatchMessage(msg) bind(c, name='DispatchMessageA') result(r)
      import :: msg_t, c_intptr_t
      type(msg_t), intent(in) :: msg
      integer(c_intptr_t) :: r
    end function DispatchMessage
    function DefWindowProc(hwnd, message, wparam, lparam) bind(c, name='DefWindowProcA') result(r)
      import :: c_ptr, c_int, c_intptr_t
      type(c_ptr), value :: hwnd
      integer(c_int), value :: message
      integer(c_intptr_t), value :: wparam, lparam
      integer(c_intptr_t) :: r
    end function DefWindowProc
    subroutine PostQuitMessage(code) bind(c, name='PostQuitMessage')
      import :: c_int
      integer(c_int), value :: code
    end subroutine PostQuitMessage
    function BeginPaint(hwnd, paint) bind(c, name='BeginPaint') result(hdc)
      import :: c_ptr, paint_t
      type(c_ptr), value :: hwnd
      type(paint_t), intent(out) :: paint
      type(c_ptr) :: hdc
    end function BeginPaint
    function EndPaint(hwnd, paint) bind(c, name='EndPaint') result(r)
      import :: c_ptr, paint_t, c_int
      type(c_ptr), value :: hwnd
      type(paint_t), intent(in) :: paint
      integer(c_int) :: r
    end function EndPaint
    function InvalidateRect(hwnd, rect, erase) bind(c, name='InvalidateRect') result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: hwnd, rect
      integer(c_int), value :: erase
      integer(c_int) :: r
    end function InvalidateRect
    function SetWindowText(hwnd, text) bind(c, name='SetWindowTextA') result(r)
      import :: c_ptr, c_char, c_int
      type(c_ptr), value :: hwnd
      character(kind=c_char), intent(in) :: text(*)
      integer(c_int) :: r
    end function SetWindowText
    function SetDIBitsToDevice(hdc, x, y, w, h, xs, ys, start, lines, bits, info, usage) &
        bind(c, name='SetDIBitsToDevice') result(r)
      import :: c_ptr, c_int, bitmap_t
      type(c_ptr), value :: hdc
      integer(c_int), value :: x, y, w, h, xs, ys, start, lines, usage
      integer(c_int), intent(in) :: bits(*)
      type(bitmap_t), intent(in) :: info
      integer(c_int) :: r
    end function SetDIBitsToDevice
  end interface
end module windows

module picture
  use windows
  implicit none
  private
  public :: window_procedure
  integer, parameter :: dp = kind(1.0d0), MOST = 400
  integer :: width = 0, height = 0
  real(dp) :: xm = -0.65_dp, ym = 0.0_dp, scale = 3.2_dp   ! the centre and the width of the picture
  integer(c_int), allocatable :: pixels(:, :)
contains
  ! Windows calls this procedure for everything that happens
  function window_procedure(hwnd, message, wparam, lparam) bind(c) result(r)
    type(c_ptr), value :: hwnd
    integer(c_int), value :: message
    integer(c_intptr_t), value :: wparam, lparam
    integer(c_intptr_t) :: r
    integer(c_int) :: ok
    integer :: x, y
    r = 0
    x = int(ibits(lparam, 0, 16))
    y = int(ibits(lparam, 16, 16))
    select case (message)
    case (WM_SIZE)
      width = x
      height = y
      call calculate()
      ok = InvalidateRect(hwnd, c_null_ptr, 0)
    case (WM_LBUTTONDOWN, WM_RBUTTONDOWN)
      xm = xm + (x - width / 2) * scale / width
      ym = ym - (y - height / 2) * scale / width
      scale = scale * merge(0.4_dp, 2.5_dp, message == WM_LBUTTONDOWN)
      call calculate()
      call show_title(hwnd)
      ok = InvalidateRect(hwnd, c_null_ptr, 0)
    case (WM_PAINT)
      call paint(hwnd)
    case (WM_KEYDOWN)
      if (wparam == 27) ok = DestroyWindow(hwnd)
    case (WM_DESTROY)
      call PostQuitMessage(0)
    case default
      r = DefWindowProc(hwnd, message, wparam, lparam)
    end select
  end function window_procedure

  subroutine calculate()
    integer :: i, j
    real(dp) :: h
    if (width < 1 .or. height < 1) return
    if (allocated(pixels)) deallocate(pixels)
    allocate(pixels(width, height))
    h = scale / width
    do concurrent (j = 1:height, i = 1:width)              ! the first line is the lowest one
      pixels(i, j) = colour(xm + (i - 0.5_dp - 0.5_dp * width) * h, ym + (j - 0.5_dp - 0.5_dp * height) * h)
    end do
  end subroutine calculate

  pure integer function colour(cx, cy)
    real(dp), intent(in) :: cx, cy
    real(dp) :: x, y, t
    integer :: n
    x = 0
    y = 0
    colour = 0
    do n = 1, MOST
      t = x * x - y * y + cx
      y = 2 * x * y + cy
      x = t
      if (x * x + y * y > 16) then
        t = n - log(log(x * x + y * y)) / log(2.0_dp)
        colour = 65536 * level(t, 0.0_dp) + 256 * level(t, 0.9_dp) + level(t, 1.8_dp)
        return
      end if
    end do
  end function colour

  pure integer function level(t, phase)
    real(dp), intent(in) :: t, phase
    level = int(127.5_dp * (1 - cos(0.18_dp * t + phase)))
  end function level

  subroutine paint(hwnd)
    type(c_ptr), intent(in) :: hwnd
    type(paint_t) :: p
    type(c_ptr) :: hdc
    integer(c_int) :: ok
    hdc = BeginPaint(hwnd, p)
    if (allocated(pixels)) ok = SetDIBitsToDevice(hdc, 0, 0, width, height, 0, 0, 0, height, pixels, &
                                                  bitmap_t(width=width, height=height), 0)
    ok = EndPaint(hwnd, p)
  end subroutine paint

  subroutine show_title(hwnd)
    type(c_ptr), intent(in) :: hwnd
    character(len=80) :: text
    integer(c_int) :: ok
    write(text, '(a,f0.10,a,f0.10,a,es9.2)') 'x = ', xm, '  y = ', ym, '  width = ', scale
    ok = SetWindowText(hwnd, trim(text) // c_null_char)
  end subroutine show_title
end module picture

program window
  use windows
  use picture
  implicit none
  character(kind=c_char), target :: name(8) = ['F', 'o', 'r', 't', 'r', 'a', 'n', c_null_char]
  type(wndclass_t) :: class
  type(msg_t) :: msg
  type(c_ptr) :: hwnd
  integer(c_int) :: ok
  integer(c_intptr_t) :: r
  class%instance = GetModuleHandle(c_null_ptr)
  class%cursor = LoadCursor(c_null_ptr, 32512_c_intptr_t)  ! the arrow
  class%classname = c_loc(name)
  class%wndproc = c_funloc(window_procedure)
  if (RegisterClass(class) == 0) error stop 'RegisterClass failed'
  hwnd = CreateWindowEx(0, name, 'Mandelbrot' // c_null_char, WS_OVERLAPPEDWINDOW, CW_USEDEFAULT, CW_USEDEFAULT, 960, 720, &
                        c_null_ptr, c_null_ptr, class%instance, c_null_ptr)
  if (.not. c_associated(hwnd)) error stop 'CreateWindowEx failed'
  ok = ShowWindow(hwnd, SW_SHOW)
  do while (GetMessage(msg, c_null_ptr, 0, 0) > 0)
    r = DispatchMessage(msg)
  end do
end program window
