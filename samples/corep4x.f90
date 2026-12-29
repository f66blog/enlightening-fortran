! The screen of the M5Stack CoreP4X (480 x 480) without any library: all devices are used through their registers.
!
!   use corep4x
!   call screen_start(ok)                      ! power, panel, transfer of the picture; about half a second
!   call screen_show(image)                    ! integer :: image(480,480), colors as in the web: red * 65536 + green * 256 + blue
!   call backlight(60)                         ! percent
!   n = touches(points)                        ! integer :: points(2,5), n: number of fingers, points: their x and y in the image
!
! enfor -esp32p4 -o screen samples/corep4x.f90 samples/screen.f90       python tools/p4run.py screen
!
! The way of the picture: memory -> DMA -> DSI bridge -> DSI host -> 2 lanes -> panel (ST7102). The values of the registers are
! those that the software of Espressif (ESP-IDF, Apache 2.0) would write; pins, voltages, times and the commands of the panel
! are from M5GFX (MIT and FreeBSD license, M5Stack and lovyan03).
module corep4x
  use iso_c_binding, only: c_ptr, c_f_pointer, c_loc, c_intptr_t, c_null_ptr
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: screen_start, screen_show, screen_step, picture_state, touches, backlight, peek, poke, change, delay, power_on, address_of, i2c_read, i2c_write
  public :: STEP_POWER, STEP_PANEL, STEP_PICTURE, WIDTH, HEIGHT

  integer, parameter :: WIDTH = 480, HEIGHT = 480
  integer, parameter :: STEP_POWER = 1, STEP_PANEL = 2, STEP_PICTURE = 3
  integer, parameter :: SDA = 11, SCL = 9                         ! pins
  integer, parameter :: POWER = int(z'6E'), EXPANDER = int(z'4F') ! chips at the I2C: power control, more pins
  integer, parameter :: TOUCH = int(z'58')                        ! ... and the one that feels the fingers (CST3530)
  integer, parameter :: GPIO = int(z'500E0000'), IOMUX = int(z'500E1000'), CLOCK = int(z'500E6000')
  integer, parameter :: PMU = int(z'50115000'), HOST = int(z'500A0000'), BRIDGE = int(z'500A0800')
  integer, parameter :: DMA = int(z'50081000'), CACHE = int(z'3FF10000'), PIXEL_PORT = int(z'50105000')
  integer, parameter :: LOW = int(z'1E1B41'), HIGH = int(z'108840')   ! 64 bits at a time, the port does not move

  integer :: half_wave = 4                                        ! of the I2C, microseconds
  logical :: touch_ready = .false.
  integer, pointer :: frame(:,:) => null()                        ! two pixels with 16 bits in each word

contains

  ! ---- registers

  function pointer_to(at) result(r)            ! without transfer, which asks for memory: not possible in an interrupt
    integer, intent(in) :: at
    integer, pointer :: r, word
    type(c_ptr), target :: p
    p = c_null_ptr
    call c_f_pointer(c_loc(p), word)
    word = at
    call c_f_pointer(p, r)
  end function pointer_to

  integer function peek(at)
    integer, intent(in) :: at
    integer, pointer :: r
    r => pointer_to(at)
    peek = r
  end function peek

  subroutine poke(at, value)
    integer, intent(in) :: at, value
    integer, pointer :: r
    r => pointer_to(at)
    r = value
  end subroutine poke

  subroutine change(at, mask, bits)            ! the bits of mask become 0, then those of bits 1
    integer, intent(in) :: at, mask, bits
    call poke(at, ior(iand(peek(at), not(mask)), bits))
  end subroutine change

  integer function address_of(x)
    integer, intent(in), target :: x(:)
    integer(c_intptr_t) :: a(1)
    a = transfer([c_loc(x(1))], a)
    address_of = int(a(1))
  end function address_of

  subroutine delay(microseconds)
    integer, intent(in) :: microseconds
    integer(int64) :: t0, t, rate
    call system_clock(t0, rate)
    do
      call system_clock(t)
      if ((t - t0) * 1000000 >= microseconds * rate) exit
    end do
  end subroutine delay

  logical function wait_for(at, mask, bits)    ! not longer than 0.1 s
    integer, intent(in) :: at, mask, bits
    integer :: k
    do k = 1, 10000
      wait_for = iand(peek(at), mask) == bits
      if (wait_for) return
      call delay(10)
    end do
  end function wait_for

  ! ---- I2C by hand: a line is low if the pin drives it, otherwise a resistor makes it high

  subroutine line(pin, high)
    integer, intent(in) :: pin
    logical, intent(in) :: high
    if (high) then
      call poke(GPIO + int(z'28'), ibset(0, pin))
    else
      call poke(GPIO + int(z'24'), ibset(0, pin))
    end if
    call delay(half_wave)
  end subroutine line

  subroutine i2c_prepare()
    integer :: pins(2), k
    pins = [SDA, SCL]
    do k = 1, 2
      call poke(GPIO + int(z'28'), ibset(0, pins(k)))
      call poke(GPIO + int(z'0C'), ibset(0, pins(k)))
      call poke(GPIO + int(z'558') + 4 * pins(k), 256 + 1024)     ! the output is that of the GPIO registers
      call poke(IOMUX + 4 + 4 * pins(k), int(z'1B00'))            ! GPIO, input on, resistor on
    end do
    do k = 1, 9                                ! somebody may still be in the middle of a byte
      call line(SCL, .false.)
      call line(SCL, .true.)
    end do
    call stop_i2c()
  end subroutine i2c_prepare

  subroutine start_i2c()
    call line(SDA, .true.)
    call line(SCL, .true.)
    call line(SDA, .false.)
    call line(SCL, .false.)
  end subroutine start_i2c

  subroutine stop_i2c()
    call line(SCL, .false.)
    call line(SDA, .false.)
    call line(SCL, .true.)
    call line(SDA, .true.)
  end subroutine stop_i2c

  subroutine bit(send, received)
    logical, intent(in) :: send
    logical, intent(out) :: received
    integer :: k
    call line(SDA, send)
    call line(SCL, .true.)
    do k = 1, 200                              ! the other side may hold the clock
      if (btest(peek(GPIO + int(z'3C')), SCL)) exit
      call delay(5)
    end do
    received = btest(peek(GPIO + int(z'3C')), SDA)
    call line(SCL, .false.)
  end subroutine bit

  subroutine byte_out(value, ok)
    integer, intent(in) :: value
    logical, intent(inout) :: ok
    logical :: r
    integer :: k
    do k = 7, 0, -1
      call bit(btest(value, k), r)
    end do
    call bit(.true., r)
    if (r) ok = .false.                        ! no answer
  end subroutine byte_out

  integer function byte_in(more)
    logical, intent(in) :: more
    logical :: r
    integer :: k
    byte_in = 0
    do k = 7, 0, -1
      call bit(.true., r)
      if (r) byte_in = ibset(byte_in, k)
    end do
    call bit(.not. more, r)
  end function byte_in

  subroutine i2c_write(chip, register, values, ok)
    integer, intent(in) :: chip, register, values(:)
    logical, intent(out) :: ok
    integer :: k, try
    do try = 1, 20
      ok = .true.
      call start_i2c()
      call byte_out(chip * 2, ok)
      if (ok) call byte_out(register, ok)
      do k = 1, size(values)
        if (ok) call byte_out(values(k), ok)
      end do
      call stop_i2c()
      if (ok) return
      call delay(50000)                        ! the expander needs 0.7 s after a cold start
    end do
  end subroutine i2c_write

  integer function i2c_read(chip, register)    ! -1: no answer
    integer, intent(in) :: chip, register
    integer :: try
    logical :: ok
    do try = 1, 20
      ok = .true.
      call start_i2c()
      call byte_out(chip * 2, ok)
      if (ok) call byte_out(register, ok)
      if (ok) call start_i2c()
      if (ok) call byte_out(chip * 2 + 1, ok)
      if (ok) i2c_read = byte_in(.false.)
      call stop_i2c()
      if (ok) return
      call delay(50000)
    end do
    i2c_read = -1
  end function i2c_read

  subroutine i2c_change(chip, register, mask, bits, ok)
    integer, intent(in) :: chip, register, mask, bits
    logical, intent(inout) :: ok
    integer :: v
    logical :: done
    v = i2c_read(chip, register)
    ok = ok .and. v >= 0
    if (.not. ok) return
    call i2c_write(chip, register, [iand(ior(iand(v, not(mask)), bits), 255)], done)
    ok = done
  end subroutine i2c_change

  ! ---- fingers

  subroutine touch_send(number, ok)            ! a register of this chip has a number with 4 bytes; writing it is a command
    integer, intent(in) :: number
    logical, intent(out) :: ok
    integer :: k
    ok = .true.
    call start_i2c()
    call byte_out(TOUCH * 2, ok)
    do k = 24, 0, -8
      if (ok) call byte_out(iand(ishft(number, -k), 255), ok)
    end do
  end subroutine touch_send

  subroutine touch_receive(bytes, ok)
    integer, intent(out) :: bytes(:)
    logical, intent(out) :: ok
    integer :: k
    ok = .true.
    bytes = 0
    call start_i2c()
    call byte_out(TOUCH * 2 + 1, ok)
    do k = 1, size(bytes)
      if (ok) bytes(k) = byte_in(k < size(bytes))
    end do
    call stop_i2c()
  end subroutine touch_receive

  subroutine touch_start(ok)
    logical, intent(out) :: ok
    integer, parameter :: STEPS(5) = [int(z'0400'), int(z'0400'), 0, int(z'0C00'), int(z'0100')]      ! awake; usual reports
    integer :: k
    do k = 1, 5
      call touch_send(ior(ishft(int(z'D000'), 16), STEPS(k)), ok)
      call stop_i2c()
      if (k <= 2) call delay(20000)
    end do
  end subroutine touch_start

  ! the number of fingers on the screen (up to 5), -1: the chip does not answer; points(1:2, k): x and y, 1 to 480
  integer function touches(points) result(n)
    integer, intent(out) :: points(:,:)
    integer :: b(29), k, at, keys, fingers
    logical :: ok, done
    points = 0
    n = -1
    half_wave = 1
    if (.not. touch_ready) call touch_start(touch_ready)
    if (touch_ready) then
      call touch_send(ior(ishft(int(z'D007'), 16), 0), ok)
      b = 0
      if (ok) call touch_receive(b(1:9), ok)
      if (.not. ok) call stop_i2c()
      fingers = min(iand(b(4), 15), 5)
      keys = ishft(b(4), -4)
      if (ok .and. fingers + keys > 1) call touch_receive(b(10:min(29, 5 * (fingers + keys) + 4)), ok)
      call touch_send(ior(ishft(int(z'D000'), 16), int(z'02AB')), done)   ! read, the next report may come
      call stop_i2c()
      if (ok) then
        n = 0
        do k = 1, min(fingers, size(points, dim=2))
          at = 5 * (keys + k - 1) + 4
          if (at + 4 > 29 .or. ishft(b(9), -4) == 0) exit
          n = k
          points(1, k) = min(WIDTH, b(at+1) + 256 * iand(b(at+4), 15) + 1)
          points(2, k) = min(HEIGHT, b(at+2) + 16 * iand(b(at+4), 240) + 1)
        end do
      end if
    end if
    half_wave = 4
  end function touches

  ! ---- power and light

  subroutine power_on(ok)
    logical, intent(out) :: ok
    logical :: done
    call i2c_prepare()
    call i2c_write(POWER, 9, [0], ok)          ! the chip does not sleep, no watchdog
    if (.not. ok) return
    call i2c_write(POWER, 10, [0], done)
    call i2c_change(POWER, 6, 0, 8, ok)
    call i2c_write(EXPANDER, int(z'23'), [0], done)
    ok = ok .and. done
    call i2c_change(EXPANDER, int(z'13'), int(z'80'), 0, ok)      ! pins 8 to 12: outputs
    call i2c_change(EXPANDER, int(z'14'), int(z'0F'), 0, ok)
    call i2c_change(EXPANDER, 3, 0, int(z'80'), ok)
    call i2c_change(EXPANDER, 4, 0, int(z'0F'), ok)
    call i2c_change(EXPANDER, 5, 0, int(z'80'), ok)
    call i2c_change(EXPANDER, 6, 0, int(z'0F'), ok)               ! power on, no reset
    if (.not. ok) return
    call i2c_write(EXPANDER, int(z'25'), [iand(1000, 255), 1000 / 256], ok)          ! light: 1000 Hz
    call backlight(0)
    call delay(150000)
    call i2c_change(EXPANDER, 6, 4, 0, ok)     ! pin 11: reset of the panel; pin 8: of the touch chip
    call i2c_change(EXPANDER, 5, int(z'80'), 0, ok)
    call delay(100000)
    call i2c_change(EXPANDER, 5, 0, int(z'80'), ok)
    call i2c_change(EXPANDER, 6, 0, 4, ok)
    call delay(150000)
  end subroutine power_on

  subroutine backlight(percent)
    integer, intent(in) :: percent
    integer :: v
    logical :: ok
    v = int(z'8000') + min(4095, max(0, percent) * 41)
    call i2c_write(EXPANDER, int(z'1B'), [iand(v, 255), v / 256], ok)
  end subroutine backlight

  ! ---- DSI

  subroutine phy_write(code, value)            ! registers of the transmitter
    integer, intent(in) :: code, value
    call poke(HOST + int(z'B4'), 0)
    call poke(HOST + int(z'B8'), 65536 + code)
    call poke(HOST + int(z'B4'), 2)
    call poke(HOST + int(z'B4'), 0)
    call poke(HOST + int(z'B8'), value)
    call poke(HOST + int(z'B4'), 2)
    call poke(HOST + int(z'B4'), 0)
  end subroutine phy_write

  subroutine host_start(ok)                    ! 2 lanes with 600 Mbit/s, commands in the slow mode
    logical, intent(out) :: ok
    ! 2.5 V for the transmitter
    call change(PMU + int(z'1C4'), 0, ibset(0, 27))
    call change(PMU + int(z'1C0'), ibset(0, 14), 0)
    call change(PMU + int(z'1C4'), int(z'70000000'), int(z'10000000'))
    call poke(PMU + int(z'1C4'), ibset(peek(PMU + int(z'1C4')), 31))
    call change(PMU + int(z'1C4'), 7 * 2**23, 6 * 2**23)
    call change(PMU + int(z'1C0'), 7 * 2**9, ibset(0, 7))
    call change(PMU + int(z'1C4'), 0, ibset(0, 26))
    call change(PMU + int(z'1C0'), 0, ibset(0, 8))
    call delay(200)
    call change(PMU + int(z'1C4'), ibset(0, 27), 0)
    ! clocks
    call change(CLOCK + int(z'18'), 0, ibset(0, 12))
    call change(CLOCK + int(z'C0'), 0, ibset(0, 26))
    call change(CLOCK + int(z'C0'), ibset(0, 26), 0)
    call poke(CLOCK + int(z'38'), iand(peek(CLOCK + int(z'38')), int(z'3FFFFFFF')))
    call change(CLOCK + int(z'3C'), int(z'7FFFFE3'), int(z'9A3')) ! 40 MHz for the PLL, 240 MHz / 10 for the pixels
    ! transmitter
    call poke(HOST + int(z'A4'), 1)
    call poke(HOST + 4, 1)
    call poke(HOST + int(z'A0'), 1)
    call poke(HOST + int(z'A0'), 3)
    call poke(HOST + int(z'A0'), 7)
    call poke(HOST + int(z'A0'), 15)
    call poke(BRIDGE + 4, 2)
    call poke(BRIDGE + 4, 0)
    call phy_write(int(z'44'), int(z'10'))
    call phy_write(int(z'22'), int(z'80'))
    call phy_write(int(z'19'), int(z'30'))
    call phy_write(int(z'17'), 1)
    call phy_write(int(z'18'), int(z'1D'))
    call phy_write(int(z'18'), int(z'80'))
    ok = wait_for(HOST + int(z'B0'), 1, 1)
    if (ok) ok = wait_for(HOST + int(z'B0'), int(z'94'), int(z'94'))
    if (.not. ok) return
    ! host
    call poke(HOST + int(z'34'), 1)
    call poke(HOST + int(z'94'), 3)
    call poke(HOST + int(z'9C'), int(z'320068'))
    call poke(HOST + int(z'98'), int(z'2E0080'))
    call poke(HOST + int(z'2C'), int(z'19'))
    call poke(HOST + 8, int(z'804'))
    call poke(HOST + int(z'78'), int(z'7FFF'))
    call poke(HOST + int(z'7C'), 0)
    call poke(HOST + int(z'80'), 0)
    call poke(HOST + int(z'84'), 0)
    call poke(HOST + int(z'88'), 0)
    call poke(HOST + int(z'8C'), 0)
    call poke(HOST + int(z'F4'), 6000)
    call poke(HOST + int(z'A4'), int(z'3F01'))
    call poke(HOST + int(z'68'), int(z'10F7F02'))
  end subroutine host_start

  integer function hex(text)
    character(len=2), intent(in) :: text
    character(len=*), parameter :: DIGITS = '0123456789ABCDEF'
    hex = 16 * (index(DIGITS, text(1:1)) - 1) + index(DIGITS, text(2:2)) - 1
  end function hex

  subroutine command(text, ok)                 ! bytes in hexadecimal form with a blank between them
    character(len=*), intent(in) :: text
    logical, intent(inout) :: ok
    integer :: n, k, word, first
    n = (len(text) + 1) / 3
    first = hex(text(1:2))
    if (n > 2) then
      do k = 0, n - 1
        if (mod(k, 4) == 0) word = 0
        word = ior(word, ishft(hex(text(3*k+1:3*k+2)), 8 * mod(k, 4)))
        if (mod(k, 4) == 3 .or. k == n - 1) then
          ok = ok .and. wait_for(HOST + int(z'74'), 8, 0)
          call poke(HOST + int(z'70'), word)
        end if
      end do
      word = int(z'39') + n * 256
    else if (n == 2) then
      word = int(z'15') + first * 256 + hex(text(4:5)) * 65536
    else
      word = int(z'05') + first * 256
    end if
    ok = ok .and. wait_for(HOST + int(z'74'), 2, 0)
    call poke(HOST + int(z'6C'), word)
    ok = ok .and. wait_for(HOST + int(z'74'), 5, 5)               ! sent
  end subroutine command

  subroutine timing()                          ! 24 MHz, 562 x 692: 61.7 pictures per second
    call poke(HOST + int(z'0C'), 0)
    call poke(HOST + int(z'10'), 0)
    call poke(HOST + int(z'14'), 0)
    call poke(HOST + int(z'38'), int(z'FF02'))
    call poke(HOST + int(z'3C'), WIDTH)
    call poke(HOST + int(z'40'), 0)
    call poke(HOST + int(z'44'), 0)
    call poke(HOST + int(z'48'), 6)
    call poke(HOST + int(z'4C'), int(z'7D'))
    call poke(HOST + int(z'50'), int(z'6DC'))
    call poke(HOST + int(z'54'), 4)
    call poke(HOST + int(z'58'), 8)
    call poke(HOST + int(z'60'), HEIGHT)
    call poke(HOST + int(z'5C'), 200)
    call bridge_start()
  end subroutine timing

  subroutine bridge_start()                    ! from the beginning: it counts what it asked for
    call poke(BRIDGE + 4, 2)                   ! not the reset in the clock registers: that is also the host's
    call poke(BRIDGE + 4, 0)
    call poke(BRIDGE + int(z'38'), int(z'1E00232'))
    call poke(BRIDGE + int(z'3C'), int(z'20028'))
    call poke(BRIDGE + int(z'30'), int(z'1E002B4'))
    call poke(BRIDGE + int(z'34'), int(z'40008'))
    call poke(BRIDGE + int(z'0C'), int(z'E100'))
    call poke(BRIDGE + int(z'0C'), ibset(int(z'E100'), 31))
    call poke(BRIDGE + int(z'40'), int(z'2B40'))
    call poke(BRIDGE + int(z'18'), int(z'102'))
    call poke(BRIDGE + int(z'88'), int(z'10'))
    call change(BRIDGE + int(z'6C'), ibset(0, 28), 0)
    call poke(BRIDGE + 8, 256)
    call poke(BRIDGE + int(z'8C'), 768)
    call poke(BRIDGE + 4, 1)
    call poke(BRIDGE + int(z'44'), 1)
  end subroutine bridge_start

  subroutine panel_start(ok)
    logical, intent(inout) :: ok
    call command('99 71 02 A2', ok)
    call command('99 71 02 A3', ok)
    call command('99 71 02 A4', ok)
    call command('78 21', ok)
    call command('79 CF', ok)
    call command('B0 22 43 1E 43 2F 57 57', ok)
    call command('B7 7D 7D', ok)
    call command('BF 7A 7A', ok)
    call command('C8 00 00 13 23 3E 00 6A 03 B0 06 11 0F 07 85 03 21 D5 01 18 00 22 56 0F 98 0A 32 F8 0D 48 0F F3 80 0F ' // &
                 'AC C1 03 C4', ok)
    call command('C9 00 00 13 23 3E 00 6A 03 B0 06 11 0F 07 85 03 21 D5 01 18 00 22 56 0F 98 0A 32 F8 0D 48 0F F3 80 0F ' // &
                 'AC C1 03 C4', ok)
    call command('D7 10 0C 02 19 40 40', ok)
    call command('A3 40 03 80 CF 44 00 00 00 02 05 6F 6F 00 1A 00 45 05 00 00 00 00 46 00 00 02 20 52 00 05 00 00 FF', ok)
    call command('A6 02 00 24 55 35 00 38 00 97 97 00 24 55 36 00 37 00 97 97 02 AC 51 3A 00 00 00 97 97 00 AC 21 00 0B ' // &
                 '00 00 97 97 00 00 06 00 00 00 00', ok)
    call command('A7 19 19 00 64 40 07 16 40 00 04 03 97 97 00 64 40 25 34 00 00 02 01 97 97 00 64 40 4B 5A 00 00 02 01 ' // &
                 '97 97 00 24 40 69 78 00 00 00 00 97 97 00 44', ok)
    call command('AC 11 08 13 0A 18 1A 1B 00 06 03 19 1B 1B 1B 18 1B 10 09 12 0B 18 1A 1B 02 06 01 19 1B 1B 1B 18 1B FF ' // &
                 '67 FF 67 00', ok)
    call command('AD CC 40 46 11 04 6F 6F', ok)
    call command('E8 30 07 00 B3 B3 9C 00 E2 04 00 00 00 00 EF', ok)
    call command('75 03 04', ok)
    call command('E7 8B 3C 00 0C F0 5D 00 5D 00 5D 00 5D 00 FF 00 08 7B 00 00 C8 6A 5A 08 1A 3C 00 71 01 8C 01 7F F0 22', ok)
    call command('E9 3C 7F 08 07 1A 7A 22 1A 33', ok)
    call command('11', ok)                     ! no sleep
    call delay(120000)
    call command('36 03', ok)
    call command('29', ok)                     ! display on
    call delay(20000)
    call command('35 00', ok)
    call command('29', ok)
  end subroutine panel_start

  ! ---- the picture

  subroutine write_back(from, bytes)           ! what is only in the caches goes to the memory, the DMA reads it there
    integer, intent(in) :: from, bytes
    logical :: ok
    call poke(CACHE + int(z'A0'), iand(from, not(63)))
    call poke(CACHE + int(z'A4'), iand(bytes + iand(from, 63) + 63, not(63)))
    call poke(CACHE + int(z'9C'), int(z'10'))                     ! first the small one, then the large one
    call change(CACHE + int(z'98'), int(z'1E0'), 0)
    call change(CACHE + int(z'98'), 0, 4)
    ok = wait_for(CACHE + int(z'98'), 16, 16)
    call poke(CACHE + int(z'9C'), int(z'20'))
    call change(CACHE + int(z'98'), 0, 4)
    ok = wait_for(CACHE + int(z'98'), 16, 16)
  end subroutine write_back

  ! The DMA loads its registers again by itself after every picture, 62 times in a second: no interrupt and no program is
  ! needed. (A list with an item that points to itself does not work: the DMA makes used items invalid.)
  subroutine picture_start(ok)
    logical, intent(out) :: ok
    integer, pointer :: space(:)
    integer :: k
    if (.not. associated(frame)) then
      allocate(space(WIDTH / 2 * HEIGHT + 1024))
      k = iand(-address_of(space), 4095) / 4   ! a multiple of 4096
      call c_f_pointer(c_loc(space(k + 1)), frame, [WIDTH / 2, HEIGHT])
      frame = 0
    end if
    call write_back(address_of(frame(:, 1)), WIDTH * HEIGHT * 2)
    call poke(HOST + int(z'38'), int(z'1FF02'))          ! color bars meanwhile
    call change(CLOCK + int(z'14'), 0, ibset(0, 13))
    call change(CLOCK + int(z'18'), 0, ibset(0, 5))
    call change(CLOCK + int(z'C0'), 0, ibset(0, 21))
    call change(CLOCK + int(z'C0'), ibset(0, 21), 0)
    call bridge_start()
    call poke(DMA + int(z'58'), 1)
    ok = wait_for(DMA + int(z'58'), 1, 0)
    call poke(DMA + int(z'10'), 3)
    call poke(DMA + int(z'124'), int(z'0A020001'))
    call poke(DMA + int(z'180'), -1)
    call poke(DMA + int(z'120'), 5)
    call poke(DMA + int(z'100'), address_of(frame(:, 1)))
    call poke(DMA + int(z'104'), 0)
    call poke(DMA + int(z'108'), PIXEL_PORT)
    call poke(DMA + int(z'10C'), 0)
    call poke(DMA + int(z'110'), WIDTH * HEIGHT / 4 - 1)
    call poke(DMA + int(z'118'), LOW)
    call poke(DMA + int(z'11C'), HIGH)
    call poke(DMA + int(z'18'), int(z'101'))
    call change(HOST + int(z'38'), ibset(0, 16), 0)               ! no color bars
    call poke(HOST + int(z'34'), 0)
    call poke(BRIDGE + int(z'54'), 3)
    call poke(BRIDGE + int(z'40'), int(z'2B41'))
    call poke(BRIDGE + int(z'44'), 1)
  end subroutine picture_start

  logical function picture_runs()              ! does the DMA write again and again, and was it never too late?
    integer :: k
    picture_runs = .true.
    do k = 1, 5
      call poke(DMA + int(z'198'), 16)
      call delay(5000)
      if (.not. wait_for(DMA + int(z'188'), 16, 16)) picture_runs = .false.
    end do
    if (btest(peek(BRIDGE + int(z'58')), 0)) picture_runs = .false.
  end function picture_runs

  subroutine picture_state()                   ! a report
    integer :: n, k, v, least, most
    least = 9999
    most = 0
    n = 0
    do k = 1, 2000                             ! the buffer of the bridge must be filled and used all the time
      v = iand(peek(BRIDGE + int(z'14')), 16383)
      least = min(least, v)
      most = max(most, v)
      call poke(DMA + int(z'198'), 16)
      call delay(20)
      if (btest(peek(DMA + int(z'188')), 4)) n = n + 1
    end do
    write(*, '(a,3(1x,z8.8),3(a,i0))') '  dma on, events; bridge:', peek(DMA + int(z'18')), peek(DMA + int(z'188')), &
      peek(BRIDGE + int(z'58')), ', buffer ', least, ' to ', most, ', writes ', n
    write(*, '(a,4(1x,z8.8))') '  host:', peek(HOST + 4), peek(HOST + int(z'34')), peek(HOST + int(z'38')), &
      peek(HOST + int(z'BC'))
  end subroutine picture_state

  ! one step after the other, with a report
  subroutine screen_step(step, ok, report)
    integer, intent(in) :: step
    logical, intent(out) :: ok
    logical, intent(in) :: report
    select case (step)
    case (STEP_POWER)
      if (report) then
        call i2c_prepare()
        write(*, '(a,2(1x,z2.2))') 'power chip: ', i2c_read(POWER, 0), i2c_read(POWER, 1)
        write(*, '(a,3(1x,z8.8))') 'clocks: ', peek(CLOCK + 4), peek(CLOCK + 8), peek(CLOCK + 12)
      end if
      call power_on(ok)
      if (ok) call backlight(60)
    case (STEP_PANEL)
      call host_start(ok)
      if (report) write(*, '(a,2(1x,z8.8))') 'transmitter: ', peek(HOST + int(z'B0')), peek(PMU + int(z'1C4'))
      if (.not. ok) return
      call command('01', ok)                   ! reset
      call delay(120000)
      call timing()
      call change(HOST + int(z'38'), int(z'1110000'), int(z'10000'))      ! color bars, the host makes them itself
      call poke(HOST + int(z'34'), 0)
      call panel_start(ok)
      if (report) write(*, '(a,3(1x,z8.8))') 'commands: ', peek(HOST + int(z'74')), peek(HOST + int(z'BC')), &
                                             peek(HOST + int(z'C0'))
    case (STEP_PICTURE)
      call picture_start(ok)
      if (ok) ok = picture_runs()
      if (report) then
        write(*, '(a,l1)') 'picture: ', ok
        call picture_state()
      end if
    end select
  end subroutine screen_step

  subroutine screen_start(ok)
    logical, intent(out) :: ok
    integer :: try, step
    do try = 1, 5                              ! just after the power has come, something may not be ready
      do step = STEP_POWER, STEP_PICTURE
        call screen_step(step, ok, .false.)
        if (.not. ok) exit
      end do
      if (ok) return
      write(*, '(a,i0,a)') 'screen: step ', step, ' has failed'
      call delay(300000)
    end do
  end subroutine screen_start

  subroutine screen_show(image)
    integer, intent(in) :: image(WIDTH, HEIGHT)
    call pack_colors(image, frame)
    call write_back(address_of(frame(:, 1)), WIDTH * HEIGHT * 2)
  end subroutine screen_show

  ! 8 bits for each color -> 5, 6 and 5 bits, two pixels in a word; from the end, because the panel is built in upside down
  subroutine pack_colors(image, words)
    integer, intent(in) :: image(2, WIDTH / 2 * HEIGHT)
    integer, intent(out) :: words(WIDTH / 2 * HEIGHT)
    integer :: k, a, b
    do k = 1, WIDTH / 2 * HEIGHT
      b = image(1, k)
      a = image(2, k)
      a = ior(ior(iand(ishft(a, -8), int(z'F800')), iand(ishft(a, -5), int(z'7E0'))), iand(ishft(a, -3), int(z'1F')))
      b = ior(ior(iand(ishft(b, 8), not(int(z'7FFFFFF'))), iand(ishft(b, 11), int(z'7E00000'))), &
              iand(ishft(b, 13), int(z'1F0000')))
      words(WIDTH / 2 * HEIGHT + 1 - k) = ior(a, b)
    end do
  end subroutine pack_colors
end module corep4x
