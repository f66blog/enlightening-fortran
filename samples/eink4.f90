! The e-paper of the Metalio E-Ink4 Plus (ESP32-S31), 684 x 1216 with 16 levels, without any library: every signal is made here.
!
!   use eink4
!   integer, allocatable :: image(:,:)         ! allocate(image(WIDTH, HEIGHT)); x from left to right, y from top to bottom
!   call paper_start(ok)                       ! finds the chips; .not. ok: `paper_error` says why
!   call paper_text(image, x, y, 'text', size, level)      ! 8 * size pixels for each character
!   call paper_light(50, 30, ok)               ! light in front of the paper: 50 % bright, 30 % warm; 0: off
!   call paper_gray(photo, image)              ! from brightness, real, 0.0 to 1.0, to levels, for photos (dithering)
!   call paper_show(image, ok)                 ! levels: 0 black to 15 white; two seconds, then the picture stays
!   call paper_fast(image, x1, y1, x2, y2, ok) ! only this part, only black and white (levels from 8 on), and only the pixels that
!                                              ! change: some hundredths of a second. A faint trace stays until the next paper_show
!   call paper_power(.true., ok)               ! before many paper_fast: the high voltages stay on. Do not forget .false.!
!   call paper_touch_start(ok); call paper_touch(x, y, down, key)         ! a finger; key: 1, 2, 3 for the marks below the paper
!
! enfor -esp32s31 -parallel -o paper samples/eink4.f90 samples/paper.f90        python tools/p4run.py paper
!
! How it works: 684 rows, one after the other, each with 1216 pixels, 4 in every byte: 01 pulls a pixel to black, 10 to white,
! 00 leaves it. One pass over all the rows (a frame) moves the particles a little. So a picture needs many frames:
!   all to white, all to black, black again for the balance, then for each level a to white, b to black, c to white.
! One frame to white makes 0.05 to 0.20, the second one 0.60: far too much for 16 tones. But after some frames to the other side
! a push has less effect, and in this way there are enough steps: samples/tones.f90 is the chart where they were measured.
! The registers of the pins are slow, 0.25 microseconds; a row with 304 bytes would take ten times as long as it may. But every
! core has 8 fast lines that one instruction of the processor sets (CSR 805h). In one frame all pixels go to the same side, so
! one of the two lines of each pixel is always 0: 4 lines for the data and one for the clock are enough. ROW_CODE below does it.
! Every pixel gets as much of the one voltage as of the other one: direct current would damage the paper.
! The high voltages come from a chip (TPS65185 or SY7636A) that is switched on only for these frames; nothing is printed
! meanwhile, so no error can leave them on. Only after paper_power(.true., ok) the program itself has to care for that.
!
! Pins, addresses, voltages and the order of the steps are those of the firmware of the maker (Metalio-E-INK4-Plus, version
! 2.0.96, github.com/CloudZao), the program and the sequences of the gray tones are new. The shapes of the characters: font8x8 by
! Daniel Hepper after the VGA fonts of IBM, public domain.
module eink4
  use, intrinsic :: iso_c_binding, only: c_ptr, c_f_pointer, c_loc, c_null_ptr
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: paper_start, paper_text, paper_gray, paper_show, paper_fast, paper_power, paper_drive, paper_light, &
    paper_touch_start, paper_touch, paper_error, paper_report, paper_pins, WIDTH, HEIGHT, light

  integer, parameter :: WIDTH = 684, HEIGHT = 1216
  integer, parameter :: WORDS = HEIGHT / 32                       ! of a row of the panel, that runs along y: a bit for each pixel
  ! The 16 tones, nearly in equal steps for the eye. How light the paper is (white: 1), measured in photos of one device, and the
  ! frames for it: a to white, b to black, c to white; then 1: b follows a at once, or 0: b comes just before c; then d to black.
  ! A pixel disturbs its neighbors: if tones of the kinds 1 and 0 are mixed, the mixture is lighter than both (samples/mix.f90).
  ! So nearly all are of kind 0, and paper_gray takes only these
  real, parameter :: light(0:15) = [0.050, 0.079, 0.093, 0.123, 0.170, 0.210, 0.267, 0.294, 0.373, 0.455, 0.550, 0.645, 0.710, &
    0.790, 0.890, 1.0]
  integer, parameter :: PUSHES(5, 0:15) = reshape([15,8,0,0,4,  15,3,0,0,0,  15,4,0,1,0,  15,2,0,0,0,  15,5,1,0,0, &
    15,4,1,0,0,  15,3,1,0,0,  15,1,0,0,0,  15,2,1,0,0,  15,1,0,1,0,  15,5,2,0,0,  15,3,2,0,0,  15,2,2,0,0,  15,4,3,0,0, &
    15,2,3,0,0,  15,0,0,0,0], [5, 16])
  integer, parameter :: GRAYS(14) = [0, 1, 3, 4, 5, 6, 7, 8, 10, 11, 12, 13, 14, 15]
  integer, parameter :: FAST = 6                                  ! frames of paper_fast
  character(len=80) :: paper_error = ' '

  integer, parameter :: GPIO = int(z'20583000'), IOMUX = int(z'20582000'), LP_SYS = int(z'20700000')
  integer, parameter :: SDA = 0, SCL = 1, XSTL = 4, D0 = 8, XCL = 16, XLE = 17, XOE = 18, MODE = 19     ! pins 0 to 31
  integer, parameter :: SPV = 35 - 32, BORDER = 37 - 32, CKV = 40 - 32                                  ! pins 32 to 63
  integer, parameter :: TPS = int(z'68'), SY = int(z'62'), FINGER = int(z'38')
  integer, parameter :: VCOM_CTRL = 1, PWRUP = 2, WAKEUP = 4, SCREEN_ON = 32, GOOD = 128                ! port 0 of the expander
  integer, parameter :: VCOM = 1200                               ! millivolts below 0

  integer, pointer :: out => null(), set => null(), clear => null(), set1 => null(), clear1 => null(), inputs => null()
  ! for paper_fast, a bit for each pixel: is it black, is it white (none of them: gray or not known), which ones change, and which
  ! ones have got FAST frames to one side that were not followed by as many to the other side: the next paper_show gives them back
  integer, allocatable, target :: is_black(:,:), is_white(:,:), to_black(:,:), to_white(:,:), owes_black(:,:), owes_white(:,:)
  logical :: powered = .false.
  integer, target :: no_pixels(WORDS) = 0
  ! instructions for the processor, 4 pixels at a time: data with the clock low, then high, 16 MHz; behind them two numbers: the
  ! address of the words of a row and that of their end
  !       auipc t0,0;  lw a0,108(t0);  lw a1,112(t0);  li t1,31;  csrc 803h,t1       the 5 lines are outputs
  !    1: lw t1,0(a0);  addi a0,a0,4;  li t2,8
  !    2: srli a2,t1,28;  slli t1,t1,4;  csrw 805h,a2;  li a3,2
  !    3: addi a3,a3,-1;  bnez a3,3b;  nop;  nop;  ori a2,a2,16;  csrw 805h,a2;  nop;  nop;  nop;  addi t2,t2,-1;  bnez t2,2b
  !       bne a0,a1,1b;  andi a2,a2,15;  csrw 805h,a2;  ret
  integer, target :: ROW_CODE(29) = [ &
    663, 113419523, 117613955, 32506643, -2144128909, 336643, 4523283, 8389523, 29578771, 4395795, -2141843341, &
    2098835, -620909, -33120541, 19, 19, 17196563, -2141843341, 19, 19, 19, -818285, -66874141, -88793885, &
    16152083, -2141843341, 32871, 0, 0]
  type :: sender                               ! a pointer in a type, because its address is needed
    procedure(no_arguments), pointer, nopass :: row => null()
  end type sender
  type(sender), target :: send
  integer :: expander = 0, chip = 0, port0 = 0, per_us = 10, idle = 0, frame_us = 0, prepare_ms = 0, status = 0
  integer :: dots(8, 32:126), light_seen(2) = 0
  logical :: light_ready = .false.
  character(len=16), parameter :: SHAPES(32:126) = [character(len=16) :: &
    '0000000000000000', '183C3C1818001800', '3636000000000000', '36367F367F363600', '0C3E031E301F0C00', '006333180C666300', &
    '1C361C6E3B336E00', '0606030000000000', '180C0606060C1800', '060C1818180C0600', '00663CFF3C660000', '000C0C3F0C0C0000', &
    '00000000000C0C06', '0000003F00000000', '00000000000C0C00', '6030180C06030100', '3E63737B6F673E00', '0C0E0C0C0C0C3F00', &
    '1E33301C06333F00', '1E33301C30331E00', '383C36337F307800', '3F031F3030331E00', '1C06031F33331E00', '3F3330180C0C0C00', &
    '1E33331E33331E00', '1E33333E30180E00', '000C0C00000C0C00', '000C0C00000C0C06', '180C0603060C1800', '00003F00003F0000', &
    '060C1830180C0600', '1E3330180C000C00', '3E637B7B7B031E00', '0C1E33333F333300', '3F66663E66663F00', '3C66030303663C00', &
    '1F36666666361F00', '7F46161E16467F00', '7F46161E16060F00', '3C66030373667C00', '3333333F33333300', '1E0C0C0C0C0C1E00', &
    '7830303033331E00', '6766361E36666700', '0F06060646667F00', '63777F7F6B636300', '63676F7B73636300', '1C36636363361C00', &
    '3F66663E06060F00', '1E3333333B1E3800', '3F66663E36666700', '1E33070E38331E00', '3F2D0C0C0C0C1E00', '3333333333333F00', &
    '33333333331E0C00', '6363636B7F776300', '6363361C1C366300', '3333331E0C0C1E00', '7F6331184C667F00', '1E06060606061E00', &
    '03060C1830604000', '1E18181818181E00', '081C366300000000', '00000000000000FF', '0C0C180000000000', '00001E303E336E00', &
    '0706063E66663B00', '00001E3303331E00', '3830303E33336E00', '00001E333F031E00', '1C36060F06060F00', '00006E33333E301F', &
    '0706366E66666700', '0C000E0C0C0C1E00', '300030303033331E', '070666361E366700', '0E0C0C0C0C0C1E00', '0000337F7F6B6300', &
    '00001F3333333300', '00001E3333331E00', '00003B66663E060F', '00006E33333E3078', '00003B6E66060F00', '00003E031E301F00', &
    '080C3E0C0C2C1800', '0000333333336E00', '00003333331E0C00', '0000636B7F7F3600', '000063361C366300', '00003333333E301F', &
    '00003F190C263F00', '380C0C070C0C3800', '1818180018181800', '070C0C380C0C0700', '6E3B000000000000']


  abstract interface
    subroutine no_arguments()
    end subroutine no_arguments
  end interface

contains

  ! ---- registers

  function pointer_to(at) result(r)
    integer, intent(in) :: at
    integer, pointer :: r, word
    type(c_ptr), target :: p
    p = c_null_ptr
    call c_f_pointer(c_loc(p), word)
    word = at
    call c_f_pointer(p, r)
  end function pointer_to

  integer function address_of(x)
    integer, intent(in), target :: x
    type(c_ptr), target :: p
    integer, pointer :: word
    p = c_loc(x)
    call c_f_pointer(c_loc(p), word)
    address_of = word
  end function address_of

  subroutine change(at, mask, bits)            ! the bits of mask become 0, then those of bits 1
    integer, intent(in) :: at, mask, bits
    integer, pointer :: r
    r => pointer_to(at)
    r = ior(iand(r, not(mask)), bits)
  end subroutine change

  subroutine pause(n)                          ! n times reading the pins, see per_us
    integer, intent(in) :: n
    integer :: k
    do k = 1, n
      idle = ieor(idle, inputs)
    end do
  end subroutine pause

  subroutine sleep_ms(ms)
    integer, intent(in) :: ms
    integer(int64) :: t0, t, rate
    call system_clock(t0, rate)
    do
      call system_clock(t)
      if ((t - t0) * 1000 >= ms * rate) exit
    end do
  end subroutine sleep_ms

  ! ---- I2C by hand: a line is low if the pin drives it, otherwise a resistor makes it high

  subroutine line(pin, high)
    integer, intent(in) :: pin
    logical, intent(in) :: high
    call change(GPIO + int(z'34'), ibset(0, pin), merge(0, ibset(0, pin), high))
    call pause(4 * per_us)
  end subroutine line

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
      if (btest(inputs, SCL)) exit
      call pause(5 * per_us)
    end do
    received = btest(inputs, SDA)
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

  logical function answers(address)
    integer, intent(in) :: address
    answers = .true.
    call start_i2c()
    call byte_out(address * 2, answers)
    call stop_i2c()
  end function answers

  subroutine write_chip(address, register, value, ok)      ! ok: becomes .false. after an error; then nothing is done
    integer, intent(in) :: address, register, value
    logical, intent(inout) :: ok
    integer :: try
    if (.not. ok) return
    do try = 1, 3
      ok = .true.
      call start_i2c()
      call byte_out(address * 2, ok)
      if (ok) call byte_out(register, ok)
      if (ok) call byte_out(value, ok)
      call stop_i2c()
      if (ok) return
      call sleep_ms(2)
    end do
  end subroutine write_chip

  integer function read_chip(address, register) result(v)  ! -1: no answer
    integer, intent(in) :: address, register
    integer :: try, k
    logical :: ok, r
    do try = 1, 3
      ok = .true.
      v = 0
      call start_i2c()
      call byte_out(address * 2, ok)
      if (ok) call byte_out(register, ok)
      if (ok) call start_i2c()
      if (ok) call byte_out(address * 2 + 1, ok)
      if (ok) then
        do k = 7, 0, -1
          call bit(.true., r)
          if (r) v = ibset(v, k)
        end do
        call bit(.true., r)
      end if
      call stop_i2c()
      if (ok) return
      call sleep_ms(2)
    end do
    v = -1
  end function read_chip

  subroutine read_several(address, register, values, ok)   ! registers one after the other
    integer, intent(in) :: address, register
    integer, intent(out) :: values(:)
    logical, intent(out) :: ok
    integer :: n, k
    logical :: r
    ok = .true.
    values = 0
    call start_i2c()
    call byte_out(address * 2, ok)
    if (ok) call byte_out(register, ok)
    if (ok) call start_i2c()
    if (ok) call byte_out(address * 2 + 1, ok)
    if (ok) then
      do n = 1, size(values)
        do k = 7, 0, -1
          call bit(.true., r)
          if (r) values(n) = ibset(values(n), k)
        end do
        call bit(n == size(values), r)         ! low: one more, please
      end do
    end if
    call stop_i2c()
  end subroutine read_several

  subroutine power_pins(bits, ok)              ! VCOM_CTRL, PWRUP, WAKEUP
    integer, intent(in) :: bits
    logical, intent(inout) :: ok
    port0 = ior(SCREEN_ON, bits)
    call write_chip(expander, 2, port0, ok)
  end subroutine power_pins

  ! ---- start

  subroutine paper_start(ok)
    logical, intent(out) :: ok
    integer, parameter :: PINS(16) = [8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 4, 19, 35, 37, 40]
    integer, parameter :: PLACES(8) = [32, 36, 33, 34, 35, 37, 38, 39]
    integer :: k, j
    integer(int64) :: t0, t1, rate
    character(len=16) :: shape
    integer, pointer :: word
    ok = .false.
    if (.not. allocated(is_black)) then
      allocate(is_black(WORDS, WIDTH), is_white(WORDS, WIDTH), to_black(WORDS, WIDTH), to_white(WORDS, WIDTH), &
        owes_black(WORDS, WIDTH), owes_white(WORDS, WIDTH))
      is_black = 0
      is_white = 0
      owes_black = 0
      owes_white = 0
    end if
    call c_f_pointer(c_loc(send), word)
    word = address_of(ROW_CODE(1))
    out => pointer_to(GPIO + 4)
    set => pointer_to(GPIO + 8)
    clear => pointer_to(GPIO + 12)
    set1 => pointer_to(GPIO + 20)
    clear1 => pointer_to(GPIO + 24)
    inputs => pointer_to(GPIO + 100)
    do k = 32, 126
      shape = SHAPES(k)
      do j = 1, 8
        read(shape(2*j-1:2*j), '(z2)') dots(j, k)
      end do
    end do
    call system_clock(t0, rate)
    call pause(20000)
    call system_clock(t1)
    per_us = max(1, int(20000 * rate / (max(t1 - t0, 1_int64) * 1000000)) + 1)
    ! the pins can still be held from a sleep of the other firmware
    call change(LP_SYS + int(z'1C4'), int(z'1313'), 0)     ! 0, 1, 4: they belong to the big processor
    call change(LP_SYS + int(z'274'), int(z'28000FFF'), 0) ! 8 to 19, 35, 37
    call change(LP_SYS + int(z'270'), 1, 0)                ! 40
    clear = ior(ior(int(z'FF00'), ibset(0, XCL)), ior(ior(ibset(0, XLE), ibset(0, XOE)), ior(ibset(0, MODE), 3)))
    set = ibset(0, XSTL)
    clear1 = ior(ibset(0, BORDER), ibset(0, CKV))
    set1 = ibset(0, SPV)
    do k = 1, size(PINS)
      call change(GPIO + int(z'AF4') + 4 * PINS(k), int(z'FFF'), 256 + 1024)
      call change(IOMUX + 4 * PINS(k), int(z'7FFF'), int(z'1E00'))          ! as input, too: see paper_pins
      call change(GPIO + merge(int(z'34'), int(z'40'), PINS(k) < 32), 0, ibset(0, mod(PINS(k), 32)))
    end do
    do k = SDA, SCL
      call change(GPIO + int(z'34'), ibset(0, k), 0)
      call change(GPIO + int(z'AF4') + 4 * k, int(z'FFF'), 256 + 1024)
      call change(IOMUX + 4 * k, int(z'7FFF'), int(z'1B00'))              ! input on, resistor on
    end do
    do k = 1, 9                                ! somebody may still be in the middle of a byte
      call line(SCL, .false.)
      call line(SCL, .true.)
    end do
    call stop_i2c()
    expander = 0
    do k = 1, size(PLACES)
      if (.not. answers(PLACES(k))) cycle
      expander = PLACES(k)
      exit
    end do
    if (expander == 0) then
      paper_error = 'the chip with more pins (TCA9555) does not answer'
      return
    end if
    ok = .true.
    call power_pins(0, ok)
    call write_chip(expander, 3, int(z'14'), ok)           ! power of the other devices stays on, the switch-off line stays low
    call write_chip(expander, 6, int(z'C0'), ok)
    call write_chip(expander, 7, int(z'E3'), ok)
    call sleep_ms(80)
    call power_pins(WAKEUP, ok)
    call sleep_ms(5)
    chip = 0
    if (answers(TPS)) then
      chip = TPS
    else
      call power_pins(PWRUP, ok)
      call sleep_ms(5)
      if (answers(SY)) chip = SY
    end if
    call power_pins(0, ok)
    if (chip == 0 .or. .not. ok) then
      paper_error = 'the chip for the high voltages does not answer'
      ok = .false.
      return
    end if
  end subroutine paper_start

  ! ---- the high voltages

  subroutine power_on(ok)
    logical, intent(out) :: ok
    integer :: k, v
    ok = .true.
    set1 = ibset(0, SPV)
    if (chip == TPS) then
      call power_pins(WAKEUP, ok)
      call sleep_ms(5)
      call write_chip(TPS, 9, int(z'E4'), ok)              ! the order of the voltages
      call write_chip(TPS, 10, int(z'55'), ok)
      call power_pins(WAKEUP + PWRUP + VCOM_CTRL, ok)
      do k = 1, 200
        if (.not. ok) exit
        v = read_chip(expander, 0)
        if (v >= 0 .and. iand(v, GOOD) /= 0) exit
        call sleep_ms(1)
      end do
      if (k > 200) ok = .false.
      call write_chip(TPS, 1, int(z'3F'), ok)
      call write_chip(TPS, 4, iand(VCOM / 10 / 256, 1), ok)
      call write_chip(TPS, 3, iand(VCOM / 10, 255), ok)
      do k = 1, 200
        if (.not. ok) exit
        status = read_chip(TPS, 15)
        if (status >= 0 .and. iand(status, int(z'FA')) == int(z'FA')) exit
        call sleep_ms(1)
      end do
      if (k > 200) ok = .false.
    else
      call power_pins(PWRUP, ok)
      call sleep_ms(5)
      call write_chip(SY, 0, int(z'40'), ok)
      call write_chip(SY, 1, iand(VCOM / 10, 255), ok)
      v = read_chip(SY, 2)
      if (v < 0) ok = .false.
      call write_chip(SY, 2, ior(iand(v, 127), 128 * iand(VCOM / 10 / 256, 1)), ok)
      v = read_chip(SY, 3)
      if (v < 0) ok = .false.
      call write_chip(SY, 3, ior(iand(v, 31), int(z'60')), ok)
      call write_chip(SY, 6, int(z'AA'), ok)
      call write_chip(SY, 0, int(z'C0'), ok)
      do k = 1, 250
        if (.not. ok) exit
        status = read_chip(SY, 7)
        if (status < 0 .or. iand(status, int(z'1E')) /= 0) ok = .false.
        if (iand(status, 1) /= 0) exit
        call sleep_ms(2)
      end do
      if (k > 250) ok = .false.
      call power_pins(PWRUP + VCOM_CTRL, ok)
      call sleep_ms(10)
    end if
    if (ok) set = ibset(0, XOE)
  end subroutine power_on

  subroutine power_off(ok)                     ! always all the steps, also after an error
    logical, intent(inout) :: ok
    logical :: done
    clear = ibset(0, XOE)
    call pause(20 * per_us)
    done = .true.
    if (chip == SY) then
      call power_pins(PWRUP, done)
      call sleep_ms(5)
      call write_chip(SY, 0, int(z'40'), done)
      call sleep_ms(150)
      done = .true.
      call power_pins(0, done)
    else
      call power_pins(WAKEUP, done)
      call sleep_ms(10)
      done = .true.
      call power_pins(0, done)
      call sleep_ms(120)
    end if
    clear1 = ibset(0, SPV)
    ok = ok .and. done
  end subroutine power_off

  ! ---- the signals

  subroutine gate_clock(high)                  ! the next row: its transistors open while the clock is high
    integer, intent(in) :: high                ! microseconds
    set1 = ibset(0, CKV)
    call pause(high * per_us)
    clear1 = ibset(0, CKV)
    call pause(per_us)
  end subroutine gate_clock

  subroutine side(to_white)                    ! which of the two lines of each pixel the fast lines drive
    logical, intent(in) :: to_white
    integer :: k, n
    do k = 0, 7
      n = 256                                  ! the other one: the register of the pin, that is 0
      if (mod(k, 2) == 1 .eqv. to_white) n = 214 + k / 2   ! fast line 0 to 3
      call change(GPIO + int(z'AF4') + 4 * (D0 + k), 511, n)
    end do
    call change(GPIO + int(z'AF4') + 4 * XCL, 511, 218)    ! fast line 4
  end subroutine side

  subroutine slow()                            ! back to the registers
    integer :: k
    do k = D0, XCL
      call change(GPIO + int(z'AF4') + 4 * k, 511, 256)
    end do
  end subroutine slow

  subroutine shift(first, n)                   ! n words
    integer, intent(in), target :: first(*)
    integer, intent(in) :: n
    ROW_CODE(28) = address_of(first(1))
    ROW_CODE(29) = ROW_CODE(28) + 4 * n
    call send%row()
  end subroutine shift

  subroutine frame(pattern, first, last)       ! one frame; nothing for the rows before first and behind last: they pass quickly
    integer, intent(in), target :: pattern(WORDS, *)
    integer, intent(in) :: first, last
    integer :: r
    set = ibset(0, MODE)                       ! without it the gates do not open
    clear1 = ibset(0, SPV)                     ! the first row follows
    call pause(per_us)
    set1 = ibset(0, CKV)
    call pause(8 * per_us)
    set1 = ibset(0, SPV)
    call pause(8 * per_us)
    clear1 = ibset(0, CKV)
    call pause(per_us)
    call gate_clock(16)
    call gate_clock(16)
    do r = 1, WIDTH + 1                        ! row r is written to the shift register while row r - 1 is open
      if (r < first .or. r > last + 1) then    ! the outputs are 0 already
        call gate_clock(2)
        cycle
      end if
      set1 = ibset(0, CKV)
      call shift(no_pixels, 1)
      clear = ibset(0, XSTL)
      if (r > last) then
        call shift(no_pixels, WORDS)
      else
        call shift(pattern(1, r), WORDS)
      end if
      set = ibset(0, XSTL)
      call shift(no_pixels, 2)
      clear1 = ibset(0, CKV)
      call pause(per_us)
      set = ibset(0, XLE)                      ! to the outputs
      clear = ibset(0, XLE)
    end do
    call gate_clock(4)
    clear = ibset(0, MODE)
  end subroutine frame

  subroutine paper_show(image, ok)
    integer, intent(in) :: image(WIDTH, HEIGHT)
    logical, intent(out) :: ok
    integer, parameter :: CLEAN = 15, BEFORE = 16, A = 15, B = 8, C = 3, D = 4   ! the longest ones
    integer :: wave(2 * CLEAN + BEFORE + A + B + C + D, 0:15), p(5), n, at
    wave = 0
    wave(1:CLEAN, :) = 1
    wave(CLEAN+1:2*CLEAN, :) = -1
    do n = 0, 15
      p = PUSHES(:, n)
      at = 2 * CLEAN + BEFORE
      wave(at-(p(1)-p(2)+p(3)-p(5))+1:at, n) = -1
      at = at + A
      wave(at-p(1)+1:at, n) = 1
      if (p(4) == 0) at = at + B - p(2)
      wave(at+1:at+p(2), n) = -1
      at = 2 * CLEAN + BEFORE + A + B
      wave(at+1:at+p(3), n) = 1
      at = at + C
      wave(at+1:at+p(5), n) = -1
    end do
    call paper_drive(image, wave, ok)
    if (.not. ok) return
    call bits_of(image, 1, WIDTH, 1, WORDS, 0, 0, is_black)
    call bits_of(image, 1, WIDTH, 1, WORDS, 15, 15, is_white)
  end subroutine paper_show

  ! the pixels with levels from low to high as bits, for x1 to x2 and the words w1 to w2; row r of the panel is x = WIDTH + 1 - r
  subroutine bits_of(image, x1, x2, w1, w2, low, high, bits)
    integer, intent(in) :: image(WIDTH, HEIGHT), x1, x2, w1, w2, low, high
    integer, intent(inout) :: bits(WORDS, WIDTH)
    integer :: x, n, i, w(WIDTH)
    do n = w1, w2
      w(x1:x2) = 0
      do i = 32 * n - 31, 32 * n               ! as the picture lies in memory, that is much faster
        do x = x1, x2
          w(x) = ishft(w(x), 1)
          if (image(x, i) >= low .and. image(x, i) <= high) w(x) = ior(w(x), 1)
        end do
      end do
      do x = x1, x2
        bits(n, WIDTH + 1 - x) = w(x)
      end do
    end do
  end subroutine bits_of

  subroutine paper_power(on, ok)               ! the high voltages for several paper_fast
    logical, intent(in) :: on
    logical, intent(out) :: ok
    ok = .true.
    if (on .eqv. powered) return
    if (on) then
      ok = chip /= 0
      if (ok) call power_on(ok)
      powered = ok
      if (.not. ok .and. chip /= 0) call power_off(ok)
    else
      call power_off(ok)
      powered = .false.
    end if
    if (.not. ok) paper_error = 'the high voltages are not right, or a chip did not answer'
  end subroutine paper_power

  subroutine paper_fast(image, x1, y1, x2, y2, ok)       ! y1 and y2 are extended to whole words, 32 pixels
    integer, intent(in) :: image(WIDTH, HEIGHT), x1, y1, x2, y2
    logical, intent(out) :: ok
    integer :: xa, xb, w1, w2, first, last, r, n, f, d, black, white
    logical :: alone
    ok = .true.
    xa = max(1, x1)
    xb = min(WIDTH, x2)
    w1 = (max(1, y1) + 31) / 32
    w2 = (min(HEIGHT, y2) + 31) / 32
    if (xa > xb .or. w1 > w2) return
    first = WIDTH + 1 - xb
    last = WIDTH + 1 - xa
    to_black(:, first:last) = 0
    to_white(:, first:last) = 0
    call bits_of(image, xa, xb, w1, w2, 8, huge(0), to_white)
    black = 0
    white = 0
    do r = first, last
      do n = w1, w2
        d = to_white(n, r)
        to_white(n, r) = iand(d, not(is_white(n, r)))
        to_black(n, r) = iand(not(d), not(is_black(n, r)))
        white = ior(white, to_white(n, r))
        black = ior(black, to_black(n, r))
      end do
    end do
    if (ior(black, white) == 0) return         ! nothing changes
    alone = .not. powered
    call paper_power(.true., ok)
    if (.not. ok) return
    call no_outputs()
    if (white /= 0) then
      do f = 1, FAST
        call frame(to_white, first, last)
      end do
    end if
    if (black /= 0) then
      call side(.false.)
      do f = 1, FAST
        call frame(to_black, first, last)
      end do
    end if
    call slow()
    do r = first, last
      do n = w1, w2
        d = to_white(n, r)                     ! these got FAST to white: that pays an older debt, or it is a new one
        owes_black(n, r) = ior(owes_black(n, r), iand(d, not(owes_white(n, r))))
        owes_white(n, r) = iand(owes_white(n, r), not(d))
        is_white(n, r) = ior(is_white(n, r), d)
        is_black(n, r) = iand(is_black(n, r), not(d))
        d = to_black(n, r)
        owes_white(n, r) = ior(owes_white(n, r), iand(d, not(owes_black(n, r))))
        owes_black(n, r) = iand(owes_black(n, r), not(d))
        is_black(n, r) = ior(is_black(n, r), d)
        is_white(n, r) = iand(is_white(n, r), not(d))
      end do
    end do
    if (alone) call paper_power(.false., ok)
  end subroutine paper_fast

  subroutine no_outputs()                      ! the outputs are 0 for the rows before the first one
    call side(.true.)
    call shift(no_pixels, 1)
    clear = ibset(0, XSTL)
    call shift(no_pixels, WORDS)
    set = ibset(0, XSTL)
    call shift(no_pixels, 2)
    set = ibset(0, XLE)
    clear = ibset(0, XLE)
  end subroutine no_outputs

  ! ---- the finger: a chip FT6336U at the same two lines as the other ones. After paper_start

  subroutine paper_touch_start(ok)
    logical, intent(out) :: ok
    ok = expander /= 0
    call write_chip(expander, 3, int(z'10'), ok)           ! its reset; the other bits stay as in paper_start
    call sleep_ms(10)
    call write_chip(expander, 3, int(z'14'), ok)
    call sleep_ms(300)
    if (ok) ok = answers(FINGER)
    call write_chip(FINGER, int(z'A4'), 0, ok)
    if (.not. ok) paper_error = 'the chip for the fingers does not answer'
  end subroutine paper_touch_start

  subroutine paper_touch(x, y, down, key)      ! about 2 ms. x and y change only while a finger is on the paper (down)
    integer, intent(inout) :: x, y
    logical, intent(inout) :: down             ! stays as it was if the chip does not answer
    integer, intent(out) :: key                ! 0, or below the paper from left to right: 1, 2, 3
    integer :: v(5), a, b
    logical :: ok
    key = 0
    call read_several(FINGER, 2, v, ok)        ! how many; kind and x; y
    if (.not. ok) return
    a = iand(v(1), 15)
    if (a == 0 .or. a > 2 .or. ishft(v(2), -6) == 1) then
      down = .false.
      return
    end if
    a = 256 * iand(v(2), 15) + v(3)
    b = 256 * iand(v(4), 15) + v(5)
    if (b >= HEIGHT) then                      ! the marks tell x = 100, 200, 300 and y = 1600
      down = .false.
      if (abs(b - 1600) <= 30) key = nint(a / 100.0)
      if (key > 3) key = 0
      return
    end if
    down = .true.
    x = max(1, min(WIDTH, a + 1))
    y = b + 1
  end subroutine paper_touch

  subroutine paper_gray(photo, image)          ! brightness, 0.0 black to 1.0 white, to levels
    real, intent(in) :: photo(WIDTH, HEIGHT)
    integer, intent(out) :: image(WIDTH, HEIGHT)
    real :: now(0:WIDTH+1), next(0:WIDTH+1), v, e
    integer :: k, x, y
    next = 0
    do y = 1, HEIGHT                           ! the error of a pixel goes to its neighbors (Floyd and Steinberg)
      now = next
      next = 0
      do x = 1, WIDTH
        v = light(0) + (1 - light(0)) * max(0.0, min(1.0, photo(x, y))) + now(x)
        k = 1
        do while (k < size(GRAYS))
          if (v < (light(GRAYS(k)) + light(GRAYS(k+1))) / 2) exit
          k = k + 1
        end do
        image(x, y) = GRAYS(k)
        e = v - light(GRAYS(k))
        now(x+1) = now(x+1) + e * (7.0 / 16)
        next(x-1) = next(x-1) + e * (3.0 / 16)
        next(x) = next(x) + e * (5.0 / 16)
        next(x+1) = next(x+1) + e * (1.0 / 16)
      end do
    end do
  end subroutine paper_gray

  ! For experiments: every pixel gets its own sequence of pushes. wave(f, n) is what the pixels with the number n (0, 1, 2 ...)
  ! get in frame f: 1 to white, -1 to black, 0 nothing. All pushes of a frame go to the same side, and the sum is 0 for every n
  subroutine paper_drive(image, wave, ok)
    integer, intent(in) :: image(WIDTH, HEIGHT), wave(:, 0:)
    logical, intent(out) :: ok
    integer, allocatable, target :: pattern(:,:,:)
    integer, allocatable :: which(:), way(:), first_of(:)
    logical, allocatable :: there(:)
    integer :: frames, last, used, f, g, n, x, y
    integer(int64) :: t0, t1, rate
    call system_clock(t0, rate)
    frames = size(wave, dim=1)
    last = size(wave, dim=2) - 1
    ok = .false.
    paper_error = 'the numbers for paper_drive are not right'
    if (chip == 0) return
    if (minval(image) < 0 .or. maxval(image) > last .or. frames > 200) return
    do n = 0, last
      if (sum(wave(:, n)) /= 0) return
    end do
    allocate(which(frames), way(frames), first_of(frames), there(0:last))
    there = .false.
    do y = 1, HEIGHT
      do x = 1, WIDTH
        there(image(x, y)) = .true.
      end do
    end do
    used = 0
    do f = 1, frames                           ! equal frames share their bits
      way(f) = 0
      do n = 0, last
        if (wave(f, n) == 0) cycle
        if (abs(wave(f, n)) /= 1 .or. way(f) == -wave(f, n)) return
        way(f) = wave(f, n)
      end do
      which(f) = 0
      do g = 1, f - 1
        if (all(wave(f, :) == wave(g, :) .or. .not. there)) which(f) = which(g)
      end do
      if (which(f) > 0) cycle
      used = used + 1
      which(f) = used
      first_of(used) = f
    end do
    allocate(pattern(WORDS, WIDTH, used))
    call patterns(image, wave, first_of(1:used), pattern)
    call system_clock(t1)
    prepare_ms = int((t1 - t0) * 1000 / rate)
    if (.not. powered) call power_on(ok)
    if (powered) ok = .true.
    if (ok) then
      if (any(owes_white /= 0)) then           ! what paper_fast has left
        call side(.true.)
        do f = 1, FAST
          call frame(owes_white, 1, WIDTH)
        end do
      end if
      if (any(owes_black /= 0)) then
        call side(.false.)
        do f = 1, FAST
          call frame(owes_black, 1, WIDTH)
        end do
      end if
      owes_white = 0
      owes_black = 0
      call system_clock(t0, rate)
      g = 0
      do f = 1, frames
        if (way(f) /= g .and. way(f) /= 0) call side(way(f) > 0)
        if (way(f) /= 0) g = way(f)
        call frame(pattern(1, 1, which(f)), 1, WIDTH)
      end do
      call system_clock(t1)
      frame_us = int((t1 - t0) * 1000000 / rate) / frames
      call slow()
    end if
    is_black = 0                               ! not known here
    is_white = 0
    if (.not. powered .or. .not. ok) then
      call power_off(ok)
      powered = .false.
    end if
    paper_error = ' '
    if (.not. ok) paper_error = 'the high voltages are not right, or a chip did not answer'
  end subroutine paper_drive

  ! pattern(:,:,u): a bit for each pixel that is pushed in the frame frames(u). The picture is large and outside the chip, where
  ! only neighbors come quickly: it is read once, as it lies there. planes: the bits of the numbers of 32 pixels, one below the
  ! other
  subroutine patterns(image, wave, frames, pattern)
    integer, intent(in) :: image(WIDTH, HEIGHT), wave(:, 0:), frames(:)
    integer, intent(inout) :: pattern(:,:,:)
    integer :: planes(WIDTH, 0:7), masks(32), numbers(32), n, i, x, k, p, most, rest, mask, found, u, w
    most = 0
    do while (ishft(size(wave, dim=2) - 1, -most - 1) > 0)
      most = most + 1
    end do
    do n = 1, WORDS
      planes(:, 0:most) = 0
      do i = 32 * n - 31, 32 * n
        do x = 1, WIDTH
          k = image(x, i)
          do p = 0, most
            planes(x, p) = ior(ishft(planes(x, p), 1), iand(ishft(k, -p), 1))
          end do
        end do
      end do
      do x = 1, WIDTH
        rest = -1                              ! which numbers are there, and where
        found = 0
        do while (rest /= 0)
          i = trailz(rest)
          mask = rest
          k = 0
          do p = 0, most
            if (btest(planes(x, p), i)) then
              mask = iand(mask, planes(x, p))
              k = ibset(k, p)
            else
              mask = iand(mask, not(planes(x, p)))
            end if
          end do
          found = found + 1
          masks(found) = mask
          numbers(found) = k
          rest = iand(rest, not(mask))
        end do
        do u = 1, size(frames)
          w = 0
          do i = 1, found
            if (wave(frames(u), numbers(i)) /= 0) w = ior(w, masks(i))
          end do
          pattern(n, WIDTH + 1 - x, u) = w
        end do
      end do
    end do
  end subroutine patterns

  subroutine paper_pins(ok)                    ! a test: does every pin follow? Without the high voltages
    logical, intent(out) :: ok
    integer, parameter :: PINS(16) = [8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 4, 19, 35, 37, 40]
    character(len=4), parameter :: NAMES(16) = [character(len=4) :: 'D0', 'D1', 'D2', 'D3', 'D4', 'D5', 'D6', 'D7', 'XCL', 'XLE', &
      'XOE', 'XSTL', 'MODE', 'SPV', 'BORD', 'CKV']
    integer, pointer :: inputs1
    integer :: k, b, seen(2), was
    inputs1 => pointer_to(GPIO + 104)
    ok = .true.
    do k = 1, size(PINS)
      b = ibset(0, mod(PINS(k), 32))
      if (PINS(k) < 32) then
        was = iand(out, b)
        set = b
        call pause(20 * per_us)
        seen(1) = merge(1, 0, iand(inputs, b) /= 0)
        clear = b
        call pause(20 * per_us)
        seen(2) = merge(1, 0, iand(inputs, b) /= 0)
        if (was /= 0) set = b
      else
        set1 = b
        call pause(20 * per_us)
        seen(1) = merge(1, 0, iand(inputs1, b) /= 0)
        clear1 = b
        call pause(20 * per_us)
        seen(2) = merge(1, 0, iand(inputs1, b) /= 0)
      end if
      if (seen(1) /= 1 .or. seen(2) /= 0) ok = .false.
      write(*, '(a,i3,2a,2(i0,1x),a)') 'pin ', PINS(k), ' ', NAMES(k) // ': ', seen, &
        trim(merge('ok   ', 'WRONG', seen(1) == 1 .and. seen(2) == 0))
    end do
    set1 = ibset(0, SPV)
  end subroutine paper_pins

  ! The light in front of the paper: cold white at pin 6, warm white at pin 7, both switched 19500 times per second by the PWM
  ! device LEDC0, that goes on alone. brightness, warmth: 0 to 100; both colors together at 50. The maker allows not more than
  ! 10 % of the time for each color, so 100 is that here, too. What the device really does is read back; otherwise it goes off
  subroutine paper_light(brightness, warmth, ok)
    integer, intent(in) :: brightness, warmth
    logical, intent(out) :: ok
    integer, parameter :: LEDC = int(z'20392000'), CLOCKS = int(z'20587148'), MEMORY = int(z'20586208')
    integer, parameter :: PINS(2) = [6, 7], MOST = 102               ! of 1024
    integer :: duty(2), k, at, b, w
    integer, pointer :: r
    b = max(0, min(100, brightness))
    w = max(0, min(100, warmth))
    duty = MOST * b * [min(100, 2 * (100 - w)), min(100, 2 * w)] / 10000
    if (.not. light_ready) then
      do k = 1, 2
        clear = ibset(0, PINS(k))              ! dark until the device has the pins
        call change(GPIO + int(z'AF4') + 4 * PINS(k), int(z'FFF'), 256 + 1024)
        call change(IOMUX + 4 * PINS(k), int(z'7FFF'), int(z'1800'))
        call change(GPIO + int(z'34'), 0, ibset(0, PINS(k)))
      end do
      call change(LP_SYS + int(z'1C4'), int(z'C0C0'), 0)             ! not held from a sleep
      call change(CLOCKS, 0, 1)
      call change(CLOCKS, 0, 2)                ! reset
      call change(CLOCKS, 2 + 24, 0)           ! the crystal, 40 MHz
      call change(CLOCKS, 0, 32)
      call change(MEMORY, 4, 8)                ! its memory is on
      call change(LEDC + int(z'178'), 0, 1)    ! timer 0: 10 bits, 40 MHz / 2 / 1024
      call change(LEDC + int(z'174'), 0, 3)
      call change(LEDC + int(z'170'), 0, 12)
      r => pointer_to(LEDC + int(z'A0'))
      r = 10 + 512 * 32
      r = 10 + 512 * 32 + ibset(0, 26)
      light_ready = .true.
    end if
    ok = .true.
    do k = 1, 2
      at = LEDC + 20 * (k - 1)
      r => pointer_to(LEDC + int(z'400') + 64 * (k - 1))             ! no gradual change
      r = 3 + ibset(0, 21)
      r => pointer_to(LEDC + int(z'100') + 4 * (k - 1))
      r = 1
      r => pointer_to(at + 4)
      r = 0
      r => pointer_to(at + 8)
      r = 16 * duty(k)
      call change(at, 0, 4)                    ! output on, timer 0
      r => pointer_to(at + 12)
      r = ibset(0, 31)
      call change(at, 0, 16)
    end do
    call sleep_ms(2)
    do k = 1, 2
      r => pointer_to(LEDC + 20 * (k - 1) + 16)
      light_seen(k) = r / 16
      if (light_seen(k) /= duty(k)) ok = .false.
    end do
    do k = 1, 2                                ! 126, 127: the outputs of the device; 256: the register of the pin, that is 0
      call change(GPIO + int(z'AF4') + 4 * PINS(k), 511, merge(125 + k, 256, ok .and. duty(k) > 0))
    end do
    if (.not. ok) write(paper_error, '(a,4(1x,i0))') 'the light does not do what it shall:', duty, light_seen
  end subroutine paper_light

  subroutine paper_report()                    ! what was found and measured
    write(*, '(a,z2.2,2a)') 'pins: TCA9555 at ', expander, ', high voltages: ', &
      trim(merge('TPS65185', 'SY7636A ', chip == TPS)) // ' '
    write(*, '(a,z8.8,a,i0,a,i0,a,i0,a)') 'status ', status, ', reading the pins: ', per_us, ' per microsecond, one frame: ', &
      frame_us, ' microseconds, preparing: ', prepare_ms, ' ms'
  end subroutine paper_report

  subroutine paper_text(image, x, y, text, size, level)
    integer, intent(inout) :: image(WIDTH, HEIGHT)
    integer, intent(in) :: x, y, size, level   ! x, y: left upper corner
    character(len=*), intent(in) :: text
    integer :: k, c, i, j, x0, y0
    do k = 1, len(text)
      c = iachar(text(k:k))
      if (c < 32 .or. c > 126) cycle
      do j = 0, 7
        do i = 0, 7
          if (.not. btest(dots(j + 1, c), i)) cycle
          x0 = x + ((k - 1) * 8 + i) * size
          y0 = y + j * size
          if (x0 < 1 .or. y0 < 1 .or. x0 + size - 1 > WIDTH .or. y0 + size - 1 > HEIGHT) cycle
          image(x0:x0+size-1, y0:y0+size-1) = level
        end do
      end do
    end do
  end subroutine paper_text
end module eink4
