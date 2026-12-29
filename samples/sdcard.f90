! The microSD card of the M5Stack CoreP4X: reads and writes the files of a card with FAT32 (up to 32 GB).
!
!   call power_on(ok)                          ! only without the screen; screen_start does the same
!   call card_start(ok, message)               ! again after another card was put in
!   call open_directory('/music', d, ok)
!   do while (next_entry(d, f));  print *, f%name, f%bytes, f%directory;  end do
!   call open_card_file('/hello.txt', f, ok)
!   call read_card(f, words, n)                ! the next n bytes in words (4 in each); a multiple of 512 except at the end; 0: end
!   call copy_from_card('/data.txt', 'data.txt', ok)       ! then open(newunit=u, file='data.txt') etc. as usual, in memory
!   call save_card_file('/new.txt', words, bytes, ok, message)     ! a whole file, new or in place of the old one
!   call delete_card_file('/new.txt', ok, message);  call make_directory('/new', ok, message)
!
! Writing: first the contents go to free places of the card, then the table of the clusters (FAT), then the entry in the
! directory; only then the old contents become free. If the power fails, there is the old file or the new one, at worst some
! space is lost. Everything that was written is read again and compared.
!
! The card is connected with 4 lines (SPI). First these are moved one by one by the program, that always works; then the
! SPI unit of the chip reads the same place, and if the result is the same, it does the work from now on (20 MHz).
! Only one task may use the module at a time. Names with other characters than those of ASCII have ? there, which fits to
! every character when a file is opened. enfor -esp32p4 -o program samples/corep4x.f90 samples/sdcard.f90 program.f90
module sdcard
  use corep4x, only: peek, poke, change, delay
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: card_start, card_file, card_directory, open_directory, next_entry, open_card_file, read_card, copy_from_card, &
    card_mb, card_fast, read_sectors, card_label, save_card_file, delete_card_file, make_directory

  integer, parameter :: GPIO = int(z'500E0000'), IOMUX = int(z'500E1000'), CLOCKS = int(z'500E6000'), SPI = int(z'500D0000')
  integer, parameter :: MOSI = 7, MISO = 8, CLK = 10, CS = 50

  type :: place_t                              ! of an entry of a directory
    integer :: cluster = 0, sector = 0, entry = 0
  end type place_t
  type :: card_file
    character(len=64) :: name = ' '
    logical :: directory = .false.
    integer :: bytes = 0
    integer :: left = 0, cluster = 0, sector = 0                 ! the next one to be read
    integer :: first = 0                                         ! cluster
    type(place_t) :: from, to                                    ! its entries, the last one has the short name
  end type card_file
  type :: card_directory
    integer :: cluster = 0, sector = 0, entry = 0
    integer :: words(128) = 0
  end type card_directory

  integer, parameter :: DAY = (2027 - 1980) * 512 + 32 + 1       ! of all files that are written: there is no clock
  logical :: ready = .false., blocks = .false., card_fast = .false., slow = .true.
  integer :: card_mb = 0
  character(len=11) :: card_label = ' '
  integer :: crc_table(0:255) = 0
  integer :: per_cluster = 0, fat_first = 0, data_first = 0, root = 0, clusters = 0, fat_sector = -1, fat_words(128) = 0
  integer :: fats = 0, fat_size = 0, info_sector = 0, next_free = 2
  logical :: fat_changed = .false., counted = .true.

contains

  ! ---- bytes to and from the card
  subroutine select(on)
    logical, intent(in) :: on
    integer :: b
    call poke(GPIO + merge(int(z'18'), int(z'14'), on), ibset(0, CS - 32))
    if (.not. on) b = byte(255)                ! the card lets the line go
  end subroutine select

  integer function byte(v)                     ! sends one, at the same time one arrives
    integer, intent(in) :: v
    integer :: k
    if (card_fast) then
      call poke(SPI + int(z'98'), v)
      call spi_run(1)
      byte = iand(peek(SPI + int(z'98')), 255)
      return
    end if
    byte = 0
    do k = 7, 0, -1
      call poke(GPIO + merge(8, 12, btest(v, k)), ibset(0, MOSI))
      if (slow) call delay(2)
      call poke(GPIO + 8, ibset(0, CLK))
      if (slow) call delay(2)
      if (btest(peek(GPIO + int(z'3C')), MISO)) byte = ibset(byte, k)
      call poke(GPIO + 12, ibset(0, CLK))
    end do
  end function byte

  subroutine spi_run(bytes)                    ! up to 64 of W0 to W15, what arrives comes to the same place
    integer, intent(in) :: bytes
    integer :: k
    call poke(SPI + int(z'1C'), 8 * bytes - 1)
    call change(SPI + int(z'30'), 0, int(z'60000000'))            ! empty queues
    call change(SPI + int(z'30'), int(z'60000000'), 0)
    call poke(SPI, ibset(0, 23))               ! take the new values
    do k = 1, 100000
      if (.not. btest(peek(SPI), 23)) exit
    end do
    call poke(SPI, ibset(0, 24))
    do k = 1, 100000
      if (.not. btest(peek(SPI), 24)) exit
    end do
  end subroutine spi_run

  subroutine spi_prepare()
    call change(CLOCKS + int(z'18'), 0, 1)
    call change(CLOCKS + int(z'1C'), 0, ibset(0, 19))
    call change(CLOCKS + int(z'C8'), 0, ibset(0, 7))
    call change(CLOCKS + int(z'C8'), ibset(0, 7), 0)
    call change(CLOCKS + int(z'80'), int(z'1FFFFF'), int(z'100008'))        ! the quartz with 40 MHz, not divided
    call poke(SPI + int(z'E0'), 0)
    call poke(SPI + int(z'10'), int(z'18000001'))                 ! both directions at the same time, nothing else
    call poke(SPI + int(z'14'), 0)
    call poke(SPI + int(z'18'), 0)
    call poke(SPI + int(z'30'), int(z'180000'))
    call poke(SPI + int(z'20'), int(z'3F'))                       ! its own selection lines are not used
    call poke(SPI + int(z'0C'), int(z'1001'))                     ! a half: 20 MHz
    call poke(GPIO + int(z'158') + 4 * 54, 128 + MISO)            ! input 54 of the unit comes from this pin
  end subroutine spi_prepare

  subroutine pins_to(unit)                     ! who moves the lines?
    logical, intent(in) :: unit
    call poke(GPIO + int(z'558') + 4 * MOSI, 1024 + merge(55, 256, unit))
    call poke(GPIO + int(z'558') + 4 * CLK, 1024 + merge(53, 256, unit))
  end subroutine pins_to

  subroutine receive(words)                    ! 512 bytes
    integer, intent(out) :: words(128)
    integer :: k, j
    if (card_fast) then
      do k = 0, 7
        do j = 0, 15
          call poke(SPI + int(z'98') + 4 * j, -1)
        end do
        call spi_run(64)
        do j = 0, 15
          words(16 * k + j + 1) = peek(SPI + int(z'98') + 4 * j)
        end do
      end do
    else
      do k = 1, 128
        j = byte(255)
        j = ior(j, ishft(byte(255), 8))
        j = ior(j, ishft(byte(255), 16))
        words(k) = ior(j, ishft(byte(255), 24))
      end do
    end if
  end subroutine receive

  ! ---- the card
  integer function command(number, argument) result(r)            ! the first byte of the answer, 255: none
    integer, intent(in) :: number, argument
    integer :: b(5), k, j, crc
    b(1) = 64 + number
    do k = 1, 4
      b(k+1) = iand(ishft(argument, 8 * k - 32), 255)
    end do
    crc = 0
    r = byte(255)
    do k = 1, 5
      r = byte(b(k))
      do j = 7, 0, -1
        crc = 2 * crc
        if (btest(b(k), j) .neqv. btest(crc, 7)) crc = ieor(crc, 9)
        crc = iand(crc, 127)
      end do
    end do
    r = byte(2 * crc + 1)
    if (number == 12) r = byte(255)            ! one that says nothing
    do k = 1, 10
      r = byte(255)
      if (r < 128) exit
    end do
  end function command

  integer function application(number, argument)
    integer, intent(in) :: number, argument
    application = command(55, 0)
    application = command(number, argument)
  end function application

  logical function token()                     ! waits for the start of a block, at most 0.3 s
    integer(int64) :: t0, t, rate
    integer :: r
    call system_clock(t0, rate)
    do
      r = byte(255)
      if (r /= 255) exit
      call system_clock(t)
      if (t - t0 > 3 * rate / 10) exit
    end do
    token = r == 254
  end function token

  logical function correct(words)              ! compares with the check sum that follows
    integer, intent(in) :: words(128)
    integer :: crc, k, j
    crc = 0
    do k = 1, 128
      do j = 0, 24, 8
        crc = ieor(iand(ishft(crc, 8), 65535), crc_table(ieor(ishft(crc, -8), iand(ishft(words(k), -j), 255))))
      end do
    end do
    k = byte(255)
    correct = ior(ishft(k, 8), byte(255)) == crc
  end function correct

  subroutine read_sectors(first, count, words, ok)
    integer, intent(in) :: first, count
    integer, intent(out) :: words(128, count)
    logical, intent(out) :: ok
    integer :: again, k, place, r
    place = first
    if (.not. blocks) place = 512 * first
    do again = 1, 3
      call select(.true.)
      ok = command(merge(18, 17, count > 1), place) == 0
      do k = 1, count
        if (ok) ok = token()
        if (.not. ok) exit
        call receive(words(:, k))
        ok = correct(words(:, k))
      end do
      if (count > 1) then
        r = command(12, 0)
        do k = 1, 100000                       ! until it is ready
          if (byte(255) == 255) exit
        end do
      end if
      call select(.false.)
      if (ok) return
    end do
  end subroutine read_sectors

  ! ---- writing
  subroutine transmit(words)                   ! 512 bytes and the check sum
    integer, intent(in) :: words(128)
    integer :: k, j, crc, r
    if (card_fast) then
      do k = 0, 7
        do j = 0, 15
          call poke(SPI + int(z'98') + 4 * j, words(16 * k + j + 1))
        end do
        call spi_run(64)
      end do
    else
      do k = 1, 128
        do j = 0, 24, 8
          r = byte(iand(ishft(words(k), -j), 255))
        end do
      end do
    end if
    crc = 0
    do k = 1, 128
      do j = 0, 24, 8
        crc = ieor(iand(ishft(crc, 8), 65535), crc_table(ieor(ishft(crc, -8), iand(ishft(words(k), -j), 255))))
      end do
    end do
    r = byte(ishft(crc, -8))
    r = byte(iand(crc, 255))
  end subroutine transmit

  logical function finished()                  ! the card is not busy any more; at most 1 s
    integer(int64) :: t0, t, rate
    call system_clock(t0, rate)
    do
      finished = byte(255) == 255
      if (finished) exit
      call system_clock(t)
      if (t - t0 > rate) exit
    end do
  end function finished

  subroutine write_sectors(first, count, words, ok)
    integer, intent(in) :: first, count, words(128, count)
    logical, intent(out) :: ok
    integer :: again, k, place, r, now(128)
    logical :: more
    place = first
    if (.not. blocks) place = 512 * first
    do again = 1, 3
      call select(.true.)
      ok = command(merge(25, 24, count > 1), place) == 0
      if (ok) then
        r = byte(255)
        do k = 1, count
          r = byte(merge(252, 254, count > 1))
          call transmit(words(:, k))
          r = iand(byte(255), 31)
          more = finished()
          ok = r == 5 .and. more
          if (.not. ok) exit
        end do
        if (count > 1) then
          r = byte(253)                        ! no more
          r = byte(255)
          more = finished()
          ok = ok .and. more
        end if
      end if
      call select(.false.)
      if (ok) then                             ! did the card take it without an error?
        call select(.true.)
        ok = command(13, 0) == 0
        if (ok) ok = byte(255) == 0
        call select(.false.)
      end if
      do k = 1, count
        if (.not. ok) exit
        call read_sectors(first + k - 1, 1, now, ok)
        if (ok) ok = all(now == words(:, k))
      end do
      if (ok) return
    end do
  end subroutine write_sectors

  subroutine identify(ok, message)
    logical, intent(out) :: ok
    character(len=*), intent(out) :: message
    integer :: k, r, b(16)
    logical :: new
    integer(int64) :: t0, t, rate
    ok = .false.
    message = 'there is no card'
    call poke(GPIO + int(z'14'), ibset(0, CS - 32))               ! high, then outputs
    call poke(GPIO + 8, ibset(0, MOSI))
    call poke(GPIO + 12, ibset(0, CLK))
    call pins_to(.false.)
    call poke(GPIO + int(z'558') + 4 * CS, 1024 + 256)
    call poke(IOMUX + 4 + 4 * MOSI, int(z'1A00'))
    call poke(IOMUX + 4 + 4 * CLK, int(z'1A00'))
    call poke(IOMUX + 4 + 4 * CS, int(z'1A00'))
    call poke(IOMUX + 4 + 4 * MISO, int(z'1B00'))                 ! with a resistor to 3.3 V
    call poke(GPIO + int(z'24'), ior(ibset(0, MOSI), ibset(0, CLK)))
    call poke(GPIO + int(z'30'), ibset(0, CS - 32))
    call poke(GPIO + int(z'28'), ibset(0, MISO))
    slow = .true.
    card_fast = .false.
    call delay(2000)
    do k = 1, 20                               ! it wakes up
      r = byte(255)
    end do
    do k = 1, 20
      call select(.true.)
      r = command(0, 0)
      call select(.false.)
      if (r == 1) exit
      call delay(10000)
    end do
    if (r /= 1) return
    message = 'the card does not answer as expected'
    call select(.true.)
    r = command(8, int(z'1AA'))
    new = r == 1
    if (new) then
      do k = 1, 4
        b(k) = byte(255)
      end do
      if (b(4) /= int(z'AA')) return
    end if
    call select(.false.)
    call system_clock(t0, rate)
    do
      call select(.true.)
      r = application(41, merge(int(z'40000000'), 0, new))
      call select(.false.)
      if (r == 0) exit
      call system_clock(t)
      if (t - t0 > 2 * rate) return
      call delay(5000)
    end do
    blocks = .false.
    call select(.true.)
    if (new) then
      if (command(58, 0) /= 0) return
      do k = 1, 4
        b(k) = byte(255)
      end do
      blocks = btest(b(1), 6)
    end if
    if (.not. blocks) r = command(16, 512)
    call select(.false.)
    slow = .false.
    card_mb = 0
    call select(.true.)
    if (command(9, 0) == 0) then
      if (token()) then
        do k = 1, 16
          b(k) = byte(255)
        end do
        k = byte(255)
        k = byte(255)
        if (b(1) / 64 == 1) card_mb = (iand(b(8), 63) * 65536 + b(9) * 256 + b(10) + 1) / 2
      end if
    end if
    call select(.false.)
    ok = .true.
  end subroutine identify

  subroutine card_start(ok, message)
    logical, intent(out) :: ok
    character(len=*), intent(out) :: message
    integer :: k, j, c, first(128), second(128)
    ready = .false.
    fat_sector = -1
    do k = 0, 255
      c = ishft(k, 8)
      do j = 1, 8
        c = merge(ieor(2 * c, int(z'1021')), 2 * c, btest(c, 15))
        c = iand(c, 65535)
      end do
      crc_table(k) = c
    end do
    call identify(ok, message)
    if (.not. ok) return
    call read_sectors(0, 1, first, ok)
    if (.not. ok) then
      message = 'the card cannot be read'
      return
    end if
    call spi_prepare()                         ! can the SPI unit do the same?
    call pins_to(.true.)
    card_fast = .true.
    call read_sectors(0, 1, second, ok)
    if (ok) ok = all(first == second)
    if (.not. ok) then                         ! no: from the beginning, by hand
      call pins_to(.false.)
      call identify(ok, message)
      if (.not. ok) return
    end if
    call find_volume(first, ok, message)
    ready = ok
  end subroutine card_start

  ! ---- FAT32
  integer function at(words, place, bytes)     ! a number in a sector
    integer, intent(in) :: words(128), place, bytes
    integer :: k, p
    at = 0
    do k = 0, bytes - 1
      p = place + k
      at = ior(at, ishft(iand(ishft(words(p/4+1), -8 * mod(p, 4)), 255), 8 * k))
    end do
  end function at

  subroutine find_volume(sector0, ok, message)
    integer, intent(in) :: sector0(128)
    logical, intent(out) :: ok
    character(len=*), intent(out) :: message
    integer :: s(128), start, k, kind, total
    s = sector0
    start = 0
    ok = .false.
    message = 'the card has no volume with FAT32'
    if (at(s, 510, 2) /= int(z'AA55')) return
    if (.not. is_boot(s)) then                 ! a table with 4 parts of the card
      do k = 0, 3
        kind = at(s, 450 + 16 * k, 1)
        if (kind == 11 .or. kind == 12) start = at(s, 454 + 16 * k, 4)
        if (kind == 7 .and. start == 0) message = 'exFAT or NTFS: only FAT32 can be read'
        if (start /= 0) exit
      end do
      if (start == 0) return
      call read_sectors(start, 1, s, ok)
      if (.not. ok) return
      ok = .false.
      if (.not. is_boot(s)) return
    end if
    message = 'only FAT32 can be read, not FAT12 or FAT16'
    if (at(s, 17, 2) /= 0 .or. at(s, 22, 2) /= 0) return
    message = 'sectors with more than 512 bytes'
    if (at(s, 11, 2) /= 512) return
    per_cluster = at(s, 13, 1)
    total = at(s, 32, 4)
    fat_first = start + at(s, 14, 2)
    fats = at(s, 16, 1)
    fat_size = at(s, 36, 4)
    info_sector = start + at(s, 48, 2)
    counted = .true.
    next_free = 2
    fat_changed = .false.
    data_first = fat_first + fats * fat_size
    root = at(s, 44, 4)
    clusters = (total - (data_first - start)) / per_cluster
    do k = 1, 11
      card_label(k:k) = achar(at(s, 70 + k, 1))
    end do
    ok = .true.
    message = 'FAT32'
  end subroutine find_volume

  logical function is_boot(s)
    integer, intent(in) :: s(128)
    is_boot = (at(s, 0, 1) == int(z'EB') .or. at(s, 0, 1) == int(z'E9')) .and. at(s, 11, 2) == 512 .and. at(s, 13, 1) > 0 &
              .and. at(s, 16, 1) > 0
  end function is_boot

  integer function next_cluster(c)             ! 0: there is none
    integer, intent(in) :: c
    integer :: n
    logical :: ok
    next_cluster = 0
    call need_fat(c, ok)
    if (.not. ok) return
    n = iand(fat_words(mod(c, 128) + 1), int(z'0FFFFFFF'))
    if (n >= 2 .and. n < clusters + 2) next_cluster = n
  end function next_cluster

  subroutine need_fat(c, ok)                   ! the sector of the table with cluster c
    integer, intent(in) :: c
    logical, intent(out) :: ok
    integer :: n
    n = fat_first + c / 128
    ok = .true.
    if (n == fat_sector) return
    if (fat_changed) call write_fat(ok)
    if (.not. ok) return
    call read_sectors(n, 1, fat_words, ok)
    fat_sector = merge(n, -1, ok)
  end subroutine need_fat

  subroutine write_fat(ok)                     ! all copies
    logical, intent(out) :: ok
    integer :: k
    logical :: one
    ok = .true.
    if (.not. fat_changed) return
    do k = 0, fats - 1
      call write_sectors(fat_sector + k * fat_size, 1, fat_words, one)
      ok = ok .and. one
    end do
    fat_changed = .false.
    if (.not. ok) fat_sector = -1
  end subroutine write_fat

  subroutine set_fat(c, value, ok)
    integer, intent(in) :: c, value
    logical, intent(out) :: ok
    call need_fat(c, ok)
    if (.not. ok) return
    fat_words(mod(c, 128) + 1) = ior(iand(fat_words(mod(c, 128) + 1), not(int(z'0FFFFFFF'))), value)
    fat_changed = .true.
  end subroutine set_fat

  integer function new_cluster(before)         ! behind the cluster `before` or 0; 0: the card is full
    integer, intent(in) :: before
    integer :: k, c
    logical :: ok
    new_cluster = 0
    c = next_free
    do k = 1, clusters
      if (c < 2 .or. c >= clusters + 2) c = 2
      call need_fat(c, ok)
      if (.not. ok) return
      if (iand(fat_words(mod(c, 128) + 1), int(z'0FFFFFFF')) == 0) exit
      c = c + 1
    end do
    if (k > clusters) return
    call set_fat(c, int(z'0FFFFFFF'), ok)      ! the last one
    if (ok .and. before /= 0) call set_fat(before, c, ok)
    if (.not. ok) return
    next_free = c + 1
    new_cluster = c
  end function new_cluster

  subroutine free_chain(first, ok)
    integer, intent(in) :: first
    logical, intent(out) :: ok
    integer :: c, n, k
    logical :: one
    ok = .true.
    c = first
    do k = 1, clusters
      if (c < 2) exit
      n = next_cluster(c)
      call set_fat(c, 0, ok)
      if (.not. ok) exit
      next_free = min(next_free, c)
      c = n
    end do
    call write_fat(one)
    ok = ok .and. one
  end subroutine free_chain

  subroutine forget_count(ok)                  ! the number of free clusters on the card is not kept up to date: unknown
    logical, intent(out) :: ok
    integer :: s(128)
    ok = .true.
    if (.not. counted) return
    call read_sectors(info_sector, 1, s, ok)
    if (.not. ok) return
    if (s(1) == int(z'41615252') .and. s(122) == int(z'61417272') .and. s(123) /= -1) then
      s(123) = -1
      call write_sectors(info_sector, 1, s, ok)
    end if
    counted = .not. ok
  end subroutine forget_count

  integer function sector_of(c)
    integer, intent(in) :: c
    sector_of = data_first + (c - 2) * per_cluster
  end function sector_of

  logical function next_entry(d, f)            ! without those for the volume, . and ..
    type(card_directory), intent(inout) :: d
    type(card_file), intent(out) :: f
    character(len=64) :: long
    character(len=12) :: short
    integer :: p, kind, k, c, n, i
    logical :: ok
    type(place_t) :: here, start
    integer, parameter :: PLACES(13) = [1, 3, 5, 7, 9, 14, 16, 18, 20, 22, 24, 28, 30]
    next_entry = .false.
    long = ' '
    start = place_t()
    do while (d%cluster /= 0)
      if (d%entry == 0) then
        call read_sectors(sector_of(d%cluster) + d%sector, 1, d%words, ok)
        if (.not. ok) return
      end if
      here = place_t(d%cluster, d%sector, d%entry)
      p = 32 * d%entry
      d%entry = d%entry + 1
      if (d%entry == 16) then
        d%entry = 0
        d%sector = d%sector + 1
        if (d%sector == per_cluster) then
          d%sector = 0
          d%cluster = next_cluster(d%cluster)
        end if
      end if
      c = at(d%words, p, 1)
      if (c == 0) then                         ! the end
        d%cluster = 0
        return
      end if
      kind = at(d%words, p + 11, 1)
      if (c == 229) then                       ! a deleted one
        long = ' '
      else if (kind == 15) then                ! a part of a long name, the last one comes first
        if (btest(c, 6)) then
          long = ' '
          start = here
        end if
        n = 13 * (iand(c, 31) - 1)
        do k = 1, 13
          c = at(d%words, p + PLACES(k), 2)
          if (c == 0) exit
          if (n + k > len(long)) exit
          if (c < 32 .or. c > 126) c = 63
          long(n+k:n+k) = achar(c)
        end do
      else if (btest(kind, 3) .or. c == 46) then
        long = ' '
      else
        short = ' '
        n = 0
        do k = 0, 10
          c = at(d%words, p + k, 1)
          if (k == 8 .and. c /= 32) then
            n = n + 1
            short(n:n) = '.'
          end if
          if (c == 32) cycle
          if (c < 32 .or. c > 126) c = 63
          i = at(d%words, p + 12, 1)           ! Windows: written in small letters
          if (c >= 65 .and. c <= 90 .and. btest(i, merge(3, 4, k < 8))) c = c + 32
          n = n + 1
          short(n:n) = achar(c)
        end do
        f%name = long
        if (long == ' ') f%name = short
        f%directory = btest(kind, 4)
        f%bytes = at(d%words, p + 28, 4)
        f%left = f%bytes
        f%cluster = ior(ishft(iand(at(d%words, p + 20, 2), 4095), 16), at(d%words, p + 26, 2))
        f%first = f%cluster
        f%to = here
        f%from = here
        if (long /= ' ') f%from = start
        next_entry = .true.
        return
      end if
    end do
  end function next_entry

  logical function same_name(a, b)             ! b may have ?
    character(len=*), intent(in) :: a, b
    integer :: k
    same_name = .false.
    if (len_trim(a) /= len_trim(b)) return
    do k = 1, len_trim(a)
      if (b(k:k) /= '?' .and. small(a(k:k)) /= small(b(k:k))) return
    end do
    same_name = .true.
  end function same_name

  character(len=1) function small(c)
    character(len=1), intent(in) :: c
    small = c
    if (c >= 'A' .and. c <= 'Z') small = achar(iachar(c) + 32)
  end function small

  subroutine walk(path, f, ok)                 ! from the root; / between the names, .. is one step back
    character(len=*), intent(in) :: path
    type(card_file), intent(out) :: f
    logical, intent(out) :: ok
    type(card_directory) :: d
    integer :: from, to, before(20), depth
    ok = ready
    f%directory = .true.
    f%cluster = root
    depth = 0
    from = 1
    do while (ok .and. from <= len_trim(path))
      to = index(path(from:), '/')
      if (to == 0) to = len_trim(path) - from + 2
      to = from + to - 2                       ! the last character of the name
      if (to < from .or. path(from:to) == '.') then
        continue
      else if (path(from:to) == '..') then
        f = card_file()
        f%directory = .true.
        f%cluster = root
        if (depth > 0) f%cluster = before(depth)
        depth = max(0, depth - 1)
      else
        ok = f%directory .and. depth < size(before)
        if (.not. ok) return
        depth = depth + 1
        before(depth) = f%cluster
        d = card_directory()
        d%cluster = f%cluster
        ok = .false.
        do while (next_entry(d, f))
          ok = same_name(f%name, path(from:to))
          if (ok) exit
        end do
      end if
      from = to + 2
    end do
  end subroutine walk

  subroutine open_directory(path, d, ok)
    character(len=*), intent(in) :: path
    type(card_directory), intent(out) :: d
    logical, intent(out) :: ok
    type(card_file) :: f
    call walk(path, f, ok)
    if (ok) ok = f%directory
    if (ok) d%cluster = f%cluster
  end subroutine open_directory

  subroutine open_card_file(path, f, ok)
    character(len=*), intent(in) :: path
    type(card_file), intent(out) :: f
    logical, intent(out) :: ok
    call walk(path, f, ok)
    if (ok) ok = .not. f%directory
  end subroutine open_card_file

  subroutine read_card(f, words, bytes)        ! -1: it cannot be read
    type(card_file), intent(inout) :: f
    integer, intent(out) :: words(:)           ! a multiple of 128
    integer, intent(out) :: bytes
    integer :: n, room
    logical :: ok
    bytes = 0
    room = size(words) / 128
    do while (room > 0 .and. f%left /= 0 .and. f%cluster /= 0)
      n = min(room, per_cluster - f%sector, 64)
      if (f%left > 0) n = min(n, (f%left - 1) / 512 + 1)          ! more than 2 GB: negative
      call read_sectors(sector_of(f%cluster) + f%sector, n, words(bytes/4+1:bytes/4+128*n), ok)
      if (.not. ok) then
        bytes = -1
        return
      end if
      f%sector = f%sector + n
      if (f%sector == per_cluster) then
        f%sector = 0
        f%cluster = next_cluster(f%cluster)
      end if
      if (f%left > 0 .and. f%left <= 512 * n) then
        bytes = bytes + f%left
        f%left = 0
      else
        bytes = bytes + 512 * n
        f%left = f%left - 512 * n
      end if
      room = room - n
    end do
  end subroutine read_card

  ! ---- changes in directories
  subroutine put_bytes(words, place, bytes, value)
    integer, intent(inout) :: words(128)
    integer, intent(in) :: place, bytes, value
    integer :: k, p, s
    do k = 0, bytes - 1
      p = place + k
      s = 8 * mod(p, 4)
      words(p/4+1) = ior(iand(words(p/4+1), not(ishft(255, s))), ishft(iand(ishft(value, -8 * k), 255), s))
    end do
  end subroutine put_bytes

  subroutine split(path, directory, name)
    character(len=*), intent(in) :: path
    character(len=*), intent(out) :: directory, name
    integer :: k
    k = index(trim(path), '/', back=.true.)
    directory = path(1:k)
    name = path(k+1:)
  end subroutine split

  logical function good_name(name)
    character(len=*), intent(in) :: name
    integer :: k, n
    n = len_trim(name)
    good_name = .false.
    if (n == 0 .or. n > 64 .or. name(1:1) == ' ') return
    if (name(n:n) == '.') return
    do k = 1, n
      if (iachar(name(k:k)) < 32 .or. iachar(name(k:k)) > 126 .or. index('"*/:<>?\|', name(k:k)) > 0) return
    end do
    good_name = .true.
  end function good_name

  ! the name for old programs, 8 and 3 characters; flags: how it is written in small letters; long: this is not the whole name
  subroutine short_name(name, short, flags, long)
    character(len=*), intent(in) :: name
    character(len=11), intent(out) :: short
    integer, intent(out) :: flags
    logical, intent(out) :: long
    integer :: k, n, dot, c, base, ext, part
    logical :: large(2), little(2)
    short = ' '
    flags = 0
    n = len_trim(name)
    dot = index(name(1:n), '.', back=.true.)
    if (dot <= 1) dot = n + 1
    long = dot > 9 .or. n - dot > 3
    base = 0
    ext = 0
    large = .false.
    little = .false.
    do k = 1, n
      c = iachar(name(k:k))
      if (k == dot) cycle
      part = merge(1, 2, k < dot)
      if (c >= 97 .and. c <= 122) then
        little(part) = .true.
        c = c - 32
      else if (c >= 65 .and. c <= 90) then
        large(part) = .true.
      else if (c == 32 .or. c == 46) then
        long = .true.
        cycle
      else if (index('+,;=[]', achar(c)) > 0) then
        long = .true.
        c = 95
      end if
      if (part == 1 .and. base < 8) then
        base = base + 1
        short(base:base) = achar(c)
      else if (part == 2 .and. ext < 3) then
        ext = ext + 1
        short(8+ext:8+ext) = achar(c)
      end if
    end do
    if (any(large .and. little)) long = .true.
    if (base == 0) then
      short(1:1) = '_'
      long = .true.
    end if
    if (little(1)) flags = 8
    if (little(2)) flags = flags + 16
    if (long) flags = 0
  end subroutine short_name

  logical function short_exists(cluster, short)
    integer, intent(in) :: cluster
    character(len=11), intent(in) :: short
    integer :: c, s, e, k, w(128)
    logical :: ok
    short_exists = .true.                      ! also if it cannot be read
    c = cluster
    do while (c /= 0)
      do s = 0, per_cluster - 1
        call read_sectors(sector_of(c) + s, 1, w, ok)
        if (.not. ok) return
        do e = 0, 15
          if (at(w, 32 * e, 1) == 0) then
            short_exists = .false.
            return
          end if
          if (at(w, 32 * e + 11, 1) == 15) cycle
          do k = 1, 11
            if (at(w, 32 * e + k - 1, 1) /= iachar(short(k:k))) exit
          end do
          if (k > 11) return
        end do
      end do
      c = next_cluster(c)
    end do
    short_exists = .false.
  end function short_exists

  subroutine step(p, more, ok)                 ! to the next entry; more: the directory may become longer
    type(place_t), intent(inout) :: p
    logical, intent(in) :: more
    logical, intent(out) :: ok
    integer :: c, zeros(128), k
    ok = .true.
    p%entry = p%entry + 1
    if (p%entry < 16) return
    p%entry = 0
    p%sector = p%sector + 1
    if (p%sector < per_cluster) return
    p%sector = 0
    c = next_cluster(p%cluster)
    if (c == 0 .and. more) then
      zeros = 0
      c = new_cluster(0)                       ! empty first, then it becomes a part of the directory
      ok = c /= 0
      do k = 0, per_cluster - 1
        if (ok) call write_sectors(sector_of(c) + k, 1, zeros, ok)
      end do
      if (ok) call set_fat(p%cluster, c, ok)
      if (ok) call write_fat(ok)
    end if
    p%cluster = c
    ok = ok .and. c /= 0
  end subroutine step

  subroutine add_entry(directory, name, first, bytes, kind, ok, message)
    integer, intent(in) :: directory, first, bytes, kind
    character(len=*), intent(in) :: name
    logical, intent(out) :: ok
    character(len=*), intent(inout) :: message
    character(len=11) :: short, base
    character(len=8) :: tail
    type(place_t) :: p, start
    integer :: flags, need, run, w(128), k, j, n, c, length, total
    logical :: long
    integer, parameter :: PLACES(13) = [1, 3, 5, 7, 9, 14, 16, 18, 20, 22, 24, 28, 30]
    call short_name(name, short, flags, long)
    length = len_trim(name)
    need = 1
    if (long) then
      need = 1 + (length + 12) / 13
      base = short
      ok = .false.
      do n = 1, 9999                           ! NAME~1, NAME~2 ...
        write(tail, '(a,i0)') '~', n
        k = min(len_trim(base(1:8)), 8 - len_trim(tail))
        short(1:8) = base(1:k) // tail
        ok = .not. short_exists(directory, short)
        if (ok) exit
      end do
      if (.not. ok) return
    end if
    message = 'the directory cannot be changed'
    p = place_t(directory, 0, 0)               ! as many free entries as necessary, one after the other
    run = 0
    do
      if (p%entry == 0 .or. run < 0) call read_sectors(sector_of(p%cluster) + p%sector, 1, w, ok)
      if (.not. ok) return
      c = at(w, 32 * p%entry, 1)
      if (c == 0 .or. c == 229) then
        if (run == 0) start = p
        run = run + 1
        if (run == need) exit
      else
        run = 0
      end if
      call step(p, .true., ok)
      if (.not. ok) return
    end do
    total = 0
    do k = 1, 11
      total = iand(ior(ishft(total, -1), ishft(iand(total, 1), 7)) + iachar(short(k:k)), 255)
    end do
    ! The entry with the short name is the last one. The others are written before; without it they have no meaning
    p = start
    do n = need - 1, 0, -1
      call read_sectors(sector_of(p%cluster) + p%sector, 1, w, ok)
      if (.not. ok) return
      j = 32 * p%entry
      w(j/4+1:j/4+8) = 0
      if (n > 0) then
        call put_bytes(w, j, 1, merge(n + 64, n, n == need - 1))
        call put_bytes(w, j + 11, 1, 15)
        call put_bytes(w, j + 13, 1, total)
        do k = 1, 13
          c = 13 * (n - 1) + k
          if (c <= length) call put_bytes(w, j + PLACES(k), 2, iachar(name(c:c)))
          if (c > length + 1) call put_bytes(w, j + PLACES(k), 2, 65535)
        end do
      else
        do k = 1, 11
          call put_bytes(w, j + k - 1, 1, iachar(short(k:k)))
        end do
        call put_bytes(w, j + 11, 1, kind)
        call put_bytes(w, j + 12, 1, flags)
        call put_bytes(w, j + 16, 2, DAY)
        call put_bytes(w, j + 18, 2, DAY)
        call put_bytes(w, j + 24, 2, DAY)
        call put_bytes(w, j + 20, 2, ishft(first, -16))
        call put_bytes(w, j + 26, 2, iand(first, 65535))
        call put_bytes(w, j + 28, 4, bytes)
      end if
      call write_sectors(sector_of(p%cluster) + p%sector, 1, w, ok)
      if (.not. ok) return
      if (n > 0) call step(p, .false., ok)
      if (.not. ok) return
    end do
    message = ' '
  end subroutine add_entry

  subroutine find(path, directory, name, f, exists, ok, message)
    character(len=*), intent(in) :: path
    type(card_file), intent(out) :: directory, f
    character(len=*), intent(out) :: name
    logical, intent(out) :: exists, ok
    character(len=*), intent(out) :: message
    character(len=200) :: before
    type(card_directory) :: d
    exists = .false.
    ok = ready
    message = 'there is no card'
    if (.not. ok) return
    call split(path, before, name)
    ok = good_name(name)
    message = 'this name is not possible'
    if (.not. ok) return
    call walk(before, directory, ok)
    if (ok) ok = directory%directory
    message = 'there is no such directory'
    if (.not. ok) return
    if (directory%cluster == 0) directory%cluster = root
    d%cluster = directory%cluster
    do while (next_entry(d, f))
      exists = same_name(f%name, name)
      if (exists) exit
    end do
    message = ' '
  end subroutine find

  subroutine save_card_file(path, words, bytes, ok, message)
    character(len=*), intent(in) :: path
    integer, intent(in) :: words(:), bytes     ! at least as many words as necessary
    logical, intent(out) :: ok
    character(len=*), intent(out) :: message
    type(card_file) :: directory, f
    character(len=100) :: name
    logical :: exists, one
    integer :: first, c, k, n, done, sectors, rest(128), w(128), s
    call find(path, directory, name, f, exists, ok, message)
    if (.not. ok) return
    ok = .not. (exists .and. f%directory)
    message = 'this is a directory'
    if (.not. ok) return
    call forget_count(ok)
    message = 'the card cannot be written'
    if (.not. ok) return
    sectors = (bytes + 511) / 512
    first = 0
    c = 0
    done = 0
    do while (done < sectors)
      c = new_cluster(c)
      if (c == 0) then
        message = 'the card is full'
        ok = .false.
        exit
      end if
      if (first == 0) first = c
      n = min(per_cluster, bytes / 512 - done) ! complete ones
      if (n > 0) call write_sectors(sector_of(c), n, words(128*done+1:128*(done+n)), ok)
      if (.not. ok) exit
      if (n < per_cluster .and. done + n < sectors) then         ! the last one, with zeros at the end
        n = max(n, 0)
        rest = 0
        do k = 0, mod(bytes, 512) - 1
          s = 8 * mod(k, 4)
          rest(k/4+1) = ior(rest(k/4+1), iand(words(128*(done+n)+k/4+1), ishft(255, s)))
        end do
        call write_sectors(sector_of(c) + n, 1, rest, ok)
        if (.not. ok) exit
      end if
      done = done + per_cluster
    end do
    if (ok) call write_fat(ok)
    if (ok .and. exists) then                  ! the old entry gets the new contents
      call read_sectors(sector_of(f%to%cluster) + f%to%sector, 1, w, ok)
      if (ok) then
        k = 32 * f%to%entry
        call put_bytes(w, k + 20, 2, ishft(first, -16))
        call put_bytes(w, k + 26, 2, iand(first, 65535))
        call put_bytes(w, k + 28, 4, bytes)
        call write_sectors(sector_of(f%to%cluster) + f%to%sector, 1, w, ok)
      end if
      if (.not. ok) return                     ! nobody knows which one is valid: both stay
      call free_chain(f%first, ok)
      message = ' '
      return
    else if (ok) then
      call add_entry(directory%cluster, name, first, bytes, 32, ok, message)
    end if
    if (.not. ok) call free_chain(first, one)
    if (ok) message = ' '
  end subroutine save_card_file

  subroutine delete_card_file(path, ok, message)
    character(len=*), intent(in) :: path
    logical, intent(out) :: ok
    character(len=*), intent(out) :: message
    type(card_file) :: directory, f, inside
    type(card_directory) :: d
    character(len=100) :: name
    type(place_t) :: p
    logical :: exists
    integer :: w(128)
    call find(path, directory, name, f, exists, ok, message)
    if (.not. ok) return
    ok = exists
    message = 'there is no such file'
    if (.not. ok) return
    if (f%directory) then
      d%cluster = f%first
      ok = .not. next_entry(d, inside)
      message = 'the directory is not empty'
      if (.not. ok) return
    end if
    message = 'the card cannot be written'
    call forget_count(ok)
    if (.not. ok) return
    ! the short name first: without it the rest has no meaning
    call read_sectors(sector_of(f%to%cluster) + f%to%sector, 1, w, ok)
    if (.not. ok) return
    call put_bytes(w, 32 * f%to%entry, 1, 229)
    call write_sectors(sector_of(f%to%cluster) + f%to%sector, 1, w, ok)
    if (.not. ok) return
    p = f%from
    do while (p%cluster /= f%to%cluster .or. p%sector /= f%to%sector .or. p%entry /= f%to%entry)
      call read_sectors(sector_of(p%cluster) + p%sector, 1, w, ok)
      if (.not. ok) return
      call put_bytes(w, 32 * p%entry, 1, 229)
      call write_sectors(sector_of(p%cluster) + p%sector, 1, w, ok)
      if (ok) call step(p, .false., ok)
      if (.not. ok) return
    end do
    call free_chain(f%first, ok)
    if (ok) message = ' '
  end subroutine delete_card_file

  subroutine make_directory(path, ok, message)
    character(len=*), intent(in) :: path
    logical, intent(out) :: ok
    character(len=*), intent(out) :: message
    type(card_file) :: directory, f
    character(len=100) :: name
    logical :: exists, one
    integer :: c, k, w(128), up
    call find(path, directory, name, f, exists, ok, message)
    if (.not. ok) return
    ok = .not. exists
    message = 'this name exists already'
    if (.not. ok) return
    message = 'the card cannot be written'
    call forget_count(ok)
    if (.not. ok) return
    c = new_cluster(0)
    ok = c /= 0
    if (.not. ok) message = 'the card is full'
    if (.not. ok) return
    do k = per_cluster - 1, 0, -1
      w = 0
      if (k == 0) then
        up = directory%cluster
        if (up == root) up = 0
        w(1:3) = int(z'20202020')
        w(9:11) = int(z'20202020')
        call put_bytes(w, 0, 1, 46)
        call put_bytes(w, 32, 2, 46 * 257)
        call put_bytes(w, 11, 1, 16)
        call put_bytes(w, 43, 1, 16)
        call put_bytes(w, 24, 2, DAY)
        call put_bytes(w, 56, 2, DAY)
        call put_bytes(w, 20, 2, ishft(c, -16))
        call put_bytes(w, 26, 2, iand(c, 65535))
        call put_bytes(w, 52, 2, ishft(up, -16))
        call put_bytes(w, 58, 2, iand(up, 65535))
      end if
      call write_sectors(sector_of(c) + k, 1, w, ok)
      if (.not. ok) exit
    end do
    if (ok) call write_fat(ok)
    if (ok) call add_entry(directory%cluster, name, c, 0, 16, ok, message)
    if (.not. ok) call free_chain(c, one)
    if (ok) message = ' '
  end subroutine make_directory

  subroutine copy_from_card(path, name, ok)
    character(len=*), intent(in) :: path, name
    logical, intent(out) :: ok
    type(card_file) :: f
    integer, allocatable :: words(:)
    character(len=1) :: rest(4)
    integer :: u, n, ios
    call open_card_file(path, f, ok)
    if (.not. ok) return
    open(newunit=u, file=name, access='stream', form='unformatted', status='replace', action='write', iostat=ios)
    ok = ios == 0
    if (.not. ok) return
    allocate(words(4096))
    do
      call read_card(f, words, n)
      if (n <= 0) exit
      write(u, iostat=ios) words(1:n/4)
      if (ios == 0 .and. mod(n, 4) /= 0) then
        rest = transfer(words(n/4+1), rest)
        write(u, iostat=ios) rest(1:mod(n, 4))
      end if
      if (ios /= 0) exit
    end do
    ok = n == 0 .and. ios == 0
    if (ok) close(u)
    if (.not. ok) close(u, status='delete')
  end subroutine copy_from_card
end module sdcard
