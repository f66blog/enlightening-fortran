! The microSD card of the M5Stack CoreP4X: what is on it, and how fast it can be read. Nothing is written.
! enfor -esp32p4 -o card-test samples/corep4x.f90 samples/sdcard.f90 samples/card_test.f90      python tools/p4run.py card-test
program card_test
  use corep4x, only: power_on
  use sdcard
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  logical :: ok
  character(len=60) :: message
  type(card_directory) :: d
  type(card_file) :: f, largest
  integer, allocatable :: words(:)
  integer :: n, k, total
  integer(int64) :: t0, t1, rate
  call power_on(ok)
  if (.not. ok) stop 'no power'
  call card_start(ok, message)
  write(*, '(2a)') 'card: ', trim(message)
  if (.not. ok) stop
  write(*, '(a,i0,3a,l1)') 'size: ', card_mb, ' MB, name: ', trim(card_label), ', with the SPI unit: ', card_fast
  call open_directory('/', d, ok)
  k = 0
  do while (next_entry(d, f))
    k = k + 1
    if (k <= 40) write(*, '(i12,2x,2a)') f%bytes, trim(f%name), merge('/', ' ', f%directory)
    if (.not. f%directory .and. f%bytes > largest%bytes) largest = f
  end do
  write(*, '(i0,a)') k, ' entries'
  if (largest%bytes == 0) stop
  allocate(words(16384))
  f = largest
  total = 0
  call system_clock(t0, rate)
  do while (total < 8000000)
    call read_card(f, words, n)
    if (n <= 0) exit
    total = total + n
  end do
  call system_clock(t1)
  if (n < 0) write(*, '(a)') 'it cannot be read'
  write(*, '(3a,i0,a,f0.2,a)') 'read ', trim(largest%name), ': ', total, ' bytes, ', total / (real(t1 - t0) / rate) / 1e6, ' MB/s'
end program card_test
