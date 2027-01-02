! f_coarray.f90 - coarrays: the images. mkrt puts this text into m_blob, like that of f_gpu.f90.
! Every image is a process, so that it has variables of its own; the coarrays are in memory that all of them see. This is
! made for learning and for finding mistakes, not for speed: only one image runs at a time. The turn changes where the
! images meet and, now and then, before a reference to another image; which one comes next is drawn by lot. The same seed
! gives the same run, and another seed another one.
! The first process is no image. It starts them, waits for their ends and goes on with the next one.
! co_start and co_declare are called at the start of the main program, co_image for every subscript in [ ].
!@ this_image num_images co_sync_all event_query image_index lcobound ucobound
module enfor_coarray
  use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
  use c_kinds
  use iso_c_binding, only: c_ptr, c_loc, c_f_pointer, c_null_char
  implicit none
  private
  public :: co_allocate, co_deallocate, co_argument
  public :: image_index, lcobound, ucobound, co_from, co_subs, co_index, co_upper, co_pick
  public :: this_image, num_images, event_type, event_query, co_post, co_wait
  public :: co_start, co_declare, co_image, co_sync_all, co_sync_memory, co_sync_one, co_sync_set, co_enter
  public :: co_leave, co_access, co_at, co_join, co_meet, co_slot, co_order, me, n
  integer, parameter :: wp = c_int64_t, MOST = 64          ! images
  integer, parameter :: HEAD = 327680                      ! bytes before the coarrays
  integer, parameter :: SLOTS = 196608, SLOT = 2048        ! there: where co_sum etc. have a place for every image; bytes
  ! what an image is doing
  integer, parameter :: READY = 0, AT_ALL = 1, AT_SET = 2, AT_CRITICAL = 3, ENDED = 4, TOGETHER = 5, AT_EVENT = 6
  character(len=12), parameter :: names(6) = [character(len=12) :: 'co_sum', 'co_max', 'co_min', 'co_broadcast', &
    'allocate', 'deallocate']
  type :: event_type                                       ! the compiler makes it known in iso_fortran_env
    private
    integer :: posts = 0                                   ! without a wait for them
  end type event_type
  type :: post_t                                           ! what had ended when an event was posted
    integer(wp) :: at = 0                                  ! the event: its place in the common memory, 0: this entry is free
    integer :: posts = 0, number = 0                       ! how many; in the order of time
    integer :: clock(MOST) = 0
  end type post_t
  type :: common_t                                         ! at the start of the common memory
    integer(wp) :: lot = 1                                 ! random numbers
    integer(wp) :: with(MOST) = 0                          ! sync images: the others, one bit for each
    integer :: images = 1, seed = 1
    integer :: go(MOST) = 0                                ! 1: it is the turn of this image
    integer :: state(MOST) = 0, line(MOST) = 0
    integer :: inside(MOST) = 0                            ! the critical construct (its line) in which the image is
    integer :: checking = 0, misses = 0                    ! option -check; number of messages about missing syncs
    integer :: miss(2, 20) = 0                             ! their lines
    integer(wp) :: cells = 0                               ! of the notes about the coarrays, see co_access
    ! clock(j, i): the segments of image j up to this number have ended for image i, by sync; clock(i, i): the number of its
    ! own one. asked: the same at its last sync images; lock: where the last critical construct of this kind ended
    integer :: clock(MOST, MOST) = 0, asked(MOST, MOST) = 0, lock(MOST, 32) = 0, lock_line(32) = 0
    integer(wp) :: event(MOST) = 0                         ! event wait: the event and the number of posts
    integer :: until(MOST) = 0, number = 0
    type(post_t) :: post(200) = post_t()
    integer :: what(MOST) = 0                              ! the number of co_sum, co_max... that the image has called
    integer(wp) :: bytes(MOST) = 0                         ! of its argument
    integer :: root(MOST) = 0                              ! its argument result_image or source_image, 0: none
    integer :: met(MOST, MOST) = 0                         ! how often image j has named image i in sync images
  end type common_t
  type(common_t), pointer :: c => null()
  integer(wp) :: room = 0                                  ! bytes of the notes
  integer(wp) :: base = 0, part = 0                        ! where the memory is here; bytes for every image
  integer :: me = 1, n = 1
  character(len=40), pointer :: files(:) => null()         ! names of the source files
  type :: coarray_t                                        ! what co_declare got
    integer(wp), pointer :: info(:) => null()
    integer(wp), pointer :: own(:) => null()               ! allocatable and only one image: its memory
    logical :: dynamic = .false.
  end type coarray_t
  integer(wp) :: fixed = 0                                 ! bytes of the other coarrays in every image
  type(coarray_t), allocatable :: list(:)
  integer :: used = 1                                      ! the last one that was looked for
  integer(wp), pointer :: cell(:,:) => null()              ! see co_access
  integer :: call_line = 0                                 ! of the next co_sum etc.
  integer :: since = 0                                     ! references to other images since the images met
  integer(wp) :: turns(MOST) = 0, parent = 0               ! Windows: events, the first process
  integer :: ends(2, 0:MOST) = 0                           ! macOS: a pipe for the turn of every image; 0: see start_mac
  integer(wp), pointer :: own(:) => null()                 ! a single image
  interface this_image
    module procedure co_this
  end interface this_image
  interface event_query
    module procedure co_query
  end interface event_query
  ! t[2,*]: the compiler gives the lower and upper bounds of the image dimensions instead of the coarray, see m_expr
  interface image_index
    module procedure co_index
  end interface image_index
  interface lcobound
    module procedure co_pick
  end interface lcobound
  interface ucobound
    module procedure co_upper
  end interface ucobound
  interface num_images
    module procedure co_number
  end interface num_images
  interface
    integer(wp) function os_syscall(number, a, b, c, d, e, f)                ! Linux
      import :: wp
      integer(wp), intent(in) :: number, a, b, c, d, e, f
    end function os_syscall
    integer(wp) function os_address(s)
      import :: wp
      character(len=*), intent(in) :: s
    end function os_address
    subroutine os_clock(count, rate)
      import :: wp
      integer(wp), intent(out) :: count, rate
    end subroutine os_clock
    function c_fork() bind(c, name='fork') result(id)                        ! macOS
      import :: c_int
      integer(c_int) :: id
    end function c_fork
    function c_waitpid(id, status, options) bind(c, name='waitpid') result(r)
      import :: c_int
      integer(c_int), value :: id, options
      integer(c_int), intent(out) :: status
      integer(c_int) :: r
    end function c_waitpid
    function c_kill(id, signal) bind(c, name='kill') result(r)
      import :: c_int
      integer(c_int), value :: id, signal
      integer(c_int) :: r
    end function c_kill
    function c_pipe(ends) bind(c, name='pipe') result(r)
      import :: c_int
      integer(c_int), intent(out) :: ends(2)
      integer(c_int) :: r
    end function c_pipe
    function c_poll(list, n, milliseconds) bind(c, name='poll') result(r)
      import :: c_int
      integer(c_int), intent(inout) :: list(2, *)
      integer(c_int), value :: n, milliseconds
      integer(c_int) :: r
    end function c_poll
    function c_read(file, text, bytes) bind(c, name='read') result(r)
      import :: c_char, c_int, wp
      integer(c_int), value :: file
      character(kind=c_char), intent(out) :: text(*)
      integer(wp), value :: bytes
      integer(wp) :: r
    end function c_read
    function c_write(file, text, bytes) bind(c, name='write') result(r)
      import :: c_char, c_int, wp
      integer(c_int), value :: file
      character(kind=c_char), intent(in) :: text(*)
      integer(wp), value :: bytes
      integer(wp) :: r
    end function c_write
    function c_mmap(at, bytes, protect, flags, file, offset) bind(c, name='mmap') result(address)
      import :: c_int, wp
      integer(wp), value :: at, bytes, offset
      integer(c_int), value :: protect, flags, file
      integer(wp) :: address
    end function c_mmap
    function VirtualAlloc(address, bytes, kind, protect) bind(c, name='VirtualAlloc') result(r)
      import :: c_int, wp
      integer(wp), value :: address, bytes
      integer(c_int), value :: kind, protect
      integer(wp) :: r
    end function VirtualAlloc
    function CreateFileMappingA(file, attributes, protect, high, low, name) &
        bind(c, name='CreateFileMappingA') result(handle)
      import :: c_char, c_int, wp
      integer(wp), value :: file, attributes
      integer(c_int), value :: protect, high, low
      character(kind=c_char), intent(in) :: name(*)
      integer(wp) :: handle
    end function CreateFileMappingA
    function MapViewOfFile(handle, access, high, low, bytes) bind(c, name='MapViewOfFile') result(address)
      import :: c_int, wp
      integer(wp), value :: handle, bytes
      integer(c_int), value :: access, high, low
      integer(wp) :: address
    end function MapViewOfFile
    function CreateEventA(attributes, manual, first, name) bind(c, name='CreateEventA') result(handle)
      import :: c_char, c_int, wp
      integer(wp), value :: attributes
      integer(c_int), value :: manual, first
      character(kind=c_char), intent(in) :: name(*)
      integer(wp) :: handle
    end function CreateEventA
    function SetEvent(handle) bind(c, name='SetEvent') result(r)
      import :: c_int, wp
      integer(wp), value :: handle
      integer(c_int) :: r
    end function SetEvent
    function WaitForMultipleObjects(n, handles, all, milliseconds) bind(c, name='WaitForMultipleObjects') result(r)
      import :: c_int, wp
      integer(c_int), value :: n, all, milliseconds
      integer(wp), intent(in) :: handles(*)
      integer(c_int) :: r
    end function WaitForMultipleObjects
    function OpenProcess(access, inherit, id) bind(c, name='OpenProcess') result(handle)
      import :: c_int, wp
      integer(c_int), value :: access, inherit, id
      integer(wp) :: handle
    end function OpenProcess
    function GetCurrentProcessId() bind(c, name='GetCurrentProcessId') result(id)
      import :: c_int
      integer(c_int) :: id
    end function GetCurrentProcessId
    function GetExitCodeProcess(handle, code) bind(c, name='GetExitCodeProcess') result(r)
      import :: c_int, wp
      integer(wp), value :: handle
      integer(c_int), intent(out) :: code
      integer(c_int) :: r
    end function GetExitCodeProcess
    function TerminateProcess(handle, code) bind(c, name='TerminateProcess') result(r)
      import :: c_int, wp
      integer(wp), value :: handle
      integer(c_int), value :: code
      integer(c_int) :: r
    end function TerminateProcess
    function GetCommandLineA() bind(c, name='GetCommandLineA') result(text)
      import :: wp
      integer(wp) :: text
    end function GetCommandLineA
    function GetModuleFileNameA(handle, name, size) bind(c, name='GetModuleFileNameA') result(r)
      import :: c_char, c_int, wp
      integer(wp), value :: handle
      character(kind=c_char), intent(out) :: name(*)
      integer(c_int), value :: size
      integer(c_int) :: r
    end function GetModuleFileNameA
    function CreateProcessA(name, line, p, t, inherit, flags, env, dir, startup, info) &
        bind(c, name='CreateProcessA') result(r)
      import :: c_char, c_int, wp
      character(kind=c_char), intent(in) :: name(*)
      integer(wp), value :: line, p, t, env, dir
      integer(c_int), value :: inherit, flags
      integer(wp), intent(in) :: startup(*)
      integer(wp), intent(out) :: info(*)
      integer(c_int) :: r
    end function CreateProcessA
    function GetEnvironmentVariableA(name, value, size) bind(c, name='GetEnvironmentVariableA') result(n)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: name(*)
      character(kind=c_char), intent(out) :: value(*)
      integer(c_int), value :: size
      integer(c_int) :: n
    end function GetEnvironmentVariableA
    function SetEnvironmentVariableA(name, value) bind(c, name='SetEnvironmentVariableA') result(r)
      import :: c_char, c_int
      character(kind=c_char), intent(in) :: name(*), value(*)
      integer(c_int) :: r
    end function SetEnvironmentVariableA
  end interface

contains

  integer function co_this()
    co_this = me
  end function co_this

  integer function co_number()
    co_number = n
  end function co_number

  ! ------------------------------------------------ the start
  subroutine co_start(bytes, images, names, number, checking, heap)
    integer(wp), intent(in) :: bytes                       ! of the coarrays of one image
    integer, intent(in) :: images                          ! option -images
    integer, intent(in) :: number, checking, heap          ! heap /= 0: there are allocatable coarrays
    character(len=40), intent(in), target :: names(number)
    character(len=40) :: id
    integer(wp) :: k, rate, free
    integer :: seed
    files => names
    allocate(list(0))
    fixed = (bytes + 65535) / 65536 * 65536
    n = 1
    id = ' '
    if ($IMAGES) then
      if (.not. $LINUX) id = setting('ENFOR_IMAGE')
      n = value_of(setting('ENFOR_IMAGES'), images)
      if (n < 1 .or. n > MOST) then
        write(error_unit, '(a,i0,a,i0)') 'the number of images must be between 1 and ', MOST, ', not ', n
        stop 2, quiet=.true.
      end if
    end if
    free = 0
    if (heap /= 0 .and. n > 1) then                        ! only addresses; the memory comes when it is used
      seed = min(256, 4096 / n)
      if (checking /= 0) seed = min(seed, 24576 / (n * (n + 1)))               ! the notes need much more
      free = value_of(setting('ENFOR_MEMORY'), seed) * 1048576_wp
      if (id /= ' ') read(id, *) k, k, k, free             ! Windows: what the first process has got
    end if
    call sizes(free, checking)
    if (checking /= 0 .and. n > 1 .and. room == 0 .and. id == ' ') &
      write(error_unit, '(a)') 'The coarrays are too large to look for missing syncs'
    seed = 1
    if ($IMAGES) seed = value_of(setting('ENFOR_SEED'), 1)
    if (seed <= 0) then                                    ! another one every time
      call os_clock(k, rate)
      seed = 1 + int(mod(abs(k / 7), 99999_wp))
      if (id == ' ') write(error_unit, '(a,i0)') 'ENFOR_SEED=', seed
    end if
    if (n == 1) then
      allocate(own((HEAD + part) / 8))
      base = transfer(c_loc(own), base)
      call open_head(.true., seed)
    else if ($MAC) then
      call start_mac(seed)
    else if ($LINUX) then
      call start_linux(seed)
    else
      call start_windows(id, seed)
    end if
  end subroutine co_start

  subroutine sizes(heap, checking)
    integer(wp), intent(in) :: heap                        ! bytes for the allocatable coarrays of an image
    integer, intent(in) :: checking
    part = fixed + heap
    room = 0
    if (checking == 0 .or. n == 1) return                  ! for every word a note for writing and n for reading
    room = n * part / 4 * (n + 1) * 8
    if (room > merge(2_wp**32, 2_wp**37, heap == 0) .or. n * part > 2_wp**32 + n * fixed) room = 0
  end subroutine sizes

  logical function smaller()                               ! there are not so many addresses: less for allocatable coarrays
    integer(wp) :: heap
    heap = (part - fixed) / 2 / 65536 * 65536
    smaller = heap >= 1048576
    if (smaller) call sizes(heap, merge(1, 0, room > 0))
  end function smaller

  subroutine open_head(fresh, seed)
    logical, intent(in) :: fresh
    integer, intent(in) :: seed
    integer :: k
    call c_f_pointer(pointer_of(base), c)
    if (.not. fresh) then
      n = c%images
      return
    end if
    c = common_t()
    if (room > 0) c%checking = 1
    c%images = n
    c%seed = seed
    c%lot = seed
    do k = 1, 5
      c%lot = mod((c%lot + 1000) * 48271_wp, 2147483647_wp)
    end do
    c%go(1) = 1                                            ! in the order of their numbers until all are there
  end subroutine open_head

  type(c_ptr) function pointer_of(address)
    integer(wp), intent(in) :: address
    type(c_ptr) :: p(1)
    p = transfer([address], p)
    pointer_of = p(1)
  end function pointer_of

  integer function value_of(text, default) result(r)
    character(len=*), intent(in) :: text
    integer, intent(in) :: default
    integer :: ios
    r = default
    if (text == ' ') return
    read(text, *, iostat=ios) r
    if (ios /= 0) r = default
  end function value_of

  function setting(name) result(r)                         ! an environment variable
    character(len=*), intent(in) :: name
    character(len=40) :: r
    character(len=:), allocatable :: text
    character(kind=c_char) :: value(40)
    integer(wp) :: h, m
    integer :: i, k
    r = ' '
    if (.not. $LINUX) then
      k = GetEnvironmentVariableA(name // c_null_char, value, 40)
      if (k >= 40) k = 0
      do i = 1, k
        r(i:i) = value(i)
      end do
      return
    end if
    allocate(character(len=131072) :: text)
    h = os_syscall(2_wp, os_address('/proc/self/environ' // c_null_char), 0_wp, 0_wp, 0_wp, 0_wp, 0_wp)
    if (h < 0) return
    text(1:1) = c_null_char
    k = 1
    do while (k < len(text))
      m = os_syscall(0_wp, h, os_address(text) + k, int(len(text) - k, kind=wp), 0_wp, 0_wp, 0_wp)
      if (m <= 0) exit
      k = k + int(m)
    end do
    m = os_syscall(3_wp, h, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp)
    i = index(text(1:k), c_null_char // name // '=')
    if (i == 0) return
    i = i + len(name) + 2
    m = index(text(i:k), c_null_char)
    if (m > 1) r = text(i:min(k, i+int(m)-2))
  end function setting

  ! the descriptors of a coarray t: of the own part, and of all parts, with the image as the last dimension
  ! info: offset, bytes, rank, bytes of an element, 1 if there are initial values; lower bound and extent of each dimension
  subroutine co_declare(mine, all, info, first)
    integer(wp), intent(inout) :: mine(*), all(*)
    integer(wp), intent(in), target :: info(*)
    character(len=1), intent(in), target :: first(*)
    type(coarray_t) :: new
    character(len=1), pointer :: values(:)
    integer :: r, i
    r = int(info(3))
    new%info => info(1:14+2*r)                             ! with the name
    list = [list, new]
    call describe(mine, all, info, base + HEAD + info(1))
    if (info(5) /= 0) then
      call c_f_pointer(pointer_of(mine(1)), values, [info(2)])
      do i = 1, int(info(2))
        values(i) = first(i)
      end do
    end if
  end subroutine co_declare

  subroutine describe(mine, all, info, start)              ! start: address in the part of image 1
    integer(wp), intent(inout) :: mine(*), all(*)
    integer(wp), intent(in) :: info(*), start
    integer(wp) :: stride
    integer :: k, r
    r = int(info(3))
    stride = info(4)
    mine(1) = start + (me - 1) * part
    do k = 1, r
      mine(3*k) = info(4+2*k)
      mine(3*k+1) = info(5+2*k)
      mine(3*k+2) = stride
      stride = stride * info(5+2*k)
    end do
    call describe_all(mine, all, r)
  end subroutine describe

  subroutine describe_all(mine, all, r)                    ! from the addresses, bounds and strides in mine
    integer(wp), intent(inout) :: mine(*), all(*)
    integer, intent(in) :: r
    integer :: k
    mine(2) = mine(1)
    do k = 1, r
      mine(2) = mine(2) - mine(3*k) * mine(3*k+2)
      all(3*k:3*k+2) = mine(3*k:3*k+2)
    end do
    all(1) = mine(1) - (me - 1) * part
    all(2) = mine(2) - me * part
    all(3*r+3) = 1
    all(3*r+4) = n
    all(3*r+5) = part
  end subroutine describe_all

  ! a coarray as an argument: only its own part is passed. mine: a descriptor of it
  subroutine co_argument(all, mine, rank)
    integer(wp), intent(inout) :: all(*), mine(*)
    integer, intent(in) :: rank
    call describe_all(mine, all, rank)
  end subroutine co_argument

  ! ------------------------------------------------ allocatable coarrays
  ! All images do the same and so find the same place, without asking the others. bounds: lower and upper ones
  subroutine co_allocate(mine, all, info, first, bounds, line)
    integer(wp), intent(inout) :: mine(*), all(*)
    integer(wp), intent(in), target :: info(*)             ! like that of co_declare, without the bounds
    character(len=1), intent(in), target :: first(*)       ! initial value of an element
    integer(wp), intent(in) :: bounds(2, *)
    integer, intent(in) :: line
    type(coarray_t) :: new
    character(len=1), pointer :: values(:)
    integer(wp) :: bytes, k
    integer :: r, d, i, size_of
    call_line = line
    r = int(info(3))
    if (mine(1) /= 0) then
      flush(output_unit)
      write(error_unit, '(2a,i0,3a)') place(line), ': image ', me, ': ', name_in(info), ' is already allocated'
      error stop 1, quiet=.true.
    end if
    allocate(new%info(14+2*r))
    new%info = info(1:14+2*r)
    new%dynamic = .true.
    bytes = info(4)
    k = 0
    do d = 1, r
      new%info(4+2*d) = bounds(1, d)
      new%info(5+2*d) = max(0_wp, bounds(2, d) - bounds(1, d) + 1)
      bytes = bytes * new%info(5+2*d)
      k = mod(k * 31 + bounds(1, d) + 7 * bounds(2, d), 1000000007_wp)
    end do
    new%info(2) = bytes
    call co_join(5, bytes, int(abs(k)))
    if (n == 1) then
      allocate(new%own((bytes + 7) / 8 + 1))
      new%info(1) = transfer(c_loc(new%own), bytes) - base - HEAD
    else
      new%info(1) = place_for(bytes)
      if (new%info(1) + bytes > part) then
        flush(output_unit)
        write(error_unit, '(5a,i0,a,i0,a)') place(line), ': not enough memory for ', name_in(info), ' (the allocatable ', &
          'coarrays of an image can have ', (part - fixed) / 1048576, ' MB; ENFOR_MEMORY=', (part - fixed) / 524288, &
          ' gives more)'
        error stop 1, quiet=.true.
      end if
      if ($IMAGES .and. .not. $LINUX) call commit_parts(new%info(1), bytes)
    end if
    list = [list, new]
    call describe(mine, all, new%info, base + HEAD + new%info(1))
    if (info(5) /= 0 .and. bytes > 0) then
      call c_f_pointer(pointer_of(mine(1)), values, [bytes])
      size_of = int(info(4))
      do i = 1, int(bytes)
        values(i) = first(mod(i - 1, size_of) + 1)
      end do
    end if
  end subroutine co_allocate                               ! sync all follows, after source=

  integer(wp) function place_for(bytes) result(at)         ! the first gap
    integer(wp), intent(in) :: bytes
    integer :: k
    logical :: found
    at = fixed
    do
      found = .true.
      do k = 1, size(list)
        if (.not. list(k)%dynamic) cycle
        if (list(k)%info(1) >= at + max(bytes, 1_wp) .or. list(k)%info(1) + max(list(k)%info(2), 1_wp) <= at) cycle
        at = (list(k)%info(1) + max(list(k)%info(2), 1_wp) + 63) / 64 * 64
        found = .false.
      end do
      if (found) return
    end do
  end function place_for

  subroutine co_deallocate(mine, all, info, line)
    integer(wp), intent(inout) :: mine(*), all(*)
    integer(wp), intent(in) :: info(*)
    integer, intent(in) :: line
    integer :: k
    call_line = line
    if (mine(1) == 0) then
      flush(output_unit)
      write(error_unit, '(2a,i0,3a)') place(line), ': image ', me, ': ', name_in(info), ' is not allocated'
      error stop 1, quiet=.true.
    end if
    do k = 1, size(list)
      if (list(k)%dynamic .and. list(k)%info(1) == all(1) - base - HEAD) exit
    end do
    call co_join(6, list(k)%info(1), 0)
    call co_sync_all(line)
    if (associated(list(k)%own)) deallocate(list(k)%own)
    deallocate(list(k)%info)
    list = [list(1:k-1), list(k+1:)]
    mine(1) = 0
    all(1) = 0
  end subroutine co_deallocate

  function name_in(info) result(r)
    integer(wp), intent(in) :: info(*)
    character(len=:), allocatable :: r
    character(len=64) :: name
    integer :: k
    k = int(info(3))
    name = transfer(info(7+2*k:14+2*k), name)
    r = name(1:int(info(6+2*k)))
  end function name_in

  ! ------------------------------------------------ whose turn is it?
  logical function runs(i)                                 ! could image i go on?
    integer, intent(in) :: i
    integer :: k
    runs = .false.
    select case (c%state(i))
    case (READY)
      runs = .true.
    case (AT_SET)
      do k = 1, n
        if (btest(c%with(i), k - 1) .and. c%met(i, k) < c%met(k, i)) return
      end do
      runs = .true.
    case (AT_CRITICAL)
      runs = all(c%inside(1:n) /= c%line(i))
    case (AT_EVENT)
      runs = posts_at(c%event(i)) >= c%until(i)
    end select
  end function runs

  integer function posts_at(at)                            ! of the event at this place
    integer(wp), intent(in) :: at
    type(event_type), pointer :: e
    call c_f_pointer(pointer_of(base + at), e)
    posts_at = e%posts
  end function posts_at

  integer function lot(m)                                  ! 1 to m
    integer, intent(in) :: m
    c%lot = mod(c%lot * 48271_wp, 2147483647_wp)
    lot = 1 + int(mod(c%lot / 8, int(m, kind=wp)))
  end function lot

  integer function next_image() result(r)                  ! 0: none can go on
    integer :: list(MOST), k, m
    m = 0
    do k = 1, n
      if (.not. runs(k)) cycle
      m = m + 1
      list(m) = k
    end do
    r = 0
    if (m > 0) r = list(lot(m))
  end function next_image

  subroutine give_turn(i)
    integer, intent(in) :: i
    integer(wp) :: k
    c%go(i) = 1
    if ($MAC) then
      k = c_write(ends(2, i), c_null_char, 1_wp)
    else if ($LINUX) then
      k = os_syscall(202_wp, transfer(c_loc(c%go(i)), k), 1_wp, 1_wp, 0_wp, 0_wp, 0_wp)        ! futex: wake
    else
      k = SetEvent(turns(i))
    end if
  end subroutine give_turn

  subroutine wait_for_turn()
    integer(wp) :: k
    if ($MAC) then
      call wait_for_pipe()
    else if ($LINUX) then
      do while (c%go(me) == 0)
        k = os_syscall(202_wp, transfer(c_loc(c%go(me)), k), 0_wp, 0_wp, 0_wp, 0_wp, 0_wp)     ! futex: wait
      end do
    else if (WaitForMultipleObjects(2, [turns(me), parent], 0, -1) /= 0) then
      stop 1, quiet=.true.                                 ! the first process has been stopped
    end if
    c%go(me) = 0
    c%state(me) = READY
  end subroutine wait_for_turn

  subroutine wait_for_pipe()
    integer :: list(2, 2), r
    character(kind=c_char) :: byte(1)
    do
      list(1, 1) = ends(1, 0)
      list(1, 2) = ends(1, me)
      list(2, :) = 1                                       ! is there something to read? the answer is in the upper half
      r = c_poll(list, 2, -1)
      if (r <= 0) cycle                                    ! interrupted
      if (ishft(list(2, 1), -16) /= 0) stop 1, quiet=.true.          ! the first process has been stopped
      if (ishft(list(2, 2), -16) == 0) cycle
      if (c_read(ends(1, me), byte, 1_wp) == 1) return
    end do
  end subroutine wait_for_pipe

  subroutine next_turn()                                   ! the state of this image is known
    integer :: i
    if (n == 1) then
      if (.not. runs(1)) call stuck()
      c%state(1) = READY
      return
    end if
    i = next_image()
    if (i == 0) call stuck()
    if (i == me) then
      c%state(me) = READY
      return
    end if
    flush(output_unit)
    flush(error_unit)
    call give_turn(i)
    call wait_for_turn()
  end subroutine next_turn

  subroutine stuck()
    call waiting()
    stop 1, quiet=.true.
  end subroutine stuck

  subroutine waiting()
    integer :: k
    character(len=24) :: where
    flush(output_unit)
    write(error_unit, '(a)') 'The images wait for each other:'
    do k = 1, n
      select case (c%state(k))
      case (AT_ALL)
        where = ' waits at sync all'
      case (AT_SET)
        where = ' waits at sync images'
      case (TOGETHER)
        where = ' waits at ' // names(c%what(k))
      case (AT_CRITICAL)
        where = ' waits at critical'
      case (AT_EVENT)
        where = ' waits at event wait'
      case default
        where = ' has ended'
      end select
      if (c%state(k) == ENDED) then
        write(error_unit, '(a,i0,a)') '  image ', k, trim(where)
      else if (c%state(k) == AT_SET) then
        write(error_unit, '(a,i0,4a)', advance='no') '  image ', k, trim(where), ' in ', place(c%line(k)), ', for'
        call the_others(k)
      else if (c%state(k) == AT_EVENT) then
        write(error_unit, '(a,i0,4a,2(i0,a))') '  image ', k, trim(where), ' in ', place(c%line(k)), ' (', &
          posts_at(c%event(k)), ' of ', c%until(k), ' posts)'
      else
        write(error_unit, '(a,i0,3a)') '  image ', k, trim(where), ' in ', place(c%line(k))
      end if
    end do
    flush(error_unit)
  end subroutine waiting

  subroutine the_others(i)                                 ! for which image i waits
    integer, intent(in) :: i
    integer :: k
    do k = 1, n
      if (btest(c%with(i), k - 1) .and. c%met(i, k) < c%met(k, i)) write(error_unit, '(a,i0)', advance='no') ' ', k
    end do
    write(error_unit, '(a)') ''
  end subroutine the_others

  subroutine how_to_repeat()
    write(error_unit, '(a,i0,a,i0)') 'To repeat this run: ENFOR_IMAGES=', n, ' ENFOR_SEED=', c%seed
  end subroutine how_to_repeat

  ! ------------------------------------------------ called by the program
  ! the subscript k in [k]. line < 0: inside an input or output statement, where the turn must not change
  integer function co_image(k, line)
    integer, intent(in) :: k, line
    co_image = k
    if (k < 1 .or. k > n) then
      flush(output_unit)
      write(error_unit, '(2a,2(a,i0),a,i0)') place(abs(line)), ':', ' image ', me, ': there is no image ', k, &
        '; the number of images is ', n
      error stop 1, quiet=.true.
    end if
    if (line < 0 .or. n == 1 .or. k == me) return
    since = since + 1                                      ! often at first, later seldom: it takes some time
    if (lot(merge(2, 64, since <= 100)) /= 1) return
    c%state(me) = READY
    call next_turn()
  end function co_image

  ! the image for the subscripts sub in t[...]; the last upper bound means nothing
  integer function co_from(low, high, sub, line) result(k)
    integer, intent(in) :: low(:), high(:), sub(:), line
    integer :: d
    do d = 1, size(low)
      if (sub(d) >= low(d) .and. (sub(d) <= high(d) .or. d == size(low))) cycle
      flush(output_unit)
      write(error_unit, '(2a,4(i0,a))', advance='no') place(abs(line)), ': image ', me, ': image subscript ', d, ' is ', &
        sub(d), ', but the lower bound is ', low(d), ''
      if (d < size(low)) write(error_unit, '(a,i0)', advance='no') ', the upper bound ', high(d)
      write(error_unit, '(a)') ''
      error stop 1, quiet=.true.
    end do
    k = co_image(number_of(low, high, sub), line)
  end function co_from

  integer function number_of(low, high, sub) result(k)
    integer, intent(in) :: low(:), high(:), sub(:)
    integer :: d
    k = sub(size(low)) - low(size(low))
    do d = size(low) - 1, 1, -1
      k = k * max(0, high(d) - low(d) + 1) + sub(d) - low(d)
    end do
    k = k + 1
  end function number_of

  function co_subs(low, high) result(r)                    ! this_image(t)
    integer, intent(in) :: low(:), high(:)
    integer :: r(size(low))
    integer :: d, k, m
    k = me - 1
    do d = 1, size(low) - 1
      m = max(1, high(d) - low(d) + 1)
      r(d) = low(d) + mod(k, m)
      k = k / m
    end do
    r(size(low)) = low(size(low)) + k
  end function co_subs

  integer function co_index(low, high, sub) result(k)      ! image_index(t, sub): 0 if there is no such image
    integer, intent(in) :: low(:), high(:), sub(:)
    integer :: d
    k = 0
    do d = 1, size(low)
      if (sub(d) < low(d) .or. (d < size(low) .and. sub(d) > high(d))) return
    end do
    k = number_of(low, high, sub)
    if (k > n) k = 0
  end function co_index

  function co_upper(low, high) result(r)                   ! ucobound(t)
    integer, intent(in) :: low(:), high(:)
    integer :: r(size(low))
    integer :: d, k
    r = high
    k = 1
    do d = 1, size(low) - 1
      k = k * max(1, high(d) - low(d) + 1)
    end do
    r(size(low)) = low(size(low)) + (n + k - 1) / k - 1
  end function co_upper

  integer function co_pick(v, d)                           ! one of these values
    integer, intent(in) :: v(:), d
    if (d < 1 .or. d > size(v)) then
      flush(output_unit)
      write(error_unit, '(a,i0,a)') 'there is no image dimension ', d, ' in this coarray'
      error stop 1, quiet=.true.
    end if
    co_pick = v(d)
  end function co_pick

  subroutine co_sync_all(line)
    integer, intent(in) :: line
    integer :: i
    since = 0
    c%state(me) = AT_ALL
    c%line(me) = line
    if (all(c%state(1:n) == AT_ALL)) then
      c%state(1:n) = READY
      if (c%checking /= 0) then
        c%clock(1:n, 1) = [(c%clock(i, i), i = 1, n)]
        do i = n, 1, -1
          c%clock(1:n, i) = c%clock(1:n, 1)
          c%clock(i, i) = c%clock(i, i) + 1
        end do
      end if
    end if
    if (line == 0 .and. me < n) then                       ! the start
      call give_turn(me + 1)
      call wait_for_turn()
    else
      call next_turn()
    end if
  end subroutine co_sync_all

  subroutine co_sync_memory()
    c%clock(me, me) = c%clock(me, me) + 1
    c%state(me) = READY
    call next_turn()
  end subroutine co_sync_memory

  subroutine co_sync_one(k, line)                          ! sync images (k); 0: all
    integer, intent(in) :: k, line
    integer :: i
    if (k == 0) then
      call co_sync_set([(i, i = 1, n)], line)
    else
      call co_sync_set([k], line)
    end if
  end subroutine co_sync_one

  subroutine co_sync_set(set, line)
    integer, intent(in) :: set(:), line
    integer :: i, k
    since = 0
    c%with(me) = 0
    do i = 1, size(set)
      k = co_image(set(i), -line)
      if (btest(c%with(me), k - 1)) then
        flush(output_unit)
        write(error_unit, '(2a,2(a,i0),a)') place(line), ':', ' image ', me, ': image ', k, ' is there twice in sync images'
        error stop 1, quiet=.true.
      end if
      c%with(me) = ibset(c%with(me), k - 1)
      c%met(k, me) = c%met(k, me) + 1
    end do
    c%state(me) = AT_SET
    c%line(me) = line
    if (c%checking /= 0) then                              ! what has ended for both
      c%asked(1:n, me) = c%clock(1:n, me)
      do k = 1, n
        if (.not. btest(c%with(me), k - 1) .or. k == me) cycle
        if (c%met(me, k) < c%met(k, me)) cycle             ! it is not there yet and will do this
        c%clock(1:n, me) = max(c%clock(1:n, me), c%asked(1:n, k))
        c%clock(1:n, k) = max(c%clock(1:n, k), c%asked(1:n, me))
      end do
    end if
    call next_turn()
    c%clock(me, me) = c%clock(me, me) + 1
  end subroutine co_sync_set

  ! ------------------------------------------------ events
  ! post does not wait. What the image did before it has ended for the image whose wait gets this post
  subroutine co_post(e)
    type(event_type), intent(inout), target :: e
    integer(wp) :: at
    at = transfer(c_loc(e), at) - base
    e%posts = e%posts + 1
    since = 0
    if (c%checking /= 0) call keep_post(at)
    c%clock(me, me) = c%clock(me, me) + 1
    c%state(me) = READY
    call next_turn()
  end subroutine co_post

  subroutine keep_post(at)
    integer(wp), intent(in) :: at
    integer :: k, last
    c%number = c%number + 1
    last = 0
    do k = 1, size(c%post)
      if (c%post(k)%at == 0) exit
      if (c%post(k)%at /= at) cycle
      if (last == 0) last = k
      if (c%post(k)%number > c%post(last)%number) last = k
    end do
    if (k <= size(c%post)) then
      c%post(k) = post_t(at, 1, c%number, c%clock(:, me))
    else if (last > 0) then                                ! too many: together with the one before
      c%post(last)%posts = c%post(last)%posts + 1
      c%post(last)%clock = max(c%post(last)%clock, c%clock(:, me))
    else                                                   ! no notes any more: better no message than a wrong one
      c%checking = 0
      write(error_unit, '(a)') 'Too many posted events: no more search for missing syncs'
    end if
  end subroutine keep_post

  subroutine co_wait(e, until, line)
    type(event_type), intent(inout), target :: e
    integer, intent(in) :: until, line
    integer :: left, k, first
    since = 0
    c%event(me) = transfer(c_loc(e), base) - base
    c%until(me) = max(1, until)
    c%line(me) = line
    c%state(me) = AT_EVENT
    call next_turn()
    e%posts = e%posts - c%until(me)
    left = c%until(me)
    do while (left > 0 .and. c%checking /= 0)              ! these posts, the oldest ones
      first = 0
      do k = 1, size(c%post)
        if (c%post(k)%at /= c%event(me)) cycle
        if (first == 0) first = k
        if (c%post(k)%number < c%post(first)%number) first = k
      end do
      if (first == 0) exit
      c%clock(1:n, me) = max(c%clock(1:n, me), c%post(first)%clock(1:n))
      k = min(left, c%post(first)%posts)
      left = left - k
      c%post(first)%posts = c%post(first)%posts - k
      if (c%post(first)%posts == 0) c%post(first)%at = 0
    end do
    c%clock(me, me) = c%clock(me, me) + 1
  end subroutine co_wait

  subroutine co_query(event, count)                     ! it orders nothing
    type(event_type), intent(in) :: event
    integer, intent(out) :: count
    c%state(me) = READY
    call next_turn()                                       ! it may stand in a loop that waits for a post
    count = event%posts
  end subroutine co_query

  ! ------------------------------------------------ for co_sum, co_max, co_min, co_broadcast
  subroutine co_at(line)
    integer, intent(in) :: line
    call_line = line
  end subroutine co_at

  subroutine co_join(what, bytes, root)                    ! do all images want the same?
    integer, intent(in) :: what, root
    integer(wp), intent(in) :: bytes
    integer :: k
    if (what <= 4 .and. (root < 0 .or. root > n .or. (root == 0 .and. what == 4))) then
      flush(output_unit)
      write(error_unit, '(2a,2(a,i0),a,i0)') place(call_line), ':', ' image ', me, ': there is no image ', root, &
        '; the number of images is ', n
      error stop 1, quiet=.true.
    end if
    c%what(me) = what
    c%bytes(me) = bytes
    c%root(me) = root
    call co_meet()
    if (what > 4) then
      if (any(c%bytes(1:n) /= bytes) .or. any(c%root(1:n) /= root)) then
        flush(output_unit)
        write(error_unit, '(4a)') place(call_line), ': ', trim(names(what)), &
          trim(merge(': the bounds are not the same on all images', ': the images mean different coarrays       ', what == 5))
        error stop 1, quiet=.true.
      end if
      return
    end if
    do k = 1, n
      if (c%bytes(k) == bytes .and. c%root(k) == root) cycle
      flush(output_unit)
      write(error_unit, '(5a,i0,a,i0)') place(call_line), ': the arguments of ', trim(names(what)), &
        trim(merge(' have different sizes ', ' name different images', c%bytes(k) /= bytes)), ' on the images ', &
        me, ' and ', k
      error stop 1, quiet=.true.
    end do
  end subroutine co_join

  subroutine co_meet()                                     ! like sync all, but it does not order other accesses
    integer :: k
    c%state(me) = TOGETHER
    c%line(me) = call_line
    do k = 1, n
      if (c%state(k) /= TOGETHER .or. c%what(k) /= c%what(me)) exit
    end do
    if (k > n) c%state(1:n) = READY
    call next_turn()
  end subroutine co_meet

  type(c_ptr) function co_slot(k)                          ! the place for the values of image k
    integer, intent(in) :: k
    co_slot = pointer_of(base + SLOTS + (k - 1) * SLOT)
  end function co_slot

  subroutine co_order(p)                                   ! the images in some order: a sum of reals depends on it
    integer, intent(out) :: p(:)
    integer :: k, j, t
    p = [(k, k = 1, size(p))]
    do k = size(p), 2, -1
      j = lot(k)
      t = p(k)
      p(k) = p(j)
      p(j) = t
    end do
  end subroutine co_order

  integer function lock_of(line) result(i)
    integer, intent(in) :: line
    do i = 1, size(c%lock_line) - 1
      if (c%lock_line(i) == 0) c%lock_line(i) = line
      if (c%lock_line(i) == line) return
    end do
  end function lock_of

  subroutine co_enter(line)                                ! critical
    integer, intent(in) :: line
    integer :: i
    c%state(me) = AT_CRITICAL
    c%line(me) = line
    call next_turn()
    c%inside(me) = line
    i = lock_of(line)
    c%clock(1:n, me) = max(c%clock(1:n, me), c%lock(1:n, i))
  end subroutine co_enter

  subroutine co_leave()
    c%lock(1:n, lock_of(c%inside(me))) = c%clock(1:n, me)
    c%clock(me, me) = c%clock(me, me) + 1
    c%inside(me) = 0
    c%state(me) = READY
    call next_turn()
  end subroutine co_leave

  ! ------------------------------------------------ is a sync missing? (-check)
  ! Two accesses to the same place by two images, one of them for writing, need a sync between them: what image j did in its
  ! segment s has ended for image i if s <= clock(j, i). For every word (4 bytes) of a coarray there is a note of the last
  ! writing, cell(0), and of the last reading of every image j, cell(j): segment, line and, for writing, the image.
  ! So a missing sync is found even if the result of this run is right.
  ! d: the address or a descriptor; info: first byte in the element, number of bytes, line (< 0: writing), rank
  subroutine co_access(d, info)
    integer(wp), intent(in) :: d(*)
    integer, intent(in) :: info(4)
    integer(wp) :: at, step
    integer :: k, r, i(15)
    logical :: writes
    if (n == 1) return
    if (c%checking == 0) return
    if (.not. associated(cell)) call c_f_pointer(pointer_of(base + HEAD + n * part), cell, [n + 1, int(n * part / 4)])
    r = info(4)
    writes = info(3) < 0
    do k = 1, r
      if (d(3*k+1) <= 0) return
    end do
    at = d(1) + info(1)
    i = 0
    do
      do step = (at + 3) / 4, (at + info(2) - 1) / 4       ! a word of short strings belongs to its first byte
        call note(int(step - base / 4 - HEAD / 4) + 1, writes, abs(info(3)))
      end do
      k = 1
      do while (k <= r)                                    ! the next element
        i(k) = i(k) + 1
        at = at + d(3*k+2)
        if (i(k) < d(3*k+1)) exit
        at = at - i(k) * d(3*k+2)
        i(k) = 0
        k = k + 1
      end do
      if (k > r) exit
    end do
  end subroutine co_access

  subroutine note(w, writes, line)
    integer, intent(in) :: w, line
    logical, intent(in) :: writes
    integer(wp) :: new
    integer :: j
    new = ior(ishft(int(c%clock(me, me), kind=wp), 36), int(line, kind=wp))
    if (cell(1, w) /= 0) then
      j = int(ibits(cell(1, w), 30, 6)) + 1
      if (j /= me .and. ishft(cell(1, w), -36) > c%clock(j, me)) &
        call missing(w, j, .true., int(ibits(cell(1, w), 0, 30)), writes, line)
    end if
    if (writes) then
      do j = 1, n
        if (j == me .or. cell(j+1, w) == 0) cycle
        if (ishft(cell(j+1, w), -36) > c%clock(j, me)) &
          call missing(w, j, .false., int(ibits(cell(j+1, w), 0, 30)), .true., line)
      end do
      cell(1, w) = ior(new, ishft(int(me - 1, kind=wp), 30))
    else
      cell(me+1, w) = new
    end if
  end subroutine note

  subroutine missing(w, j, wrote, before, writes, line)    ! image j did it in the line before, now this one in line
    integer, intent(in) :: w, j, before, line
    logical, intent(in) :: wrote, writes
    integer(wp) :: at
    integer :: k, low, high
    low = min(before, line)
    high = max(before, line)
    do k = 1, c%misses
      if (c%miss(1, k) == low .and. c%miss(2, k) == high) return
    end do
    if (c%misses == size(c%miss, dim=2)) return
    c%misses = c%misses + 1
    c%miss(:, c%misses) = [low, high]
    at = (w - 1) * 4_wp
    write(error_unit, '(3a,i0,a)') 'No sync between two accesses to ', name_of(mod(at, part)), '[', at / part + 1, ']:'
    write(error_unit, '(a,i0,3a)') '  image ', j, trim(merge(' writes it in', ' reads it in ', wrote)), &
      ' ', place(before)
    write(error_unit, '(a,i0,3a)') '  image ', me, trim(merge(' writes it in', ' reads it in ', writes)), &
      ' ', place(line)
  end subroutine missing

  function name_of(at) result(r)                           ! the element at this place in the part of an image
    integer(wp), intent(in) :: at
    character(len=:), allocatable :: r
    character(len=20) :: digits
    character(len=64) :: name
    integer(wp), pointer :: info(:)
    integer(wp) :: e
    integer :: k, m
    r = '?'
    do m = 1, size(list)
      info => list(m)%info
      if (at < info(1) - 3 .or. at >= info(1) + info(2)) cycle
      k = int(info(3))
      name = transfer(info(7+2*k:), name)
      r = name(1:int(info(6+2*k)))
      if (k == 0) return
      e = max(0_wp, at - info(1)) / info(4)
      do k = 1, int(info(3))
        write(digits, '(i0)') info(4+2*k) + mod(e, info(5+2*k))
        e = e / info(5+2*k)
        r = r // merge('(', ',', k == 1) // trim(digits)
      end do
      r = r // ')'
      return
    end do
  end function name_of

  function place(line) result(r)                           ! file:line
    integer, intent(in) :: line
    character(len=:), allocatable :: r
    character(len=10) :: digits
    write(digits, '(i0)') mod(line, 1000000)
    r = trim(files(line / 1000000)) // ':' // trim(digits)
  end function place

  ! ------------------------------------------------ the first process
  ! Image i has ended. Its exit code is not 0: there was an error, and the others must end, too
  logical function goes_on(i, code)
    integer, intent(in) :: i, code
    integer :: k
    goes_on = .false.
    if (code /= 0) return
    c%state(i) = ENDED
    if (all(c%state(1:n) == ENDED)) return
    k = next_image()
    if (k == 0) return
    call give_turn(k)
    goes_on = .true.
  end function goes_on

  subroutine start_linux(seed)
    integer, intent(in) :: seed
    integer(wp) :: id(MOST), r
    integer, target :: status
    integer :: i, k, code
    do                                                     ! mmap, shared; the system need not have it all
      base = os_syscall(9_wp, 0_wp, HEAD + n * part + room, 3_wp, merge(33_wp, 16417_wp, part == fixed), -1_wp, 0_wp)
      if (base >= 0 .or. base <= -4096) exit
      if (.not. smaller()) call no_start()
    end do
    call open_head(.true., seed)
    do i = 1, n
      me = i
      id(i) = os_syscall(57_wp, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp, 0_wp)                            ! fork
      if (id(i) == 0) then
        r = os_syscall(157_wp, 1_wp, 9_wp, 0_wp, 0_wp, 0_wp, 0_wp)                             ! prctl: end with the parent
        call wait_for_turn()
        return
      end if
      if (id(i) < 0) then
        do k = 1, i - 1
          r = os_syscall(62_wp, id(k), 9_wp, 0_wp, 0_wp, 0_wp, 0_wp)                           ! kill
        end do
        call no_start()
      end if
    end do
    do
      r = os_syscall(61_wp, -1_wp, transfer(c_loc(status), r), 0_wp, 0_wp, 0_wp, 0_wp)         ! wait4
      if (r == -4) cycle                                   ! interrupted
      if (r < 0) stop 1, quiet=.true.
      do i = 1, n
        if (id(i) == r) exit
      end do
      if (i > n) cycle
      id(i) = 0
      code = ibits(status, 8, 8)
      if (iand(status, 127) /= 0) code = 128 + iand(status, 127)
      if (.not. goes_on(i, code)) exit
    end do
    do k = 1, n
      if (id(k) == 0) cycle
      r = os_syscall(62_wp, id(k), 9_wp, 0_wp, 0_wp, 0_wp, 0_wp)
      r = os_syscall(61_wp, id(k), 0_wp, 0_wp, 0_wp, 0_wp, 0_wp)
    end do
    call the_end(i, code)
  end subroutine start_linux

  ! The same with the functions of macOS. Pipe 0 is never written to: its other end is closed when the first process ends
  subroutine start_mac(seed)
    integer, intent(in) :: seed
    integer :: id(MOST), i, k, r, status, code
    do                                                     ! shared, without a file
      base = c_mmap(0_wp, HEAD + n * part + room, 3, merge(4097, 4161, part == fixed), -1, 0_wp)
      if (base /= -1) exit
      if (.not. smaller()) call no_start()
    end do
    call open_head(.true., seed)
    do i = 0, n
      if (c_pipe(ends(:, i)) /= 0) call no_start()
    end do
    do i = 1, n
      me = i
      id(i) = c_fork()
      if (id(i) == 0) then
        r = int(os_syscall(3_wp, int(ends(2, 0), kind=wp), 0_wp, 0_wp, 0_wp, 0_wp, 0_wp))      ! close
        call wait_for_turn()
        return
      end if
      if (id(i) < 0) then
        do k = 1, i - 1
          r = c_kill(id(k), 9)
        end do
        call no_start()
      end if
    end do
    call give_turn(1)
    do
      r = c_waitpid(-1, status, 0)
      if (r < 0) cycle                                     ! interrupted
      do i = 1, n
        if (id(i) == r) exit
      end do
      if (i > n) cycle
      id(i) = 0
      code = ibits(status, 8, 8)
      if (iand(status, 127) /= 0) code = 128 + iand(status, 127)
      if (.not. goes_on(i, code)) exit
    end do
    do k = 1, n
      if (id(k) == 0) cycle
      r = c_kill(id(k), 9)
      r = c_waitpid(id(k), status, 0)
    end do
    call the_end(i, code)
  end subroutine start_mac

  subroutine the_end(i, code)
    integer, intent(in) :: i, code
    if (code == 0 .and. any(c%state(1:n) /= ENDED)) then   ! nobody can go on
      call waiting()
      call how_to_repeat()
      stop 1, quiet=.true.
    end if
    if (code /= 0) then
      write(error_unit, '(2(a,i0))') 'Image ', i, ' has stopped all images with the exit code ', code
      call how_to_repeat()
    else if (c%misses > 0) then
      write(error_unit, '(a,i0)') 'Pairs of accesses without a sync between them: ', c%misses
      call how_to_repeat()
      stop 1, quiet=.true.
    end if
    stop code, quiet=.true.
  end subroutine the_end

  subroutine no_start()
    write(error_unit, '(a)') 'the images cannot be started'
    stop 1, quiet=.true.
  end subroutine no_start

  subroutine start_windows(id, seed)
    character(len=*), intent(in) :: id                     ! number of the image, of the first process; blank: this is the first
    integer, intent(in) :: seed
    integer(wp) :: process(MOST), startup(13), info(3), memory, r
    integer :: k, i, number, left, who(MOST), code
    character(len=40) :: name
    character(kind=c_char) :: file(1000)
    integer(wp) :: free
    if (id == ' ') then
      number = GetCurrentProcessId()
    else
      read(id, *) me, n, number, free
    end if
    write(name, '(a,i0)') 'enfor-', number
    do
      memory = HEAD + n * part + room                      ! 67108864: only reserved, see commit
      r = CreateFileMappingA(-1_wp, 0_wp, 4 + merge(0, 67108864, part == fixed), int(memory / 4294967296_wp), &
        low_word(memory), trim(name) // c_null_char)
      base = 0
      if (r /= 0) base = MapViewOfFile(r, 983071, 0, 0, 0_wp)
      if (base /= 0) exit
      if (id /= ' ') call no_start()
      if (.not. smaller()) call no_start()
    end do
    if (part > fixed) then
      call commit(base, int(HEAD, kind=wp))
      call commit_parts(0_wp, fixed)
    end if
    do k = 1, n
      write(name, '(a,i0,a,i0)') 'enfor-', number, '-', k
      turns(k) = CreateEventA(0_wp, 0, 0, trim(name) // c_null_char)
      if (turns(k) == 0) call no_start()
    end do
    call open_head(id == ' ', seed)
    if (id /= ' ') then
      parent = OpenProcess(1048576, 0, number)
      call wait_for_turn()
      return
    end if
    c%go(1) = 0
    if (GetModuleFileNameA(0_wp, file, size(file)) == 0) call no_start()
    startup = 0
    startup(1) = 104
    do i = 1, n
      write(name, '(i0,3(1x,i0))') i, n, number, part - fixed
      k = SetEnvironmentVariableA('ENFOR_IMAGE' // c_null_char, trim(name) // c_null_char)
      if (CreateProcessA(file, GetCommandLineA(), 0_wp, 0_wp, 1, 0, 0_wp, 0_wp, startup, info) == 0) then
        do k = 1, i - 1
          code = TerminateProcess(process(k), 1)
        end do
        call no_start()
      end if
      process(i) = info(1)
      who(i) = i
    end do
    call give_turn(1)
    left = n
    do
      k = WaitForMultipleObjects(left, process, 0, -1) + 1
      if (k < 1 .or. k > left) stop 1, quiet=.true.
      i = GetExitCodeProcess(process(k), code)
      i = who(k)
      process(k:left-1) = process(k+1:left)
      who(k:left-1) = who(k+1:left)
      left = left - 1
      if (.not. goes_on(i, code)) exit
    end do
    do k = 1, left
      number = TerminateProcess(process(k), 1)
    end do
    call the_end(i, code)
  end subroutine start_windows

  subroutine commit(address, bytes)                        ! Windows: memory for reserved addresses
    integer(wp), intent(in) :: address, bytes
    if (bytes <= 0) return
    if (VirtualAlloc(address, bytes, 4096, 4) /= 0) return
    write(error_unit, '(a)') 'There is not enough memory for the coarrays'
    error stop 1, quiet=.true.
  end subroutine commit

  subroutine commit_parts(at, bytes)                       ! this place in the parts of all images, and the notes about it
    integer(wp), intent(in) :: at, bytes
    integer(wp) :: width
    integer :: k
    width = 2 * (n + 1)                                    ! bytes of notes for a byte
    do k = 0, n - 1
      call commit(base + HEAD + k * part + at, bytes)
      if (room > 0) call commit(base + HEAD + n * part + (k * part + at) * width, bytes * width)
    end do
  end subroutine commit_parts

  integer function low_word(k)
    integer(wp), intent(in) :: k
    integer(wp) :: m
    m = iand(k, 4294967295_wp)
    if (m > 2147483647_wp) m = m - 4294967296_wp
    low_word = int(m)
  end function low_word
end module enfor_coarray
!@ co_sum co_max co_min co_broadcast
! Every image puts its values into its place in the common memory, in parts if they are many; image 1 combines them
module enfor_collectives
  use enfor_coarray, only: co_join, co_meet, co_slot, co_order, me, n
  use iso_c_binding, only: c_f_pointer
  implicit none
  private
  public :: co_sum, co_max, co_min, co_broadcast
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8 complex(4):8 complex(8):16
  interface co_sum
    module procedure sum0_$N, sum1_$N, sum2_$N, sum3_$N
  end interface co_sum
!end repeat
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8
  interface co_max
    module procedure max0_$N, max1_$N, max2_$N, max3_$N
  end interface co_max
!end repeat
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8
  interface co_min
    module procedure min0_$N, min1_$N, min2_$N, min3_$N
  end interface co_min
!end repeat
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8 complex(4):8 complex(8):16 logical(4):4
  interface co_broadcast
    module procedure cast0_$N, cast1_$N, cast2_$N, cast3_$N
  end interface co_broadcast
!end repeat
  interface co_broadcast
    module procedure text0, text1
  end interface co_broadcast

contains

  integer function image_of(k)
    integer, intent(in), optional :: k
    image_of = 0
    if (present(k)) image_of = merge(k, -1, k > 0)
  end function image_of

!repeat integer(4):4 integer(8):8 real(4):4 real(8):8 complex(4):8 complex(8):16
  subroutine sums_$N(v, what, root)
    $1, intent(inout) :: v(:)
    integer, intent(in) :: what, root
    $1, pointer :: p(:), q(:)
    $1 :: total(2048 / $2)
    integer :: first, m, k, order(n)
    call co_join(what, size(v) * $2_8, root)
    do first = 1, size(v), size(total)
      m = min(size(total), size(v) - first + 1)
      call c_f_pointer(co_slot(me), p, [m])
      p = v(first:first+m-1)
      call co_meet()
      if (me == 1) then                                    ! this image does it for all
        call co_order(order)
        call c_f_pointer(co_slot(order(1)), p, [m])
        total(1:m) = p
        do k = 2, n
          call c_f_pointer(co_slot(order(k)), p, [m])
          total(1:m) = total(1:m) + p
        end do
        call c_f_pointer(co_slot(1), q, [m])
        q = total(1:m)
      end if
      call co_meet()
      call c_f_pointer(co_slot(1), p, [m])
      if (root == 0 .or. root == me) v(first:first+m-1) = p
      call co_meet()
    end do
  end subroutine sums_$N
!end repeat
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8
  subroutine ends_$N(v, what, root)
    $1, intent(inout) :: v(:)
    integer, intent(in) :: what, root
    $1, pointer :: p(:), q(:)
    $1 :: total(2048 / $2)
    integer :: first, m, k, order(n)
    call co_join(what, size(v) * $2_8, root)
    do first = 1, size(v), size(total)
      m = min(size(total), size(v) - first + 1)
      call c_f_pointer(co_slot(me), p, [m])
      p = v(first:first+m-1)
      call co_meet()
      if (me == 1) then                                    ! this image does it for all
        call co_order(order)
        call c_f_pointer(co_slot(order(1)), p, [m])
        total(1:m) = p
        do k = 2, n
          call c_f_pointer(co_slot(order(k)), p, [m])
          if (what == 2) then
            total(1:m) = max(total(1:m), p)
          else
            total(1:m) = min(total(1:m), p)
          end if
        end do
        call c_f_pointer(co_slot(1), q, [m])
        q = total(1:m)
      end if
      call co_meet()
      call c_f_pointer(co_slot(1), p, [m])
      if (root == 0 .or. root == me) v(first:first+m-1) = p
      call co_meet()
    end do
  end subroutine ends_$N
!end repeat
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8 complex(4):8 complex(8):16 logical(4):4
  subroutine share_$N(v, root)
    $1, intent(inout) :: v(:)
    integer, intent(in) :: root
    $1, pointer :: p(:)
    integer :: first, m
    call co_join(4, size(v) * $2_8, root)
    do first = 1, size(v), 2048 / $2
      m = min(2048 / $2, size(v) - first + 1)
      call c_f_pointer(co_slot(1), p, [m])
      if (me == root) p = v(first:first+m-1)
      call co_meet()
      v(first:first+m-1) = p
      call co_meet()
    end do
  end subroutine share_$N
!end repeat
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8 complex(4):8 complex(8):16
  subroutine sum0_$N(a, result_image)
    $1, intent(inout) :: a
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = [a]
    call sums_$N(v, 1, image_of(result_image))
    a = v(1)
  end subroutine sum0_$N
  subroutine sum1_$N(a, result_image)
    $1, intent(inout) :: a(:)
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = a
    call sums_$N(v, 1, image_of(result_image))
    a = v
  end subroutine sum1_$N
  subroutine sum2_$N(a, result_image)
    $1, intent(inout) :: a(:,:)
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = reshape(a, [size(a)])
    call sums_$N(v, 1, image_of(result_image))
    a = reshape(v, shape(a))
  end subroutine sum2_$N
  subroutine sum3_$N(a, result_image)
    $1, intent(inout) :: a(:,:,:)
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = reshape(a, [size(a)])
    call sums_$N(v, 1, image_of(result_image))
    a = reshape(v, shape(a))
  end subroutine sum3_$N
!end repeat
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8
  subroutine max0_$N(a, result_image)
    $1, intent(inout) :: a
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = [a]
    call ends_$N(v, 2, image_of(result_image))
    a = v(1)
  end subroutine max0_$N
  subroutine max1_$N(a, result_image)
    $1, intent(inout) :: a(:)
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = a
    call ends_$N(v, 2, image_of(result_image))
    a = v
  end subroutine max1_$N
  subroutine max2_$N(a, result_image)
    $1, intent(inout) :: a(:,:)
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = reshape(a, [size(a)])
    call ends_$N(v, 2, image_of(result_image))
    a = reshape(v, shape(a))
  end subroutine max2_$N
  subroutine max3_$N(a, result_image)
    $1, intent(inout) :: a(:,:,:)
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = reshape(a, [size(a)])
    call ends_$N(v, 2, image_of(result_image))
    a = reshape(v, shape(a))
  end subroutine max3_$N
!end repeat
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8
  subroutine min0_$N(a, result_image)
    $1, intent(inout) :: a
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = [a]
    call ends_$N(v, 3, image_of(result_image))
    a = v(1)
  end subroutine min0_$N
  subroutine min1_$N(a, result_image)
    $1, intent(inout) :: a(:)
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = a
    call ends_$N(v, 3, image_of(result_image))
    a = v
  end subroutine min1_$N
  subroutine min2_$N(a, result_image)
    $1, intent(inout) :: a(:,:)
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = reshape(a, [size(a)])
    call ends_$N(v, 3, image_of(result_image))
    a = reshape(v, shape(a))
  end subroutine min2_$N
  subroutine min3_$N(a, result_image)
    $1, intent(inout) :: a(:,:,:)
    integer, intent(in), optional :: result_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = reshape(a, [size(a)])
    call ends_$N(v, 3, image_of(result_image))
    a = reshape(v, shape(a))
  end subroutine min3_$N
!end repeat
!repeat integer(4):4 integer(8):8 real(4):4 real(8):8 complex(4):8 complex(8):16 logical(4):4
  subroutine cast0_$N(a, source_image)
    $1, intent(inout) :: a
    integer, intent(in) :: source_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = [a]
    call share_$N(v, source_image)
    a = v(1)
  end subroutine cast0_$N
  subroutine cast1_$N(a, source_image)
    $1, intent(inout) :: a(:)
    integer, intent(in) :: source_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = a
    call share_$N(v, source_image)
    a = v
  end subroutine cast1_$N
  subroutine cast2_$N(a, source_image)
    $1, intent(inout) :: a(:,:)
    integer, intent(in) :: source_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = reshape(a, [size(a)])
    call share_$N(v, source_image)
    a = reshape(v, shape(a))
  end subroutine cast2_$N
  subroutine cast3_$N(a, source_image)
    $1, intent(inout) :: a(:,:,:)
    integer, intent(in) :: source_image
    $1, allocatable :: v(:)
    if (n == 1) return
    v = reshape(a, [size(a)])
    call share_$N(v, source_image)
    a = reshape(v, shape(a))
  end subroutine cast3_$N
!end repeat

  subroutine text0(a, source_image)
    character(len=*), intent(inout) :: a
    integer, intent(in) :: source_image
    integer :: v(len(a)), k
    if (n == 1) return
    v = [(ichar(a(k:k)), k = 1, len(a))]
    call share_1(v, source_image)
    do k = 1, len(a)
      a(k:k) = achar(v(k))
    end do
  end subroutine text0

  subroutine text1(a, source_image)
    character(len=*), intent(inout) :: a(:)
    integer, intent(in) :: source_image
    integer :: k
    do k = 1, size(a)
      call text0(a(k), source_image)
    end do
  end subroutine text1
end module enfor_collectives
