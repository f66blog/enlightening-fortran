! f_metal.f90 - like f_webgpu.f90, for programs translated with -mac -gpu: Metal, the GPU of Apple silicon. The program for
! the GPU is text in MSL (made by src/m_msl.f90), which macOS translates when it is first needed. Metal is used through
! the functions of the Objective-C runtime, which are looked for when the program runs, so that it also starts where
! there is no Metal. Every array has its own buffer (in MSL m1, m2 ...). Large allocations (from 1 MB on) are placed at
! the boundary of a page of 16 KB by gpu_big_alloc; the GPU borrows such a block as it is (newBufferWithBytesNoCopy),
! because the memory of Apple silicon is shared. The other arrays are copied to one buffer, those that change also back.
! The description desc and b: see f_gpu.f90.
! With the variable ENFOR_GPU_REPORT in the environment, the program tells what happens (on standard error).
!@ run_on_metal
module enfor_metal
  use iso_c_binding, only: c_ptr, c_funptr, c_f_pointer, c_f_procpointer, c_loc, c_int64_t, c_int, c_char, &
    c_null_char, c_associated
  implicit none
  private
  public :: run_on_metal, gpu_big_alloc, gpu_big_free, gpu_finish
  integer, parameter :: wp = c_int64_t, MAXARR = 15, MAXPAR = 400, MAXKERNEL = 500, WIDE = 100000, MAXBLOCK = 2000
  ! a page of macOS on Apple silicon has 16 KB; the runtime library knows the blocks by addresses that are a multiple of 64 KB
  integer(wp), parameter :: PAGE = 65536
  real(8), parameter :: FIRST_WORK = 1.5d8                 ! at once, as long as nobody knows the speed
  real(8), parameter :: ONE_CORE = 15d-12                  ! seconds for one unit of work on one core (an M4)
  abstract interface
    ! objc_msgSend has to be called with the arguments of the method, every sort with its own interface. Objects,
    ! selectors, pointers and numbers are all 8 bytes, and a structure of more than 16 bytes is passed by its address
    function msg0_i(o, s) bind(c) result(r)
      import :: wp
      integer(wp), value :: o, s
      integer(wp) :: r
    end function msg0_i
    function msg1_i(o, s, a) bind(c) result(r)
      import :: wp
      integer(wp), value :: o, s, a
      integer(wp) :: r
    end function msg1_i
    function msg2_i(o, s, a, b) bind(c) result(r)
      import :: wp
      integer(wp), value :: o, s, a, b
      integer(wp) :: r
    end function msg2_i
    function msg3_i(o, s, a, b, c) bind(c) result(r)
      import :: wp
      integer(wp), value :: o, s, a, b, c
      integer(wp) :: r
    end function msg3_i
    function msg4_i(o, s, a, b, c, d) bind(c) result(r)
      import :: wp
      integer(wp), value :: o, s, a, b, c, d
      integer(wp) :: r
    end function msg4_i
    function none_i() bind(c) result(r)
      import :: wp
      integer(wp) :: r
    end function none_i
    subroutine one_i(a) bind(c)
      import :: wp
      integer(wp), value :: a
    end subroutine one_i
    function named_i(name) bind(c) result(r)
      import :: c_char, wp
      character(kind=c_char), intent(in) :: name(*)
      integer(wp) :: r
    end function named_i
  end interface
  interface
    function dlopen(name, mode) bind(c, name='dlopen') result(handle)
      import :: c_char, c_int, c_ptr
      character(kind=c_char), intent(in) :: name(*)
      integer(c_int), value :: mode
      type(c_ptr) :: handle
    end function dlopen
    function dlsym(handle, name) bind(c, name='dlsym') result(address)
      import :: c_char, c_ptr, c_funptr
      type(c_ptr), value :: handle
      character(kind=c_char), intent(in) :: name(*)
      type(c_funptr) :: address
    end function dlsym
    function getenv(name) bind(c, name='getenv') result(r)
      import :: c_char, wp
      character(kind=c_char), intent(in) :: name(*)
      integer(wp) :: r
    end function getenv
    function strlen(s) bind(c, name='strlen') result(r)
      import :: wp
      integer(wp), value :: s
      integer(wp) :: r
    end function strlen
    function mmap(address, n, protection, flags, file, offset) bind(c, name='mmap') result(r)
      import :: wp, c_int
      integer(wp), value :: address, n, offset
      integer(c_int), value :: protection, flags, file
      integer(wp) :: r
    end function mmap
    function munmap(address, n) bind(c, name='munmap') result(r)
      import :: wp, c_int
      integer(wp), value :: address, n
      integer(c_int) :: r
    end function munmap
    function memcpy(to, from, n) bind(c, name='memcpy') result(r)
      import :: wp
      integer(wp), value :: to, from, n
      integer(wp) :: r
    end function memcpy
    subroutine os_clock(count, rate)       ! services of the runtime library
      import :: wp
      integer(wp), intent(out) :: count, rate
    end subroutine os_clock
  end interface

  procedure(msg0_i), pointer :: msg0 => null()
  procedure(msg1_i), pointer :: msg1 => null()
  procedure(msg2_i), pointer :: msg2 => null()
  procedure(msg3_i), pointer :: msg3 => null()
  procedure(msg4_i), pointer :: msg4 => null()
  procedure(none_i), pointer :: pool_push => null(), default_device => null(), all_devices => null()
  procedure(one_i), pointer :: pool_pop => null()
  procedure(named_i), pointer :: selector => null(), class => null()

  type :: kernel_t
    integer(wp) :: pipeline(2) = 0                         ! arrays not side by side, side by side
    logical :: failed(2) = .false.
    real(8) :: rate = 0                                    ! work that may be started at once
    real(8) :: waited = 0                                  ! the time on the CPU before the translation, estimated
    integer :: runs = 0, rest = 0, pause = 8               ! on the GPU; the next times on the CPU; then rest = pause
  end type kernel_t
  type(kernel_t) :: kernels(MAXKERNEL)
  integer :: nkernel = 0
  integer :: state = 0                                     ! 0 not started, 1 ready, 2 there is no GPU
  logical :: report = .false.
  real(8) :: expected = 0.05d0, translating = 0            ! the time of a translation: expected, and spent just now
  integer(wp) :: device = 0, queue = 0, most = 0, frequency = 1
  integer(wp) :: par_buffer = 0, mem_buffer = 0, mem_size = 0, res_buffer = 0, res_size = 0
  type :: block_t                                          ! memory from gpu_big_alloc
    integer(wp) :: address = 0, size = 0
    integer(wp) :: buffer = 0                              ! lent to the GPU (0: not yet, -1: not possible)
  end type block_t
  type(block_t) :: blocks(MAXBLOCK)
  integer :: nblock = 0
  character(kind=c_char), target :: main_name(10) = ['e', 'n', 'f', 'o', 'r', '_', 'm', 'a', 'i', 'n']
contains
  logical function run_on_metal(desc, b) result(done)
    integer, intent(inout), target :: desc(*)
    integer(wp), intent(inout) :: b(*)
    real(8) :: work, one, w(100)
    integer :: i, k, n, base
    integer(wp) :: pool, t0, t1
    logical :: vague
    done = .false.
    vague = .false.
    one = 0
    w = 1
    do i = 1, desc(5)                                      ! the work of one iteration
      base = 10 + 3 * (i - 1)
      n = int(min(max(b(3 + i), -1_wp), 2000000000_wp))
      if (n < 0) then
        n = desc(base + 3)
        if (n > 1) vague = .true.                          ! a loop (1: a function)
      end if
      w(i) = n
      k = desc(base + 1)
      if (k > 0) w(i) = w(i) * w(k)
      one = one + w(i) * desc(base + 2)
    end do
    work = one
    do i = 1, desc(4)
      if (b(i) <= 0 .or. b(i) > 2147000000_wp) return
      work = work * b(i)
    end do
    if (work < 1000.0d0 * desc(9) .or. state == 2) return
    if (desc(1) == 0) then                                 ! a new program
      if (nkernel < MAXKERNEL) then
        nkernel = nkernel + 1
        desc(1) = nkernel
      else
        desc(1) = -1
      end if
    end if
    if (desc(1) > 0) then
      k = desc(1)
      if (state == 0) report = getenv('ENFOR_GPU_REPORT' // c_null_char) /= 0
      if (desc(9) > 0) then                                ! with -gpu-always, always the GPU
        if (.not. worth(kernels(k), k, work)) return
      end if
      if (state == 0) call start()
      if (state == 1) then
        translating = 0
        call os_clock(t0, frequency)
        pool = pool_push()
        call go(desc, b, work, merge(2, merge(1, 0, one > 200), vague), done)
        call pool_pop(pool)
        call os_clock(t1, frequency)
        if (done .and. desc(9) > 0) call judge(kernels(k), k, work, real(t1 - t0, kind=8) / frequency - translating)
      end if
    end if
    if (.not. done .and. desc(9) == 0) write (0, '(a)') 'note: the CPU executes a do concurrent construct'
  end function run_on_metal

  ! the GPU, or one core of the CPU? A program is translated when the CPU has spent about the time of a translation
  ! on it, so at most that is lost. Later, the GPU is left for a while when it was slower than one core.
  logical function worth(kernel, k, work) result(yes)
    type(kernel_t), intent(inout) :: kernel
    integer, intent(in) :: k
    real(8), intent(in) :: work
    yes = .false.
    if (all(kernel%pipeline == 0) .and. .not. all(kernel%failed)) then
      if (kernel%waited < expected) then
        kernel%waited = kernel%waited + work * ONE_CORE
        if (kernel%waited < expected) return
      end if
    end if
    if (kernel%rest > 0) then
      kernel%rest = kernel%rest - 1
      return
    end if
    yes = .true.
    if (report .and. kernel%runs == 0) write(0, '(a,i0,a,f8.4,a)') 'metal: program ', k, &
      ' to the GPU; one core of the CPU would need about ', work * ONE_CORE, ' s'
  end function worth

  subroutine judge(kernel, k, work, spent)
    type(kernel_t), intent(inout) :: kernel
    integer, intent(in) :: k
    real(8), intent(in) :: work, spent
    kernel%runs = kernel%runs + 1
    if (kernel%runs == 1) return                           ! the first time costs more
    if (spent <= work * ONE_CORE) then
      kernel%pause = 8
      return
    end if
    kernel%rest = kernel%pause
    if (report) write(0, '(a,i0,a,f8.4,a,f8.4,a,i0,a)') 'metal: program ', k, ' took ', spent, &
      ' s on the GPU, one core of the CPU about ', work * ONE_CORE, ' s; the next ', kernel%rest, ' times on the CPU'
    kernel%pause = min(2 * kernel%pause, 1024)
  end subroutine judge

  integer function low_half(v)
    integer(wp), intent(in) :: v
    integer(wp) :: x
    x = iand(v, 4294967295_wp)
    if (x > 2147483647_wp) x = x - 4294967296_wp
    low_half = int(x)
  end function low_half

  integer(wp) function number_of(p)
    type(c_ptr), intent(in) :: p
    number_of = transfer(p, 0_wp)
  end function number_of

  type(c_ptr) function pointer_of(a)
    integer(wp), intent(in) :: a
    type(c_ptr) :: p(1)
    p = transfer([a], p)
    pointer_of = p(1)
  end function pointer_of

  ! ---------------------------------------------------------------- Objective-C
  integer(wp) function sel(name)
    character(len=*), intent(in) :: name
    sel = selector(name // c_null_char)
  end function sel

  integer(wp) function send0(o, name)
    integer(wp), intent(in) :: o
    character(len=*), intent(in) :: name
    send0 = msg0(o, sel(name))
  end function send0

  integer(wp) function send1(o, name, a)
    integer(wp), intent(in) :: o, a
    character(len=*), intent(in) :: name
    send1 = msg1(o, sel(name), a)
  end function send1

  integer(wp) function send2(o, name, a, b)
    integer(wp), intent(in) :: o, a, b
    character(len=*), intent(in) :: name
    send2 = msg2(o, sel(name), a, b)
  end function send2

  integer(wp) function send4(o, name, a, b, c, d)
    integer(wp), intent(in) :: o, a, b, c, d
    character(len=*), intent(in) :: name
    send4 = msg4(o, sel(name), a, b, c, d)
  end function send4

  integer(wp) function send3(o, name, a, b, c)
    integer(wp), intent(in) :: o, a, b, c
    character(len=*), intent(in) :: name
    send3 = msg3(o, sel(name), a, b, c)
  end function send3

  subroutine release(o)
    integer(wp), intent(inout) :: o
    integer(wp) :: r
    if (o /= 0) r = send0(o, 'release')
    o = 0
  end subroutine release

  logical function responds(o, name)       ! BOOL is one byte
    integer(wp), intent(in) :: o
    character(len=*), intent(in) :: name
    responds = iand(send1(o, 'respondsToSelector:', sel(name)), 255_wp) /= 0
  end function responds

  integer(wp) function string(at, n)       ! NSString, which must be released
    integer(wp), intent(in) :: at, n
    string = send3(send0(class('NSString' // c_null_char), 'alloc'), 'initWithBytes:length:encoding:', at, n, 4_wp)
  end function string

  subroutine say_c(what, s, length)        ! a line with the text of a C string, or of length bytes
    character(len=*), intent(in) :: what
    integer(wp), intent(in) :: s
    integer(wp), intent(in), optional :: length
    integer, target :: words(1000)
    character(len=4000) :: text
    integer(wp) :: n, done, k, r
    integer :: i
    if (s == 0) then
      write(0, '(2a)') what, '(nothing)'
      return
    end if
    if (present(length)) then
      n = length
    else
      n = strlen(s)
    end if
    done = 0
    do
      k = min(n - done, 4000_wp)
      r = memcpy(number_of(c_loc(words)), s + done, k)
      do i = 1, int(k)
        text(i:i) = achar(iand(ishft(words((i + 3) / 4), -8 * mod(i - 1, 4)), 255))
      end do
      if (done == 0) write(0, '(2a)') what, text(1:k)
      if (done > 0) write(0, '(a)') text(1:k)
      done = done + k
      if (done >= n) exit
    end do
  end subroutine say_c

  subroutine say_error(what, error)        ! what Metal says about it
    character(len=*), intent(in) :: what
    integer(wp), intent(in) :: error
    if (.not. report) return
    if (error == 0) then
      write(0, '(2a)') what, ' (without a message)'
    else
      call say_c(what // ': ', send0(send0(error, 'localizedDescription'), 'UTF8String'))
    end if
  end subroutine say_error

  ! ---------------------------------------------------------------- the device
  subroutine start()
    type(c_ptr) :: metal, objc, other
    type(c_funptr) :: f
    integer(wp) :: pool, list, count
    state = 2
    call os_clock(count, frequency)
    report = getenv('ENFOR_GPU_REPORT' // c_null_char) /= 0
    ! a program without windows gets a device only if Core Graphics is there, too
    other = dlopen('/System/Library/Frameworks/CoreGraphics.framework/CoreGraphics' // c_null_char, 1)
    other = dlopen('/System/Library/Frameworks/Foundation.framework/Foundation' // c_null_char, 1)
    metal = dlopen('/System/Library/Frameworks/Metal.framework/Metal' // c_null_char, 1)
    objc = dlopen('/usr/lib/libobjc.A.dylib' // c_null_char, 1)
    if (.not. (c_associated(metal) .and. c_associated(objc))) then
      if (report) write(0, '(a)') 'metal: there is no Metal'
      return
    end if
    f = dlsym(objc, 'objc_msgSend' // c_null_char)
    if (.not. c_associated(f)) return
    call c_f_procpointer(f, msg0)
    call c_f_procpointer(f, msg1)
    call c_f_procpointer(f, msg2)
    call c_f_procpointer(f, msg3)
    call c_f_procpointer(f, msg4)
    call c_f_procpointer(dlsym(objc, 'sel_registerName' // c_null_char), selector)
    call c_f_procpointer(dlsym(objc, 'objc_getClass' // c_null_char), class)
    call c_f_procpointer(dlsym(objc, 'objc_autoreleasePoolPush' // c_null_char), pool_push)
    call c_f_procpointer(dlsym(objc, 'objc_autoreleasePoolPop' // c_null_char), pool_pop)
    call c_f_procpointer(dlsym(metal, 'MTLCreateSystemDefaultDevice' // c_null_char), default_device)
    call c_f_procpointer(dlsym(metal, 'MTLCopyAllDevices' // c_null_char), all_devices)
    if (.not. (associated(selector) .and. associated(class) .and. associated(pool_push) .and. associated(pool_pop) &
               .and. associated(default_device))) then
      if (report) write(0, '(a)') 'metal: functions of Metal or Objective-C are missing'
      return
    end if
    pool = pool_push()
    device = default_device()
    if (device == 0 .and. associated(all_devices)) then
      list = all_devices()
      if (list /= 0) then
        if (send0(list, 'count') > 0) device = send0(send1(list, 'objectAtIndex:', 0_wp), 'retain')
        call release(list)
      end if
    end if
    if (device /= 0) then
      queue = send0(device, 'newCommandQueue')
      most = send0(device, 'maxBufferLength')
      par_buffer = send2(device, 'newBufferWithLength:options:', 4_wp * MAXPAR, 0_wp)        ! shared memory
      if (report) call say_c('metal: device ', send0(send0(device, 'name'), 'UTF8String'))
      if (queue /= 0 .and. par_buffer /= 0 .and. most > 0) state = 1
    else if (report) then
      write(0, '(a)') 'metal: there is no device'
    end if
    call pool_pop(pool)
  end subroutine start

  ! the program for the GPU: k its number, c 1 or 2 (arrays side by side?)
  subroutine translate(desc, k, c)
    integer, intent(inout), target :: desc(*)
    integer, intent(in) :: k, c
    integer(wp), target :: error
    integer(wp) :: text, options, library, fname, f, pipeline, r, t0, t1
    kernels(k)%failed(c) = .true.
    call os_clock(t0, frequency)
    desc(desc(3) + 4) = iachar(merge('1', '0', c == 2)) + 32 * 256 + 32 * 65536 + 32 * 16777216      ! #define E_CLOSE 1
    text = string(number_of(c_loc(desc(desc(3)))), 4_wp * desc(2))
    options = send0(send0(class('MTLCompileOptions' // c_null_char), 'alloc'), 'init')
    if (text == 0 .or. options == 0) then
      call release(text)
      call release(options)
      return
    end if
    if (responds(options, 'setMathMode:')) then           ! macOS 15: MTLMathModeSafe
      r = send1(options, 'setMathMode:', 0_wp)
    else
      r = send1(options, 'setFastMathEnabled:', 0_wp)
    end if
    if (responds(options, 'setMathFloatingPointFunctions:')) r = send1(options, 'setMathFloatingPointFunctions:', 1_wp)
    error = 0
    library = send3(device, 'newLibraryWithSource:options:error:', text, options, number_of(c_loc(error)))
    call release(text)
    call release(options)
    if (library == 0) then
      call say_error('metal: the MSL text cannot be translated', error)
      if (report) call say_c('metal: the text was' // achar(10), number_of(c_loc(desc(desc(3)))), 4_wp * desc(2))
      return
    end if
    fname = string(number_of(c_loc(main_name)), 10_wp)
    f = send1(library, 'newFunctionWithName:', fname)
    call release(fname)
    call release(library)
    if (f == 0) then
      if (report) write(0, '(a)') 'metal: the function enfor_main is missing'
      return
    end if
    error = 0
    pipeline = send2(device, 'newComputePipelineStateWithFunction:error:', f, number_of(c_loc(error)))
    call release(f)
    if (pipeline == 0) then
      call say_error('metal: no pipeline', error)
      return
    end if
    if (send0(pipeline, 'maxTotalThreadsPerThreadgroup') < 64) then
      if (report) write(0, '(a)') 'metal: the GPU cannot calculate 64 iterations together'
      call release(pipeline)
      return
    end if
    kernels(k)%pipeline(c) = pipeline
    kernels(k)%failed(c) = .false.
    call os_clock(t1, frequency)
    expected = real(t1 - t0, kind=8) / real(frequency, kind=8)
    translating = translating + expected
    if (report) write(0, '(a,i0,3a,f8.4,a)') 'metal: program ', k, ' (', trim(merge('arrays side by side    ', &
      'arrays not side by side', c == 2)), ') translated in ', real(t1 - t0, kind=8) / real(frequency, kind=8), ' s'
  end subroutine translate

  ! a buffer of the GPU in shared memory with at least n bytes; it is used again if it is large enough
  subroutine buffer(b, size, n, ok)
    integer(wp), intent(inout) :: b, size
    integer(wp), intent(in) :: n
    logical, intent(out) :: ok
    integer(wp) :: m
    m = max(65536_wp, n)
    ok = .true.
    if (b /= 0 .and. size >= m) return
    call release(b)
    size = min(most, (int(m * 1.25d0, kind=wp) + 255) / 256 * 256)
    b = send2(device, 'newBufferWithLength:options:', size, 0_wp)
    ok = b /= 0 .and. size >= n
    if (.not. ok) size = 0
  end subroutine buffer

  ! ---------------------------------------------------------------- memory that the GPU borrows
  ! Allocations from 1 MB on (the runtime library calls this): pages of their own, which the GPU can use as they are
  integer(wp) function gpu_big_alloc(bytes) result(a)
    integer(wp), intent(in) :: bytes
    integer(wp) :: size, raw, extra
    integer :: k, r
    a = 0
    do k = 1, nblock
      if (blocks(k)%address == 0) exit
    end do
    if (k > MAXBLOCK) return
    size = (bytes + PAGE - 1) / PAGE * PAGE
    raw = mmap(0_wp, size + PAGE, 3, 4098, -1, 0_wp)      ! read and write; MAP_PRIVATE, MAP_ANON
    if (raw == -1 .or. raw == 0) return
    a = (raw + PAGE - 1) / PAGE * PAGE
    extra = a - raw
    if (extra > 0) r = munmap(raw, extra)
    r = munmap(a + size, PAGE - extra)
    nblock = max(nblock, k)
    blocks(k) = block_t(a, size, 0_wp)
  end function gpu_big_alloc

  integer(wp) function gpu_big_free(a) result(done)        ! 1 if it was such a block
    integer(wp), intent(in) :: a
    integer :: k, r
    done = 0
    do k = 1, nblock
      if (blocks(k)%address == a) exit
    end do
    if (k > nblock) return
    if (blocks(k)%buffer > 0) call release(blocks(k)%buffer)        ! the GPU forgets it before it is gone
    r = munmap(a, blocks(k)%size)
    blocks(k) = block_t()
    done = 1
  end function gpu_big_free

  subroutine gpu_finish()                  ! at the end of the program: every construct has waited for the GPU already
  end subroutine gpu_finish

  integer function block_of(first, last)   ! the block that contains these bytes, or 0
    integer(wp), intent(in) :: first, last
    integer :: k
    block_of = 0
    do k = 1, nblock
      if (blocks(k)%address == 0 .or. blocks(k)%buffer < 0) cycle
      if (first >= blocks(k)%address .and. last <= blocks(k)%address + blocks(k)%size) then
        block_of = k
        return
      end if
    end do
  end function block_of

  logical function lent(k)                 ! the buffer of block k for the GPU
    integer, intent(in) :: k
    if (blocks(k)%buffer == 0) then
      blocks(k)%buffer = send4(device, 'newBufferWithBytesNoCopy:length:options:deallocator:', blocks(k)%address, &
        blocks(k)%size, 0_wp, 0_wp)
      if (blocks(k)%buffer == 0) blocks(k)%buffer = -1
      if (blocks(k)%buffer < 0 .and. report) write(0, '(a)') 'metal: a block cannot be lent to the GPU'
    end if
    lent = blocks(k)%buffer > 0
  end function lent

  ! ---------------------------------------------------------------- one construct
  subroutine go(desc, b, work, care, done)
    integer, intent(inout), target :: desc(*)
    integer(wp), intent(inout) :: b(*)
    real(8), intent(in) :: work
    integer, intent(in) :: care
    logical, intent(out) :: done
    integer(wp) :: lo(MAXARR), hi(MAXARR), at(MAXARR), origin(MAXARR), base(MAXARR), first, last, total, v
    integer(wp) :: buffers(MAXARR + 1), offsets(MAXARR + 1), copied
    integer(wp), pointer :: d(:)
    integer, target :: p(MAXPAR), how(2, 50)
    integer(wp), target :: values(50)
    integer :: group(MAXARR), blk(MAXARR), n, i, k, j, a, rank, scalars, arrays, red, c
    logical :: changed(MAXARR), again, close, ok
    done = .false.
    n = desc(7)
    scalars = 10 + 3 * desc(5)
    arrays = scalars + desc(6)
    red = desc(10)
    p = 0
    ! --- which part of the memory does every array occupy?
    do i = 1, n
      a = arrays + 4 * (i - 1)
      rank = desc(a + 2)
      changed(i) = btest(desc(a + 3), 0)
      call c_f_pointer(pointer_of(b(3 + desc(5) + desc(6) + i)), d, [2 + 3 * rank])
      if (d(1) == 0 .or. iand(d(1), 3_wp) /= 0) return
      lo(i) = d(1)
      hi(i) = d(1)
      origin(i) = d(2)
      do k = 1, rank
        if (d(3 * k + 1) <= 0 .or. iand(d(3 * k + 2), 3_wp) /= 0) return
        v = (d(3 * k + 1) - 1) * d(3 * k + 2)
        lo(i) = lo(i) + min(v, 0_wp)
        hi(i) = hi(i) + max(v, 0_wp)
        p(desc(a + 1) + k + 1) = int(d(3 * k + 2) / 4)
      end do
      hi(i) = hi(i) + desc(a + 4)
      blk(i) = block_of(lo(i), hi(i))
    end do
    ! --- an array that is partly in a block: every array in that block is copied, so that nobody writes there twice
    do i = 1, n
      if (blk(i) /= 0) cycle
      do k = 1, nblock
        if (blocks(k)%address == 0) cycle
        if (lo(i) >= blocks(k)%address + blocks(k)%size .or. hi(i) <= blocks(k)%address) cycle
        do j = 1, n
          if (blk(j) == k) blk(j) = 0
        end do
      end do
    end do
    do i = 1, n
      if (blk(i) /= 0) then
        if (.not. lent(blk(i))) blk(i) = 0
      end if
    end do
    ! --- the other arrays are copied; those that overlap together
    total = 0
    group = 0
    do i = 1, n
      if (group(i) /= 0 .or. blk(i) /= 0) cycle
      group(i) = i
      first = lo(i)
      last = hi(i)
      again = .true.
      do while (again)
        again = .false.
        do j = i + 1, n
          if (group(j) /= 0 .or. blk(j) /= 0 .or. lo(j) >= last .or. hi(j) <= first) cycle
          group(j) = i
          first = min(first, lo(j))
          last = max(last, hi(j))
          changed(i) = changed(i) .or. changed(j)
          again = .true.
        end do
      end do
      lo(i) = first
      hi(i) = last
      at(i) = total
      total = total + (last - first + 255) / 256 * 256
    end do
    if (total > 2147483000_wp .or. total > most) return
    ! --- parameters
    close = .true.
    do i = 1, 3
      p(i) = 1
      if (i <= desc(4)) p(i) = int(b(i))
    end do
    do i = 1, desc(6)                                      ! integer(8): two words
      k = mod(desc(scalars + i), WIDE) + 1
      p(k) = low_half(b(3 + desc(5) + i))
      if (desc(scalars + i) >= WIDE) p(k + 1) = low_half(shifta(b(3 + desc(5) + i), 32))
    end do
    do i = 1, n
      if (blk(i) /= 0) then                                ! the buffer starts with the block
        base(i) = blocks(blk(i))%address
      else
        base(i) = lo(group(i))
      end if
      v = (origin(i) - base(i)) / 4                        ! element 0 of every dimension, in words
      if (abs(v) > 2147483000_wp) return
      a = arrays + 4 * (i - 1)
      p(desc(a + 1) + 1) = int(v)
      if (p(desc(a + 1) + 2) /= desc(a + 4) / 4) close = .false.
    end do
    a = 3 + desc(5) + desc(6) + n
    do i = 1, red
      how(:, i) = desc(arrays+4*n+2*i-1:arrays+4*n+2*i)
      values(i) = b(a + i)
    end do
    ! --- the program for the GPU
    k = desc(1)
    c = merge(2, 1, close)
    if (kernels(k)%pipeline(c) == 0 .and. .not. kernels(k)%failed(c)) call translate(desc, k, c)
    if (kernels(k)%failed(c)) return
    ! --- to the GPU
    if (total > 0) then
      call buffer(mem_buffer, mem_size, total, ok)
      if (.not. ok) return
    end if
    copied = 0
    do i = 1, n
      if (blk(i) /= 0) then
        buffers(i) = blocks(blk(i))%buffer
        offsets(i) = 0
      else
        buffers(i) = mem_buffer
        offsets(i) = at(group(i))
        if (group(i) == i) then
          v = memcpy(send0(mem_buffer, 'contents') + at(i), lo(i), hi(i) - lo(i))
          copied = copied + hi(i) - lo(i)
        end if
      end if
    end do
    call run(kernels(k), kernels(k)%pipeline(c), int(desc(4)), n, buffers, offsets, red, p, how, values, work, care, ok)
    if (.not. ok) then
      kernels(k)%failed = .true.                           ! once is enough
      return
    end if
    ! --- back
    do i = 1, n
      if (blk(i) /= 0 .or. group(i) /= i .or. .not. changed(i)) cycle
      v = memcpy(lo(i), send0(mem_buffer, 'contents') + at(i), hi(i) - lo(i))
      copied = copied + hi(i) - lo(i)
    end do
    if (report) write(0, '(a,i0,a,i0,a)') 'metal: ', count(blk(1:n) /= 0), ' arrays borrowed, ', copied, ' bytes copied'
    do i = 1, red
      b(a + i) = values(i)
    end do
    done = .true.
  end subroutine go

  ! the iterations, in parts of about 0.1 s, because systems stop programs that occupy the GPU for seconds
  subroutine run(kernel, pipeline, rank, narr, buffers, offsets, red, p, how, values, work, care, ok)
    type(kernel_t), intent(inout) :: kernel
    integer(wp), intent(in) :: pipeline, buffers(MAXARR + 1), offsets(MAXARR + 1)
    integer, intent(in) :: rank, narr, red, how(2, 50), care
    integer, intent(inout), target :: p(MAXPAR)
    integer(wp), intent(inout) :: values(50)
    real(8), intent(in) :: work
    logical, intent(out) :: ok
    integer(wp), target :: u(2), grid(3), threads(3)
    integer(wp) :: extent, group, wide, last, across, limit, all, shift, n, commands, encoder, pool, r, t0, t1, begin
    integer(wp) :: status
    real(8) :: per, allowed, ms, x(50), longest
    integer(wp) :: l(50), words
    integer :: i, parts
    ok = .false.
    extent = p(rank)
    group = 64
    if (rank == 2) group = 8
    if (rank == 3) group = 4
    if ((rank >= 2 .and. p(1) > 65535 * group) .or. (rank == 3 .and. p(2) > 65535 * group)) return
    wide = group
    last = group
    across = 1
    words = red + count(how(2, 1:red) == 3)
    if (red > 0) then                      ! every group gives a result, everybody calculates p(4) iterations
      all = 1
      do i = 1, rank
        all = all * p(i)
      end do
      p(4) = int(max(1_wp, min(64_wp, all / 65536, (p(1) + group - 1) / group)))
      wide = group * p(4)
      if (rank > 1) across = (p(1) + wide - 1) / wide
      if (rank > 2) across = across * ((p(2) + group - 1) / group)
      if (rank == 1) last = wide
      limit = min(65535_wp, 16777216_wp / (4 * words * across)) * last
      if (limit < last) return
      call buffer(res_buffer, res_size, 4 * words * across * ((min(limit, extent) + last - 1) / last), ok)
      if (.not. ok) return
      ok = .false.
      do i = 1, red
        x(i) = transfer(low_half(values(i)), 1.0)
        l(i) = low_half(values(i))
        if (how(2, i) == 3) l(i) = values(i)
      end do
    else
      limit = 65535 * group
    end if
    r = memcpy(send0(par_buffer, 'contents'), number_of(c_loc(p)), 4_wp * MAXPAR)
    per = work / extent
    allowed = kernel%rate
    if (allowed == 0) allowed = merge(per * last, FIRST_WORK, care == 2)
    if (kernel%rate == 0 .and. care == 1) allowed = min(allowed, work / 16)
    shift = 0
    parts = 0
    longest = 0
    call os_clock(begin, frequency)
    t1 = begin
    do while (shift < extent)
      n = min(limit, extent - shift, max(last, int(allowed / per / last, kind=wp) * last))
      u = [shift, 0_wp]                                    ! 4 words: the first iteration and zeros
      grid = [(n + last - 1) / last, 1_wp, 1_wp]
      threads = [group, 1_wp, 1_wp]
      if (rank == 2) then
        grid = [(p(1) + wide - 1) / wide, (n + last - 1) / last, 1_wp]
        threads = [group, group, 1_wp]
      else if (rank == 3) then
        grid = [(p(1) + wide - 1) / wide, (p(2) + group - 1) / group, (n + last - 1) / last]
        threads = [group, group, group]
      end if
      pool = pool_push()
      commands = send0(queue, 'commandBuffer')
      encoder = 0
      if (commands /= 0) encoder = send0(commands, 'computeCommandEncoder')
      if (encoder == 0) then
        if (report) write(0, '(a)') 'metal: no commands'
        call pool_pop(pool)
        return
      end if
      r = send1(encoder, 'setComputePipelineState:', pipeline)
      r = send3(encoder, 'setBuffer:offset:atIndex:', par_buffer, 0_wp, 0_wp)
      do i = 1, narr
        r = send3(encoder, 'setBuffer:offset:atIndex:', buffers(i), offsets(i), int(i, kind=wp))
      end do
      if (red > 0) r = send3(encoder, 'setBuffer:offset:atIndex:', res_buffer, 0_wp, int(narr + 1, kind=wp))
      r = send3(encoder, 'setBytes:length:atIndex:', number_of(c_loc(u)), 16_wp, 30_wp)
      r = send2(encoder, 'dispatchThreadgroups:threadsPerThreadgroup:', number_of(c_loc(grid)), number_of(c_loc(threads)))
      r = send0(encoder, 'endEncoding')
      r = send0(commands, 'commit')
      r = send0(commands, 'waitUntilCompleted')
      status = send0(commands, 'status')
      if (status /= 4) then                                ! MTLCommandBufferStatusCompleted
        call say_error('metal: the GPU has failed', send0(commands, 'error'))
        call pool_pop(pool)
        return
      end if
      call pool_pop(pool)
      if (red > 0) call collect(x, l, how, red, words, int(across * ((n + last - 1) / last)))
      t0 = t1
      call os_clock(t1, frequency)
      ms = 1000.0d0 * real(t1 - t0, kind=8) / real(frequency, kind=8)
      longest = max(longest, ms)
      shift = shift + n
      parts = parts + 1
      if (n < extent) then
        if (ms < 25) then
          allowed = max(allowed, 4 * per * n)
        else
          allowed = max(per * last, per * n * min(4.0d0, 100 / ms))
        end if
      end if
    end do
    kernel%rate = allowed
    do i = 1, red                          ! back as 8 bytes, like the CPU leaves them
      if (how(2, i) == 2) then
        values(i) = iand(int(transfer(real(x(i), kind=4), 0), kind=wp), 4294967295_wp)
      else
        values(i) = l(i)
      end if
    end do
    call os_clock(t1, frequency)
    if (report) write(0, '(a,i0,a,i0,a,f8.4,a,f8.4,a)') 'metal: ', extent, ' iterations in ', parts, ' parts, ', &
      real(t1 - begin, kind=8) / real(frequency, kind=8), ' s (the longest ', longest / 1000, ' s)'
    ok = .true.
  end subroutine run

  ! reduce: the results of the groups are put together here; in every group one word for each variable, two for integer(8)
  subroutine collect(x, l, how, red, words, groups)
    real(8), intent(inout) :: x(50)
    integer(wp), intent(inout) :: l(50)
    integer, intent(in) :: how(2, 50), red, groups
    integer(wp), intent(in) :: words
    integer, pointer :: r(:, :)
    integer(wp) :: a, m
    integer :: i, k, at, op
    real(8) :: y
    call c_f_pointer(pointer_of(send0(res_buffer, 'contents')), r, [int(words), groups])
    at = 0
    do k = 1, red
      at = at + 1
      op = how(1, k)
      if (how(2, k) == 2) then
        do i = 1, groups
          y = transfer(r(at, i), 1.0)
          select case (op)
          case (1)
            x(k) = x(k) + y
          case (2)
            x(k) = x(k) * y
          case (3)
            if (y > x(k) .or. y /= y) x(k) = y
          case default
            if (y < x(k) .or. y /= y) x(k) = y
          end select
        end do
        cycle
      end if
      if (how(2, k) == 3) at = at + 1
      a = l(k)
      do i = 1, groups
        if (how(2, k) == 3) then
          m = ior(shiftl(int(r(at, i), kind=wp), 32), iand(int(r(at-1, i), kind=wp), 4294967295_wp))
        else
          m = r(at, i)
        end if
        select case (op)
        case (1)
          a = a + m
        case (2)
          a = a * m
        case (3)
          a = max(a, m)
        case (4)
          a = min(a, m)
        case (5, 8)
          a = iand(a, m)
        case (6, 9)
          a = ior(a, m)
        case (10)
          a = ieor(ieor(a, m), 1_wp)
        case default
          a = ieor(a, m)
        end select
        if (how(2, k) /= 3) a = low_half(a)                ! 32 bits with sign
      end do
      l(k) = a
    end do
  end subroutine collect
end module enfor_metal
