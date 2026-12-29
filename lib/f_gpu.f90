! f_gpu.f90 - for programs translated with -gpu: elementary functions on the GPU and the start of its programs.
! mkrt puts this text into m_blob, like that of f_intrinsics.f90.

! single precision; the accuracy that Vulkan guarantees for its own functions is much too low. The compiler
! translates them to SPIR-V (m_gpu, library_call). The coefficients are made by gpugen.py
!@ gpu_sin
module enfor_gpu_math
  implicit none
  integer, parameter :: INF = 2139095040, SIGN_BIT = -huge(1) - 1
contains
  ! x - k * pi/2 with abs(r) <= pi/4; accurate for abs(x) < 6000 or so
  pure real function gpu_reduced(x, k) result(r)
    real, intent(in) :: x, k
    r = ((x - k * 1.5703125) - k * 0.0004837512969970703) - k * 7.549790126404332e-08
  end function gpu_reduced

  pure real function gpu_sine(r) result(s)
    real, intent(in) :: r
    real :: z
    z = r * r
    s = r + r * z * (((2.8263446e-06 * z - 0.000198525624) * z + 0.00833337847) * z - 0.166666672)
  end function gpu_sine

  pure real function gpu_cosine(r) result(c)
    real, intent(in) :: r
    real :: z
    z = r * r
    c = (1 - 0.5 * z) + z * z * ((2.44306702e-05 * z - 0.00138873013) * z + 0.0416666456)
  end function gpu_cosine

  pure real function gpu_sin(x) result(y)
    real, intent(in) :: x
    real :: k, r
    integer :: q
    k = gpu_anint(x * 0.636619772)
    r = gpu_reduced(x, k)
    q = int(k)
    if (iand(q, 1) == 0) then
      y = gpu_sine(r)
    else
      y = gpu_cosine(r)
    end if
    if (iand(q, 2) /= 0) y = -y
  end function gpu_sin

  pure real function gpu_cos(x) result(y)
    real, intent(in) :: x
    real :: k, r
    integer :: q
    k = gpu_anint(x * 0.636619772)
    r = gpu_reduced(x, k)
    q = int(k)
    if (iand(q, 1) == 0) then
      y = gpu_cosine(r)
    else
      y = gpu_sine(r)
    end if
    if (iand(q + 1, 2) /= 0) y = -y
  end function gpu_cos

  pure real function gpu_tan(x) result(y)
    real, intent(in) :: x
    real :: k, r
    k = gpu_anint(x * 0.636619772)
    r = gpu_reduced(x, k)
    if (iand(int(k), 1) == 0) then
      y = gpu_sine(r) / gpu_cosine(r)
    else
      y = -gpu_cosine(r) / gpu_sine(r)
    end if
  end function gpu_tan

  pure real function gpu_anint(x) result(y)
    real, intent(in) :: x
    y = aint(x)
    if (abs(x - y) >= 0.5) y = y + sign(1.0, x)
  end function gpu_anint

  pure real function gpu_scaled(x, n) result(y)            ! x * 2**n in two steps
    real, intent(in) :: x
    integer, intent(in) :: n
    integer :: k
    k = n / 2
    y = x * transfer(ishft(k + 127, 23), 1.0) * transfer(ishft(n - k + 127, 23), 1.0)
  end function gpu_scaled

  pure real function gpu_exp2(x, low) result(y)            ! exp(x + low), low is small
    real, intent(in) :: x, low
    real :: k, r
    if (x > 89.0) then
      y = transfer(INF, 1.0)
    else if (x < -104.0) then
      y = 0
    else if (x /= x) then
      y = x
    else
      k = gpu_anint(x * 1.44269504)
      r = ((x - k * 0.69140625) - k * 0.0017409306) + low
      y = (((0.00138131413 * r + 0.00836941879) * r + 0.041668456) * r + 0.166665152) * r + 0.49999994
      y = 1 + (r + r * r * y)
      y = gpu_scaled(y, int(k))
    end if
  end function gpu_exp2

  pure real function gpu_exp(x) result(y)
    real, intent(in) :: x
    y = gpu_exp2(x, 0.0)
  end function gpu_exp

  ! log(x) = f - f**2/2 + tail(f) + n * log(2) with x = 2**n * (1 + f), 1/sqrt(2) <= 1 + f < sqrt(2)
  pure integer function gpu_exponent(x) result(n)
    real, intent(in) :: x
    n = ishft(transfer(x, 0) - 1060439283, -23)            ! the bits of 1/sqrt(2)
    if (n >= 256) n = n - 512
  end function gpu_exponent

  pure real function gpu_tail(f) result(t)
    real, intent(in) :: f
    t = (((-0.0762199089 * f + 0.127663165) * f - 0.131668285) * f + 0.142015725) * f - 0.166227058
    t = f * f * f * (((t * f + 0.200012133) * f - 0.250008374) * f + 0.333333313)
  end function gpu_tail

  pure real function gpu_log(x) result(y)
    real, intent(in) :: x
    real :: f, n, z
    integer :: k
    if (x > 0 .and. x < transfer(INF, 1.0)) then
      z = x
      n = 0
      if (x < 1.17549435e-38) then
        z = x * 8388608.0
        n = -23
      end if
      k = gpu_exponent(z)
      n = n + k
      f = transfer(transfer(z, 0) - k * 8388608, 1.0) - 1
      y = n * 0.69140625 + (f + (n * 0.0017409306 + (gpu_tail(f) - 0.5 * f * f)))
    else if (x > 0) then
      y = x
    else if (abs(x) > 0 .or. x /= x) then
      y = transfer(INF + 4194304, 1.0)
    else
      y = transfer(ior(INF, SIGN_BIT), 1.0)
    end if
  end function gpu_log

  pure real function gpu_log10(x) result(y)
    real, intent(in) :: x
    y = 0.434294482 * gpu_log(x)
  end function gpu_log10

  pure real function gpu_upper(x) result(y)                ! the first 12 bits
    real, intent(in) :: x
    y = transfer(iand(transfer(x, 0), -4096), 1.0)
  end function gpu_upper

  pure real function gpu_pow(x, y) result(r)               ! exp(y * log(x)), log(x) in two parts
    real, intent(in) :: x, y
    real :: f, n, z, a, b, h, l, s, p, q
    integer :: k
    if (.not. (x > 0 .and. x < transfer(INF, 1.0)) .or. x < 1.17549435e-38) then
      if (abs(y) > 0) then
        r = gpu_exp(y * gpu_log(x))
      else
        r = 1
      end if
      return
    end if
    k = gpu_exponent(x)
    n = k
    f = transfer(transfer(x, 0) - k * 8388608, 1.0) - 1
    a = gpu_upper(f)                                       ! f - f**2/2 = h + l
    b = f - a
    p = 0.5 * a * a                                        ! exact
    q = b * (0.5 * (f + a))
    h = f - p
    l = ((f - h) - p) - q
    z = n * 0.69140625                                     ! exact
    s = z + h
    if (abs(z) > abs(h)) then
      l = l + ((z - s) + h)
    else
      l = l + ((h - s) + z)
    end if
    l = l + (n * 0.0017409306 + gpu_tail(f))
    h = s + l
    l = (s - h) + l
    a = gpu_upper(h)                                       ! y * (h + l)
    b = gpu_upper(y)
    p = a * b
    q = (h - a) * y + a * (y - b) + l * y
    if (abs(p) < 200) then
      r = gpu_exp2(p, q)
    else
      r = gpu_exp(p)
    end if
  end function gpu_pow

  pure real function gpu_rpow(x, n) result(r)
    real, intent(in) :: x
    integer, intent(in) :: n
    real :: p
    integer :: k
    r = 1
    p = x
    k = abs(n)
    do while (k > 0)
      if (iand(k, 1) == 1) r = r * p
      p = p * p
      k = k / 2
    end do
    if (n < 0) r = 1 / r
  end function gpu_rpow

  pure real function gpu_from_long(a) result(r)            ! real(a), rounded to the nearest value like on the CPU
    integer(8), intent(in) :: a
    integer(8) :: m, lost
    integer :: s
    m = abs(a)
    lost = 0
    s = 0
    do while (m < 0 .or. m >= 1073741824)
      lost = ior(lost, iand(m, 15_8))
      m = ishft(m, -4)
      s = s + 4
    end do
    if (lost /= 0) m = ior(m, 1_8)
    r = real(int(m)) * transfer(ishft(127 + s, 23), 1.0)
    if (a < 0) r = -r
  end function gpu_from_long

  pure integer function gpu_ipow(x, n) result(r)
    integer, intent(in) :: x, n
    integer :: p, k
    r = 1
    p = x
    k = n
    if (n < 0) then
      r = 0
      if (x == 1) r = 1
      if (x == -1) r = 1 - 2 * iand(n, 1)
      k = 0
    end if
    do while (k > 0)
      if (iand(k, 1) == 1) r = r * p
      p = p * p
      k = k / 2
    end do
  end function gpu_ipow

  pure real function gpu_fmod(x, y) result(r)              ! exact: every difference is
    real, intent(in) :: x, y
    real :: b, t
    integer :: e
    r = abs(x)
    b = abs(y)
    if (.not. (b > 0) .or. .not. (r < transfer(INF, 1.0))) then
      r = transfer(INF + 4194304, 1.0)
      return
    end if
    do while (r >= b)
      e = ishft(transfer(r, 0), -23) - ishft(transfer(b, 0), -23)
      t = b
      if (e > 0) t = gpu_scaled(b, e)
      if (t > r) t = 0.5 * t
      r = r - t
    end do
    if (x < 0) r = -r
  end function gpu_fmod

  pure real function gpu_atan(x) result(y)
    real, intent(in) :: x
    real :: a, z, h
    a = abs(x)
    h = 0
    if (a > 2.41421356) then
      h = 1.57079637
      a = -1 / a
    else if (a > 0.414213562) then
      h = 0.785398185
      a = (a - 1) / (a + 1)
    end if
    z = a * a
    y = h + (a + a * z * (((0.0800483152 * z - 0.138634503) * z + 0.199764863) * z - 0.333329201))
    if (x < 0) y = -y
  end function gpu_atan

  pure real function gpu_atan2(y, x) result(r)
    real, intent(in) :: y, x
    real :: a, b
    a = abs(x)
    b = abs(y)
    if (b > a) then
      r = 1.57079637 - gpu_atan(a / b)
    else if (a > 0) then
      r = gpu_atan(b / a)
    else
      r = 0
    end if
    if (transfer(x, 0) < 0) r = 3.14159274 - r
    if (transfer(y, 0) < 0) r = -r
  end function gpu_atan2

  pure real function gpu_arc(x) result(y)                  ! asin for abs(x) <= 1/2
    real, intent(in) :: x
    real :: z
    z = x * x
    y = (((0.0424931161 * z + 0.0239986684) * z + 0.0455044769) * z + 0.074950479) * z + 0.166667581
    y = x + x * z * y
  end function gpu_arc

  pure real function gpu_asin(x) result(y)
    real, intent(in) :: x
    real :: a
    a = abs(x)
    if (a <= 0.5) then
      y = gpu_arc(a)
    else
      y = 1.57079637 - 2 * gpu_arc(sqrt(0.5 * (1 - a)))
    end if
    if (x < 0) y = -y
  end function gpu_asin

  pure real function gpu_acos(x) result(y)
    real, intent(in) :: x
    if (x > 0.5) then
      y = 2 * gpu_arc(sqrt(0.5 * (1 - x)))
    else if (x < -0.5) then
      y = 3.14159274 - 2 * gpu_arc(sqrt(0.5 * (1 + x)))
    else
      y = 1.57079637 - (gpu_arc(x) + 4.37113883e-08)
    end if
  end function gpu_acos

  pure real function gpu_half_exp(x) result(y)            ! exp(x) / 2
    real, intent(in) :: x
    if (x < 88) then
      y = 0.5 * gpu_exp(x)
    else
      y = gpu_exp(x - 0.693147182)
    end if
  end function gpu_half_exp

  pure real function gpu_sinh(x) result(y)
    real, intent(in) :: x
    real :: a, z
    a = abs(x)
    if (a < 1) then
      z = x * x
      y = x + x * z * ((0.000203839023 * z + 0.00833014864) * z + 0.166667193)
    else
      z = gpu_half_exp(a)
      y = z - 0.25 / z
      if (x < 0) y = -y
    end if
  end function gpu_sinh

  pure real function gpu_cosh(x) result(y)
    real, intent(in) :: x
    real :: z
    z = gpu_half_exp(abs(x))
    y = z + 0.25 / z
  end function gpu_cosh

  pure real function gpu_tanh(x) result(y)
    real, intent(in) :: x
    real :: a, z
    a = abs(x)
    if (a < 0.625) then
      z = x * x
      y = (((-0.00563727692 * z + 0.0205797572) * z - 0.0537220202) * z + 0.133312374) * z - 0.333332747
      y = x + x * z * y
    else
      if (a > 10) a = 10
      y = 1 - 2 / (1 + gpu_exp(2 * a))
      if (x < 0) y = -y
      if (x /= x) y = x
    end if
  end function gpu_tanh
end module enfor_gpu_math

! The start of the programs for the GPU. The compiler calls run_on_gpu in front of a do concurrent construct; if the
! result is false, the CPU does the work: the loop is short, there is no Vulkan or something is not possible.
! desc describes the program: 1 its number here (0 at first), 2 its length, 3 where it starts in desc, 4 number of
! indices, 5 loops, 6 scalar variables, 7 arrays, 8 parameters, 9 the least amount of work in units of 1000, 10 variables
! of reduce; then for
! every loop the one around it, its weight and a guess of its iterations; places of the variables among the parameters;
! for every array the place of its parameters, its rank, whether it is changed (+ 2: elements are read in
! groups of 16 bytes if possible) and the size of an element; for every
! variable of reduce the operator and the type (1 integer or logical, 2 real)
! b: numbers of iterations, those of the inner loops, values of the variables, addresses of array descriptors, values of
! the variables of reduce, which are changed
!@ run_on_gpu
module enfor_gpu
  use c_kinds
  use iso_c_binding, only: c_ptr, c_funptr, c_null_ptr, c_null_char, c_associated
  implicit none
  private
  public :: run_on_gpu, gpu_big_alloc, gpu_big_free, gpu_finish
  integer, parameter :: wp = c_int64_t, PAGE = 65536, MAXBLOCK = 2000, MAXKERNEL = 500, MAXARR = 15, WIDE = 100000
  integer, parameter :: PAR_BYTES = 4096, RESULT_BYTES = 16777216
  integer(wp), parameter :: BIGPAGE = 2097152, LARGE = 8388608             ! blocks from LARGE on get pages of 2 MB
  real(8), parameter :: FIRST_WORK = 1.5d8                 ! at once, as long as nobody knows the speed
  real(8), parameter :: TARGET_TIME = 0.1d0                ! s, for a submission
  real(8), parameter :: LONG_TIME = 0.4d0                  ! s, for a submission that does not fill the GPU
  integer(wp), parameter :: CROWD = 16384                  ! so many iterations fill every GPU
  type, bind(c) :: head_t                                  ! many structures of Vulkan begin like this
    integer(c_int) :: stype = 0
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0
  end type head_t
  type, bind(c) :: application_t
    integer(c_int) :: stype = 0
    type(c_ptr) :: next = c_null_ptr, name = c_null_ptr
    integer(c_int) :: version = 0
    type(c_ptr) :: engine = c_null_ptr
    integer(c_int) :: engine_version = 0, api_version = 4198400
  end type application_t
  type, bind(c) :: instance_info_t
    type(head_t) :: h = head_t(1)
    type(c_ptr) :: application = c_null_ptr
    integer(c_int) :: nlayer = 0
    type(c_ptr) :: layers = c_null_ptr
    integer(c_int) :: nextension = 0
    type(c_ptr) :: extensions = c_null_ptr
  end type instance_info_t
  type, bind(c) :: properties_t
    integer(c_int) :: api_version, driver_version, vendor, device, kind
    character(kind=c_char) :: name(256), uuid(16)
    integer(c_int) :: gap, limits(126), sparse(6)
  end type properties_t
  type, bind(c) :: properties2_t
    integer(c_int) :: stype = 1000059001
    type(c_ptr) :: next = c_null_ptr
    integer(wp) :: p(103) = 0                              ! properties_t
  end type properties2_t
  type, bind(c) :: float_controls_t
    integer(c_int) :: stype = 1000197000
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: independent(2) = 0, preserve(3) = 0, others(12) = 0    ! preserve: 16, 32, 64 bits
  end type float_controls_t
  type, bind(c) :: memory_properties_t
    integer(c_int) :: ntype, types(2, 32), nheap, heaps(4, 16)
  end type memory_properties_t
  type, bind(c) :: queue_info_t
    integer(c_int) :: stype = 2
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0, family = 0, count = 1
    type(c_ptr) :: priorities = c_null_ptr
  end type queue_info_t
  type, bind(c) :: device_info_t
    integer(c_int) :: stype = 3
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0, nqueue = 1
    type(c_ptr) :: queues = c_null_ptr
    integer(c_int) :: nlayer = 0
    type(c_ptr) :: layers = c_null_ptr
    integer(c_int) :: nextension = 0
    type(c_ptr) :: extensions = c_null_ptr, features = c_null_ptr
  end type device_info_t
  type, bind(c) :: buffer_info_t
    type(head_t) :: h = head_t(12)
    integer(wp) :: size = 0
    integer(c_int) :: usage = 32, sharing = 0, nfamily = 0
    type(c_ptr) :: families = c_null_ptr
  end type buffer_info_t
  type, bind(c) :: requirements_t
    integer(wp) :: size, alignment
    integer(c_int) :: types
  end type requirements_t
  type, bind(c) :: allocate_info_t
    integer(c_int) :: stype = 5
    type(c_ptr) :: next = c_null_ptr
    integer(wp) :: size = 0
    integer(c_int) :: type = 0
  end type allocate_info_t
  type, bind(c) :: import_t
    type(head_t) :: h = head_t(1000178000, c_null_ptr, 128)
    type(c_ptr) :: address = c_null_ptr
  end type import_t
  type, bind(c) :: module_info_t
    type(head_t) :: h = head_t(16)
    integer(wp) :: size = 0
    type(c_ptr) :: code = c_null_ptr
  end type module_info_t
  type, bind(c) :: binding_t
    integer(c_int) :: binding = 0, type = 7, count = 1, stage = 32
    type(c_ptr) :: samplers = c_null_ptr
  end type binding_t
  type, bind(c) :: set_layout_info_t
    integer(c_int) :: stype = 32
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0, count = 0
    type(c_ptr) :: bindings = c_null_ptr
  end type set_layout_info_t
  type, bind(c) :: layout_info_t
    integer(c_int) :: stype = 30
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0, nset = 1
    type(c_ptr) :: sets = c_null_ptr
    integer(c_int) :: nrange = 1
    type(c_ptr) :: ranges = c_null_ptr
  end type layout_info_t
  type, bind(c) :: stage_t
    integer(c_int) :: stype = 18
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0, stage = 32
    integer(wp) :: module = 0
    type(c_ptr) :: name = c_null_ptr, specialization = c_null_ptr
  end type stage_t
  type, bind(c) :: pipeline_info_t
    type(head_t) :: h = head_t(29)
    type(stage_t) :: stage = stage_t()
    integer(wp) :: layout = 0, base = 0
    integer(c_int) :: index = -1
  end type pipeline_info_t
  type, bind(c) :: constants_t
    integer(c_int) :: n = 3
    type(c_ptr) :: map = c_null_ptr
    integer(wp) :: size = 12
    type(c_ptr) :: values = c_null_ptr
  end type constants_t
  type, bind(c) :: pool_info_t
    integer(c_int) :: stype = 33
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0, maxsets = MAXKERNEL, nsize = 1
    type(c_ptr) :: sizes = c_null_ptr
  end type pool_info_t
  type, bind(c) :: set_info_t
    integer(c_int) :: stype = 34
    type(c_ptr) :: next = c_null_ptr
    integer(wp) :: pool = 0
    integer(c_int) :: count = 1
    type(c_ptr) :: layouts = c_null_ptr
  end type set_info_t
  type, bind(c) :: piece_t
    integer(wp) :: buffer = 0, offset = 0, range = 0
  end type piece_t
  type, bind(c) :: write_t
    integer(c_int) :: stype = 35
    type(c_ptr) :: next = c_null_ptr
    integer(wp) :: set = 0
    integer(c_int) :: binding = 0, element = 0, count = 1, type = 7
    type(c_ptr) :: images = c_null_ptr, buffers = c_null_ptr, views = c_null_ptr
  end type write_t
  type, bind(c) :: command_pool_info_t
    integer(c_int) :: stype = 39
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 2, family = 0
  end type command_pool_info_t
  type, bind(c) :: command_info_t
    integer(c_int) :: stype = 40
    type(c_ptr) :: next = c_null_ptr
    integer(wp) :: pool = 0
    integer(c_int) :: level = 0, count = 1
  end type command_info_t
  type, bind(c) :: begin_info_t
    type(head_t) :: h = head_t(42, c_null_ptr, 1)
    type(c_ptr) :: inheritance = c_null_ptr
  end type begin_info_t
  type, bind(c) :: submit_t
    integer(c_int) :: stype = 4
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: nwait = 0
    type(c_ptr) :: waits = c_null_ptr, stages = c_null_ptr
    integer(c_int) :: ncommand = 1
    type(c_ptr) :: commands = c_null_ptr
    integer(c_int) :: nsignal = 0
    type(c_ptr) :: signals = c_null_ptr
  end type submit_t
  type, bind(c) :: barrier_t
    integer(c_int) :: stype = 46
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: from = 64, to = 8192
  end type barrier_t
  type, bind(c) :: extension_t
    character(kind=c_char) :: name(256)
    integer(c_int) :: version
  end type extension_t

  abstract interface
    ! functions with the same sort of arguments share an interface: a pointer to a structure is a c_ptr
    function create_i(device, info, allocator, object) bind(c) result(r)
      import :: c_ptr, c_int, wp
      type(c_ptr), value :: device, info, allocator
      integer(wp), intent(out) :: object
      integer(c_int) :: r
    end function create_i
    function instance_i(info, allocator, instance) bind(c) result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: info, allocator
      type(c_ptr), intent(out) :: instance
      integer(c_int) :: r
    end function instance_i
    function list_i(a, n, list) bind(c) result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: a
      integer(c_int), intent(inout) :: n
      type(c_ptr), value :: list
      integer(c_int) :: r
    end function list_i
    function extensions_i(a, layer, n, list) bind(c) result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: a, layer
      integer(c_int), intent(inout) :: n
      type(c_ptr), value :: list
      integer(c_int) :: r
    end function extensions_i
    subroutine about_i(a, info) bind(c)
      import :: c_ptr
      type(c_ptr), value :: a, info
    end subroutine about_i
    subroutine queue_i(device, family, index, queue) bind(c)
      import :: c_ptr, c_int
      type(c_ptr), value :: device
      integer(c_int), value :: family, index
      type(c_ptr), intent(out) :: queue
    end subroutine queue_i
    subroutine need_i(device, buffer, need) bind(c)
      import :: c_ptr, wp, requirements_t
      type(c_ptr), value :: device
      integer(wp), value :: buffer
      type(requirements_t), intent(out) :: need
    end subroutine need_i
    function bind_i(device, buffer, memory, offset) bind(c) result(r)
      import :: c_ptr, wp, c_int
      type(c_ptr), value :: device
      integer(wp), value :: buffer, memory, offset
      integer(c_int) :: r
    end function bind_i
    function map_i(device, memory, offset, size, flags, address) bind(c) result(r)
      import :: c_ptr, wp, c_int
      type(c_ptr), value :: device
      integer(wp), value :: memory, offset, size
      integer(c_int), value :: flags
      type(c_ptr), intent(out) :: address
      integer(c_int) :: r
    end function map_i
    subroutine destroy_i(device, object, allocator) bind(c)
      import :: c_ptr, wp
      type(c_ptr), value :: device, allocator
      integer(wp), value :: object
    end subroutine destroy_i
    function pipelines_i(device, cache, n, info, allocator, pipeline) bind(c) result(r)
      import :: c_ptr, wp, c_int
      type(c_ptr), value :: device, info, allocator
      integer(wp), value :: cache
      integer(c_int), value :: n
      integer(wp), intent(out) :: pipeline
      integer(c_int) :: r
    end function pipelines_i
    function new_sets_i(device, info, set) bind(c) result(r)
      import :: c_ptr, wp, c_int
      type(c_ptr), value :: device, info
      integer(wp), intent(out) :: set
      integer(c_int) :: r
    end function new_sets_i
    subroutine update_i(device, n, writes, m, copies) bind(c)
      import :: c_ptr, c_int
      type(c_ptr), value :: device, writes, copies
      integer(c_int), value :: n, m
    end subroutine update_i
    function commands_i(device, info, commands) bind(c) result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: device, info
      type(c_ptr), intent(out) :: commands
      integer(c_int) :: r
    end function commands_i
    function fences_i(device, n, fence) bind(c) result(r)
      import :: c_ptr, c_int, wp
      type(c_ptr), value :: device
      integer(c_int), value :: n
      integer(wp), intent(in) :: fence
      integer(c_int) :: r
    end function fences_i
    function wait_i(device, n, fence, all, timeout) bind(c) result(r)
      import :: c_ptr, c_int, wp
      type(c_ptr), value :: device
      integer(c_int), value :: n, all
      integer(wp), intent(in) :: fence
      integer(wp), value :: timeout
      integer(c_int) :: r
    end function wait_i
    function begin_i(commands, info) bind(c) result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: commands, info
      integer(c_int) :: r
    end function begin_i
    function end_i(commands) bind(c) result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: commands
      integer(c_int) :: r
    end function end_i
    subroutine bind_pipeline_i(commands, point, pipeline) bind(c)
      import :: c_ptr, c_int, wp
      type(c_ptr), value :: commands
      integer(c_int), value :: point
      integer(wp), value :: pipeline
    end subroutine bind_pipeline_i
    subroutine bind_sets_i(commands, point, layout, first, n, set, m, offsets) bind(c)
      import :: c_ptr, c_int, wp
      type(c_ptr), value :: commands, offsets
      integer(c_int), value :: point, first, n, m
      integer(wp), value :: layout
      integer(wp), intent(in) :: set
    end subroutine bind_sets_i
    subroutine push_i(commands, layout, stage, offset, size, values) bind(c)
      import :: c_ptr, c_int, wp
      type(c_ptr), value :: commands
      integer(wp), value :: layout
      integer(c_int), value :: stage, offset, size
      integer(c_int), intent(in) :: values
    end subroutine push_i
    subroutine dispatch_i(commands, x, y, z) bind(c)
      import :: c_ptr, c_int
      type(c_ptr), value :: commands
      integer(c_int), value :: x, y, z
    end subroutine dispatch_i
    subroutine barrier_i(commands, from, to, flags, n, barrier, m, buffers, k, images) bind(c)
      import :: c_ptr, c_int
      type(c_ptr), value :: commands, barrier, buffers, images
      integer(c_int), value :: from, to, flags, n, m, k
    end subroutine barrier_i
    function submit_i(queue, n, submit, fence) bind(c) result(r)
      import :: c_ptr, c_int, wp
      type(c_ptr), value :: queue, submit
      integer(c_int), value :: n
      integer(wp), value :: fence
      integer(c_int) :: r
    end function submit_i
    function host_i(device, type, address, answer) bind(c) result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: device, address, answer
      integer(c_int), value :: type
      integer(c_int) :: r
    end function host_i
    function address_i(device, name) bind(c) result(f)
      import :: c_ptr, c_funptr, c_char
      type(c_ptr), value :: device
      character(kind=c_char), intent(in) :: name(*)
      type(c_funptr) :: f
    end function address_i
  end interface
  interface
    function LoadLibrary(name) bind(c, name='LoadLibraryA') result(handle)
      import :: c_char, c_ptr
      character(kind=c_char), intent(in) :: name(*)
      type(c_ptr) :: handle
    end function LoadLibrary
    function GetProcAddress(handle, name) bind(c, name='GetProcAddress') result(address)
      import :: c_char, c_ptr, c_funptr
      type(c_ptr), value :: handle
      character(kind=c_char), intent(in) :: name(*)
      type(c_funptr) :: address
    end function GetProcAddress
    function VirtualAlloc(address, size, how, protection) bind(c, name='VirtualAlloc') result(r)
      import :: wp, c_int
      integer(wp), value :: address, size
      integer(c_int), value :: how, protection
      integer(wp) :: r
    end function VirtualAlloc
    function VirtualFree(address, size, how) bind(c, name='VirtualFree') result(r)
      import :: wp, c_int
      integer(wp), value :: address, size
      integer(c_int), value :: how
      integer(c_int) :: r
    end function VirtualFree
    function dlopen(name, mode) bind(c, name='dlopen') result(handle)        ! Linux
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
    subroutine os_clock(count, rate)       ! services of the runtime library
      import :: wp
      integer(wp), intent(out) :: count, rate
    end subroutine os_clock
    integer(wp) function os_syscall(number, a, b, c, d, e, f)
      import :: wp
      integer(wp), intent(in) :: number, a, b, c, d, e, f
    end function os_syscall
  end interface

  procedure(instance_i), pointer :: create_instance => null()
  procedure(list_i), pointer :: get_devices => null(), get_queues => null()
  procedure(extensions_i), pointer :: get_extensions => null()
  procedure(about_i), pointer :: get_properties => null(), get_memory => null(), &
    get_features => null(), get_properties2 => null()
  procedure(queue_i), pointer :: get_queue => null()
  procedure(create_i), pointer :: create_buffer => null(), allocate_memory => null(), create_module => null(), &
    create_set_layout => null(), create_layout => null(), create_pool => null(), create_command_pool => null(), &
    create_fence => null()
  procedure(need_i), pointer :: get_need => null()
  procedure(bind_i), pointer :: bind_memory => null()
  procedure(map_i), pointer :: map_memory => null()
  procedure(destroy_i), pointer :: destroy_buffer => null(), free_memory => null()
  procedure(pipelines_i), pointer :: create_pipelines => null()
  procedure(new_sets_i), pointer :: allocate_sets => null()
  procedure(update_i), pointer :: update_sets => null()
  procedure(commands_i), pointer :: allocate_commands => null()
  procedure(fences_i), pointer :: reset_fences => null()
  procedure(wait_i), pointer :: wait_fences => null()
  procedure(begin_i), pointer :: begin_commands => null()
  procedure(end_i), pointer :: end_commands => null()
  procedure(bind_pipeline_i), pointer :: bind_pipeline => null()
  procedure(bind_sets_i), pointer :: bind_sets => null()
  procedure(push_i), pointer :: push_constants => null()
  procedure(dispatch_i), pointer :: dispatch => null()
  procedure(barrier_i), pointer :: pipeline_barrier => null()
  procedure(submit_i), pointer :: queue_submit => null()
  procedure(address_i), pointer :: device_address => null()
  procedure(host_i), pointer :: host_properties => null()

  type :: buffer_t
    integer(wp) :: buffer = 0, memory = 0, address = 0, size = 0
  end type buffer_t
  type :: kernel_t
    integer(wp) :: pipeline(8) = 0, layout = 0, set = 0, module = 0          ! for several values of the constants
    real(8) :: rate = 0                                    ! work that may be started at once
    logical :: known = .false.                             ! was a part long enough to know the speed?
  end type kernel_t
  integer :: state = 0                                     ! 0 not started, 1 ready, 2 there is no GPU
  type(c_ptr) :: dll = c_null_ptr, instance = c_null_ptr, device = c_null_ptr, queue = c_null_ptr
  type(c_ptr), target :: commands = c_null_ptr
  logical :: nvidia = .false., weaker = .false.
  logical :: preserves = .false.                           ! can the GPU keep NaN, infinity and -0?
  logical :: warned = .false.
  logical :: has_long = .false.                            ! can the GPU calculate with integer(8)?
  logical :: unchecked = .false.                           ! nobody knows whether the last submission was successful
  integer(wp) :: pool = 0, fence = 0, most_bytes = 0, frequency = 0
  type(memory_properties_t), target :: memory
  type(buffer_t) :: par, copies, results                   ! parameters; copies of small arrays; for reduce
  type(buffer_t) :: blocks(MAXBLOCK)                       ! memory of the program, buffer -1: the GPU cannot use it
  integer :: nblock = 0
  type(kernel_t) :: kernels(MAXKERNEL)
  integer :: nkernel = 0
  character(kind=c_char), target :: main_name(5) = ['m', 'a', 'i', 'n', c_null_char]
contains
  logical function run_on_gpu(desc, b) result(done)
    integer, intent(inout) :: desc(*)
    integer(wp), intent(inout) :: b(*)
    real(8) :: work, one, w(100)
    integer :: i, k, n, base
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
    if (state == 0) call start()
    if (state == 2 .or. desc(1) < 0) return
    call go(desc, b, work, merge(2, merge(1, 0, one > 200), vague), done)
    if (.not. done .and. desc(9) == 0) write (0, '(a)') 'note: the CPU executes a do concurrent construct'
  end function run_on_gpu

  subroutine start()
    state = 2
    if ($LINUX) then
      dll = dlopen('libvulkan.so.1' // c_null_char, 2)
    else
      dll = LoadLibrary('vulkan-1.dll' // c_null_char)
    end if
    if (.not. c_associated(dll)) return
    call c_f_procpointer(there('vkCreateInstance'), create_instance)
    call c_f_procpointer(there('vkEnumeratePhysicalDevices'), get_devices)
    call c_f_procpointer(there('vkGetPhysicalDeviceQueueFamilyProperties'), get_queues)
    call c_f_procpointer(there('vkEnumerateDeviceExtensionProperties'), get_extensions)
    call c_f_procpointer(there('vkGetPhysicalDeviceProperties'), get_properties)
    call c_f_procpointer(there('vkGetPhysicalDeviceMemoryProperties'), get_memory)
    call c_f_procpointer(there('vkGetDeviceQueue'), get_queue)
    call c_f_procpointer(there('vkCreateBuffer'), create_buffer)
    call c_f_procpointer(there('vkAllocateMemory'), allocate_memory)
    call c_f_procpointer(there('vkCreateShaderModule'), create_module)
    call c_f_procpointer(there('vkCreateDescriptorSetLayout'), create_set_layout)
    call c_f_procpointer(there('vkCreatePipelineLayout'), create_layout)
    call c_f_procpointer(there('vkCreateDescriptorPool'), create_pool)
    call c_f_procpointer(there('vkCreateCommandPool'), create_command_pool)
    call c_f_procpointer(there('vkCreateFence'), create_fence)
    call c_f_procpointer(there('vkGetBufferMemoryRequirements'), get_need)
    call c_f_procpointer(there('vkBindBufferMemory'), bind_memory)
    call c_f_procpointer(there('vkMapMemory'), map_memory)
    call c_f_procpointer(there('vkDestroyBuffer'), destroy_buffer)
    call c_f_procpointer(there('vkFreeMemory'), free_memory)
    call c_f_procpointer(there('vkCreateComputePipelines'), create_pipelines)
    call c_f_procpointer(there('vkAllocateDescriptorSets'), allocate_sets)
    call c_f_procpointer(there('vkUpdateDescriptorSets'), update_sets)
    call c_f_procpointer(there('vkAllocateCommandBuffers'), allocate_commands)
    call c_f_procpointer(there('vkResetFences'), reset_fences)
    call c_f_procpointer(there('vkWaitForFences'), wait_fences)
    call c_f_procpointer(there('vkBeginCommandBuffer'), begin_commands)
    call c_f_procpointer(there('vkEndCommandBuffer'), end_commands)
    call c_f_procpointer(there('vkCmdBindPipeline'), bind_pipeline)
    call c_f_procpointer(there('vkCmdBindDescriptorSets'), bind_sets)
    call c_f_procpointer(there('vkCmdPushConstants'), push_constants)
    call c_f_procpointer(there('vkCmdDispatch'), dispatch)
    call c_f_procpointer(there('vkCmdPipelineBarrier'), pipeline_barrier)
    call c_f_procpointer(there('vkQueueSubmit'), queue_submit)
    call c_f_procpointer(there('vkGetDeviceProcAddr'), device_address)
    if (associated(device_address)) call start_device()
  end subroutine start

  type(c_funptr) function there(name)
    character(len=*), intent(in) :: name
    if ($LINUX) then
      there = dlsym(dll, name // c_null_char)
    else
      there = GetProcAddress(dll, name // c_null_char)
    end if
  end function there

  subroutine start_device()
    character(len=*), parameter :: BORROW = 'VK_EXT_external_memory_host', CONTROLS = 'VK_KHR_shader_float_controls'
    type(application_t), target :: application
    type(instance_info_t), target :: info
    type(c_ptr), target :: list(16), names(2)
    type(c_ptr) :: physical
    type(properties_t), target :: p
    integer(c_int), target :: q(6, 16)
    type(queue_info_t), target :: qinfo
    type(device_info_t), target :: dinfo
    type(extension_t), allocatable, target :: ext(:)
    integer(c_int), target :: size_of_pool(2), features(55)
    type(pool_info_t), target :: pinfo
    type(command_pool_info_t), target :: cinfo
    type(command_info_t), target :: binfo
    type(head_t), target :: finfo
    real(c_float), target :: priority(1)
    character(kind=c_char), target :: ext_name(29, 2)
    integer(c_int) :: n, r
    integer(wp) :: command_pool, count
    integer :: i, k, first
    logical :: can_borrow
    info%application = c_loc(application)
    if (create_instance(c_loc(info), c_null_ptr, instance) /= 0) return
    n = size(list)
    r = get_devices(instance, n, c_loc(list))
    if (n < 1) return
    first = 1
    do i = n, 1, -1                                        ! the first real GPU, or the first device at all
      if (real_gpu(list(i))) first = i
    end do
    physical = list(first)
    call get_properties(physical, c_loc(p))
    most_bytes = p%limits(8)                               ! maxStorageBufferRange, without sign
    if (most_bytes < 0) most_bytes = most_bytes + 4294967296_wp
    call get_memory(physical, c_loc(memory))
    n = 16
    r = get_queues(physical, n, c_loc(q))
    do k = 1, n
      if (iand(q(1, k), 2) /= 0) exit
    end do
    if (k > n) return
    allocate(ext(1000))
    n = size(ext)
    r = get_extensions(physical, c_null_ptr, n, c_loc(ext))
    ext_name = c_null_char
    do i = 1, len(BORROW)
      ext_name(i, 1) = BORROW(i:i)
    end do
    do i = 1, len(CONTROLS)
      ext_name(i, 2) = CONTROLS(i:i)
    end do
    can_borrow = .false.
    do i = 1, n
      if (all(ext(i)%name(1:28) == ext_name(1:28, 1))) can_borrow = .true.
      if (all(ext(i)%name(1:29) == ext_name(:, 2))) preserves = .true.
    end do
    if (preserves) preserves = p%api_version >= 4198400 .and. can_preserve(physical)             ! Vulkan 1.1
    nvidia = p%vendor == 4318
    priority = 1.0
    qinfo%family = k - 1
    qinfo%priorities = c_loc(priority)
    dinfo%queues = c_loc(qinfo)
    if (can_borrow) then
      dinfo%nextension = 1
      names(1) = c_loc(ext_name(1, 1))
    end if
    if (preserves) then
      dinfo%nextension = dinfo%nextension + 1
      names(dinfo%nextension) = c_loc(ext_name(1, 2))
    end if
    if (dinfo%nextension > 0) dinfo%extensions = c_loc(names)
    features = 0
    if (get_features_there()) call get_features(physical, c_loc(features))
    has_long = features(41) /= 0
    features(:40) = 0                                      ! only what is needed
    features(42:) = 0
    dinfo%features = c_loc(features)
    if (create_device(physical, c_loc(dinfo)) /= 0) return
    call get_queue(device, qinfo%family, 0, queue)
    if (can_borrow) call c_f_procpointer(device_address(device, &
      'vkGetMemoryHostPointerPropertiesEXT' // c_null_char), host_properties)
    size_of_pool = [7, 8 * MAXKERNEL]
    pinfo%sizes = c_loc(size_of_pool)
    if (create_pool(device, c_loc(pinfo), c_null_ptr, pool) /= 0) return
    cinfo%family = qinfo%family
    if (create_command_pool(device, c_loc(cinfo), c_null_ptr, command_pool) /= 0) return
    binfo%pool = command_pool
    if (allocate_commands(device, c_loc(binfo), commands) /= 0) return
    finfo%stype = 8
    if (create_fence(device, c_loc(finfo), c_null_ptr, fence) /= 0) return
    if (.not. new_buffer(par, int(PAR_BYTES, kind=wp))) return
    call os_clock(count, frequency)
    state = 1
  end subroutine start_device

  logical function get_features_there() result(ok)
    call c_f_procpointer(there('vkGetPhysicalDeviceFeatures'), get_features)
    ok = associated(get_features)
  end function get_features_there

  logical function can_preserve(physical) result(ok)
    type(c_ptr), intent(in) :: physical
    type(properties2_t), target :: p
    type(float_controls_t), target :: f
    call c_f_procpointer(there('vkGetPhysicalDeviceProperties2'), get_properties2)
    ok = associated(get_properties2)
    if (.not. ok) return
    p%next = c_loc(f)
    call get_properties2(physical, c_loc(p))
    ok = f%preserve(2) /= 0
  end function can_preserve

  logical function real_gpu(physical)
    type(c_ptr), intent(in) :: physical
    type(properties_t), target :: p
    call get_properties(physical, c_loc(p))
    real_gpu = p%kind == 1 .or. p%kind == 2
  end function real_gpu

  integer(c_int) function create_device(physical, info) result(r)
    type(c_ptr), intent(in) :: physical, info
    integer(wp) :: d
    procedure(create_i), pointer :: f
    call c_f_procpointer(there('vkCreateDevice'), f)
    r = f(physical, info, c_null_ptr, d)
    device = pointer_of(d)
  end function create_device

  integer function memory_type(allowed)                    ! the best one for both processors, or -1
    integer(c_int), intent(in) :: allowed
    integer, parameter :: wish(4) = [15, 14, 7, 6]
    integer :: i, k
    do i = 1, size(wish)
      do k = 1, memory%ntype
        memory_type = k - 1
        if (btest(allowed, k - 1) .and. iand(memory%types(1, k), wish(i)) == wish(i)) return
      end do
    end do
    memory_type = -1
  end function memory_type

  logical function new_buffer(b, bytes) result(ok)
    type(buffer_t), intent(out) :: b
    integer(wp), intent(in) :: bytes
    type(buffer_info_t), target :: info
    type(requirements_t) :: need
    type(allocate_info_t), target :: a
    type(c_ptr) :: address
    ok = .false.
    info%size = bytes
    if (create_buffer(device, c_loc(info), c_null_ptr, b%buffer) /= 0) return
    call get_need(device, b%buffer, need)
    a%size = need%size
    a%type = memory_type(need%types)
    if (a%type < 0) return
    if (allocate_memory(device, c_loc(a), c_null_ptr, b%memory) /= 0) return
    if (bind_memory(device, b%buffer, b%memory, 0_wp) /= 0) return
    if (map_memory(device, b%memory, 0_wp, -1_wp, 0, address) /= 0) return
    b%address = number_of(address)
    b%size = bytes
    ok = .true.
  end function new_buffer

  pure integer(wp) function number_of(p)
    type(c_ptr), intent(in) :: p
    number_of = transfer(p, number_of)
  end function number_of

  type(c_ptr) function pointer_of(a)
    integer(wp), intent(in) :: a
    type(c_ptr) :: p(1)
    p = transfer([a], p)
    pointer_of = p(1)
  end function pointer_of

  subroutine borrow_block(k)                               ! the GPU uses the memory of the program
    integer, intent(in) :: k
    type(head_t), target :: external, answer
    type(import_t), target :: import
    type(buffer_info_t), target :: info
    type(allocate_info_t), target :: a
    type(requirements_t) :: need
    integer(wp) :: buffer
    blocks(k)%buffer = -1
    if (.not. associated(host_properties)) return
    answer%stype = 1000178001
    if (host_properties(device, 128, pointer_of(blocks(k)%address), c_loc(answer)) /= 0) return
    external = head_t(1000072000, c_null_ptr, 128)
    info%size = blocks(k)%size
    info%h%next = c_loc(external)
    if (create_buffer(device, c_loc(info), c_null_ptr, buffer) /= 0) return
    call get_need(device, buffer, need)
    import%address = pointer_of(blocks(k)%address)
    a%next = c_loc(import)
    a%size = blocks(k)%size
    a%type = memory_type(iand(need%types, answer%flags))
    if (a%type >= 0 .and. need%size <= a%size) then
      if (allocate_memory(device, c_loc(a), c_null_ptr, blocks(k)%memory) == 0) then
        if (bind_memory(device, buffer, blocks(k)%memory, 0_wp) == 0) then
          blocks(k)%buffer = buffer
          return
        end if
        call free_memory(device, blocks(k)%memory, c_null_ptr)
      end if
    end if
    call destroy_buffer(device, buffer, c_null_ptr)
  end subroutine borrow_block

  ! large arrays get memory of their own, which the GPU can use. The runtime library calls these functions
  integer(wp) function gpu_big_alloc(bytes) result(a)
    integer(wp), intent(in) :: bytes
    integer(wp) :: size, extra, r, unit
    integer :: k
    a = 0
    do k = 1, nblock
      if (blocks(k)%address == 0) exit
    end do
    if (k > MAXBLOCK) return
    size = (bytes + PAGE - 1) / PAGE * PAGE
    if ($LINUX) then                                       ! a multiple of unit as address: too much, then give some back
      unit = PAGE
      if (bytes >= LARGE) unit = BIGPAGE
      do
        a = os_syscall(9_wp, 0_wp, size + unit, 3_wp, 34_wp, -1_wp, 0_wp)
        if (a > 0 .or. a <= -4096) exit
        a = 0
        if (unit == PAGE) return
        unit = PAGE
      end do
      extra = modulo(-a, unit)
      if (extra > 0) r = os_syscall(11_wp, a, extra, 0_wp, 0_wp, 0_wp, 0_wp)
      a = a + extra
      r = os_syscall(11_wp, a + size, unit - extra, 0_wp, 0_wp, 0_wp, 0_wp)
      ! madvise(MADV_HUGEPAGE): pages of 2 MB save much time when the GPU gets the memory and at every start. It is only
      ! a wish: without it, or if there are none, the kernel uses ordinary pages
      if (unit == BIGPAGE) r = os_syscall(28_wp, a, size, 14_wp, 0_wp, 0_wp, 0_wp)
    else
      a = VirtualAlloc(0_wp, size, 12288, 4)
      if (a == 0) return
    end if
    nblock = max(nblock, k)
    blocks(k) = buffer_t(address=a, size=(bytes + PAGE - 1) / PAGE * PAGE)
  end function gpu_big_alloc

  integer(wp) function gpu_big_free(a) result(done)
    integer(wp), intent(in) :: a
    integer :: k
    integer(c_int) :: r
    done = 0
    do k = 1, nblock
      if (blocks(k)%address == a) exit
    end do
    if (k > nblock) return
    if (blocks(k)%buffer > 0) then
      call destroy_buffer(device, blocks(k)%buffer, c_null_ptr)
      call free_memory(device, blocks(k)%memory, c_null_ptr)
    end if
    if ($LINUX) then
      done = os_syscall(11_wp, a, blocks(k)%size, 0_wp, 0_wp, 0_wp, 0_wp)
    else
      r = VirtualFree(a, 0_wp, 32768)
    end if
    blocks(k) = buffer_t()
    done = 1
  end function gpu_big_free

  subroutine new_kernel(desc)
    integer, intent(inout), target :: desc(*)
    type(module_info_t), target :: minfo
    type(binding_t), target :: bindings(MAXARR + 2)
    type(set_layout_info_t), target :: sinfo
    integer(wp), target :: set_layout(1)
    integer(c_int), target :: range(3)
    type(layout_info_t), target :: linfo
    type(set_info_t), target :: dinfo
    integer(c_int), allocatable, target :: plain(:)
    integer :: i, k, n
    k = nkernel + 1
    desc(1) = -1
    if (k > MAXKERNEL) return
    minfo%size = 4_wp * desc(2)
    minfo%code = c_loc(desc(desc(3)))
    if (.not. (preserves .and. nvidia)) then
      allocate (plain(desc(2)))
      call plain_module(desc(desc(3):desc(3)+desc(2)-1), plain, n)
      if (n < desc(2)) then
        minfo%size = 4_wp * n
        minfo%code = c_loc(plain)
      end if
      if (weaker .and. .not. warned) then
        write (0, '(a)') 'warning: this GPU cannot preserve NaN and infinity: x - x, 0 * x and tests of ' // &
          'their results may be wrong in do concurrent'
        warned = .true.
      end if
    end if
    if (create_module(device, c_loc(minfo), c_null_ptr, kernels(k)%module) /= 0) return
    n = desc(7) + 1
    if (desc(10) > 0) n = n + 1
    do i = 1, n
      bindings(i)%binding = i - 1
    end do
    sinfo%count = n
    sinfo%bindings = c_loc(bindings)
    if (create_set_layout(device, c_loc(sinfo), c_null_ptr, set_layout(1)) /= 0) return
    range = [32, 0, 4]
    linfo%sets = c_loc(set_layout)
    linfo%ranges = c_loc(range)
    if (create_layout(device, c_loc(linfo), c_null_ptr, kernels(k)%layout) /= 0) return
    dinfo%pool = pool
    dinfo%layouts = c_loc(set_layout)
    if (allocate_sets(device, c_loc(dinfo), kernels(k)%set) /= 0) return
    nkernel = k
    desc(1) = k
  end subroutine new_kernel

  ! Without -fast the compiler demands that NaN, infinity and -0 are preserved. A GPU that cannot do it must not see this:
  ! the SPIR-V program without the capability, the extension and the execution mode; n: number of words. And only the
  ! driver of NVIDIA needs the decoration Coherent, see finish_kernel in m_gpu
  subroutine plain_module(code, plain, n)
    integer, intent(in) :: code(:)
    integer(c_int), intent(out) :: plain(:)
    integer, intent(out) :: n
    integer :: i, length, op
    logical :: drop
    weaker = .false.
    plain(1:5) = code(1:5)
    n = 5
    i = 6
    do while (i <= size(code))
      length = shiftr(code(i), 16)
      op = iand(code(i), 65535)
      drop = .false.
      if (.not. preserves) then
        drop = op == 10                                    ! the only extension
        if (op == 17) drop = code(i+1) == 4466
        if (op == 16) drop = code(i+2) == 4461
        weaker = weaker .or. drop
      end if
      if (op == 71 .and. .not. nvidia) drop = code(i+2) == 23
      if (.not. drop) then
        plain(n+1:n+length) = code(i:i+length-1)
        n = n + length
      end if
      i = i + length
    end do
  end subroutine plain_module

  logical function new_pipeline(k, how) result(ok)         ! how: 1, + 1 if everything is in groups of 16 bytes,
    type(kernel_t), intent(inout) :: k                     ! + 2 if the elements of all arrays follow each other,
    integer, intent(in) :: how                             ! + 4 if the first ones are at the begin of the buffers
    type(pipeline_info_t), target :: info
    type(constants_t), target :: constants
    integer(c_int), target :: values(3)
    integer(wp), target :: map(6)
    values = [ibits(how - 1, 0, 1), ibits(how - 1, 1, 1), ibits(how - 1, 2, 1)]
    map = [0_wp, 4_wp, 1 + 4 * 2_wp ** 32, 4_wp, 2 + 8 * 2_wp ** 32, 4_wp]             ! number and offset together, size
    constants%map = c_loc(map)
    constants%values = c_loc(values)
    info%stage%module = k%module
    info%stage%name = c_loc(main_name)
    info%stage%specialization = c_loc(constants)
    info%layout = k%layout
    ok = create_pipelines(device, 0_wp, 1, c_loc(info), c_null_ptr, k%pipeline(how)) == 0
  end function new_pipeline

  subroutine go(desc, b, work, care, done)
    integer, intent(inout), target :: desc(*)
    integer(wp), intent(inout) :: b(*)
    real(8), intent(in) :: work
    integer, intent(in) :: care
    logical, intent(out) :: done
    integer(wp) :: lo(MAXARR), hi(MAXARR), at(MAXARR), origin(MAXARR), first, last, total, base, v
    integer(wp), pointer :: d(:)
    integer(c_int), pointer :: p(:)
    integer :: group(MAXARR), n, i, k, j, a, rank, scalars, arrays, red, how, bounds
    logical :: changed(MAXARR), again, grouped, close, from_zero
    type(piece_t), target :: piece(0:MAXARR + 1)
    done = .false.
    n = desc(7)
    if (desc(8) >= WIDE .and. .not. has_long) return
    scalars = 10 + 3 * desc(5)
    arrays = scalars + desc(6)
    red = desc(10)
    if (desc(1) == 0) call new_kernel(desc)
    if (desc(1) < 0) return
    call c_f_pointer(pointer_of(par%address), p, [PAR_BYTES / 4])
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
    end do
    ! --- large arrays stay where they are; the others are copied, arrays that overlap together
    total = 0
    group = 0
    do i = 1, n
      do k = 1, nblock
        if (lo(i) >= blocks(k)%address .and. hi(i) <= blocks(k)%address + blocks(k)%size) exit
      end do
      if (k > nblock) cycle
      if (blocks(k)%buffer == 0) call borrow_block(k)
      if (blocks(k)%buffer < 0) cycle
      group(i) = -k
    end do
    do i = 1, n
      if (group(i) /= 0) cycle
      group(i) = i
      first = lo(i)
      last = hi(i)
      again = .true.
      do while (again)
        again = .false.
        do j = i + 1, n
          if (group(j) /= 0 .or. lo(j) >= last .or. hi(j) <= first) cycle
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
      total = total + (last - first + 511) / 256 * 256
    end do
    if (total > most_bytes) return
    if (total > copies%size) then
      if (copies%buffer /= 0) then
        call destroy_buffer(device, copies%buffer, c_null_ptr)
        call free_memory(device, copies%memory, c_null_ptr)
        copies = buffer_t()
      end if
      if (.not. new_buffer(copies, max(1048576_wp, total + total / 2))) then
        copies = buffer_t()
        return
      end if
    end if
    ! --- parameters
    grouped = any([(btest(desc(arrays + 4 * i - 1), 1), i = 1, n)])
    close = .true.
    from_zero = .true.
    bounds = arrays + 4 * n + 2 * red
    do i = 1, 3
      p(i) = 1
      if (i <= desc(4)) p(i) = int(b(i))
    end do
    do i = 1, desc(6)
      k = mod(desc(scalars + i), WIDE) + 1
      p(k) = low_half(b(3 + desc(5) + i))
      if (desc(scalars + i) >= WIDE) p(k + 1) = low_half(shifta(b(3 + desc(5) + i), 32))
    end do
    piece(0) = piece_t(par%buffer, 0_wp, int(PAR_BYTES, kind=wp))
    do i = 1, n
      k = group(i)
      if (k < 0) then
        base = (lo(i) - blocks(-k)%address) / 256 * 256    ! 256: enough for every GPU
        piece(i) = piece_t(blocks(-k)%buffer, base, blocks(-k)%size - base)
        if (piece(i)%range > most_bytes) piece(i)%range = most_bytes / 256 * 256
        base = base + blocks(-k)%address
        if (hi(i) - base > piece(i)%range) return
      else
        piece(i) = piece_t(copies%buffer, at(k), (hi(k) - lo(k) + 255) / 256 * 256)
        base = lo(k)
      end if
      v = (origin(i) - base) / 4
      if (abs(v) > 2147483000_wp) return
      a = arrays + 4 * (i - 1)
      p(desc(a + 1) + 1) = int(v)
      if (p(desc(a + 1) + 2) /= desc(a + 4) / 4) close = .false.
      do k = 1, desc(a + 2)                                ! the place of the first element
        v = v + int(desc(bounds + k), kind=wp) * p(desc(a + 1) + k + 1)
      end do
      bounds = bounds + desc(a + 2)
      if (v /= 0) from_zero = .false.
      if (.not. btest(desc(a + 3), 1)) cycle
      if (any(iand(p(desc(a+1)+1:desc(a+1)+desc(a+2)+1), 3) /= 0)) grouped = .false.
    end do
    how = 1 + merge(1, 0, grouped) + merge(2, 0, close) + merge(4, 0, from_zero)
    if (kernels(desc(1))%pipeline(how) == 0) then
      if (.not. new_pipeline(kernels(desc(1)), how)) return
    end if
    do i = 1, n
      if (group(i) == i) call copy_bytes(copies%address + at(i), lo(i), hi(i) - lo(i))
    end do
    k = arrays + 4 * n + 1
    a = 4 + desc(5) + desc(6) + n
    call start_kernel(kernels(desc(1)), how, piece, n, desc(4), work, care, red, desc(k:k+2*red-1), &
      b(a:a+red-1), done)
    if (.not. done) return
    do i = 1, n
      if (group(i) == i .and. changed(i)) call copy_bytes(lo(i), copies%address + at(i), hi(i) - lo(i))
    end do
  end subroutine go

  pure integer(c_int) function low_half(v)
    integer(wp), intent(in) :: v
    integer(c_int) :: w(2)
    w = transfer(v, w)
    low_half = w(1)
  end function low_half

  subroutine copy_bytes(to, from, bytes)
    integer(wp), intent(in) :: to, from, bytes
    real(c_float), pointer :: a(:), b(:)
    integer :: n
    n = int(bytes / 4)
    call c_f_pointer(pointer_of(to), a, [n])
    call c_f_pointer(pointer_of(from), b, [n])
    call copy(a, b, n)
  end subroutine copy_bytes

  subroutine copy(a, b, n)
    integer, intent(in) :: n
    real(c_float), intent(out) :: a(n)
    real(c_float), intent(in) :: b(n)
    integer :: i
    do i = 1, n
      a(i) = b(i)
    end do
  end subroutine copy

  ! Windows stops the GPU if a program needs more than 2 seconds. Therefore long ones are divided, according to the
  ! last index: shift is the first value of a part. Linux does the same (amdgpu: 2 seconds for a submission).
  ! A dispatch has at most 65535 groups. Every submission costs time in proportion to all memory that the GPU borrows,
  ! so several dispatches go into one, as long as they are fast: the real speed for the same estimate of the work
  ! differs by a factor of 1000 (elements at random places are the slowest), therefore only measured times count.
  ! The iterations may need very different times. So the first time starts with a small part, and the next time begins
  ! with the speed of the slowest part of the last time.
  ! A few iterations do not fill the GPU: twice as many then need about the same time. So their number is doubled as long
  ! as that makes the loop faster, and parts of fewer than CROWD iterations are not made smaller to reach TARGET_TIME.
  ! care: 0 short iterations, 1 long ones, 2 there is a loop, and nobody knows how long it is
  subroutine start_kernel(k, how_read, piece, n, rank, work, care, red, how, values, done)
    type(kernel_t), intent(inout) :: k
    integer, intent(in) :: how_read, n, rank, care, red, how(2, red)
    type(piece_t), intent(inout), target :: piece(0:MAXARR+1)
    real(8), intent(in) :: work
    integer(wp), intent(inout) :: values(red)
    logical, intent(out) :: done
    type(write_t), target :: w(0:MAXARR + 1)
    integer(c_int), pointer :: p(:)
    integer :: i, extent, shift, part, more, group, x, y, z, most, last, limit, wide, words, whole
    integer(wp) :: t0, t1, across, others
    real(8) :: per, seconds, allowed, cap, least, slowest, small, now, before, before_time
    logical :: brief, few, filling, rest
    done = .false.
    call c_f_pointer(pointer_of(par%address), p, [4])
    group = 64
    if (rank == 2) group = 8
    if (rank == 3) group = 4
    if (rank >= 2 .and. p(1) > 65535 * group) return
    if (rank == 3 .and. p(2) > 65535 * group) return
    extent = p(rank)
    wide = group                                           ! iterations of the first index in a group
    last = n
    across = 1
    words = red + count(how(2, :) == 3)
    if (red > 0) then                                      ! every group gives a result
      do i = 1, rank
        across = min(across * p(i), 2147483647_wp)
      end do
      i = int(min(64_wp, across / 65536, (int(p(1), kind=wp) + group - 1) / group))
      p(4) = max(1, i)                                     ! everybody calculates so many; 65536 keep a GPU busy
      wide = group * p(4)
      across = 1
      if (rank > 1) across = (p(1) + wide - 1_wp) / wide
      if (rank > 2) across = across * ((p(2) + group - 1) / group)
      if (rank == 1) group = wide
    end if
    limit = 65535 * group
    if (red > 0) then
      if (across > RESULT_BYTES / (4 * words)) return
      limit = int(min(int(limit, kind=wp), RESULT_BYTES / (4 * words) / across * group))
      if (.not. enough_results(4 * words * across * ((min(limit, extent) + group - 1) / group))) return
      last = n + 1
      piece(last) = piece_t(results%buffer, 0_wp, results%size)
    end if
    do i = 0, last
      w(i)%set = k%set
      w(i)%binding = i
      w(i)%buffers = c_loc(piece(i))
    end do
    call update_sets(device, last + 1, c_loc(w), 0, c_null_ptr)
    per = work / extent
    others = 1                                             ! iterations of the other indices
    do i = 1, rank - 1
      others = others * p(i)
    end do
    small = per * min(real(CROWD, kind=8) / others, 1.0d9)
    filling = .true.
    before = 0                                             ! the largest part that did not fill the GPU
    before_time = 0
    shift = 0
    most = extent
    cap = huge(cap)
    if (k%rate > 0) then
      allowed = k%rate                                     ! from the last time
      if (k%known) cap = 2 * allowed
    else
      allowed = FIRST_WORK
      if (care == 2) allowed = 0                           ! one group
      if (care > 0) most = extent / 16
    end if
    least = huge(least)
    slowest = 0
    do while (shift < extent)
      whole = min(most, extent - shift)                    ! iterations of this submission
      if (per * whole > allowed) whole = int(allowed / per)
      if (whole < extent - shift) whole = min(max(1, whole / group) * group, extent - shift)
      call os_clock(t0, frequency)
      call open_commands(k, how_read)
      part = 0
      do
        more = min(limit, whole - part)
        x = (more + group - 1) / group
        y = 1
        z = 1
        if (rank == 2) then
          y = x
          x = (p(1) + wide - 1) / wide
        else if (rank == 3) then
          z = x
          y = (p(2) + group - 1) / group
          x = (p(1) + wide - 1) / wide
        end if
        call add_dispatch(k, shift + part, x, y, z, part > 0)
        part = part + more
        if (red > 0 .or. part == whole) exit               ! reduce: the results of the groups are collected first
      end do
      call submit_commands()
      call os_clock(t1, frequency)
      seconds = max(real(t1 - t0, kind=8) / real(frequency, kind=8), 1.0d-4)
      ! a submission may take 10 ms without any work, if the arrays are large: such a time says nothing about the speed
      least = min(least, seconds)
      brief = seconds < max(0.002d0, min(4 * least, 0.02d0))
      now = per * part
      few = filling .and. now < small
      rest = shift + part == extent .and. now < min(small, allowed) .and. seconds <= LONG_TIME
      if (before > 0 .and. now >= 1.5d0 * before) then
        if (now / seconds < 1.3d0 * before / before_time) then                 ! not faster: the GPU was full
          call note_speed(before, before_time, small, slowest)
          few = .false.
        end if
        before = 0
      end if
      if (.not. few) then
        filling = .false.
        if (.not. (brief .or. rest)) call note_speed(now, seconds, small, slowest)
      else if (.not. brief .and. now > before) then
        before = now
        before_time = seconds
      end if
      ! the next part may need TARGET_TIME, but not much more than this one: the iterations may be different
      if (few .and. seconds <= LONG_TIME) then
        allowed = max(allowed, now * merge(4.0d0, 2.0d0, brief))
        if (.not. brief) most = extent
      else
        if (seconds > TARGET_TIME) then
          allowed = fitting(now, seconds, small)
        else
          allowed = max(allowed, now * min(TARGET_TIME / seconds, merge(4.0d0, 2.0d0, brief)))
        end if
        allowed = min(allowed, cap)
      end if
      shift = shift + part
      if (red > 0) call collect(red, x * y * z, how, values)
    end do
    done = .true.
    k%rate = allowed
    if (slowest > 0) k%rate = slowest
    if (before > 0) then
      now = before * min(2.0d0, LONG_TIME / 2 / before_time)
      if (slowest > 0) now = min(now, slowest)
      k%rate = now
    end if
    if (slowest > 0 .or. before > 0) k%known = .true.
  end subroutine start_kernel

  ! how much work of this speed needs TARGET_TIME? Not less than now, if these are only a few iterations
  pure real(8) function fitting(now, seconds, small) result(r)
    real(8), intent(in) :: now, seconds, small
    r = now * TARGET_TIME / seconds
    if (seconds <= LONG_TIME) r = max(r, min(now, small))
  end function fitting

  subroutine note_speed(now, seconds, small, slowest)      ! slowest: work for TARGET_TIME at the lowest speed, or 0
    real(8), intent(in) :: now, seconds, small
    real(8), intent(inout) :: slowest
    real(8) :: r
    r = fitting(now, seconds, small)
    if (slowest == 0) slowest = r
    slowest = min(slowest, r)
  end subroutine note_speed

  logical function enough_results(bytes) result(ok)
    integer(wp), intent(in) :: bytes
    ok = bytes <= results%size
    if (ok) return
    if (results%buffer /= 0) then
      call destroy_buffer(device, results%buffer, c_null_ptr)
      call free_memory(device, results%memory, c_null_ptr)
      results = buffer_t()
    end if
    ok = new_buffer(results, max(65536_wp, bytes))
    if (.not. ok) results = buffer_t()
  end function enough_results

  subroutine collect(red, groups, how, values)             ! the values of the groups are added to those of the program
    integer, intent(in) :: red, groups, how(2, red)
    integer(wp), intent(inout) :: values(red)
    integer(c_int), pointer :: r(:, :)
    integer :: i, k, v, w, at
    integer(wp) :: l, m
    real(8) :: x, y
    call c_f_pointer(pointer_of(results%address), r, [red + count(how(2, :) == 3), groups])
    at = 0
    do k = 1, red
      at = at + 1
      if (how(2, k) == 3) then                             ! integer(8): two words
        at = at + 1
        l = values(k)
        do i = 1, groups
          m = ior(shiftl(int(r(at, i), kind=wp), 32), iand(int(r(at-1, i), kind=wp), 4294967295_wp))
          select case (how(1, k))
          case (1)
            l = l + m
          case (2)
            l = l * m
          case (3)
            l = max(l, m)
          case (4)
            l = min(l, m)
          case (5)
            l = iand(l, m)
          case (6)
            l = ior(l, m)
          case default
            l = ieor(l, m)
          end select
        end do
        values(k) = l
        cycle
      end if
      v = low_half(values(k))
      if (how(2, k) == 2) then
        x = transfer(v, 1.0)
        do i = 1, groups
          y = transfer(r(at, i), 1.0)
          select case (how(1, k))
          case (1)
            x = x + y
          case (2)
            x = x * y
          case (3)
            x = max(x, y)
          case default
            x = min(x, y)
          end select
        end do
        v = transfer(real(x), v)
      else
        do i = 1, groups
          w = r(at, i)
          select case (how(1, k))
          case (1)
            v = v + w
          case (2)
            v = v * w
          case (3)
            v = max(v, w)
          case (4)
            v = min(v, w)
          case (5, 8)
            v = iand(v, w)
          case (6, 9)
            v = ior(v, w)
          case (10)
            v = ieor(ieor(v, w), 1)
          case default
            v = ieor(v, w)
          end select
        end do
      end if
      values(k) = v
    end do
  end subroutine collect

  subroutine open_commands(k, how)
    type(kernel_t), intent(in) :: k
    integer, intent(in) :: how
    type(begin_info_t), target :: b
    call check(reset_fences(device, 1, fence))
    call check(begin_commands(commands, c_loc(b)))
    call bind_pipeline(commands, 1, k%pipeline(how))
    call bind_sets(commands, 1, k%layout, 0, 1, k%set, 0, c_null_ptr)
  end subroutine open_commands

  subroutine add_dispatch(k, shift, x, y, z, wait)
    type(kernel_t), intent(in) :: k
    integer, intent(in) :: shift, x, y, z
    logical, intent(in) :: wait                            ! for the dispatch before: all of its changes are visible
    type(barrier_t), target :: barrier
    if (wait) then
      barrier%to = 96                                      ! read and write by a shader
      call pipeline_barrier(commands, 2048, 2048, 0, 1, c_loc(barrier), 0, c_null_ptr, 0, c_null_ptr)
    end if
    call push_constants(commands, k%layout, 32, 0, 4, shift)
    call dispatch(commands, x, y, z)
  end subroutine add_dispatch

  subroutine submit_commands()                             ! and wait until the GPU is ready
    type(barrier_t), target :: barrier
    type(submit_t), target :: s
    integer(wp) :: t0, t1
    call pipeline_barrier(commands, 2048, 16384, 0, 1, c_loc(barrier), 0, c_null_ptr, 0, c_null_ptr)
    call check(end_commands(commands))
    s%commands = c_loc(commands)
    call os_clock(t0, frequency)
    call check(queue_submit(queue, 1, c_loc(s), fence))
    call check(wait_fences(device, 1, fence, 1, -1_wp))
    call os_clock(t1, frequency)
    unchecked = .true.
    if (real(t1 - t0, kind=8) >= 0.3d0 * frequency) call gpu_finish()
  end subroutine submit_commands

  ! After a reset of the GPU (Linux: after 2 s) Mesa reports success for the submission that was lost; only the next one
  ! fails. One without work shows whether the results can be used. This is done after a long submission and at the end
  ! of the program (rt/rtx64.asm, quit): a short one can be lost, too, if another program has caused the reset
  subroutine gpu_finish()
    type(barrier_t), target :: barrier
    type(submit_t), target :: s
    type(begin_info_t), target :: b
    if (.not. unchecked) return
    unchecked = .false.
    s%commands = c_loc(commands)
    call check(reset_fences(device, 1, fence))
    call check(begin_commands(commands, c_loc(b)))
    call pipeline_barrier(commands, 2048, 16384, 0, 1, c_loc(barrier), 0, c_null_ptr, 0, c_null_ptr)
    call check(end_commands(commands))
    call check(queue_submit(queue, 1, c_loc(s), fence))
    call check(wait_fences(device, 1, fence, 1, -1_wp))
  end subroutine gpu_finish

  subroutine check(r)                                      ! it is too late for the CPU, arrays may have been changed
    integer(c_int), intent(in) :: r
    if (r == 0) return
    unchecked = .false.                                    ! once is enough
    if (r == -4) error stop &
      'the GPU was reset, the results are lost: a part of a do concurrent construct needed too much time (about 2 s)' // &
      ', or another program has caused the reset'
    error stop 'the GPU has failed in a do concurrent construct'
  end subroutine check
end module enfor_gpu
