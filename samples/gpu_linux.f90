! gpu_linux.f90 - like gpu.f90, for Linux: the processors that Vulkan finds, and what they can do for calculations.
! Only information is read
!   enfor -linux gpu_linux.f90
! libvulkan.so.1 is the loader of Vulkan (package libvulkan1 or vulkan-icd-loader). It is loaded at run time, so that the program can say
! that it is missing; all functions are called by their addresses.
module vulkan
  use, intrinsic :: iso_c_binding
  implicit none
  integer(c_int), parameter :: DEVICE_LOCAL = 1, HOST_VISIBLE = 2, COMPUTE = 2       ! bits
  integer, parameter :: INTEGRATED_GPU = 1
  type, bind(c) :: application_t
    integer(c_int) :: stype = 0
    type(c_ptr) :: next = c_null_ptr, name = c_null_ptr
    integer(c_int) :: version = 0
    type(c_ptr) :: engine = c_null_ptr
    integer(c_int) :: engine_version = 0, api_version = 4194304          ! 1.0
  end type application_t
  type, bind(c) :: instance_info_t
    integer(c_int) :: stype = 1
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0
    type(c_ptr) :: application = c_null_ptr
    integer(c_int) :: nlayer = 0
    type(c_ptr) :: layers = c_null_ptr
    integer(c_int) :: nextension = 0
    type(c_ptr) :: extensions = c_null_ptr
  end type instance_info_t
  type, bind(c) :: properties_t                            ! 824 bytes
    integer(c_int) :: api_version, driver_version, vendor, device, kind
    character(kind=c_char) :: name(256), uuid(16)
    integer(c_long_long) :: limits(63)
    integer(c_int) :: sparse(5)
  end type properties_t
  type, bind(c) :: features_t
    integer(c_int) :: before(39), float64, int64, int16, after(13)
  end type features_t
  type, bind(c) :: memory_type_t
    integer(c_int) :: flags, heap
  end type memory_type_t
  type, bind(c) :: heap_t
    integer(c_long_long) :: size
    integer(c_int) :: flags
  end type heap_t
  type, bind(c) :: memory_t
    integer(c_int) :: ntype
    type(memory_type_t) :: types(32)
    integer(c_int) :: nheap
    type(heap_t) :: heaps(16)
  end type memory_t
  type, bind(c) :: queue_t
    integer(c_int) :: flags, count, timestamp_bits, granularity(3)
  end type queue_t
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
  end interface
  abstract interface
    function create_instance_i(info, allocator, instance) bind(c) result(r)
      import :: c_int, c_ptr, instance_info_t
      type(instance_info_t), intent(in) :: info
      type(c_ptr), value :: allocator
      type(c_ptr), intent(out) :: instance
      integer(c_int) :: r
    end function create_instance_i
    subroutine destroy_instance_i(instance, allocator) bind(c)
      import :: c_ptr
      type(c_ptr), value :: instance, allocator
    end subroutine destroy_instance_i
    function devices_i(instance, n, devices) bind(c) result(r)
      import :: c_int, c_ptr
      type(c_ptr), value :: instance
      integer(c_int), intent(inout) :: n
      type(c_ptr), intent(out) :: devices(*)
      integer(c_int) :: r
    end function devices_i
    subroutine properties_i(device, properties) bind(c)
      import :: c_ptr, properties_t
      type(c_ptr), value :: device
      type(properties_t), intent(out) :: properties
    end subroutine properties_i
    subroutine features_i(device, features) bind(c)
      import :: c_ptr, features_t
      type(c_ptr), value :: device
      type(features_t), intent(out) :: features
    end subroutine features_i
    subroutine memory_i(device, memory) bind(c)
      import :: c_ptr, memory_t
      type(c_ptr), value :: device
      type(memory_t), intent(out) :: memory
    end subroutine memory_i
    subroutine queues_i(device, n, queues) bind(c)
      import :: c_int, c_ptr, queue_t
      type(c_ptr), value :: device
      integer(c_int), intent(inout) :: n
      type(queue_t), intent(out) :: queues(*)
    end subroutine queues_i
  end interface
  procedure(create_instance_i), pointer :: create_instance => null()
  procedure(destroy_instance_i), pointer :: destroy_instance => null()
  procedure(devices_i), pointer :: get_devices => null()
  procedure(properties_i), pointer :: get_properties => null()
  procedure(features_i), pointer :: get_features => null()
  procedure(memory_i), pointer :: get_memory => null()
  procedure(queues_i), pointer :: get_queues => null()
contains
  logical function open_vulkan()
    type(c_ptr) :: dll
    dll = dlopen('libvulkan.so.1' // c_null_char, 2)
    open_vulkan = c_associated(dll)
    if (.not. open_vulkan) return
    call c_f_procpointer(address_of('vkCreateInstance'), create_instance)
    call c_f_procpointer(address_of('vkDestroyInstance'), destroy_instance)
    call c_f_procpointer(address_of('vkEnumeratePhysicalDevices'), get_devices)
    call c_f_procpointer(address_of('vkGetPhysicalDeviceProperties'), get_properties)
    call c_f_procpointer(address_of('vkGetPhysicalDeviceFeatures'), get_features)
    call c_f_procpointer(address_of('vkGetPhysicalDeviceMemoryProperties'), get_memory)
    call c_f_procpointer(address_of('vkGetPhysicalDeviceQueueFamilyProperties'), get_queues)
  contains
    type(c_funptr) function address_of(name)
      character(len=*), intent(in) :: name
      address_of = dlsym(dll, name // c_null_char)
      if (.not. c_associated(address_of)) error stop 'libvulkan.so.1 lacks a function'
    end function address_of
  end function open_vulkan
end module vulkan

program gpu
  use vulkan
  implicit none
  integer, parameter :: MOST = 16
  character(len=14), parameter :: kinds(0:4) = [character(len=14) :: 'other', 'integrated GPU', 'discrete GPU', &
    'virtual GPU', 'CPU']
  type(application_t), target :: application
  type(instance_info_t) :: info
  type(c_ptr) :: instance, devices(MOST)
  integer(c_int) :: r, n
  integer :: i
  if (.not. open_vulkan()) then
    print '(a)', 'libvulkan.so.1 is not found: install the Vulkan loader and the driver of the graphics card'
    stop
  end if
  info%application = c_loc(application)
  r = create_instance(info, c_null_ptr, instance)
  if (r /= 0) then
    print '(a,i0)', 'vkCreateInstance: error ', r
    stop
  end if
  n = MOST
  r = get_devices(instance, n, devices)
  if (r < 0) n = 0
  print '(i0,a)', n, ' device(s)'
  do i = 1, n
    call show(i, devices(i))
  end do
  call destroy_instance(instance, c_null_ptr)
contains
  subroutine show(number, device)
    integer, intent(in) :: number
    type(c_ptr), intent(in) :: device
    type(properties_t) :: p
    type(features_t) :: f
    type(memory_t) :: m
    type(queue_t) :: q(MOST)
    integer(c_int) :: nq
    integer :: k
    logical :: shared, seen(16)
    call get_properties(device, p)
    call get_features(device, f)
    call get_memory(device, m)
    nq = MOST
    call get_queues(device, nq, q)
    print '(/,i0,a,256a)', number, ': ', (p%name(k), k = 1, length(p%name))
    print '(a,a)', '   kind              ', trim(kinds(merge(p%kind, 0, p%kind >= 0 .and. p%kind <= 4)))
    print '(a,z0,a,z0)', '   vendor, device    ', p%vendor, ', ', p%device
    print '(a,2(i0,a),i0)', '   Vulkan            ', ibits(p%api_version, 22, 7), '.', ibits(p%api_version, 12, 10), '.', &
      ibits(p%api_version, 0, 12)
    print '(2a)', '   real(8)           ', yes(f%float64 /= 0)
    print '(2a)', '   integer(8)        ', yes(f%int64 /= 0)
    print '(2a)', '   calculations      ', yes(any(iand(q(1:nq)%flags, COMPUTE) /= 0))
    do k = 1, m%nheap
      print '(a,i0,a,f0.1,2a)', '   memory ', k, '          ', real(m%heaps(k)%size) / 1024.0**3, ' GB', &
        merge(' (of the device)', '                ', iand(m%heaps(k)%flags, 1) /= 0)
    end do
    shared = .false.                       ! memory that is near to the GPU and that the program can use directly
    seen = .false.
    do k = 1, m%ntype
      if (iand(m%types(k)%flags, DEVICE_LOCAL + HOST_VISIBLE) /= DEVICE_LOCAL + HOST_VISIBLE) cycle
      shared = .true.
      seen(m%types(k)%heap + 1) = .true.
    end do
    print '(2a,*(1x,i0))', '   shared with CPU   ', trim(merge('yes: memory', 'no         ', shared)), &
      pack([(k, k = 1, 16)], seen)
  end subroutine show

  pure integer function length(name)
    character(kind=c_char), intent(in) :: name(:)
    do length = 0, size(name) - 1
      if (name(length + 1) == c_null_char) return
    end do
  end function length

  pure function yes(l) result(r)
    logical, intent(in) :: l
    character(len=3) :: r
    r = merge('yes', 'no ', l)
  end function yes
end program gpu
