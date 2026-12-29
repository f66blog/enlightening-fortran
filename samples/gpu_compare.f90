! gpu_compare.f90 - the same calculations by programs written by hand in GLSL and by do concurrent, measured in turn, so that
! the speed of the GPU at the moment is the same for all of them. Which difference costs how much?
!   enfor -gpu -avx2 gpu_compare.f90 vulkan-1.dll
module vulkan
  use, intrinsic :: iso_c_binding
  implicit none
  private
  public :: start_gpu, stop_gpu, new_buffer, borrow, free_buffer, new_kernel, attach, run, seconds, buffer_t, kernel_t, &
    gpu_name, can_borrow
  integer, parameter :: handle = c_int64_t                 ! of objects that are no pointers
  integer(c_int), parameter :: NEAR = 1, VISIBLE = 2, COHERENT = 4, CACHED = 8       ! properties of memory
  integer(c_int), parameter :: STORAGE_BUFFER = 7, HOST_ALLOCATION = 128
  type :: buffer_t
    integer(handle) :: buffer = 0, memory = 0
    type(c_ptr) :: address = c_null_ptr                    ! for the CPU
    integer(c_int) :: flags = 0
  end type buffer_t
  type :: kernel_t
    integer(handle) :: pipeline = 0, layout = 0, set = 0
  end type kernel_t

  type, bind(c) :: application_t
    integer(c_int) :: stype = 0
    type(c_ptr) :: next = c_null_ptr, name = c_null_ptr
    integer(c_int) :: version = 0
    type(c_ptr) :: engine = c_null_ptr
    integer(c_int) :: engine_version = 0, api_version = 4198400          ! 1.1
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
  type, bind(c) :: properties_t
    integer(c_int) :: api_version, driver_version, vendor, device, kind
    character(kind=c_char) :: name(256), uuid(16)
    integer(c_long_long) :: limits(63)
    integer(c_int) :: sparse(5)
  end type properties_t
  type, bind(c) :: memory_type_t
    integer(c_int) :: flags, heap
  end type memory_type_t
  type, bind(c) :: heap_t
    integer(c_long_long) :: size
    integer(c_int) :: flags
  end type heap_t
  type, bind(c) :: memory_properties_t
    integer(c_int) :: ntype
    type(memory_type_t) :: types(32)
    integer(c_int) :: nheap
    type(heap_t) :: heaps(16)
  end type memory_properties_t
  type, bind(c) :: queue_family_t
    integer(c_int) :: flags, count, timestamp_bits, granularity(3)
  end type queue_family_t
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
  type, bind(c) :: extension_t
    character(kind=c_char) :: name(256)
    integer(c_int) :: version
  end type extension_t
  type, bind(c) :: buffer_info_t
    integer(c_int) :: stype = 12
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0
    integer(c_int64_t) :: size = 0
    integer(c_int) :: usage = 32, sharing = 0, nfamily = 0
    type(c_ptr) :: families = c_null_ptr
  end type buffer_info_t
  type, bind(c) :: requirements_t
    integer(c_int64_t) :: size, alignment
    integer(c_int) :: types
  end type requirements_t
  type, bind(c) :: allocate_info_t
    integer(c_int) :: stype = 5
    type(c_ptr) :: next = c_null_ptr
    integer(c_int64_t) :: size = 0
    integer(c_int) :: type = 0
  end type allocate_info_t
  type, bind(c) :: external_t                              ! also VkMemoryHostPointerPropertiesEXT
    integer(c_int) :: stype = 1000072000
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: types = HOST_ALLOCATION
  end type external_t
  type, bind(c) :: import_t
    integer(c_int) :: stype = 1000178000
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: type = HOST_ALLOCATION
    type(c_ptr) :: address = c_null_ptr
  end type import_t
  type, bind(c) :: module_info_t
    integer(c_int) :: stype = 16
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0
    integer(c_size_t) :: size = 0
    type(c_ptr) :: code = c_null_ptr
  end type module_info_t
  type, bind(c) :: binding_t
    integer(c_int) :: binding = 0, type = STORAGE_BUFFER, count = 1, stage = 32
    type(c_ptr) :: samplers = c_null_ptr
  end type binding_t
  type, bind(c) :: set_layout_info_t
    integer(c_int) :: stype = 32
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0, count = 0
    type(c_ptr) :: bindings = c_null_ptr
  end type set_layout_info_t
  type, bind(c) :: range_t
    integer(c_int) :: stage = 32, offset = 0, size = 128
  end type range_t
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
    integer(handle) :: module = 0
    type(c_ptr) :: name = c_null_ptr, specialization = c_null_ptr
  end type stage_t
  type, bind(c) :: pipeline_info_t
    integer(c_int) :: stype = 29
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0
    type(stage_t) :: stage = stage_t()
    integer(handle) :: layout = 0, base = 0
    integer(c_int) :: index = -1
  end type pipeline_info_t
  type, bind(c) :: pool_size_t
    integer(c_int) :: type = STORAGE_BUFFER, count = 64
  end type pool_size_t
  type, bind(c) :: pool_info_t
    integer(c_int) :: stype = 33
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0, maxsets = 16, nsize = 1
    type(c_ptr) :: sizes = c_null_ptr
  end type pool_info_t
  type, bind(c) :: set_info_t
    integer(c_int) :: stype = 34
    type(c_ptr) :: next = c_null_ptr
    integer(handle) :: pool = 0
    integer(c_int) :: count = 1
    type(c_ptr) :: layouts = c_null_ptr
  end type set_info_t
  type, bind(c) :: piece_t                                 ! of a buffer
    integer(handle) :: buffer = 0
    integer(c_int64_t) :: offset = 0, range = -1
  end type piece_t
  type, bind(c) :: write_t
    integer(c_int) :: stype = 35
    type(c_ptr) :: next = c_null_ptr
    integer(handle) :: set = 0
    integer(c_int) :: binding = 0, element = 0, count = 1, type = STORAGE_BUFFER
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
    integer(handle) :: pool = 0
    integer(c_int) :: level = 0, count = 1
  end type command_info_t
  type, bind(c) :: begin_info_t
    integer(c_int) :: stype = 42
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 1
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
  type, bind(c) :: fence_info_t
    integer(c_int) :: stype = 8
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: flags = 0
  end type fence_info_t
  type, bind(c) :: barrier_t                               ! what the GPU has written is visible for the CPU
    integer(c_int) :: stype = 46
    type(c_ptr) :: next = c_null_ptr
    integer(c_int) :: from = 64, to = 8192
  end type barrier_t

  abstract interface
    function pointer_properties_i(device, type, address, properties) bind(c) result(r)
      import :: c_ptr, c_int, external_t
      type(c_ptr), value :: device, address
      integer(c_int), value :: type
      type(external_t), intent(inout) :: properties
      integer(c_int) :: r
    end function pointer_properties_i
  end interface
  interface
    function vkCreateInstance(info, allocator, instance) bind(c, name='vkCreateInstance') result(r)
      import :: c_ptr, c_int, instance_info_t
      type(instance_info_t), intent(in) :: info
      type(c_ptr), value :: allocator
      type(c_ptr), intent(out) :: instance
      integer(c_int) :: r
    end function vkCreateInstance
    function vkEnumeratePhysicalDevices(instance, n, devices) bind(c, name='vkEnumeratePhysicalDevices') result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: instance
      integer(c_int), intent(inout) :: n
      type(c_ptr), intent(out) :: devices(*)
      integer(c_int) :: r
    end function vkEnumeratePhysicalDevices
    subroutine vkGetPhysicalDeviceProperties(device, p) bind(c, name='vkGetPhysicalDeviceProperties')
      import :: c_ptr, properties_t
      type(c_ptr), value :: device
      type(properties_t), intent(out) :: p
    end subroutine vkGetPhysicalDeviceProperties
    subroutine vkGetPhysicalDeviceMemoryProperties(device, p) bind(c, name='vkGetPhysicalDeviceMemoryProperties')
      import :: c_ptr, memory_properties_t
      type(c_ptr), value :: device
      type(memory_properties_t), intent(out) :: p
    end subroutine vkGetPhysicalDeviceMemoryProperties
    subroutine vkGetPhysicalDeviceQueueFamilyProperties(device, n, q) &
        bind(c, name='vkGetPhysicalDeviceQueueFamilyProperties')
      import :: c_ptr, c_int, queue_family_t
      type(c_ptr), value :: device
      integer(c_int), intent(inout) :: n
      type(queue_family_t), intent(out) :: q(*)
    end subroutine vkGetPhysicalDeviceQueueFamilyProperties
    function vkEnumerateDeviceExtensionProperties(device, layer, n, list) &
        bind(c, name='vkEnumerateDeviceExtensionProperties') result(r)
      import :: c_ptr, c_int, extension_t
      type(c_ptr), value :: device, layer
      integer(c_int), intent(inout) :: n
      type(extension_t), intent(out) :: list(*)
      integer(c_int) :: r
    end function vkEnumerateDeviceExtensionProperties
    function vkCreateDevice(physical, info, allocator, device) bind(c, name='vkCreateDevice') result(r)
      import :: c_ptr, c_int, device_info_t
      type(c_ptr), value :: physical, allocator
      type(device_info_t), intent(in) :: info
      type(c_ptr), intent(out) :: device
      integer(c_int) :: r
    end function vkCreateDevice
    function vkGetDeviceProcAddr(device, name) bind(c, name='vkGetDeviceProcAddr') result(f)
      import :: c_ptr, c_char, c_funptr
      type(c_ptr), value :: device
      character(kind=c_char), intent(in) :: name(*)
      type(c_funptr) :: f
    end function vkGetDeviceProcAddr
    subroutine vkGetDeviceQueue(device, family, index, queue) bind(c, name='vkGetDeviceQueue')
      import :: c_ptr, c_int
      type(c_ptr), value :: device
      integer(c_int), value :: family, index
      type(c_ptr), intent(out) :: queue
    end subroutine vkGetDeviceQueue
    function vkCreateBuffer(device, info, allocator, buffer) bind(c, name='vkCreateBuffer') result(r)
      import :: c_ptr, c_int, buffer_info_t, handle
      type(c_ptr), value :: device, allocator
      type(buffer_info_t), intent(in) :: info
      integer(handle), intent(out) :: buffer
      integer(c_int) :: r
    end function vkCreateBuffer
    subroutine vkGetBufferMemoryRequirements(device, buffer, need) bind(c, name='vkGetBufferMemoryRequirements')
      import :: c_ptr, requirements_t, handle
      type(c_ptr), value :: device
      integer(handle), value :: buffer
      type(requirements_t), intent(out) :: need
    end subroutine vkGetBufferMemoryRequirements
    function vkAllocateMemory(device, info, allocator, memory) bind(c, name='vkAllocateMemory') result(r)
      import :: c_ptr, c_int, allocate_info_t, handle
      type(c_ptr), value :: device, allocator
      type(allocate_info_t), intent(in) :: info
      integer(handle), intent(out) :: memory
      integer(c_int) :: r
    end function vkAllocateMemory
    function vkBindBufferMemory(device, buffer, memory, offset) bind(c, name='vkBindBufferMemory') result(r)
      import :: c_ptr, c_int, c_int64_t, handle
      type(c_ptr), value :: device
      integer(handle), value :: buffer, memory
      integer(c_int64_t), value :: offset
      integer(c_int) :: r
    end function vkBindBufferMemory
    function vkMapMemory(device, memory, offset, size, flags, address) bind(c, name='vkMapMemory') result(r)
      import :: c_ptr, c_int, c_int64_t, handle
      type(c_ptr), value :: device
      integer(handle), value :: memory
      integer(c_int64_t), value :: offset, size
      integer(c_int), value :: flags
      type(c_ptr), intent(out) :: address
      integer(c_int) :: r
    end function vkMapMemory
    subroutine vkDestroyBuffer(device, buffer, allocator) bind(c, name='vkDestroyBuffer')
      import :: c_ptr, handle
      type(c_ptr), value :: device, allocator
      integer(handle), value :: buffer
    end subroutine vkDestroyBuffer
    subroutine vkFreeMemory(device, memory, allocator) bind(c, name='vkFreeMemory')
      import :: c_ptr, handle
      type(c_ptr), value :: device, allocator
      integer(handle), value :: memory
    end subroutine vkFreeMemory
    function vkCreateShaderModule(device, info, allocator, module) bind(c, name='vkCreateShaderModule') result(r)
      import :: c_ptr, c_int, module_info_t, handle
      type(c_ptr), value :: device, allocator
      type(module_info_t), intent(in) :: info
      integer(handle), intent(out) :: module
      integer(c_int) :: r
    end function vkCreateShaderModule
    function vkCreateDescriptorSetLayout(device, info, allocator, layout) &
        bind(c, name='vkCreateDescriptorSetLayout') result(r)
      import :: c_ptr, c_int, set_layout_info_t, handle
      type(c_ptr), value :: device, allocator
      type(set_layout_info_t), intent(in) :: info
      integer(handle), intent(out) :: layout
      integer(c_int) :: r
    end function vkCreateDescriptorSetLayout
    function vkCreatePipelineLayout(device, info, allocator, layout) bind(c, name='vkCreatePipelineLayout') result(r)
      import :: c_ptr, c_int, layout_info_t, handle
      type(c_ptr), value :: device, allocator
      type(layout_info_t), intent(in) :: info
      integer(handle), intent(out) :: layout
      integer(c_int) :: r
    end function vkCreatePipelineLayout
    function vkCreateComputePipelines(device, cache, n, info, allocator, pipeline) &
        bind(c, name='vkCreateComputePipelines') result(r)
      import :: c_ptr, c_int, pipeline_info_t, handle
      type(c_ptr), value :: device, allocator
      integer(handle), value :: cache
      integer(c_int), value :: n
      type(pipeline_info_t), intent(in) :: info
      integer(handle), intent(out) :: pipeline
      integer(c_int) :: r
    end function vkCreateComputePipelines
    function vkCreateDescriptorPool(device, info, allocator, pool) bind(c, name='vkCreateDescriptorPool') result(r)
      import :: c_ptr, c_int, pool_info_t, handle
      type(c_ptr), value :: device, allocator
      type(pool_info_t), intent(in) :: info
      integer(handle), intent(out) :: pool
      integer(c_int) :: r
    end function vkCreateDescriptorPool
    function vkAllocateDescriptorSets(device, info, set) bind(c, name='vkAllocateDescriptorSets') result(r)
      import :: c_ptr, c_int, set_info_t, handle
      type(c_ptr), value :: device
      type(set_info_t), intent(in) :: info
      integer(handle), intent(out) :: set
      integer(c_int) :: r
    end function vkAllocateDescriptorSets
    subroutine vkUpdateDescriptorSets(device, n, writes, m, copies) bind(c, name='vkUpdateDescriptorSets')
      import :: c_ptr, c_int, write_t
      type(c_ptr), value :: device, copies
      integer(c_int), value :: n, m
      type(write_t), intent(in) :: writes
    end subroutine vkUpdateDescriptorSets
    function vkCreateCommandPool(device, info, allocator, pool) bind(c, name='vkCreateCommandPool') result(r)
      import :: c_ptr, c_int, command_pool_info_t, handle
      type(c_ptr), value :: device, allocator
      type(command_pool_info_t), intent(in) :: info
      integer(handle), intent(out) :: pool
      integer(c_int) :: r
    end function vkCreateCommandPool
    function vkAllocateCommandBuffers(device, info, commands) bind(c, name='vkAllocateCommandBuffers') result(r)
      import :: c_ptr, c_int, command_info_t
      type(c_ptr), value :: device
      type(command_info_t), intent(in) :: info
      type(c_ptr), intent(out) :: commands
      integer(c_int) :: r
    end function vkAllocateCommandBuffers
    function vkCreateFence(device, info, allocator, fence) bind(c, name='vkCreateFence') result(r)
      import :: c_ptr, c_int, fence_info_t, handle
      type(c_ptr), value :: device, allocator
      type(fence_info_t), intent(in) :: info
      integer(handle), intent(out) :: fence
      integer(c_int) :: r
    end function vkCreateFence
    function vkResetFences(device, n, fence) bind(c, name='vkResetFences') result(r)
      import :: c_ptr, c_int, handle
      type(c_ptr), value :: device
      integer(c_int), value :: n
      integer(handle), intent(in) :: fence
      integer(c_int) :: r
    end function vkResetFences
    function vkBeginCommandBuffer(commands, info) bind(c, name='vkBeginCommandBuffer') result(r)
      import :: c_ptr, c_int, begin_info_t
      type(c_ptr), value :: commands
      type(begin_info_t), intent(in) :: info
      integer(c_int) :: r
    end function vkBeginCommandBuffer
    subroutine vkCmdBindPipeline(commands, point, pipeline) bind(c, name='vkCmdBindPipeline')
      import :: c_ptr, c_int, handle
      type(c_ptr), value :: commands
      integer(c_int), value :: point
      integer(handle), value :: pipeline
    end subroutine vkCmdBindPipeline
    subroutine vkCmdBindDescriptorSets(commands, point, layout, first, n, set, m, offsets) &
        bind(c, name='vkCmdBindDescriptorSets')
      import :: c_ptr, c_int, handle
      type(c_ptr), value :: commands, offsets
      integer(c_int), value :: point, first, n, m
      integer(handle), value :: layout
      integer(handle), intent(in) :: set
    end subroutine vkCmdBindDescriptorSets
    subroutine vkCmdPushConstants(commands, layout, stage, offset, size, values) bind(c, name='vkCmdPushConstants')
      import :: c_ptr, c_int, handle
      type(c_ptr), value :: commands
      integer(handle), value :: layout
      integer(c_int), value :: stage, offset, size
      integer(c_int), intent(in) :: values(*)
    end subroutine vkCmdPushConstants
    subroutine vkCmdDispatch(commands, x, y, z) bind(c, name='vkCmdDispatch')
      import :: c_ptr, c_int
      type(c_ptr), value :: commands
      integer(c_int), value :: x, y, z
    end subroutine vkCmdDispatch
    subroutine vkCmdPipelineBarrier(commands, from, to, flags, n, barrier, m, buffers, k, images) &
        bind(c, name='vkCmdPipelineBarrier')
      import :: c_ptr, c_int, barrier_t
      type(c_ptr), value :: commands, buffers, images
      integer(c_int), value :: from, to, flags, n, m, k
      type(barrier_t), intent(in) :: barrier
    end subroutine vkCmdPipelineBarrier
    function vkEndCommandBuffer(commands) bind(c, name='vkEndCommandBuffer') result(r)
      import :: c_ptr, c_int
      type(c_ptr), value :: commands
      integer(c_int) :: r
    end function vkEndCommandBuffer
    function vkQueueSubmit(queue, n, submit, fence) bind(c, name='vkQueueSubmit') result(r)
      import :: c_ptr, c_int, submit_t, handle
      type(c_ptr), value :: queue
      integer(c_int), value :: n
      type(submit_t), intent(in) :: submit
      integer(handle), value :: fence
      integer(c_int) :: r
    end function vkQueueSubmit
    function vkWaitForFences(device, n, fence, all, timeout) bind(c, name='vkWaitForFences') result(r)
      import :: c_ptr, c_int, c_int64_t, handle
      type(c_ptr), value :: device
      integer(c_int), value :: n, all
      integer(handle), intent(in) :: fence
      integer(c_int64_t), value :: timeout
      integer(c_int) :: r
    end function vkWaitForFences
    subroutine vkDestroyDevice(device, allocator) bind(c, name='vkDestroyDevice')
      import :: c_ptr
      type(c_ptr), value :: device, allocator
    end subroutine vkDestroyDevice
    subroutine vkDestroyInstance(instance, allocator) bind(c, name='vkDestroyInstance')
      import :: c_ptr
      type(c_ptr), value :: instance, allocator
    end subroutine vkDestroyInstance
  end interface

  type(c_ptr) :: instance = c_null_ptr, device = c_null_ptr, queue = c_null_ptr
  type(c_ptr), target :: commands = c_null_ptr
  integer(handle) :: pool = 0, command_pool = 0, fence = 0
  type(memory_properties_t) :: memory
  character(len=80) :: gpu_name = ' '
  logical :: can_borrow = .false.          ! may the GPU use memory of the program?
  procedure(pointer_properties_i), pointer :: pointer_properties => null()
  character(kind=c_char), target :: main(5) = ['m', 'a', 'i', 'n', c_null_char]

contains

  real(8) function seconds()
    integer(c_int64_t) :: t, f
    call system_clock(t, f)
    seconds = real(t, kind=8) / real(f, kind=8)
  end function seconds

  subroutine check(r, what)
    integer(c_int), intent(in) :: r
    character(len=*), intent(in) :: what
    if (r == 0) return
    print '(3a,i0)', 'vk', what, ': error ', r
    error stop
  end subroutine check

  subroutine start_gpu(wanted)             ! wanted: number of the device; 0: the first one that is a GPU
    integer, intent(in) :: wanted
    character(len=*), parameter :: BORROW_EXT = 'VK_EXT_external_memory_host'
    type(application_t), target :: application
    type(instance_info_t) :: info
    type(c_ptr) :: list(16), physical
    type(properties_t) :: p
    type(queue_family_t) :: q(16)
    type(queue_info_t), target :: qinfo
    type(device_info_t) :: dinfo
    type(extension_t), allocatable :: ext(:)
    type(pool_size_t), target :: size_of_pool
    type(pool_info_t) :: pinfo
    type(command_pool_info_t) :: cinfo
    type(command_info_t) :: binfo
    real(c_float), target :: priority(1)
    character(kind=c_char), target :: ext_name(len(BORROW_EXT) + 1)
    type(c_ptr), target :: names(1)
    type(c_funptr) :: f
    integer(c_int) :: n
    integer :: i, k
    info%application = c_loc(application)
    call check(vkCreateInstance(info, c_null_ptr, instance), 'CreateInstance')
    n = size(list)
    i = vkEnumeratePhysicalDevices(instance, n, list)
    if (n == 0) error stop 'no device for Vulkan'
    k = min(max(wanted, 1), n)
    if (wanted == 0) then
      do i = n, 1, -1
        call vkGetPhysicalDeviceProperties(list(i), p)
        if (p%kind == 1 .or. p%kind == 2) k = i
      end do
    end if
    physical = list(k)
    call vkGetPhysicalDeviceProperties(physical, p)
    do i = 1, len(gpu_name)
      if (p%name(i) == c_null_char) exit
      gpu_name(i:i) = p%name(i)
    end do
    call vkGetPhysicalDeviceMemoryProperties(physical, memory)
    n = size(q)
    call vkGetPhysicalDeviceQueueFamilyProperties(physical, n, q)
    do k = 1, n
      if (iand(q(k)%flags, 2) /= 0) exit
    end do
    if (k > n) error stop 'the device cannot calculate'
    allocate(ext(1000))
    n = size(ext)
    i = vkEnumerateDeviceExtensionProperties(physical, c_null_ptr, n, ext)
    do i = 1, len(BORROW_EXT)
      ext_name(i) = BORROW_EXT(i:i)
    end do
    ext_name(size(ext_name)) = c_null_char
    do i = 1, n
      if (all(ext(i)%name(1:size(ext_name)) == ext_name)) can_borrow = .true.
    end do
    priority = 1.0
    names(1) = c_loc(ext_name)
    qinfo%family = k - 1
    qinfo%priorities = c_loc(priority)
    dinfo%queues = c_loc(qinfo)
    if (can_borrow) then
      dinfo%nextension = 1
      dinfo%extensions = c_loc(names)
    end if
    call check(vkCreateDevice(physical, dinfo, c_null_ptr, device), 'CreateDevice')
    call vkGetDeviceQueue(device, qinfo%family, 0, queue)
    if (can_borrow) then
      f = vkGetDeviceProcAddr(device, 'vkGetMemoryHostPointerPropertiesEXT' // c_null_char)
      can_borrow = c_associated(f)
      if (can_borrow) call c_f_procpointer(f, pointer_properties)
    end if
    pinfo%sizes = c_loc(size_of_pool)
    call check(vkCreateDescriptorPool(device, pinfo, c_null_ptr, pool), 'CreateDescriptorPool')
    cinfo%family = qinfo%family
    call check(vkCreateCommandPool(device, cinfo, c_null_ptr, command_pool), 'CreateCommandPool')
    binfo%pool = command_pool
    call check(vkAllocateCommandBuffers(device, binfo, commands), 'AllocateCommandBuffers')
    call check(vkCreateFence(device, fence_info_t(), c_null_ptr, fence), 'CreateFence')
  end subroutine start_gpu

  subroutine stop_gpu()                    ! Windows frees everything else at the end of the program
    if (c_associated(device)) call vkDestroyDevice(device, c_null_ptr)
    if (c_associated(instance)) call vkDestroyInstance(instance, c_null_ptr)
  end subroutine stop_gpu

  integer function memory_type(allowed)    ! the best one that the CPU can use, too; -1: there is none
    integer(c_int), intent(in) :: allowed
    integer, parameter :: wish(4) = [NEAR + VISIBLE + COHERENT + CACHED, VISIBLE + COHERENT + CACHED, &
                                     NEAR + VISIBLE + COHERENT, VISIBLE + COHERENT]
    integer :: i, k
    do i = 1, size(wish)
      do k = 1, memory%ntype
        memory_type = k - 1
        if (btest(allowed, k - 1) .and. iand(memory%types(k)%flags, wish(i)) == wish(i)) return
      end do
    end do
    memory_type = -1
  end function memory_type

  subroutine new_buffer(b, bytes)          ! in memory that the CPU and the GPU can use
    type(buffer_t), intent(out) :: b
    integer(c_int64_t), intent(in) :: bytes
    type(buffer_info_t) :: info
    type(requirements_t) :: need
    type(allocate_info_t) :: ainfo
    info%size = bytes
    call check(vkCreateBuffer(device, info, c_null_ptr, b%buffer), 'CreateBuffer')
    call vkGetBufferMemoryRequirements(device, b%buffer, need)
    ainfo%size = need%size
    ainfo%type = memory_type(need%types)
    if (ainfo%type < 0) error stop 'no memory for both the CPU and the GPU'
    b%flags = memory%types(ainfo%type + 1)%flags
    call check(vkAllocateMemory(device, ainfo, c_null_ptr, b%memory), 'AllocateMemory')
    call check(vkBindBufferMemory(device, b%buffer, b%memory, 0_c_int64_t), 'BindBufferMemory')
    call check(vkMapMemory(device, b%memory, 0_c_int64_t, -1_c_int64_t, 0, b%address), 'MapMemory')
  end subroutine new_buffer

  ! memory of the program for the GPU; address and bytes are multiples of 65536
  subroutine borrow(b, address, bytes, ok)
    type(buffer_t), intent(out) :: b
    type(c_ptr), intent(in) :: address
    integer(c_int64_t), intent(in) :: bytes
    logical, intent(out) :: ok
    type(external_t), target :: external, answer
    type(import_t), target :: import
    type(buffer_info_t) :: info
    type(allocate_info_t) :: ainfo
    type(requirements_t) :: need
    ok = .false.
    if (.not. can_borrow) return
    answer%stype = 1000178001
    answer%types = 0
    if (pointer_properties(device, HOST_ALLOCATION, address, answer) /= 0) return
    info%size = bytes
    info%next = c_loc(external)
    if (vkCreateBuffer(device, info, c_null_ptr, b%buffer) /= 0) return
    call vkGetBufferMemoryRequirements(device, b%buffer, need)
    import%address = address
    ainfo%next = c_loc(import)
    ainfo%size = bytes
    ainfo%type = memory_type(iand(need%types, answer%types))
    if (ainfo%type < 0 .or. need%size > bytes) return
    if (vkAllocateMemory(device, ainfo, c_null_ptr, b%memory) /= 0) return
    if (vkBindBufferMemory(device, b%buffer, b%memory, 0_c_int64_t) /= 0) return
    b%address = address
    b%flags = memory%types(ainfo%type + 1)%flags
    ok = .true.
  end subroutine borrow

  subroutine free_buffer(b)
    type(buffer_t), intent(inout) :: b
    call vkDestroyBuffer(device, b%buffer, c_null_ptr)
    call vkFreeMemory(device, b%memory, c_null_ptr)
    b = buffer_t()
  end subroutine free_buffer

  subroutine new_kernel(k, code, nbuffer)
    type(kernel_t), intent(out) :: k
    integer(c_int), intent(in), target :: code(:)
    integer, intent(in) :: nbuffer
    integer(c_int), allocatable, target :: copy(:)
    type(module_info_t) :: minfo
    type(binding_t), target :: bindings(8)
    type(set_layout_info_t) :: sinfo
    integer(handle), target :: set_layout(1)
    type(range_t), target :: range
    type(layout_info_t) :: linfo
    type(pipeline_info_t) :: pinfo
    type(set_info_t) :: dinfo
    integer :: i
    copy = code
    minfo%size = 4 * size(copy)
    minfo%code = c_loc(copy)
    pinfo%stage%name = c_loc(main)
    call check(vkCreateShaderModule(device, minfo, c_null_ptr, pinfo%stage%module), 'CreateShaderModule')
    do i = 1, nbuffer
      bindings(i)%binding = i - 1
    end do
    sinfo%count = nbuffer
    sinfo%bindings = c_loc(bindings)
    call check(vkCreateDescriptorSetLayout(device, sinfo, c_null_ptr, set_layout(1)), 'CreateDescriptorSetLayout')
    linfo%sets = c_loc(set_layout)
    linfo%ranges = c_loc(range)
    call check(vkCreatePipelineLayout(device, linfo, c_null_ptr, k%layout), 'CreatePipelineLayout')
    pinfo%layout = k%layout
    call check(vkCreateComputePipelines(device, 0_handle, 1, pinfo, c_null_ptr, k%pipeline), 'CreateComputePipelines')
    dinfo%pool = pool
    dinfo%layouts = c_loc(set_layout)
    call check(vkAllocateDescriptorSets(device, dinfo, k%set), 'AllocateDescriptorSets')
  end subroutine new_kernel

  subroutine attach(k, buffers)            ! the arrays of the kernel
    type(kernel_t), intent(in) :: k
    type(buffer_t), intent(in) :: buffers(:)
    type(piece_t), target :: piece
    type(write_t) :: w
    integer :: i
    do i = 1, size(buffers)
      piece%buffer = buffers(i)%buffer
      w%set = k%set
      w%binding = i - 1
      w%buffers = c_loc(piece)
      call vkUpdateDescriptorSets(device, 1, w, 0, c_null_ptr)
    end do
  end subroutine attach

  subroutine run(k, constants, x, y)       ! x * y groups, and wait for the end
    type(kernel_t), intent(in) :: k
    integer(c_int), intent(in) :: constants(:)
    integer, intent(in) :: x, y
    type(submit_t) :: s
    call check(vkResetFences(device, 1, fence), 'ResetFences')
    call check(vkBeginCommandBuffer(commands, begin_info_t()), 'BeginCommandBuffer')
    call vkCmdBindPipeline(commands, 1, k%pipeline)
    call vkCmdBindDescriptorSets(commands, 1, k%layout, 0, 1, k%set, 0, c_null_ptr)
    call vkCmdPushConstants(commands, k%layout, 32, 0, 4 * size(constants), constants)
    call vkCmdDispatch(commands, x, y, 1)
    call vkCmdPipelineBarrier(commands, 2048, 16384, 0, 1, barrier_t(), 0, c_null_ptr, 0, c_null_ptr)
    call check(vkEndCommandBuffer(commands), 'EndCommandBuffer')
    s%commands = c_loc(commands)
    call check(vkQueueSubmit(queue, 1, s, fence), 'QueueSubmit')
    call check(vkWaitForFences(device, 1, fence, 1, -1_c_int64_t), 'WaitForFences')
  end subroutine run
end module vulkan

module kernels
  implicit none
  ! ---- mandel
  ! #version 450
  ! layout(local_size_x = 8, local_size_y = 8) in;
  ! layout(std430, binding = 0) writeonly buffer A { int count[]; };
  ! layout(push_constant) uniform P { int width, height, most; float x0, y0, h; };
  ! void main() {
  !   int i = int(gl_GlobalInvocationID.x), j = int(gl_GlobalInvocationID.y);
  !   if (i >= width || j >= height) return;
  !   float cx = x0 + float(i) * h, cy = y0 + float(j) * h, x = 0.0, y = 0.0;
  !   int n;
  !   for (n = 0; n < most; n++) {
  !     float t = x * x - y * y + cx;
  !     y = 2.0 * x * y + cy;
  !     x = t;
  !     if (x * x + y * y > 4.0) break;
  !   }
  !   count[i + width * j] = n;
  ! }
  integer, parameter :: mandel_code(542) = [ &
    119734787, 65536, 524299, 139, 0, 131089, 1, 393227, 1, 1280527431, 1685353262, 808793134, 0, 196622, 0, 1, 393231, 5, &
    4, 1852399981, 0, 12, 393232, 4, 17, 8, 8, 1, 262215, 12, 11, 28, 196679, 26, 2, 327752, 26, 0, 35, 0, 327752, 26, 1, &
    35, 4, 327752, 26, 2, 35, 8, 327752, 26, 3, 35, 12, 327752, 26, 4, 35, 16, 327752, 26, 5, 35, 20, 262215, 115, 6, 4, &
    196679, 116, 3, 262216, 116, 0, 25, 327752, 116, 0, 35, 0, 196679, 118, 25, 262215, 118, 33, 0, 262215, 118, 34, 0, &
    262215, 129, 11, 25, 131091, 2, 196641, 3, 2, 262165, 6, 32, 1, 262165, 9, 32, 0, 262167, 10, 9, 3, 262176, 11, 1, 10, &
    262203, 11, 12, 1, 262187, 9, 13, 0, 262176, 14, 1, 9, 262187, 9, 19, 1, 131092, 23, 196630, 25, 32, 524318, 26, 6, 6, &
    6, 25, 25, 25, 262176, 27, 9, 26, 262203, 27, 28, 9, 262187, 6, 29, 0, 262176, 30, 9, 6, 262187, 6, 38, 1, 262187, 6, &
    48, 3, 262176, 49, 9, 25, 262187, 6, 54, 5, 262187, 6, 60, 4, 262187, 25, 70, 0, 262187, 6, 79, 2, 262187, 25, 93, &
    1073741824, 262187, 25, 108, 1082130432, 196637, 115, 6, 196638, 116, 115, 262176, 117, 2, 116, 262203, 117, 118, 2, &
    262176, 126, 2, 6, 262187, 9, 128, 8, 393260, 10, 129, 128, 128, 19, 327734, 2, 4, 0, 3, 131320, 5, 196855, 130, 0, &
    196859, 13, 131, 131320, 131, 327745, 14, 15, 12, 13, 262205, 9, 16, 15, 262268, 6, 17, 16, 327745, 14, 20, 12, 19, &
    262205, 9, 21, 20, 262268, 6, 22, 21, 327745, 30, 31, 28, 29, 262205, 6, 32, 31, 327855, 23, 33, 17, 32, 262312, 23, 34, &
    33, 196855, 36, 0, 262394, 34, 35, 36, 131320, 35, 327745, 30, 39, 28, 38, 262205, 6, 40, 39, 327855, 23, 41, 22, 40, &
    131321, 36, 131320, 36, 458997, 23, 42, 33, 131, 41, 35, 196855, 44, 0, 262394, 42, 43, 44, 131320, 43, 131321, 130, &
    131320, 44, 327745, 49, 50, 28, 48, 262205, 25, 51, 50, 262255, 25, 53, 17, 327745, 49, 55, 28, 54, 262205, 25, 56, 55, &
    327813, 25, 57, 53, 56, 327809, 25, 58, 51, 57, 327745, 49, 61, 28, 60, 262205, 25, 62, 61, 262255, 25, 64, 22, 327813, &
    25, 67, 64, 56, 327809, 25, 68, 62, 67, 131321, 73, 131320, 73, 458997, 25, 138, 70, 44, 99, 76, 458997, 25, 137, 70, &
    44, 92, 76, 458997, 6, 136, 29, 44, 114, 76, 327745, 30, 80, 28, 79, 262205, 6, 81, 80, 327857, 23, 82, 136, 81, 262390, &
    75, 76, 0, 262394, 82, 74, 75, 131320, 74, 327813, 25, 86, 137, 137, 327813, 25, 89, 138, 138, 327811, 25, 90, 86, 89, &
    327809, 25, 92, 90, 58, 327813, 25, 95, 93, 137, 327813, 25, 97, 95, 138, 327809, 25, 99, 97, 68, 327813, 25, 103, 92, &
    92, 327813, 25, 106, 99, 99, 327809, 25, 107, 103, 106, 327866, 23, 109, 107, 108, 196855, 111, 0, 262394, 109, 110, &
    111, 131320, 110, 131321, 75, 131320, 111, 131321, 76, 131320, 76, 327808, 6, 114, 136, 38, 131321, 73, 131320, 75, &
    327812, 6, 123, 32, 22, 327808, 6, 124, 17, 123, 393281, 126, 127, 118, 29, 124, 196670, 127, 136, 131321, 130, 131320, &
    130, 65789, 65592 ]
  ! ---- hand
  ! #version 450
  ! layout(local_size_x = 64) in;
  ! layout(std430, binding = 0) readonly buffer A { vec4 p[]; };
  ! layout(std430, binding = 1) writeonly buffer B { vec4 a[]; };
  ! layout(push_constant) uniform P { int n; float eps; };
  ! void main() {
  !   uint i = gl_GlobalInvocationID.x;
  !   if (i >= uint(n)) return;
  !   vec3 q = p[i].xyz, s = vec3(0.0);
  !   for (int j = 0; j < n; j++) {
  !     vec4 b = p[j];
  !     vec3 d = b.xyz - q;
  !     float r = inversesqrt(dot(d, d) + eps);
  !     s += d * (b.w * r * r * r);
  !   }
  !   a[i] = vec4(s, 0.0);
  ! }
  integer, parameter :: hand_code(512) = [ &
    119734787, 65536, 524299, 118, 0, 131089, 1, 393227, 1, 1280527431, 1685353262, 808793134, 0, 196622, 0, 1, 393231, &
    5, 4, 1852399981, 0, 11, 393232, 4, 17, 64, 1, 1, 196611, 2, 450, 262149, 4, 1852399981, 0, 524293, 11, 1197436007, &
    1633841004, 1986939244, 1952539503, 1231974249, 68, 196613, 19, 80, 262150, 19, 0, 110, 262150, 19, 1, 7565413, &
    196613, 21, 0, 196613, 37, 65, 262150, 37, 0, 112, 196613, 39, 0, 196613, 96, 66, 262150, 96, 0, 97, 196613, 98, 0, &
    262215, 11, 11, 28, 196679, 19, 2, 327752, 19, 0, 35, 0, 327752, 19, 1, 35, 4, 262215, 36, 6, 16, 196679, 37, 3, &
    262216, 37, 0, 24, 327752, 37, 0, 35, 0, 196679, 39, 24, 262215, 39, 33, 0, 262215, 39, 34, 0, 262215, 95, 6, 16, &
    196679, 96, 3, 262216, 96, 0, 25, 327752, 96, 0, 35, 0, 196679, 98, 25, 262215, 98, 33, 1, 262215, 98, 34, 0, &
    262215, 108, 11, 25, 131091, 2, 196641, 3, 2, 262165, 6, 32, 0, 262167, 9, 6, 3, 262176, 10, 1, 9, 262203, 10, 11, &
    1, 262187, 6, 12, 0, 262176, 13, 1, 6, 262165, 17, 32, 1, 196630, 18, 32, 262174, 19, 17, 18, 262176, 20, 9, 19, &
    262203, 20, 21, 9, 262187, 17, 22, 0, 262176, 23, 9, 17, 131092, 27, 262167, 32, 18, 3, 262167, 35, 18, 4, 196637, &
    36, 35, 196638, 37, 36, 262176, 38, 2, 37, 262203, 38, 39, 2, 262176, 41, 2, 35, 262187, 18, 46, 0, 393260, 32, 47, &
    46, 46, 46, 262187, 17, 74, 1, 262176, 75, 9, 18, 196637, 95, 35, 196638, 96, 95, 262176, 97, 2, 96, 262203, 97, &
    98, 2, 262187, 6, 106, 64, 262187, 6, 107, 1, 393260, 9, 108, 106, 107, 107, 327734, 2, 4, 0, 3, 131320, 5, 196855, &
    109, 0, 196859, 12, 110, 131320, 110, 327745, 13, 14, 11, 12, 262205, 6, 15, 14, 327745, 23, 24, 21, 22, 262205, &
    17, 25, 24, 262268, 6, 26, 25, 327854, 27, 28, 15, 26, 196855, 30, 0, 262394, 28, 29, 30, 131320, 29, 131321, 109, &
    131320, 30, 393281, 41, 42, 39, 22, 15, 262205, 35, 43, 42, 524367, 32, 44, 43, 43, 0, 1, 2, 131321, 50, 131320, &
    50, 458997, 32, 117, 47, 30, 92, 51, 458997, 17, 116, 22, 30, 94, 51, 327857, 27, 58, 116, 25, 262390, 52, 51, 0, &
    262394, 58, 51, 52, 131320, 51, 393281, 41, 62, 39, 22, 116, 262205, 35, 63, 62, 524367, 32, 66, 63, 63, 0, 1, 2, &
    327811, 32, 68, 66, 44, 327828, 18, 73, 68, 68, 327745, 75, 76, 21, 74, 262205, 18, 77, 76, 327809, 18, 78, 73, 77, &
    393228, 18, 79, 1, 32, 78, 327761, 18, 83, 63, 3, 327813, 18, 85, 83, 79, 327813, 18, 87, 85, 79, 327813, 18, 89, &
    87, 79, 327822, 32, 90, 68, 89, 327809, 32, 92, 117, 90, 327808, 17, 94, 116, 74, 131321, 50, 131320, 52, 327761, &
    18, 101, 117, 0, 327761, 18, 102, 117, 1, 327761, 18, 103, 117, 2, 458832, 35, 104, 101, 102, 103, 46, 393281, 41, &
    105, 98, 22, 15, 196670, 105, 104, 131321, 109, 131320, 109, 65789, 65592 ]

  ! ---- three
  ! #version 450
  ! layout(local_size_x = 64) in;
  ! layout(std430, binding = 0) readonly buffer A { vec4 p[]; };
  ! layout(std430, binding = 1) writeonly buffer B { float ax[]; };
  ! layout(std430, binding = 2) writeonly buffer C { float ay[]; };
  ! layout(std430, binding = 3) writeonly buffer D { float az[]; };
  ! layout(push_constant) uniform P { int n; float eps; };
  ! void main() {
  !   uint i = gl_GlobalInvocationID.x;
  !   if (i >= uint(n)) return;
  !   vec3 q = p[i].xyz, s = vec3(0.0);
  !   for (int j = 0; j < n; j++) {
  !     vec4 b = p[j];
  !     vec3 d = b.xyz - q;
  !     float r = inversesqrt(dot(d, d) + eps);
  !     s += d * (b.w * r * r * r);
  !   }
  !   ax[i] = s.x;
  !   ay[i] = s.y;
  !   az[i] = s.z;
  ! }
  integer, parameter :: three_code(629) = [ &
    119734787, 65536, 524299, 136, 0, 131089, 1, 393227, 1, 1280527431, 1685353262, 808793134, 0, 196622, 0, 1, 393231, &
    5, 4, 1852399981, 0, 11, 393232, 4, 17, 64, 1, 1, 196611, 2, 450, 262149, 4, 1852399981, 0, 524293, 11, 1197436007, &
    1633841004, 1986939244, 1952539503, 1231974249, 68, 196613, 19, 80, 262150, 19, 0, 110, 262150, 19, 1, 7565413, &
    196613, 21, 0, 196613, 37, 65, 262150, 37, 0, 112, 196613, 39, 0, 196613, 96, 66, 262150, 96, 0, 30817, 196613, 98, &
    0, 196613, 105, 67, 262150, 105, 0, 31073, 196613, 107, 0, 196613, 114, 68, 262150, 114, 0, 31329, 196613, 116, 0, &
    262215, 11, 11, 28, 196679, 19, 2, 327752, 19, 0, 35, 0, 327752, 19, 1, 35, 4, 262215, 36, 6, 16, 196679, 37, 3, &
    262216, 37, 0, 24, 327752, 37, 0, 35, 0, 196679, 39, 24, 262215, 39, 33, 0, 262215, 39, 34, 0, 262215, 95, 6, 4, &
    196679, 96, 3, 262216, 96, 0, 25, 327752, 96, 0, 35, 0, 196679, 98, 25, 262215, 98, 33, 1, 262215, 98, 34, 0, &
    262215, 104, 6, 4, 196679, 105, 3, 262216, 105, 0, 25, 327752, 105, 0, 35, 0, 196679, 107, 25, 262215, 107, 33, 2, &
    262215, 107, 34, 0, 262215, 113, 6, 4, 196679, 114, 3, 262216, 114, 0, 25, 327752, 114, 0, 35, 0, 196679, 116, 25, &
    262215, 116, 33, 3, 262215, 116, 34, 0, 262215, 123, 11, 25, 131091, 2, 196641, 3, 2, 262165, 6, 32, 0, 262167, 9, &
    6, 3, 262176, 10, 1, 9, 262203, 10, 11, 1, 262187, 6, 12, 0, 262176, 13, 1, 6, 262165, 17, 32, 1, 196630, 18, 32, &
    262174, 19, 17, 18, 262176, 20, 9, 19, 262203, 20, 21, 9, 262187, 17, 22, 0, 262176, 23, 9, 17, 131092, 27, 262167, &
    32, 18, 3, 262167, 35, 18, 4, 196637, 36, 35, 196638, 37, 36, 262176, 38, 2, 37, 262203, 38, 39, 2, 262176, 41, 2, &
    35, 262187, 18, 46, 0, 393260, 32, 47, 46, 46, 46, 262187, 17, 74, 1, 262176, 75, 9, 18, 196637, 95, 18, 196638, &
    96, 95, 262176, 97, 2, 96, 262203, 97, 98, 2, 262176, 102, 2, 18, 196637, 104, 18, 196638, 105, 104, 262176, 106, &
    2, 105, 262203, 106, 107, 2, 262187, 6, 109, 1, 196637, 113, 18, 196638, 114, 113, 262176, 115, 2, 114, 262203, &
    115, 116, 2, 262187, 6, 122, 64, 393260, 9, 123, 122, 109, 109, 327734, 2, 4, 0, 3, 131320, 5, 196855, 124, 0, &
    196859, 12, 125, 131320, 125, 327745, 13, 14, 11, 12, 262205, 6, 15, 14, 327745, 23, 24, 21, 22, 262205, 17, 25, &
    24, 262268, 6, 26, 25, 327854, 27, 28, 15, 26, 196855, 30, 0, 262394, 28, 29, 30, 131320, 29, 131321, 124, 131320, &
    30, 393281, 41, 42, 39, 22, 15, 262205, 35, 43, 42, 524367, 32, 44, 43, 43, 0, 1, 2, 131321, 50, 131320, 50, &
    458997, 32, 135, 47, 30, 92, 51, 458997, 17, 134, 22, 30, 94, 51, 327857, 27, 58, 134, 25, 262390, 52, 51, 0, &
    262394, 58, 51, 52, 131320, 51, 393281, 41, 62, 39, 22, 134, 262205, 35, 63, 62, 524367, 32, 66, 63, 63, 0, 1, 2, &
    327811, 32, 68, 66, 44, 327828, 18, 73, 68, 68, 327745, 75, 76, 21, 74, 262205, 18, 77, 76, 327809, 18, 78, 73, 77, &
    393228, 18, 79, 1, 32, 78, 327761, 18, 83, 63, 3, 327813, 18, 85, 83, 79, 327813, 18, 87, 85, 79, 327813, 18, 89, &
    87, 79, 327822, 32, 90, 68, 89, 327809, 32, 92, 135, 90, 327808, 17, 94, 134, 74, 131321, 50, 131320, 52, 327761, &
    18, 101, 135, 0, 393281, 102, 103, 98, 22, 15, 196670, 103, 101, 327761, 18, 111, 135, 1, 393281, 102, 112, 107, &
    22, 15, 196670, 112, 111, 327761, 18, 120, 135, 2, 393281, 102, 121, 116, 22, 15, 196670, 121, 120, 131321, 124, &
    131320, 124, 65789, 65592 ]

  ! ---- place
  ! #version 450
  ! layout(local_size_x = 64) in;
  ! layout(std430, binding = 0) readonly buffer A { vec4 p[]; };
  ! layout(std430, binding = 1) writeonly buffer B { float ax[]; };
  ! layout(std430, binding = 2) writeonly buffer C { float ay[]; };
  ! layout(std430, binding = 3) writeonly buffer D { float az[]; };
  ! layout(std430, binding = 4) readonly buffer E { int place, n; float eps; };
  ! void main() {
  !   uint i = gl_GlobalInvocationID.x;
  !   if (i >= uint(n)) return;
  !   int first = place;
  !   float e = eps;
  !   int last = n + 1;
  !   vec3 q = p[first + int(i) + 1].xyz, s = vec3(0.0);
  !   for (int j = 1; j != last; j++) {
  !     vec4 b = p[first + j];
  !     vec3 d = b.xyz - q;
  !     float r = inversesqrt(dot(d, d) + e);
  !     s += d * (b.w * r * r * r);
  !   }
  !   ax[i] = s.x;
  !   ay[i] = s.y;
  !   az[i] = s.z;
  ! }
  integer, parameter :: place_code(696) = [ &
    119734787, 65536, 524299, 150, 0, 131089, 1, 393227, 1, 1280527431, 1685353262, 808793134, 0, 196622, 0, 1, 393231, &
    5, 4, 1852399981, 0, 11, 393232, 4, 17, 64, 1, 1, 196611, 2, 450, 262149, 4, 1852399981, 0, 524293, 11, 1197436007, &
    1633841004, 1986939244, 1952539503, 1231974249, 68, 196613, 19, 69, 327686, 19, 0, 1667329136, 101, 262150, 19, 1, &
    110, 262150, 19, 2, 7565413, 196613, 21, 0, 196613, 52, 65, 262150, 52, 0, 112, 196613, 54, 0, 196613, 111, 66, &
    262150, 111, 0, 30817, 196613, 113, 0, 196613, 119, 67, 262150, 119, 0, 31073, 196613, 121, 0, 196613, 128, 68, &
    262150, 128, 0, 31329, 196613, 130, 0, 262215, 11, 11, 28, 196679, 19, 3, 262216, 19, 0, 24, 327752, 19, 0, 35, 0, &
    262216, 19, 1, 24, 327752, 19, 1, 35, 4, 262216, 19, 2, 24, 327752, 19, 2, 35, 8, 196679, 21, 24, 262215, 21, 33, &
    4, 262215, 21, 34, 0, 262215, 51, 6, 16, 196679, 52, 3, 262216, 52, 0, 24, 327752, 52, 0, 35, 0, 196679, 54, 24, &
    262215, 54, 33, 0, 262215, 54, 34, 0, 262215, 110, 6, 4, 196679, 111, 3, 262216, 111, 0, 25, 327752, 111, 0, 35, 0, &
    196679, 113, 25, 262215, 113, 33, 1, 262215, 113, 34, 0, 262215, 118, 6, 4, 196679, 119, 3, 262216, 119, 0, 25, &
    327752, 119, 0, 35, 0, 196679, 121, 25, 262215, 121, 33, 2, 262215, 121, 34, 0, 262215, 127, 6, 4, 196679, 128, 3, &
    262216, 128, 0, 25, 327752, 128, 0, 35, 0, 196679, 130, 25, 262215, 130, 33, 3, 262215, 130, 34, 0, 262215, 137, &
    11, 25, 131091, 2, 196641, 3, 2, 262165, 6, 32, 0, 262167, 9, 6, 3, 262176, 10, 1, 9, 262203, 10, 11, 1, 262187, 6, &
    12, 0, 262176, 13, 1, 6, 262165, 17, 32, 1, 196630, 18, 32, 327710, 19, 17, 17, 18, 262176, 20, 2, 19, 262203, 20, &
    21, 2, 262187, 17, 22, 1, 262176, 23, 2, 17, 131092, 27, 262187, 17, 34, 0, 262187, 17, 39, 2, 262176, 40, 2, 18, &
    262167, 47, 18, 3, 262167, 50, 18, 4, 196637, 51, 50, 196638, 52, 51, 262176, 53, 2, 52, 262203, 53, 54, 2, 262176, &
    60, 2, 50, 262187, 18, 65, 0, 393260, 47, 66, 65, 65, 65, 196637, 110, 18, 196638, 111, 110, 262176, 112, 2, 111, &
    262203, 112, 113, 2, 196637, 118, 18, 196638, 119, 118, 262176, 120, 2, 119, 262203, 120, 121, 2, 262187, 6, 123, &
    1, 196637, 127, 18, 196638, 128, 127, 262176, 129, 2, 128, 262203, 129, 130, 2, 262187, 6, 136, 64, 393260, 9, 137, &
    136, 123, 123, 327734, 2, 4, 0, 3, 131320, 5, 196855, 138, 0, 196859, 12, 139, 131320, 139, 327745, 13, 14, 11, 12, &
    262205, 6, 15, 14, 327745, 23, 24, 21, 22, 262205, 17, 25, 24, 262268, 6, 26, 25, 327854, 27, 28, 15, 26, 196855, &
    30, 0, 262394, 28, 29, 30, 131320, 29, 131321, 138, 131320, 30, 327745, 23, 35, 21, 34, 262205, 17, 36, 35, 327745, &
    40, 41, 21, 39, 262205, 18, 42, 41, 327808, 17, 46, 25, 22, 262268, 17, 57, 15, 327808, 17, 58, 36, 57, 327808, 17, &
    59, 58, 22, 393281, 60, 61, 54, 34, 59, 262205, 50, 62, 61, 524367, 47, 63, 62, 62, 0, 1, 2, 131321, 68, 131320, &
    68, 458997, 47, 149, 66, 30, 107, 69, 458997, 17, 148, 22, 30, 109, 69, 327851, 27, 75, 148, 46, 262390, 70, 69, 0, &
    262394, 75, 69, 70, 131320, 69, 327808, 17, 80, 36, 148, 393281, 60, 81, 54, 34, 80, 262205, 50, 82, 81, 524367, &
    47, 85, 82, 82, 0, 1, 2, 327811, 47, 87, 85, 63, 327828, 18, 91, 87, 87, 327809, 18, 93, 91, 42, 393228, 18, 94, 1, &
    32, 93, 327761, 18, 98, 82, 3, 327813, 18, 100, 98, 94, 327813, 18, 102, 100, 94, 327813, 18, 104, 102, 94, 327822, &
    47, 105, 87, 104, 327809, 47, 107, 149, 105, 327808, 17, 109, 148, 22, 131321, 68, 131320, 70, 327761, 18, 116, &
    149, 0, 393281, 40, 117, 113, 34, 15, 196670, 117, 116, 327761, 18, 125, 149, 1, 393281, 40, 126, 121, 34, 15, &
    196670, 126, 125, 327761, 18, 134, 149, 2, 393281, 40, 135, 130, 34, 15, 196670, 135, 134, 131321, 138, 131320, &
    138, 65789, 65592 ]

  ! ---- words
  ! #version 450
  ! layout(local_size_x = 64) in;
  ! layout(std430, binding = 0) readonly buffer A { ivec4 p[]; };
  ! layout(std430, binding = 1) writeonly buffer B { int ax[]; };
  ! layout(std430, binding = 2) writeonly buffer C { int ay[]; };
  ! layout(std430, binding = 3) writeonly buffer D { int az[]; };
  ! layout(std430, binding = 4) readonly buffer E { int place, n; float eps; };
  ! void main() {
  !   uint i = gl_GlobalInvocationID.x;
  !   if (i >= uint(n)) return;
  !   int first = place;
  !   float e = eps;
  !   int last = n + 1;
  !   vec3 q = intBitsToFloat(p[first + int(i) + 1].xyz), s = vec3(0.0);
  !   for (int j = 1; j != last; j++) {
  !     vec4 b = intBitsToFloat(p[first + j]);
  !     vec3 d = b.xyz - q;
  !     float r = inversesqrt(dot(d, d) + e);
  !     s += d * (b.w * r * r * r);
  !   }
  !   ax[i] = floatBitsToInt(s.x);
  !   ay[i] = floatBitsToInt(s.y);
  !   az[i] = floatBitsToInt(s.z);
  ! }
  integer, parameter :: words_code(724) = [ &
    119734787, 65536, 524299, 157, 0, 131089, 1, 393227, 1, 1280527431, 1685353262, 808793134, 0, 196622, 0, 1, 393231, &
    5, 4, 1852399981, 0, 11, 393232, 4, 17, 64, 1, 1, 196611, 2, 450, 262149, 4, 1852399981, 0, 524293, 11, 1197436007, &
    1633841004, 1986939244, 1952539503, 1231974249, 68, 196613, 19, 69, 327686, 19, 0, 1667329136, 101, 262150, 19, 1, &
    110, 262150, 19, 2, 7565413, 196613, 21, 0, 196613, 52, 65, 262150, 52, 0, 112, 196613, 54, 0, 196613, 115, 66, &
    262150, 115, 0, 30817, 196613, 117, 0, 196613, 124, 67, 262150, 124, 0, 31073, 196613, 126, 0, 196613, 134, 68, &
    262150, 134, 0, 31329, 196613, 136, 0, 262215, 11, 11, 28, 196679, 19, 3, 262216, 19, 0, 24, 327752, 19, 0, 35, 0, &
    262216, 19, 1, 24, 327752, 19, 1, 35, 4, 262216, 19, 2, 24, 327752, 19, 2, 35, 8, 196679, 21, 24, 262215, 21, 33, &
    4, 262215, 21, 34, 0, 262215, 51, 6, 16, 196679, 52, 3, 262216, 52, 0, 24, 327752, 52, 0, 35, 0, 196679, 54, 24, &
    262215, 54, 33, 0, 262215, 54, 34, 0, 262215, 114, 6, 4, 196679, 115, 3, 262216, 115, 0, 25, 327752, 115, 0, 35, 0, &
    196679, 117, 25, 262215, 117, 33, 1, 262215, 117, 34, 0, 262215, 123, 6, 4, 196679, 124, 3, 262216, 124, 0, 25, &
    327752, 124, 0, 35, 0, 196679, 126, 25, 262215, 126, 33, 2, 262215, 126, 34, 0, 262215, 133, 6, 4, 196679, 134, 3, &
    262216, 134, 0, 25, 327752, 134, 0, 35, 0, 196679, 136, 25, 262215, 136, 33, 3, 262215, 136, 34, 0, 262215, 144, &
    11, 25, 131091, 2, 196641, 3, 2, 262165, 6, 32, 0, 262167, 9, 6, 3, 262176, 10, 1, 9, 262203, 10, 11, 1, 262187, 6, &
    12, 0, 262176, 13, 1, 6, 262165, 17, 32, 1, 196630, 18, 32, 327710, 19, 17, 17, 18, 262176, 20, 2, 19, 262203, 20, &
    21, 2, 262187, 17, 22, 1, 262176, 23, 2, 17, 131092, 27, 262187, 17, 34, 0, 262187, 17, 39, 2, 262176, 40, 2, 18, &
    262167, 47, 18, 3, 262167, 50, 17, 4, 196637, 51, 50, 196638, 52, 51, 262176, 53, 2, 52, 262203, 53, 54, 2, 262167, &
    60, 17, 3, 262176, 61, 2, 50, 262187, 18, 67, 0, 393260, 47, 68, 67, 67, 67, 262167, 78, 18, 4, 196637, 114, 17, &
    196638, 115, 114, 262176, 116, 2, 115, 262203, 116, 117, 2, 196637, 123, 17, 196638, 124, 123, 262176, 125, 2, 124, &
    262203, 125, 126, 2, 262187, 6, 128, 1, 196637, 133, 17, 196638, 134, 133, 262176, 135, 2, 134, 262203, 135, 136, &
    2, 262187, 6, 143, 64, 393260, 9, 144, 143, 128, 128, 327734, 2, 4, 0, 3, 131320, 5, 196855, 145, 0, 196859, 12, &
    146, 131320, 146, 327745, 13, 14, 11, 12, 262205, 6, 15, 14, 327745, 23, 24, 21, 22, 262205, 17, 25, 24, 262268, 6, &
    26, 25, 327854, 27, 28, 15, 26, 196855, 30, 0, 262394, 28, 29, 30, 131320, 29, 131321, 145, 131320, 30, 327745, 23, &
    35, 21, 34, 262205, 17, 36, 35, 327745, 40, 41, 21, 39, 262205, 18, 42, 41, 327808, 17, 46, 25, 22, 262268, 17, 57, &
    15, 327808, 17, 58, 36, 57, 327808, 17, 59, 58, 22, 393281, 61, 62, 54, 34, 59, 262205, 50, 63, 62, 524367, 60, 64, &
    63, 63, 0, 1, 2, 262268, 47, 65, 64, 131321, 70, 131320, 70, 458997, 47, 156, 68, 30, 111, 71, 458997, 17, 155, 22, &
    30, 113, 71, 327851, 27, 77, 155, 46, 262390, 72, 71, 0, 262394, 77, 71, 72, 131320, 71, 327808, 17, 83, 36, 155, &
    393281, 61, 84, 54, 34, 83, 262205, 50, 85, 84, 262268, 78, 86, 85, 524367, 47, 89, 86, 86, 0, 1, 2, 327811, 47, &
    91, 89, 65, 327828, 18, 95, 91, 91, 327809, 18, 97, 95, 42, 393228, 18, 98, 1, 32, 97, 327761, 18, 102, 86, 3, &
    327813, 18, 104, 102, 98, 327813, 18, 106, 104, 98, 327813, 18, 108, 106, 98, 327822, 47, 109, 91, 108, 327809, 47, &
    111, 156, 109, 327808, 17, 113, 155, 22, 131321, 70, 131320, 72, 327761, 18, 120, 156, 0, 262268, 17, 121, 120, &
    393281, 23, 122, 117, 34, 15, 196670, 122, 121, 327761, 18, 130, 156, 1, 262268, 17, 131, 130, 393281, 23, 132, &
    126, 34, 15, 196670, 132, 131, 327761, 18, 140, 156, 2, 262268, 17, 141, 140, 393281, 23, 142, 136, 34, 15, 196670, &
    142, 141, 131321, 145, 131320, 145, 65789, 65592 ]

end module kernels

module loops
  implicit none
  type :: body_t
    real :: x = 0, y = 0, z = 0, mass = 0
  end type body_t
contains
  subroutine mandelbrot(steps, most, x0, y0, h)
    integer, intent(out) :: steps(:, :)
    integer, intent(in) :: most
    real, intent(in) :: x0, y0, h
    integer :: i, j
    do concurrent (j = 1:size(steps, dim=2), i = 1:size(steps, dim=1))
      block
        real :: x, y, cx, cy, t
        integer :: n
        cx = x0 + (i - 1) * h
        cy = y0 + (j - 1) * h
        x = 0
        y = 0
        do n = 0, most - 1
          t = x * x - y * y + cx
          y = 2 * x * y + cy
          x = t
          if (x * x + y * y > 4) exit
        end do
        steps(i, j) = n
      end block
    end do
  end subroutine mandelbrot

  subroutine gravity_2(b, ax, ay, az, eps)                 ! b(i) is read once
    type(body_t), intent(in) :: b(:)
    real, intent(out) :: ax(:), ay(:), az(:)
    real, intent(in) :: eps
    integer :: i
    do concurrent (i = 1:size(b))
      block
        real :: sx, sy, sz, dx, dy, dz, r, w, x, y, z
        integer :: j
        sx = 0
        sy = 0
        sz = 0
        x = b(i)%x
        y = b(i)%y
        z = b(i)%z
        do j = 1, size(b)
          dx = b(j)%x - x
          dy = b(j)%y - y
          dz = b(j)%z - z
          r = 1 / sqrt(dx * dx + dy * dy + dz * dz + eps)
          w = b(j)%mass * r * r * r
          sx = sx + dx * w
          sy = sy + dy * w
          sz = sz + dz * w
        end do
        ax(i) = sx
        ay(i) = sy
        az(i) = sz
      end block
    end do
  end subroutine gravity_2
end module loops

program gpu_compare
  use, intrinsic :: iso_c_binding
  use vulkan
  use kernels
  use loops
  implicit none
  integer, parameter :: ROUNDS = 25, PAGE = 65536, N = 32768, WIDTH = 1024, KINDS = 8
  character(len=52), parameter :: NAMES(KINDS) = [character(len=52) :: &
    'Mandelbrot, by hand', 'Mandelbrot, do concurrent', 'gravity, by hand', &
    '  the arrays in memory of the program', '  and three arrays for the results', &
    '  and the place of the array known at run time', '  and everything declared as integer', 'gravity, do concurrent']
  type(kernel_t) :: m, g(5)
  type(buffer_t) :: own(4), lent(5)
  type(body_t), pointer :: b(:)
  real, pointer :: a4(:, :), ax(:), ay(:), az(:), memory(:)
  real, allocatable, target :: block(:)
  real, allocatable :: r(:, :), bx(:), by(:), bz(:)
  integer, allocatable :: steps(:, :)
  integer, pointer :: par(:)
  real(8) :: t, best(KINDS), total(KINDS), start
  integer :: i, k, turn
  logical :: ok(5)
  call start_gpu(0)
  print '(2a)', 'GPU: ', trim(gpu_name)
  allocate(steps(WIDTH, WIDTH), r(4, N), block(23 * PAGE / 4), bx(N), by(N), bz(N))
  call random_number(r)
  i = int(modulo(-transfer(c_loc(block), 0_c_int64_t), int(PAGE, kind=c_int64_t))) / 4
  memory => block(i+1:)                    ! begins at a multiple of 65536
  call new_kernel(m, mandel_code, 1)
  call new_buffer(own(1), 4_c_int64_t * WIDTH * WIDTH)
  call attach(m, own(1:1))
  call new_kernel(g(1), hand_code, 2)
  call new_kernel(g(2), hand_code, 2)
  call new_kernel(g(3), three_code, 4)
  call new_kernel(g(4), place_code, 5)
  call new_kernel(g(5), words_code, 5)
  do i = 2, 3
    call new_buffer(own(i), 16_c_int64_t * N)
  end do
  call new_buffer(own(4), 4096_c_int64_t)
  call c_f_pointer(own(2)%address, a4, [4, N])
  a4 = r
  call c_f_pointer(c_loc(memory), b, [N])  ! pages 0 to 7: b, 8 to 15: a, 16, 18, 20: the separate results
  do i = 1, N
    b(i) = body_t(r(1, i), r(2, i), r(3, i), r(4, i))
  end do
  call borrow(lent(1), c_loc(memory), 16_c_int64_t * N, ok(1))
  do i = 2, 4
    call borrow(lent(i), c_loc(memory((12 + 2 * i) * PAGE / 4 + 1)), 4_c_int64_t * N, ok(i))
  end do
  call borrow(lent(5), c_loc(memory(8 * PAGE / 4 + 1)), 16_c_int64_t * N, ok(5))
  if (.not. all(ok)) error stop 'the GPU cannot use memory of the program'
  call c_f_pointer(own(4)%address, par, [3])
  par = [-1, N, bits(1e-4)]
  call attach(g(1), own(2:3))
  call attach(g(2), [lent(1), lent(5)])
  call attach(g(3), lent(1:4))
  call attach(g(4), [lent(1:4), own(4)])
  call attach(g(5), [lent(1:4), own(4)])
  start = seconds()
  do while (seconds() - start < 1.5)       ! a GPU at rest needs time to become fast
    call one(3)
  end do
  best = huge(best)
  total = 0
  do turn = 1, ROUNDS
    do k = 1, KINDS
      t = seconds()
      call one(k)
      t = seconds() - t
      if (turn > 1) best(k) = min(best(k), t)
      if (turn > 1) total(k) = total(k) + t
    end do
  end do
  print '(a)', 'milliseconds:                                              best     mean'
  do k = 1, KINDS
    print '(a52,2f9.2)', NAMES(k), 1000 * best(k), 1000 * total(k) / (ROUNDS - 1)
  end do
  call c_f_pointer(own(3)%address, a4, [4, N])
  call c_f_pointer(c_loc(memory(16 * PAGE / 4 + 1)), ax, [N])
  call c_f_pointer(c_loc(memory(18 * PAGE / 4 + 1)), ay, [N])
  call c_f_pointer(c_loc(memory(20 * PAGE / 4 + 1)), az, [N])
  print '(a,2es9.1)', 'largest differences:', &
    max(maxval(abs(a4(1, :) - bx)), maxval(abs(a4(2, :) - by)), maxval(abs(a4(3, :) - bz))) / maxval(abs(a4(1:3, :))), &
    max(maxval(abs(ax - bx)), maxval(abs(ay - by)), maxval(abs(az - bz))) / maxval(abs(a4(1:3, :)))
  call stop_gpu()
contains
  subroutine one(k)
    integer, intent(in) :: k
    select case (k)
    case (1)
      call run(m, [WIDTH, WIDTH, 1000, bits(-2.25), bits(-1.5), bits(3.0 / WIDTH)], WIDTH / 8, WIDTH / 8)
    case (2)
      call mandelbrot(steps, 1000, -2.25, -1.5, 3.0 / WIDTH)
    case (3:7)
      call run(g(k-2), [N, bits(1e-4)], N / 64, 1)
    case (8)
      call gravity_2(b, bx, by, bz, 1e-4)
    end select
  end subroutine one

  pure integer(c_int) function bits(x)
    real, intent(in) :: x
    bits = transfer(x, 0_c_int)
  end function bits
end program gpu_compare
