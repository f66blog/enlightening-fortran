! gpu_bench.f90 - how fast is the GPU for real(4) compared with one core of the CPU? By way of Vulkan
!   enfor -fast -avx2 gpu_bench.f90 vulkan-1.dll
! The programs for the GPU (SPIR-V) are at the end of the module kernels, with their source in GLSL as a comment.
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
  ! ---- nbody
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
  integer, parameter :: nbody_code(463) = [ &
    119734787, 65536, 524299, 118, 0, 131089, 1, 393227, 1, 1280527431, 1685353262, 808793134, 0, 196622, 0, 1, 393231, 5, &
    4, 1852399981, 0, 11, 393232, 4, 17, 64, 1, 1, 262215, 11, 11, 28, 196679, 19, 2, 327752, 19, 0, 35, 0, 327752, 19, 1, &
    35, 4, 262215, 36, 6, 16, 196679, 37, 3, 262216, 37, 0, 24, 327752, 37, 0, 35, 0, 196679, 39, 24, 262215, 39, 33, 0, &
    262215, 39, 34, 0, 262215, 95, 6, 16, 196679, 96, 3, 262216, 96, 0, 25, 327752, 96, 0, 35, 0, 196679, 98, 25, 262215, &
    98, 33, 1, 262215, 98, 34, 0, 262215, 108, 11, 25, 131091, 2, 196641, 3, 2, 262165, 6, 32, 0, 262167, 9, 6, 3, 262176, &
    10, 1, 9, 262203, 10, 11, 1, 262187, 6, 12, 0, 262176, 13, 1, 6, 262165, 17, 32, 1, 196630, 18, 32, 262174, 19, 17, 18, &
    262176, 20, 9, 19, 262203, 20, 21, 9, 262187, 17, 22, 0, 262176, 23, 9, 17, 131092, 27, 262167, 32, 18, 3, 262167, 35, &
    18, 4, 196637, 36, 35, 196638, 37, 36, 262176, 38, 2, 37, 262203, 38, 39, 2, 262176, 41, 2, 35, 262187, 18, 46, 0, &
    393260, 32, 47, 46, 46, 46, 262187, 17, 74, 1, 262176, 75, 9, 18, 196637, 95, 35, 196638, 96, 95, 262176, 97, 2, 96, &
    262203, 97, 98, 2, 262187, 6, 106, 64, 262187, 6, 107, 1, 393260, 9, 108, 106, 107, 107, 327734, 2, 4, 0, 3, 131320, 5, &
    196855, 109, 0, 196859, 12, 110, 131320, 110, 327745, 13, 14, 11, 12, 262205, 6, 15, 14, 327745, 23, 24, 21, 22, 262205, &
    17, 25, 24, 262268, 6, 26, 25, 327854, 27, 28, 15, 26, 196855, 30, 0, 262394, 28, 29, 30, 131320, 29, 131321, 109, &
    131320, 30, 393281, 41, 42, 39, 22, 15, 262205, 35, 43, 42, 524367, 32, 44, 43, 43, 0, 1, 2, 131321, 50, 131320, 50, &
    458997, 32, 117, 47, 30, 92, 51, 458997, 17, 116, 22, 30, 94, 51, 327857, 27, 58, 116, 25, 262390, 52, 51, 0, 262394, &
    58, 51, 52, 131320, 51, 393281, 41, 62, 39, 22, 116, 262205, 35, 63, 62, 524367, 32, 66, 63, 63, 0, 1, 2, 327811, 32, &
    68, 66, 44, 327828, 18, 73, 68, 68, 327745, 75, 76, 21, 74, 262205, 18, 77, 76, 327809, 18, 78, 73, 77, 393228, 18, 79, &
    1, 32, 78, 327761, 18, 83, 63, 3, 327813, 18, 85, 83, 79, 327813, 18, 87, 85, 79, 327813, 18, 89, 87, 79, 327822, 32, &
    90, 68, 89, 327809, 32, 92, 117, 90, 327808, 17, 94, 116, 74, 131321, 50, 131320, 52, 327761, 18, 101, 117, 0, 327761, &
    18, 102, 117, 1, 327761, 18, 103, 117, 2, 458832, 35, 104, 101, 102, 103, 46, 393281, 41, 105, 98, 22, 15, 196670, 105, &
    104, 131321, 109, 131320, 109, 65789, 65592 ]
  ! ---- saxpy
  ! #version 450
  ! layout(local_size_x = 256) in;
  ! layout(std430, binding = 0) readonly buffer X { float x[]; };
  ! layout(std430, binding = 1) buffer Y { float y[]; };
  ! layout(push_constant) uniform P { int n; float a; };
  ! void main() {
  !   uint i = gl_GlobalInvocationID.x;
  !   if (i < uint(n)) y[i] = y[i] + a * x[i];
  ! }
  integer, parameter :: saxpy_code(299) = [ &
    119734787, 65536, 524299, 57, 0, 131089, 1, 393227, 1, 1280527431, 1685353262, 808793134, 0, 196622, 0, 1, 393231, 5, 4, &
    1852399981, 0, 11, 393232, 4, 17, 256, 1, 1, 262215, 11, 11, 28, 196679, 19, 2, 327752, 19, 0, 35, 0, 327752, 19, 1, 35, &
    4, 262215, 31, 6, 4, 196679, 32, 3, 327752, 32, 0, 35, 0, 262215, 34, 33, 1, 262215, 34, 34, 0, 262215, 44, 6, 4, &
    196679, 45, 3, 262216, 45, 0, 24, 327752, 45, 0, 35, 0, 196679, 47, 24, 262215, 47, 33, 0, 262215, 47, 34, 0, 262215, &
    56, 11, 25, 131091, 2, 196641, 3, 2, 262165, 6, 32, 0, 262167, 9, 6, 3, 262176, 10, 1, 9, 262203, 10, 11, 1, 262187, 6, &
    12, 0, 262176, 13, 1, 6, 262165, 17, 32, 1, 196630, 18, 32, 262174, 19, 17, 18, 262176, 20, 9, 19, 262203, 20, 21, 9, &
    262187, 17, 22, 0, 262176, 23, 9, 17, 131092, 27, 196637, 31, 18, 196638, 32, 31, 262176, 33, 2, 32, 262203, 33, 34, 2, &
    262176, 37, 2, 18, 262187, 17, 40, 1, 262176, 41, 9, 18, 196637, 44, 18, 196638, 45, 44, 262176, 46, 2, 45, 262203, 46, &
    47, 2, 262187, 6, 54, 256, 262187, 6, 55, 1, 393260, 9, 56, 54, 55, 55, 327734, 2, 4, 0, 3, 131320, 5, 327745, 13, 14, &
    11, 12, 262205, 6, 15, 14, 327745, 23, 24, 21, 22, 262205, 17, 25, 24, 262268, 6, 26, 25, 327856, 27, 28, 15, 26, &
    196855, 30, 0, 262394, 28, 29, 30, 131320, 29, 393281, 37, 38, 34, 22, 15, 262205, 18, 39, 38, 327745, 41, 42, 21, 40, &
    262205, 18, 43, 42, 393281, 37, 49, 47, 22, 15, 262205, 18, 50, 49, 327813, 18, 51, 43, 50, 327809, 18, 52, 39, 51, &
    196670, 38, 52, 131321, 30, 131320, 30, 65789, 65592 ]
end module kernels

module on_cpu                              ! the same calculations for the CPU
  implicit none
contains
  subroutine mandel(count, most, x0, y0, h)
    integer, intent(out) :: count(:, :)
    integer, intent(in) :: most
    real, intent(in) :: x0, y0, h
    integer :: i, j
    do concurrent (j = 1:size(count, dim=2), i = 1:size(count, dim=1))
      count(i, j) = escape(x0 + (i - 1) * h, y0 + (j - 1) * h, most)
    end do
  end subroutine mandel

  pure integer function escape(cx, cy, most)
    real, intent(in) :: cx, cy
    integer, intent(in) :: most
    real :: x, y, t
    x = 0
    y = 0
    do escape = 0, most - 1
      t = x * x - y * y + cx
      y = 2 * x * y + cy
      x = t
      if (x * x + y * y > 4) return
    end do
  end function escape

  subroutine nbody(x, y, z, m, a, first, last, eps)        ! the accelerations of some of them
    real, intent(in) :: x(:), y(:), z(:), m(:), eps
    real, intent(out) :: a(:, :)
    integer, intent(in) :: first, last
    real :: dx, dy, dz, r, f, sx, sy, sz
    integer :: i, j
    do i = first, last
      sx = 0
      sy = 0
      sz = 0
      do j = 1, size(x)
        dx = x(j) - x(i)
        dy = y(j) - y(i)
        dz = z(j) - z(i)
        r = 1 / sqrt(dx * dx + dy * dy + dz * dz + eps)
        f = m(j) * r * r * r
        sx = sx + dx * f
        sy = sy + dy * f
        sz = sz + dz * f
      end do
      a(1:3, i) = [sx, sy, sz]
    end do
  end subroutine nbody

  subroutine copy(to, from)
    real, intent(out) :: to(:)
    real, intent(in) :: from(:)
    integer :: i
    do concurrent (i = 1:size(to))
      to(i) = from(i)
    end do
  end subroutine copy

  subroutine saxpy(y, a, x)
    real, intent(inout) :: y(:)
    real, intent(in) :: a, x(:)
    integer :: i
    do concurrent (i = 1:size(y))
      y(i) = y(i) + a * x(i)
    end do
  end subroutine saxpy
end module on_cpu

program gpu_bench
  use, intrinsic :: iso_c_binding
  use vulkan
  use kernels
  use on_cpu
  implicit none
  integer, parameter :: AGAIN = 7, PAGE = 65536
  character(len=10) :: text
  integer :: number
  number = 0                               ! gpu_bench 2: the second device of the list
  if (command_argument_count() > 0) then
    call get_command_argument(1, text)
    read(text, *) number
  end if
  call start_gpu(number)
  print '(2a)', 'GPU: ', trim(gpu_name)
  print '(a)', 'CPU: one core. All times in milliseconds, the best of some runs', ' '
  call start_time()
  call test_mandel(1024, 1024, 1000)
  call test_nbody(32768)
  call test_saxpy(12 * 1024 * 1024)
  call stop_gpu()
contains
  subroutine show(what, cpu, gpu)
    character(len=*), intent(in) :: what
    real(8), intent(in) :: cpu, gpu
    print '(a42,a,f10.2,a,f10.2,a,f7.1)', what, '  CPU', 1000 * cpu, '   GPU', 1000 * gpu, '   ratio', cpu / gpu
  end subroutine show

  subroutine start_time()                  ! one call with next to nothing to do
    type(kernel_t) :: k
    type(buffer_t) :: b(2)
    real(8) :: t, best
    integer :: i
    call new_kernel(k, saxpy_code, 2)
    do i = 1, 2
      call new_buffer(b(i), 4096_c_int64_t)
    end do
    print '(2a)', 'common memory: ', trim(merge('with cache for the CPU   ', 'without cache for the CPU', btest(b(1)%flags, 3)))
    call attach(k, b)
    best = 1
    do i = 1, 200
      t = seconds()
      call run(k, [0, 0], 1, 1)
      best = min(best, seconds() - t)
    end do
    print '(a,f8.3,/)', 'one start of the GPU:', 1000 * best
    call free_buffer(b(1))
    call free_buffer(b(2))
  end subroutine start_time

  subroutine test_mandel(width, height, most)
    integer, intent(in) :: width, height, most
    type(kernel_t) :: k
    type(buffer_t) :: b(1)
    integer, pointer :: g(:, :)
    integer, allocatable :: c(:, :)
    real(8) :: t, cpu, gpu
    real :: h
    integer :: i
    h = 3.0 / width
    allocate(c(width, height))
    call new_kernel(k, mandel_code, 1)
    call new_buffer(b(1), 4_c_int64_t * width * height)
    call c_f_pointer(b(1)%address, g, [width, height])
    call attach(k, b)
    gpu = 1e9
    cpu = 1e9
    do i = 1, AGAIN
      t = seconds()
      call run(k, [width, height, most, bits(-2.25), bits(-1.5), bits(h)], (width + 7) / 8, (height + 7) / 8)
      gpu = min(gpu, seconds() - t)
    end do
    do i = 1, 2
      t = seconds()
      call mandel(c, most, -2.25, -1.5, h)
      cpu = min(cpu, seconds() - t)
    end do
    call show('Mandelbrot 1024 x 1024, up to 1000 steps', cpu, gpu)
    print '(a,f8.4,a,/)', '    points with another result:', 100.0 * count(c /= g) / size(c), ' %'
    call free_buffer(b(1))
  end subroutine test_mandel

  subroutine test_nbody(n)
    integer, intent(in) :: n
    type(kernel_t) :: k
    type(buffer_t) :: b(2)
    real, pointer :: p(:, :), a(:, :)
    real, allocatable :: x(:), y(:), z(:), m(:), c(:, :)
    real(8) :: t, cpu, gpu
    integer :: i, part
    allocate(x(n), y(n), z(n), m(n), c(4, n))
    call random_number(x)
    call random_number(y)
    call random_number(z)
    call random_number(m)
    call new_kernel(k, nbody_code, 2)
    do i = 1, 2
      call new_buffer(b(i), 16_c_int64_t * n)
    end do
    call c_f_pointer(b(1)%address, p, [4, n])
    call c_f_pointer(b(2)%address, a, [4, n])
    p(1, :) = x
    p(2, :) = y
    p(3, :) = z
    p(4, :) = m
    call attach(k, b)
    gpu = 1e9
    do i = 1, AGAIN
      t = seconds()
      call run(k, [n, bits(1e-4)], (n + 63) / 64, 1)
      gpu = min(gpu, seconds() - t)
    end do
    part = n / 8                           ! the CPU does only a part of the work
    c = 0
    t = seconds()
    call nbody(x, y, z, m, c, 1, part, 1e-4)
    cpu = (seconds() - t) * n / part
    call show('gravity between 32768 bodies', cpu, gpu)
    print '(a,es9.1,/)', '    largest relative difference: ', &
      maxval(abs(a(1:3, 1:part) - c(1:3, 1:part))) / maxval(abs(c(1:3, 1:part)))
    call free_buffer(b(1))
    call free_buffer(b(2))
  end subroutine test_nbody

  subroutine test_saxpy(n)
    integer, intent(in) :: n
    type(kernel_t) :: k
    type(buffer_t) :: b(2)
    real, pointer :: gx(:), gy(:), px(:), py(:)
    real, allocatable, target :: x(:), y(:), ox(:), oy(:)
    real(8) :: t, cpu, gpu, mine, there, back
    integer :: i
    logical :: ok(2)
    allocate(x(n), y(n))
    call random_number(x)
    y = 1
    call new_kernel(k, saxpy_code, 2)
    do i = 1, 2
      call new_buffer(b(i), 4_c_int64_t * n)
    end do
    call c_f_pointer(b(1)%address, gx, [n])
    call c_f_pointer(b(2)%address, gy, [n])
    there = 1e9
    back = 1e9
    do i = 1, 5
      t = seconds()
      call copy(gx, x)
      call copy(gy, y)
      there = min(there, seconds() - t)
      t = seconds()
      call copy(y, gy)
      back = min(back, seconds() - t)
    end do
    call attach(k, b)
    gpu = 1e9
    cpu = 1e9
    do i = 1, AGAIN
      t = seconds()
      call run(k, [n, bits(0.5)], (n + 255) / 256, 1)
      gpu = min(gpu, seconds() - t)
      t = seconds()
      call saxpy(y, 0.5, x)
      cpu = min(cpu, seconds() - t)
    end do
    call show('y = y + a * x, 12 million elements', cpu, gpu)
    print '(a,es9.1)', '    largest difference: ', maxval(abs(gy - y))
    print '(a,f10.2)', '    copying x and y into the common memory:', 1000 * there
    print '(a,f10.2)', '    copying y back:                        ', 1000 * back
    call free_buffer(b(1))
    call free_buffer(b(2))
    ! --- the same with ordinary arrays, which the GPU uses where they are
    allocate(ox(n + PAGE), oy(n + PAGE))
    px => aligned(ox, n)
    py => aligned(oy, n)
    px = x
    py = 1
    call borrow(b(1), c_loc(px(1)), 4_c_int64_t * n, ok(1))
    call borrow(b(2), c_loc(py(1)), 4_c_int64_t * n, ok(2))
    if (all(ok)) then
      call attach(k, b)
      mine = 1e9
      do i = 1, AGAIN
        t = seconds()
        call run(k, [n, bits(0.5)], (n + 255) / 256, 1)
        mine = min(mine, seconds() - t)
      end do
      print '(a,f10.2,a,es9.1)', '    GPU with allocatable arrays, no copy:  ', 1000 * mine, '   largest difference: ', &
        maxval(abs(py - y))
    else
      print '(a)', '    allocatable arrays: the GPU cannot use them directly'
    end if
  end subroutine test_saxpy

  function aligned(a, n) result(p)         ! n elements whose address is a multiple of PAGE
    real, intent(in), target :: a(:)
    integer, intent(in) :: n
    real, pointer :: p(:)
    integer(c_intptr_t) :: address
    integer :: k
    address = transfer(c_loc(a(1)), address)
    k = int(modulo(-address, int(PAGE, kind=c_intptr_t))) / 4
    p => a(k+1:k+n)
  end function aligned

  pure integer(c_int) function bits(x)     ! real constants of a kernel are passed as integers
    real, intent(in) :: x
    bits = transfer(x, bits)
  end function bits
end program gpu_bench
