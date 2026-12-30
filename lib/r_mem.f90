! r_mem - storage of arrays and objects, strings, errors, command arguments; part of the runtime library
!
! Array descriptor, in words: address (0: not allocated), virtual origin = address - sum(lb*stride),
! then lower bound, extent and stride in bytes for every dimension; the type of a class array is behind it.
! Status: 0 ok, 1 already allocated, 2 out of memory, 3 not allocated, 4 shapes differ,
!   5 pointer not associated, 6 target cannot be deallocated, 7 no optional argument, 8 size too large
!
! Type information, in default integers: 1 size of an object, 2 template (relative, NONE: all zero),
! 3 number of entries, then 5 integers for every entry:
!   1, offset, rank, element size, element type      allocatable component
!   2, offset, count, flag, type                     embedded objects; flag 1: the parent part
!   3, offset, 0, 0, NONE                            string (address, length)
!   4, offset, 0, 0, NONE                            class object (address, type)
!   5, offset, rank, 0, NONE                         class array
!   (types relative to this one, NONE if there is nothing to free inside)
! In front of it: 0 parent type (relative, 0: none), -1 final procedure, -2 the same if it is elemental,
! -3 1 if there may be something to finalize, then the procedures bound to the type.
module r_mem
  use r_os
  use r_io, only: rt_flush, rt_closeall, assign_text
  implicit none
  private
  public :: rt_allocate, rt_pallocate, rt_realloc, rt_grow, rt_pack, rt_unpack
  public :: rt_tinit, rt_tfree, rt_tdealloc, rt_tassign, rt_tmove, rt_chartype, rt_extends
  public :: rt_index, rt_scan, rt_verify, rt_error, rt_errtext, rt_bounds, rt_stopi, rt_stops, rt_argc, rt_getarg

  interface
    subroutine move_bytes(to, from, n)
      import :: wp
      integer(wp), intent(in) :: to, from, n
    end subroutine move_bytes
    subroutine clear_bytes(to, n)
      import :: wp
      integer(wp), intent(in) :: to, n
    end subroutine clear_bytes
    subroutine move_elements(to, from, n, size, to_stride, from_stride)
      import :: wp
      integer(wp), intent(in) :: to, from, n, size, to_stride, from_stride
    end subroutine move_elements
    subroutine call_with(procedure, object)                ! both are addresses
      import :: wp
      integer(wp), intent(in) :: procedure, object
    end subroutine call_with
    subroutine mark_target(a)              ! allocated for a pointer
      import :: wp
      integer(wp), intent(in) :: a
    end subroutine mark_target
    subroutine ints_at(p, a, n)
      import :: wp
      integer, pointer, intent(out) :: p(:)
      integer(wp), intent(in) :: a
      integer, intent(in) :: n
    end subroutine ints_at
    subroutine os_command(p)               ! the command line; under Windows with the program name
      character(len=:), pointer, intent(out) :: p
    end subroutine os_command
  end interface

  character(len=53), parameter :: texts(8) = [character(len=53) :: 'variable is already allocated', 'out of memory', &
    'variable is not allocated', 'array shapes differ', 'pointer is not associated', &
    'the target of this pointer was not created by allocate', 'optional argument is not present', &
    'the number does not fit into integer(4); use kind=8']
  integer, parameter :: NONE = -huge(1) - 1
  integer(wp), parameter :: ARRAY = 1073741824, NO_FINAL = 536870912         ! flags in a count
  integer, parameter :: COMPONENT = 1, EMBEDDED = 2, STRING = 3, OBJECT = 4, OBJECTS = 5
  integer, parameter :: BEFORE = 4, MANY = 100000          ! integers of a type in front of the size
  integer :: keep = 0                      ! > 0: free objects without finalization

  type :: string_type                      ! type information of strings with a certain length
    integer :: front(3) = 0, parent = 1, length = 0, template = NONE, entries = 0
    type(string_type), pointer :: next => null()
  end type string_type
  type(string_type), pointer :: strings => null()
  integer(wp) :: any_string = 0            ! their parent type

contains

  ! ---------------------------------------------------------------- arrays
  integer function rt_allocate(d, bounds, rank, size) result(status)
    integer(wp), intent(inout) :: d(*)
    integer(wp), intent(in) :: bounds(*), size
    integer, intent(in) :: rank
    integer(wp) :: lb, n, stride, origin
    integer :: k
    status = 1
    if (d(1) /= 0) return
    status = 2
    stride = size
    origin = 0
    do k = 1, rank
      lb = bounds(2*k-1)
      n = bounds(2*k) - lb + 1
      if (n <= 0) then
        n = 0
        lb = 1
      end if
      d(3*k) = lb
      d(3*k+1) = n
      d(3*k+2) = stride
      origin = origin + lb * stride
      if (n > 1) then
        if (stride > huge(n) / n) return
      end if
      stride = stride * n
    end do
    n = os_getmem(stride)
    if (n == 0) return
    d(1) = n
    d(2) = n - origin
    status = 0
  end function rt_allocate

  integer function rt_pallocate(d, bounds, rank, size) result(status)       ! gives a new target in any case
    integer(wp), intent(inout) :: d(*)
    integer(wp), intent(in) :: bounds(*), size
    integer, intent(in) :: rank
    d(1) = 0
    status = rt_allocate(d, bounds, rank, size)
    if (status == 0) call mark_target(d(1))
  end function rt_pallocate

  integer function rt_realloc(d, s, rank, size) result(status)             ! with the shape of s
    integer(wp), intent(inout) :: d(*)
    integer(wp), intent(in) :: s(*), size
    integer, intent(in) :: rank
    integer(wp) :: bounds(30)
    integer :: k
    if (d(1) /= 0) then
      status = 0
      do k = 1, rank
        if (d(3*k+1) /= s(3*k+1)) status = 1
      end do
      if (rank > 0) then                   ! strings of another length
        if (d(5) /= size) status = 1
      end if
      if (status == 0) return
      call os_freemem(d(1))
      d(1) = 0
    end if
    do k = 1, rank
      bounds(2*k-1) = s(3*k)
      bounds(2*k) = s(3*k) + s(3*k+1) - 1
    end do
    status = rt_allocate(d, bounds, rank, size)
  end function rt_realloc

  integer function rt_grow(d, used) result(status)         ! twice the storage
    integer(wp), intent(inout) :: d(*)
    integer(wp), intent(in) :: used
    integer(wp) :: a
    status = 2
    a = os_getmem(2 * used)
    if (a == 0) return
    call move_bytes(a, d(1), used)
    call os_freemem(d(1))
    d(1) = a
    status = 0
  end function rt_grow

  ! strides of a contiguous array with the extents of d; total: its size in bytes
  logical function contiguous(d, rank, size, strides, total)
    integer(wp), intent(in) :: d(*), size
    integer, intent(in) :: rank
    integer(wp), intent(out) :: strides(15), total
    integer :: k
    contiguous = .true.
    total = size
    do k = 1, rank
      strides(k) = total
      if (d(3*k+1) /= 1 .and. d(3*k+2) /= total) contiguous = .false.
      total = total * d(3*k+1)
    end do
    if (total == 0) contiguous = .true.
  end function contiguous

  integer(wp) function rt_pack(d, rank, size) result(a)    ! contiguous copy or the array itself
    integer(wp), intent(in) :: d(*), size
    integer, intent(in) :: rank
    integer(wp) :: strides(15), total
    a = d(1)
    if (contiguous(d, rank, size, strides, total)) return
    a = new_storage(total)
    call copy_array(d, rank, size, strides, a, .true.)
  end function rt_pack

  subroutine rt_unpack(d, a, rank, size, back)             ! a: from rt_pack
    integer(wp), intent(in) :: d(*), a, size
    integer, intent(in) :: rank, back
    integer(wp) :: strides(15), total
    if (a == d(1)) return
    if (back /= 0) then
      if (.not. contiguous(d, rank, size, strides, total)) call copy_array(d, rank, size, strides, a, .false.)
    end if
    call os_freemem(a)
  end subroutine rt_unpack

  subroutine copy_array(d, rank, size, strides, a, pack)   ! between d and the contiguous array at a
    integer(wp), intent(in) :: d(*), size, strides(15), a
    integer, intent(in) :: rank
    logical, intent(in) :: pack
    integer(wp) :: i(15), p, q
    integer :: k
    i = 0
    p = d(1)
    q = a
    do
      if (pack) then
        call move_elements(q, p, d(4), size, strides(1), d(5))
      else
        call move_elements(p, q, d(4), size, d(5), strides(1))
      end if
      do k = 2, rank                       ! next column
        i(k) = i(k) + 1
        p = p + d(3*k+2)
        q = q + strides(k)
        if (i(k) < d(3*k+1)) exit
        p = p - i(k) * d(3*k+2)
        q = q - i(k) * strides(k)
        i(k) = 0
      end do
      if (k > rank) exit
    end do
  end subroutine copy_array

  integer(wp) function new_storage(n) result(a)
    integer(wp), intent(in) :: n
    a = os_getmem(n)
    if (a == 0) call rt_error(2, 0)
  end function new_storage

  ! ---------------------------------------------------------------- objects
  subroutine rt_tinit(a, count, t)         ! default values
    integer(wp), intent(in) :: a, count, t
    integer, pointer :: h(:)
    integer(wp) :: k
    if (count <= 0) return
    call ints_at(h, t, 2)
    if (h(2) == NONE) then
      call clear_bytes(a, count * h(1))
    else
      do k = 0, count - 1
        call move_bytes(a + k * h(1), t + h(2), int(h(1), kind=wp))
      end do
    end if
  end subroutine rt_tinit

  subroutine rt_tfree(a, count, t)         ! what the objects own
    integer(wp), intent(in) :: a, count, t
    integer(wp) :: n
    n = count
    if (n >= ARRAY) n = n - ARRAY
    if (n >= NO_FINAL) then
      keep = keep + 1
      call free_objects(a, n - NO_FINAL, t, count >= ARRAY)
      keep = keep - 1
    else
      call free_objects(a, n, t, count >= ARRAY)
    end if
  end subroutine rt_tfree

  ! Objects are finalized where they are freed: the object itself, its components, the parent part.
  ! In an array only elemental final procedures are called
  recursive subroutine free_objects(a, n, t, in_array)
    integer(wp), intent(in) :: a, n, t
    logical, intent(in) :: in_array
    integer, pointer :: h(:)
    integer(wp), pointer :: d(:)
    integer(wp) :: k, p
    integer :: e, f
    if (n <= 0) return
    call ints_at(h, t - 4 * BEFORE, MANY)
    f = h(BEFORE - 1)
    if (in_array) f = h(BEFORE - 2)
    do k = 0, n - 1
      if (f /= 0 .and. keep == 0) call call_with(int(f, kind=wp), a + k * h(BEFORE + 1))
      do e = BEFORE + 4, BEFORE + 5 * h(BEFORE + 3) - 1, 5
        p = a + k * h(BEFORE + 1) + h(e + 1)
        if (h(e) == EMBEDDED) then
          if (h(e + 3) == 1) then
            call free_objects(p, int(h(e + 2), kind=wp), t + h(e + 4), in_array)
          else
            call free_objects(p, int(h(e + 2), kind=wp), t + h(e + 4), h(e + 3) /= 0)
          end if
          cycle
        end if
        call words_at(d, p, MANY)
        if (d(1) == 0) cycle
        if (h(e) == OBJECT) then           ! the type is known at run time only
          call free_objects(d(1), 1_wp, d(2), .false.)
        else if (h(e) == OBJECTS) then
          call free_objects(d(1), elements(d, h(e + 2)), d(3 * h(e + 2) + 3), .true.)
        else if (h(e + 4) /= NONE) then
          call free_objects(d(1), elements(d, h(e + 2)), t + h(e + 4), h(e + 2) > 0)
        end if
        call os_freemem(d(1))
        d(1) = 0
      end do
    end do
  end subroutine free_objects

  integer(wp) function elements(d, rank) result(n)
    integer(wp), pointer, intent(in) :: d(:)
    integer, intent(in) :: rank
    integer :: k
    n = 1
    do k = 1, rank
      n = n * d(3*k+1)
    end do
  end function elements

  integer function rt_tdealloc(a, rank, t) result(status)  ! a: address of the descriptor
    integer(wp), intent(in) :: a, rank, t
    integer(wp), pointer :: d(:)
    integer :: r
    call words_at(d, a, MANY)
    status = 3
    if (d(1) == 0) return
    r = int(iand(rank, 7_wp))
    if (rank >= NO_FINAL) keep = keep + 1
    call free_objects(d(1), elements(d, r), t, r > 0)
    if (rank >= NO_FINAL) keep = keep - 1
    call os_freemem(d(1))
    d(1) = 0
    status = 0
  end function rt_tdealloc

  recursive subroutine duplicate(a, n, t)  ! gives bitwise copies their own components
    integer(wp), intent(in) :: a, n, t
    integer, pointer :: h(:), g(:)
    integer(wp), pointer :: d(:)
    integer(wp) :: k, p, q, m, bytes, u
    integer :: e
    if (n <= 0) return
    call ints_at(h, t, MANY)
    do k = 0, n - 1
      do e = 4, 5 * h(3) - 1, 5
        p = a + k * h(1) + h(e + 1)
        if (h(e) == EMBEDDED) then
          call duplicate(p, int(h(e + 2), kind=wp), t + h(e + 4))
          cycle
        end if
        call words_at(d, p, MANY)
        if (d(1) == 0) cycle
        m = 1                              ! m objects of type u
        u = 0
        if (h(e + 4) /= NONE) u = t + h(e + 4)
        select case (h(e))
        case (COMPONENT)
          m = elements(d, h(e + 2))
          bytes = m * h(e + 3)
          if (h(e + 3) == 0 .and. h(e + 2) > 0) bytes = m * d(5)           ! strings: the array knows their length
        case (STRING)
          bytes = d(2)
        case (OBJECT)
          u = d(2)
          call ints_at(g, u, 1)
          bytes = g(1)
        case default
          u = d(3 * h(e + 2) + 3)
          call ints_at(g, u, 1)
          m = elements(d, h(e + 2))
          bytes = m * g(1)
        end select
        q = new_storage(bytes)
        call move_bytes(q, d(1), bytes)
        if (h(e) == COMPONENT .or. h(e) == OBJECTS) d(2) = d(2) + (q - d(1))
        d(1) = q
        if (u /= 0) call duplicate(q, m, u)
      end do
    end do
  end subroutine duplicate

  subroutine rt_tassign(to, from, count, t)                ! deep copy; count: 1 and flags for the old value
    integer(wp), intent(in) :: to, from, count, t
    integer, pointer :: h(:)
    integer(wp) :: a, n
    call ints_at(h, t, 1)
    n = h(1)
    a = new_storage(n)
    call move_bytes(a, from, n)
    call duplicate(a, 1_wp, t)
    call rt_tfree(to, count, t)
    call move_bytes(to, a, n)
    call os_freemem(a)
  end subroutine rt_tassign

  subroutine rt_tmove(to, from, count, t)  ! from gives up its components
    integer(wp), intent(in) :: to, from, count, t
    integer, pointer :: h(:)
    call rt_tfree(to, count, t)
    call ints_at(h, t, 1)
    call move_bytes(to, from, int(h(1), kind=wp))
  end subroutine rt_tmove

  integer(wp) function rt_chartype(length, parent) result(t)
    integer, intent(in) :: length
    integer(wp), intent(in) :: parent
    type(string_type), pointer :: p
    any_string = parent
    p => strings
    do while (associated(p))
      if (p%length == length) exit
      p => p%next
    end do
    if (.not. associated(p)) then          ! made once for every length and kept
      allocate (p)
      p%length = length
      p%next => strings
      strings => p
    end if
    t = address_of(p%length)
  end function rt_chartype

  integer(wp) function address_of(i) result(a)
    integer, target, intent(in) :: i
    interface
      integer(wp) function os_address(i)
        import :: wp
        integer, intent(in) :: i
      end function os_address
    end interface
    a = os_address(i)
  end function address_of

  integer function rt_extends(a, b) result(r)              ! 1 if type a is type b or extends it
    integer(wp), intent(in) :: a, b
    integer, pointer :: h(:)
    integer(wp) :: t
    r = 1
    t = a
    do
      if (t == b) return
      call ints_at(h, t - 4, 1)
      if (h(1) == 0) exit
      if (h(1) == 1) then
        t = any_string
      else
        t = t + h(1)
      end if
    end do
    r = 0
  end function rt_extends

  ! ---------------------------------------------------------------- strings
  integer function rt_index(s, w, back) result(k)
    character(len=*), intent(in) :: s, w
    integer, intent(in) :: back
    integer :: i, last
    character(len=1) :: c
    k = 0
    last = len(s) - len(w) + 1
    if (last < 1) return
    if (len(w) == 0) then
      k = merge(last, 1, back /= 0)
      return
    end if
    c = w(1:1)
    if (back == 0) then
      do i = 1, last
        if (s(i:i) /= c) cycle
        if (len(w) > 1) then
          if (s(i:i+len(w)-1) /= w) cycle
        end if
        k = i
        return
      end do
    else
      do i = last, 1, -1
        if (s(i:i) /= c) cycle
        if (s(i:i+len(w)-1) == w) exit
      end do
      k = i
    end if
  end function rt_index

  integer function rt_scan(s, set, back) result(k)         ! first or last character that is in the set
    character(len=*), intent(in) :: s, set
    integer, intent(in) :: back
    k = find_member(s, set, back /= 0, .true.)
  end function rt_scan

  integer function rt_verify(s, set, back) result(k)       ! that is not in the set
    character(len=*), intent(in) :: s, set
    integer, intent(in) :: back
    k = find_member(s, set, back /= 0, .false.)
  end function rt_verify

  integer function find_member(s, set, back, wanted) result(k)
    character(len=*), intent(in) :: s, set
    logical, intent(in) :: back, wanted
    integer :: i, j, step
    character(len=1) :: c
    logical :: member
    step = merge(-1, 1, back)
    i = merge(len(s), 1, back)
    k = 0
    do while (i >= 1 .and. i <= len(s))
      c = s(i:i)
      member = .false.
      do j = 1, len(set)
        if (set(j:j) == c) then
          member = .true.
          exit
        end if
      end do
      if (member .eqv. wanted) then
        k = i
        return
      end if
      i = i + step
    end do
  end function find_member

  ! ---------------------------------------------------------------- end of the program
  subroutine message(s, number)            ! s and a number
    character(len=*), intent(in) :: s
    integer, intent(in) :: number
    character(len=12) :: t
    integer :: i, n
    call os_message(s)
    i = 12
    n = -abs(number)
    do
      t(i:i) = achar(48 - mod(n, 10))
      n = n / 10
      if (n == 0) exit
      i = i - 1
    end do
    if (number < 0) then
      i = i - 1
      t(i:i) = '-'
    end if
    call os_message(t(i:12))
  end subroutine message

  subroutine stop_with(code)
    integer, intent(in) :: code
    call rt_closeall()
    call os_exit(code)
  end subroutine stop_with

  subroutine rt_error(number, line)
    integer, intent(in) :: number, line
    integer :: n
    call rt_flush()
    call os_message('Runtime error: ')
    n = len_trim(texts(number))
    call os_message(texts(number)(1:n))
    if (line > 0) call message(' at line ', line)
    call end_line()
    call os_traceback()
    call stop_with(2)
  end subroutine rt_error

  subroutine rt_errtext(number, a, n)      ! errmsg=, see assign_text
    integer, intent(in) :: number
    integer(wp), intent(in) :: a, n
    call assign_text(a, n, trim(texts(number)))
  end subroutine rt_errtext

  subroutine end_line()
    if (.not. os_linux()) call os_message(achar(13))
    call os_message(achar(10))
  end subroutine end_line

  subroutine rt_bounds(i, line)
    integer, intent(in) :: i, line
    call rt_flush()
    call message('Runtime error: subscript ', i)
    call message(' out of bounds at line ', line)
    call end_line()
    call os_traceback()
    call stop_with(2)
  end subroutine rt_bounds

  subroutine rt_stopi(code, error, given)
    integer, intent(in) :: code, error, given
    if (given /= 0 .or. error /= 0) then
      call rt_flush()
      if (error /= 0) call os_message('ERROR ')
      if (given /= 0) call message('STOP ', code)
      if (given == 0) call os_message('STOP ')
      call end_line()
      if (error /= 0) call os_traceback()
    end if
    call stop_with(code)
  end subroutine rt_stopi

  subroutine rt_stops(s, error)
    character(len=*), intent(in) :: s
    integer, intent(in) :: error
    call rt_flush()
    if (error /= 0) call os_message('ERROR ')
    call os_message('STOP ')
    call os_message(s)
    call end_line()
    if (error /= 0) call os_traceback()
    call stop_with(error)
  end subroutine rt_stops

  ! ---------------------------------------------------------------- command arguments
  ! copies argument k (from 0) and returns its length, or -1 if there is none; number: how many
  integer function argument(k, s, number) result(n)
    integer, intent(in) :: k
    character(len=*), intent(inout) :: s
    integer, intent(out) :: number
    character(len=:), pointer :: p
    integer :: i, m
    logical :: quoted, linux
    call os_command(p)
    linux = os_linux()
    n = -1
    number = -1
    i = 1
    do
      do while (i <= len(p) .and. .not. linux)
        if (p(i:i) /= ' ' .and. p(i:i) /= achar(9)) exit
        i = i + 1
      end do
      if (i > len(p)) return
      number = number + 1
      m = 0
      quoted = .false.
      do while (i <= len(p))
        if (linux) then                    ! there is a zero behind every argument
          i = i + 1
          if (p(i-1:i-1) == achar(0)) exit
          m = m + 1
          if (number == k .and. m <= len(s)) s(m:m) = p(i-1:i-1)
          cycle
        end if
        if (p(i:i) == '"') then
          quoted = .not. quoted
        else if (.not. quoted .and. (p(i:i) == ' ' .or. p(i:i) == achar(9))) then
          exit
        else
          m = m + 1
          if (number == k .and. m <= len(s)) s(m:m) = p(i:i)
        end if
        i = i + 1
      end do
      if (number == k) then
        n = m
        if (m < len(s)) s(m+1:) = ' '
      end if
    end do
  end function argument

  integer function rt_argc() result(number)
    character(len=1) :: s
    integer :: n
    n = argument(-2, s, number)
    number = max(number, 0)
  end function rt_argc

  integer function rt_getarg(k, a, status) result(n)       ! status: at first the length of the string at a
    integer, intent(in) :: k
    integer(wp), intent(in) :: a           ! 0: none
    integer(wp), intent(inout) :: status
    character(len=:), pointer :: s
    character(len=1), target :: dummy
    integer :: number
    if (a /= 0) then
      call text_at(s, a, status)
    else
      s => dummy
    end if
    n = argument(k, s, number)
    if (n < 0) then
      n = 0
      if (a /= 0) s = ' '
      status = 1
    else
      status = 0
      if (a /= 0 .and. n > len(s)) status = -1
    end if
  end function rt_getarg
end module r_mem
