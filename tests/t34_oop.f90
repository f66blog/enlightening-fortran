module shapes
  implicit none
  integer, parameter :: dp = kind(1.0d0)
  type, abstract :: shape
    character(len=8) :: name = 'shape'
    integer :: id = 0
  contains
    procedure(area_of), deferred :: area
    procedure :: describe => describe_shape
    procedure :: scale => scale_shape
    procedure, non_overridable :: tag
    procedure, nopass :: about => about_shapes
    generic :: put => put_id, put_name
    procedure, private :: put_id, put_name
  end type shape
  abstract interface
    pure real(dp) function area_of(self)
      import :: shape, dp
      class(shape), intent(in) :: self
    end function area_of
  end interface
  type, extends(shape) :: circle
    real(dp) :: r = 1
  contains
    procedure :: area => circle_area
    procedure :: scale => scale_circle
  end type circle
  type, extends(shape) :: rectangle
    real(dp) :: a = 1, b = 2
    integer, allocatable :: marks(:)
  contains
    procedure :: area => rectangle_area
    procedure :: scale => scale_rectangle
    procedure :: describe => describe_rectangle
  end type rectangle
  type, extends(rectangle) :: box
    real(dp) :: height = 3
  contains
    procedure :: volume
    procedure :: describe => describe_box
  end type box
  type :: holder                           ! container with an object of any shape
    class(shape), allocatable :: item
  end type holder
contains
  subroutine describe_shape(self, depth)
    class(shape), intent(in) :: self
    integer, intent(in) :: depth
    print '(a, i0, 1x, a, 1x, i0, f9.3)', repeat(' ', depth), depth, trim(self%name), self%id, self%area()
  end subroutine describe_shape
  subroutine describe_rectangle(self, depth)
    class(rectangle), intent(in) :: self
    integer, intent(in) :: depth
    print *, 'rectangle', self%a, self%b
    call describe_shape(self, depth)
  end subroutine describe_rectangle
  subroutine describe_box(self, depth)
    class(box), intent(in) :: self
    integer, intent(in) :: depth
    print *, 'box', self%volume()
    call self%rectangle%describe(depth + 1)
  end subroutine describe_box
  subroutine scale_shape(self, factor)
    class(shape), intent(inout) :: self
    real(dp), intent(in) :: factor
    self%id = self%id + nint(factor)
  end subroutine scale_shape
  subroutine scale_circle(self, factor)
    class(circle), intent(inout) :: self
    real(dp), intent(in) :: factor
    self%r = self%r * factor
    call scale_shape(self, factor)
  end subroutine scale_circle
  subroutine scale_rectangle(self, factor)
    class(rectangle), intent(inout) :: self
    real(dp), intent(in) :: factor
    self%a = self%a * factor
    self%b = self%b * factor
  end subroutine scale_rectangle
  pure real(dp) function circle_area(self)
    class(circle), intent(in) :: self
    circle_area = 3.0_dp * self%r**2
  end function circle_area
  pure real(dp) function rectangle_area(self)
    class(rectangle), intent(in) :: self
    rectangle_area = self%a * self%b
  end function rectangle_area
  pure real(dp) function volume(self)
    class(box), intent(in) :: self
    volume = self%area() * self%height
  end function volume
  function tag(self) result(r)
    class(shape), intent(in) :: self
    character(len=10) :: r
    r = '<' // trim(self%name) // '>'
  end function tag
  subroutine about_shapes(n)
    integer, intent(in) :: n
    print *, 'shapes', n
  end subroutine about_shapes
  subroutine put_id(self, id)
    class(shape), intent(inout) :: self
    integer, intent(in) :: id
    self%id = id
  end subroutine put_id
  subroutine put_name(self, name)
    class(shape), intent(inout) :: self
    character(len=*), intent(in) :: name
    self%name = name
  end subroutine put_name
  subroutine classify(s)
    class(shape), intent(in) :: s
    select type (s)
    type is (circle)
      print *, 'circle', s%r
    class is (rectangle)
      print *, 'some rectangle', s%a, allocated(s%marks)
      select type (b => s)
      type is (rectangle)
        print *, '  exactly'
      class default
        print *, '  extended', b%b
      end select
    class default
      print *, 'something else', s%id
    end select
  end subroutine classify
  subroutine enlarge(s)
    class(shape), intent(inout) :: s
    select type (s)
    class is (rectangle)
      s%marks = [1, 2, 3]
      s%a = s%a + 1
    type is (box)
      s%height = 10
    end select
  end subroutine enlarge
  subroutine create(s, kind)
    class(shape), allocatable, intent(out) :: s
    character(len=*), intent(in) :: kind
    select case (kind)
    case ('circle');    allocate(circle :: s)
    case ('rectangle'); allocate(rectangle :: s)
    case ('box');       allocate(s, source=box(name='newbox', a=2, b=2, marks=[7, 8]))
    end select
  end subroutine create
end module shapes

program t34_oop
  use shapes
  implicit none
  type(circle) :: c
  type(rectangle) :: r
  type(box) :: b, b2
  class(shape), allocatable :: s, t
  type(holder), allocatable :: list(:), other(:)
  integer :: i
  c = circle('c', 1, 2.0_dp)
  r = rectangle(name='r', id=2, a=3, b=4)
  b = box('b', 3, 1.0_dp, 2.0_dp, [1, 2], 5.0_dp)
  print *, c%area(), r%area(), b%area(), b%volume()
  print *, c%name, c%shape%id, b%rectangle%shape%name, b%rectangle%a, size(b%marks)
  print *, c%tag(), b%tag()
  call c%about(3)
  call c%describe(1)
  call c%scale(2.0_dp)
  call c%describe(2)
  call classify(c)
  call classify(r)
  call classify(b)
  call enlarge(r)
  call enlarge(b)
  call enlarge(c)
  print *, r%a, r%marks, b%a, b%height
  call b%put(33)
  call b%put('boxy')
  print *, b%id, b%name
  ! --- allocatable
  call create(s, 'box')
  print *, s%name, s%area(), allocated(t)
  call classify(s)
  allocate(t, source=s)
  call t%put('copy')
  call t%scale(3.0_dp)
  print *, s%name, s%area(), t%name, t%area()
  s = c                                    ! new type
  print *, s%name, s%area()
  s = t
  t = circle('unit', 9)
  print *, s%tag(), s%area(), t%tag(), t%area(), same_type_as(s, b), same_type_as(s, t), extends_type_of(b, r)
  call create(s, 'circle')
  print *, s%name, s%area()
  s = s
  print *, s%name
  deallocate(t)
  call move_alloc(s, t)
  print *, allocated(s), t%area()
  allocate(s, mold=b)
  select type (s)
  type is (box)
    print *, 'mold', s%height, allocated(s%marks), s%name
    b2 = s
  end select
  print *, b2%height
  ! --- container
  allocate(list(4), other(4))
  allocate(list(1)%item, source=c)
  allocate(list(2)%item, source=r)
  allocate(list(3)%item, source=b)
  do i = 1, 3
    allocate(other(i)%item, source=list(i)%item)
  end do
  call list(1)%item%scale(10.0_dp)
  call list(3)%item%scale(10.0_dp)
  do i = 1, 4
    if (.not. allocated(list(i)%item)) then
      print *, i, 'empty'
      cycle
    end if
    print *, i, list(i)%item%name, list(i)%item%area(), other(i)%item%area()
    call classify(other(i)%item)
  end do
  print *, total(list(1:3)), total(other(1:2))
contains
  real(dp) function total(h)
    type(holder), intent(in) :: h(:)
    integer :: k
    total = 0
    do k = 1, size(h)
      total = total + h(k)%item%area()
    end do
  end function total
end program t34_oop
