! a stack for values of any type: class(*) and a submodule
module stacks
  implicit none
  private
  public :: stack

  type :: item
    class(*), allocatable :: value
  end type item

  type :: stack
    private
    type(item), allocatable :: items(:)
    integer :: n = 0
  contains
    procedure :: push
    procedure :: depth
    procedure :: print => print_stack
  end type stack

  ! what other units need to know; the code is in the submodule
  interface
    module subroutine push(self, value)
      class(stack), intent(inout) :: self
      class(*), intent(in) :: value
    end subroutine push
    pure module function depth(self) result(n)
      class(stack), intent(in) :: self
      integer :: n
    end function depth
    module subroutine print_stack(self)
      class(stack), intent(in) :: self
    end subroutine print_stack
  end interface
end module stacks

submodule (stacks) stacks_code
  implicit none
contains
  module procedure push
    type(item), allocatable :: larger(:)
    integer :: i
    if (.not. allocated(self%items)) allocate (self%items(2))
    if (self%n == size(self%items)) then
      allocate (larger(2 * self%n))
      do i = 1, self%n
        call move_alloc(self%items(i)%value, larger(i)%value)     ! gfortran 13 loses strings here
      end do
      call move_alloc(larger, self%items)
    end if
    self%n = self%n + 1
    allocate (self%items(self%n)%value, source=value)
  end procedure push

  module procedure depth
    n = self%n
  end procedure depth

  module procedure print_stack
    integer :: i
    do i = self%n, 1, -1
      call show(self%items(i)%value)
    end do
  end procedure print_stack

  subroutine show(x)
    class(*), intent(in) :: x
    select type (x)
    type is (integer)
      print '(a,i0)', 'integer    ', x
    type is (real(8))
      print '(a,f0.6)', 'real(8)    ', x
    type is (complex)
      print '(a,2f8.3)', 'complex    ', x
    type is (logical)
      print '(a,l1)', 'logical    ', x
    type is (character(len=*))
      print '(3a,i0)', 'character  ', x, ', length ', len(x)
    class default
      print '(a)', 'something else'
    end select
  end subroutine show
end submodule stacks_code

program mixed
  use stacks
  implicit none
  type :: point
    real :: x = 1, y = 2
  end type point
  type(stack) :: s
  call s%push(42)
  call s%push(3.14159265d0)
  call s%push('Fortran')
  call s%push((1.0, -2.0))
  call s%push(s%depth() > 3)
  call s%push(point())
  print '(a,i0)', 'depth ', s%depth()
  call s%print()
end program mixed
