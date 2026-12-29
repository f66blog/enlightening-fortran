! Fortran 2028の草案の generic subprogram（日本の提案 N2217 がもとになった機能）
! 1つ書けば、型と種別と次元の組合せごとの手続きをコンパイラが作る。
module generic_demo
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64, real_kinds, integer_kinds
  implicit none
  interface operator(.close.)              ! 総称手続きを演算子にすると、すべての組合せが使える
    procedure is_close
  end interface
contains
  ! real(4)とreal(8)、スカラーから3次元まで：2 x 4 = 8個の手続き
  generic subroutine axpy(a, x, y)
    real([real32, real64]), intent(in) :: a
    typeof(a), rank(0:3), intent(in) :: x
    typeof(a), rank(rank(x)), intent(inout) :: y
    y = a * x + y
  end subroutine axpy

  ! 型ごとに違う部分は select generic type に書く。ほかの型の部分は、その手続きには存在しない
  generic function name_of(x) result(s)
    type(integer(integer_kinds), real(real_kinds), complex, logical, character(len=*)), rank(0:15), intent(in) :: x
    character(len=:), allocatable :: s
    character(len=20) :: n
    select generic type (x)
    declared type is (character(len=*))
      write (n, '(a, i0, a)') 'character(', len(x), ')'
    declared type is (logical)
      n = 'logical'
    declared type is (complex)
      n = 'complex'
    declared type is (real(real32))
      n = 'real(4)'
    declared type is (real(real64))
      n = 'real(8)'
    declared type default
      write (n, '(a, i0, a)') 'integer(', kind(x), ')'
    end select
    s = trim(n)
    write (n, '(i0)') rank(x)
    select generic rank (x)
    rank (0)
      s = s // ', scalar'
    rank (1:15)
      s = s // ', rank ' // trim(n)
    end select
  end function name_of

  ! 再帰。n - 1 の型と種別から、自分自身が選ばれる
  generic recursive function factorial(n) result(res)
    integer(integer_kinds), intent(in) :: n
    typeof(n) :: res
    res = 1
    if (n > 1) res = n * factorial(n - 1)
  end function factorial

  elemental generic function is_close(x, y) result(r)
    real(real_kinds), intent(in) :: x
    typeof(x), intent(in) :: y
    logical :: r
    r = abs(x - y) <= 4 * spacing(max(abs(x), abs(y)))
  end function is_close
end module generic_demo

program main
  use generic_demo
  implicit none
  real :: s = 1, v(4) = 1
  real(real64) :: m(2, 2) = 1
  call axpy(2.0, 3.0, s)
  call axpy(2.0, [1.0, 2.0, 3.0, 4.0], v)
  call axpy(0.5_real64, reshape([1.0_real64, 2.0_real64, 3.0_real64, 4.0_real64], [2, 2]), m)
  print '(a, *(f5.1))', 'axpy: ', s, v, m
  print '(a)', name_of(1), name_of(v), name_of(m), name_of('text'), name_of((1.0, 2.0)), name_of([.true.]), name_of(1_int64)
  print '(a, i0, a, i0)', '12! = ', factorial(12), ', 20! = ', factorial(20_int64)
  print *, sqrt(2.0)**2 == 2.0, sqrt(2.0)**2 .close. 2.0, [0.1_real64 + 0.2_real64] .close. [0.3_real64]
end program main
