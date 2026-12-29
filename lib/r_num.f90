! r_num - exact conversion between real numbers and decimal digits
!
! Part of the runtime library, which is written in the language of the compiler. Big numbers are
! arrays of digits to the base 2**32, which are stored without sign in default integers.
module r_num
  implicit none
  private
  public :: decimal, to_decimal, round_decimal, text_to_real, digit_of, upper

  interface                                ! services of the machine, see rt32.asm
    integer function big_multiply(d, n, m, a)              ! d = d * m + a; returns the next digit
      integer, intent(inout) :: d(*)
      integer, intent(in) :: n, m, a
    end function big_multiply
    integer function big_divide(d, n, m)                   ! d = d / m; returns the remainder
      integer, intent(inout) :: d(*)
      integer, intent(in) :: n, m
    end function big_divide
  end interface

  integer, parameter :: BITS = 32
  integer, parameter :: STEP2 = 30, STEP5 = 13, STEP10 = 9 ! powers that fit into a digit
  integer, parameter :: MAXBIG = 130
  type :: big_t
    integer :: n = 1                                       ! digits in use
    integer :: d(0:MAXBIG) = 0                             ! the lowest one first
  end type big_t
  type(big_t) :: b                                         ! no conversion starts during another one

  integer, parameter :: MAXDIG = 900
  type :: decimal                                          ! 0.ddd * 10**e
    integer :: first = MAXDIG, n = 0, e = 0                ! n = 0 for zero
    character(len=MAXDIG) :: text = ' '
  end type decimal

contains

  subroutine multiply(m, a)                                ! b = b * m + a
    integer, intent(in) :: m, a
    integer :: next
    next = big_multiply(b%d, b%n, m, a)
    if (next == 0) return
    b%d(b%n) = next
    b%n = b%n + 1
  end subroutine multiply

  subroutine divide(m, r)                                  ! b = b / m, remainder r
    integer, intent(in) :: m
    integer, intent(out) :: r
    r = big_divide(b%d, b%n, m)
    do while (b%n > 1)
      if (b%d(b%n - 1) /= 0) exit
      b%n = b%n - 1
    end do
  end subroutine divide

  ! all digits of the finite number x without its sign
  subroutine to_decimal(x, r)
    real(8), intent(in) :: x
    type(decimal), intent(inout) :: r
    integer :: w(2), e, k, i, part
    w = transfer(x, w)
    e = iand(ishft(w(2), -20), 2047)
    w(2) = iand(w(2), 1048575)
    if (e == 0) then
      e = 1                                                ! subnormal
    else
      w(2) = ior(w(2), 1048576)
    end if
    e = e - 1075                                           ! x = w * 2**e
    r%e = 0
    r%n = 0
    r%first = MAXDIG
    if (w(1) == 0) then
      if (w(2) == 0) return
      w(1) = w(2)
      w(2) = 0
      e = e + 32
    end if
    k = 0                                                  ! no zero bits at the end
    do while (.not. btest(w(1), k))
      k = k + 1
    end do
    if (k > 0) then
      w(1) = ior(ishft(w(1), -k), ishft(w(2), 32 - k))
      w(2) = ishft(w(2), -k)
      e = e + k
    end if
    b%d(0) = w(1)
    b%d(1) = w(2)
    b%n = merge(1, 2, w(2) == 0)
    if (e >= 0) then
      call scale_up(e, STEP2, 2)
    else
      call scale_up(-e, STEP5, 5)                       ! x = w * 5**(-e) * 10**e
      r%e = e
    end if
    i = MAXDIG
    do
      call divide(10**STEP10, part)
      do k = 1, STEP10
        r%text(i:i) = achar(48 + mod(part, 10))
        part = part / 10
        i = i - 1
      end do
      if (b%n == 1 .and. b%d(0) == 0) exit
    end do
    i = i + 1
    do while (r%text(i:i) == '0')
      i = i + 1
    end do
    r%first = i
    r%n = MAXDIG + 1 - i
    r%e = r%e + r%n
  end subroutine to_decimal

  subroutine scale_up(e, step, f)                          ! b = b * f**e
    integer, intent(in) :: e, step, f
    integer :: k, m
    if (e >= step) then
      m = f**step
      do k = 1, e / step
        call multiply(m, 0)
      end do
    end if
    k = mod(e, step)
    if (k > 0) call multiply(f**k, 0)
  end subroutine scale_up

  ! keeps k digits: to nearest, ties to even
  subroutine round_decimal(r, k)
    type(decimal), intent(inout) :: r
    integer, intent(in) :: k
    integer :: i, last
    logical :: up
    if (k >= r%n) return
    if (k < 0) then
      r%n = 0
      return
    end if
    i = r%first + k                                        ! the first digit to go
    last = r%first + r%n - 1
    r%n = k
    up = r%text(i:i) > '5'
    if (r%text(i:i) == '5') then
      do while (i < last .and. .not. up)
        i = i + 1
        up = r%text(i:i) /= '0'
      end do
      if (.not. up .and. k > 0) up = mod(iachar(r%text(r%first + k - 1:r%first + k - 1)), 2) == 1
    end if
    if (.not. up) return
    do i = r%first + k - 1, r%first, -1
      if (r%text(i:i) /= '9') then
        r%text(i:i) = achar(iachar(r%text(i:i)) + 1)
        return
      end if
      r%text(i:i) = '0'
    end do
    r%first = r%first - 1                                  ! 999 -> 1000
    r%text(r%first:r%first) = '1'
    r%n = k + 1
    r%e = r%e + 1
  end subroutine round_decimal

  character(len=1) function digit_of(r, k)                 ! digit number k (from 0), or 0
    type(decimal), intent(in) :: r
    integer, intent(in) :: k
    digit_of = '0'
    if (k >= 0 .and. k < r%n) digit_of = r%text(r%first + k:r%first + k)
  end function digit_of

  character(len=1) function upper(c)
    character(len=1), intent(in) :: c
    upper = c
    if (c >= 'a' .and. c <= 'z') upper = achar(iachar(c) - 32)
  end function upper

  ! The nearest number, as bit pattern: w(1) if single, else low word and high word. point: decimals
  ! if the text has no point; factor: scale factor for a text without exponent. ok: is it a number?
  subroutine text_to_real(s, point, factor, single, w, ok)
    character(len=*), intent(in) :: s
    integer, intent(in) :: point, factor
    logical, intent(in) :: single
    integer, intent(out) :: w(2)
    logical, intent(out) :: ok
    character(len=1) :: c
    integer :: p, x, n, k, e, digits
    logical :: negative, dropped, pt, minus
    ok = .false.
    w = 0
    p = 1
    x = 0                                                  ! decimal exponent
    n = 0                                                  ! significant digits
    digits = 0
    negative = .false.
    dropped = .false.
    pt = .false.
    b%n = 1
    b%d(0) = 0
    c = next()
    if (c == achar(0)) then                                ! an empty field is 0
      ok = .true.
      return
    end if
    if (c == '+' .or. c == '-') then
      negative = c == '-'
      c = next()
    end if
    if (c == 'I' .or. c == 'N') then
      call special()
      return
    end if
    do
      if (c == '.') then
        if (pt) return
        pt = .true.
      else if (c >= '0' .and. c <= '9') then
        k = iachar(c) - 48
        digits = digits + 1
        if (n > 0 .or. k > 0) then
          if (n < 780) then
            n = n + 1
            call multiply(10, k)
          else
            if (k > 0) dropped = .true.
            x = x + 1
          end if
        end if
        if (pt) x = x - 1
      else
        exit
      end if
      c = next()
    end do
    if (.not. pt) x = x - point
    if (digits == 0) return
    if (c == achar(0)) then
      x = x - factor
    else                                                   ! E, D or Q and a sign, or only a sign
      if (c == 'E' .or. c == 'D' .or. c == 'Q') then
        c = next()
      else if (c /= '+' .and. c /= '-') then
        return
      end if
      minus = c == '-'
      if (c == '+' .or. c == '-') c = next()
      e = 0
      do
        if (c < '0' .or. c > '9') return
        if (e <= 99999) e = 10 * e + iachar(c) - 48
        c = next()
        if (c == achar(0)) exit
      end do
      if (minus) e = -e
      x = x + e
    end if
    ok = .true.
    if (n == 0) then
      call finish(0, 0)
      return
    end if
    if (dropped) then                                      ! a digit 1 stands for the rest
      call multiply(10, 1)
      x = x - 1
      n = n + 1
    end if
    if (x + n > 310) then
      call infinite()
    else if (x + n < -330) then
      call finish(0, 0)
    else
      call assemble()
    end if
  contains
    character(len=1) function next()                       ! character in upper case, or 0 at the end
      next = achar(0)
      do while (p <= len(s))
        p = p + 1
        if (s(p-1:p-1) == ' ') cycle
        next = upper(s(p-1:p-1))
        return
      end do
    end function next

    subroutine finish(low, high)                           ! adds the sign
      integer, intent(in) :: low, high
      w = [low, high]
      k = merge(1, 2, single)
      if (negative) w(k) = ior(w(k), ishft(1, 31))
    end subroutine finish

    subroutine infinite()
      if (single) call finish(2139095040, 0)
      if (.not. single) call finish(0, 2146435072)
    end subroutine infinite

    subroutine special()                                   ! INF, INFINITY, NAN, NAN(...)
      character(len=8) :: word
      k = 0
      word = ' '
      do while (c /= achar(0) .and. c /= '(')
        k = k + 1
        if (k > 8) return
        word(k:k) = c
        c = next()
      end do
      if (word == 'NAN') then
        ok = .true.
        w = [0, 2146959360]
        if (single) w(1) = 2143289344
      else if (word == 'INF' .or. word == 'INFINITY') then
        ok = .true.
        call infinite()
      end if
    end subroutine special

    ! b * 10**x (and a little more if inexact) as binary number
    subroutine assemble()
      integer :: r, s2, i, m, prec, low, last, nbits, lo, hi
      logical :: half, below
      s2 = 0
      below = .false.
      if (x >= 0) then
        call scale_up(x, STEP10, 10)
      else
        x = -x                                             ! enough bits for the quotient
        m = (x * 107 / 32 + 95 + BITS) / BITS + 1 - b%n
        if (m > 0) then
          do i = b%n - 1, 0, -1
            b%d(i + m) = b%d(i)
          end do
          b%d(0:m-1) = 0
          b%n = b%n + m
          s2 = m * BITS
        end if
        do while (x > 0)
          k = min(x, STEP10)
          call divide(10**k, r)
          if (r /= 0) below = .true.
          x = x - k
        end do
      end if
      nbits = b%n * BITS                                   ! b < 2**nbits
      do while (.not. btest(b%d(b%n - 1), nbits - (b%n - 1) * BITS - 1))
        nbits = nbits - 1
      end do
      prec = merge(24, 53, single)
      low = merge(-149, -1074, single)                     ! smallest exponent of the last bit
      last = max(nbits - s2 - prec, low)                   ! exponent of the last bit
      m = last + s2                                        ! its position in b
      lo = bits32(m)
      hi = 0
      if (.not. single) hi = bits32(m + 32)
      if (m > 0) then
        half = bit(m - 1)
        if (half .and. .not. below) then
          i = m - 2
          do while (i >= 0 .and. .not. below)
            if (mod(i + 1, BITS) == 0) then
              below = b%d(i / BITS) /= 0                   ! a whole digit
              i = i - BITS
            else
              below = bit(i)
              i = i - 1
            end if
          end do
        end if
        if (half .and. (below .or. btest(lo, 0))) then
          lo = add_one(lo)
          if (lo == 0) hi = hi + 1
        end if
      end if
      k = last - low                                       ! biased exponent; the leading bit adds 1
      if (nbits - s2 > merge(129, 1025, single)) then
        call infinite()
      else if (single) then
        lo = lo + ishft(k, 23)
        if (lo < 0 .or. lo >= 2139095040) then
          call infinite()
        else
          call finish(lo, 0)
        end if
      else
        hi = hi + ishft(k, 20)
        if (hi < 0 .or. hi >= 2146435072) then
          call infinite()
        else
          call finish(lo, hi)
        end if
      end if
    end subroutine assemble

    logical function bit(i)
      integer, intent(in) :: i
      bit = .false.
      if (i >= 0 .and. i < b%n * BITS) bit = btest(b%d(i / BITS), mod(i, BITS))
    end function bit

    integer function bits32(i)                             ! 32 bits from position i on
      integer, intent(in) :: i
      integer :: q, sh
      sh = modulo(i, BITS)
      q = (i - sh) / BITS
      bits32 = digit(q)
      if (sh > 0) bits32 = ior(ishft(bits32, -sh), ishft(digit(q + 1), BITS - sh))
    end function bits32

    integer function digit(q)
      integer, intent(in) :: q
      digit = 0
      if (q >= 0 .and. q < b%n) digit = b%d(q)
    end function digit

    integer function add_one(i)                            ! without overflow
      integer, intent(in) :: i
      integer :: j
      add_one = i
      do j = 0, 31
        add_one = ieor(add_one, ishft(1, j))
        if (btest(add_one, j)) return
      end do
    end function add_one
  end subroutine text_to_real
end module r_num
