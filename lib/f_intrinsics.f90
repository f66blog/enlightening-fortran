! f_intrinsics.f90 - intrinsic procedures that are written in Fortran (all targets)
!
! mkrt copies this text into m_blob. If a program uses one of the names behind !@, the module below this
! line is compiled together with the program; procedures that are not called are left out of it. The line
! !repeat makes the text up to !end repeat for every item of the list, which replaces $T, $N is its number.
! The parts of an item like a:b are $1, $2. A line with !and continues the list; $DOS is true for -dos.
! Modules marked with !@! are also part of the compiler, which calculates constants with them.
! The coefficients are made by specgen.py. x = h + (x - h) with 26 bits in h makes products exact.

!@ iso_c_binding
module iso_c_binding
  use c_kinds                                              ! c_int, ..., c_loc, ...: known to the compiler
  implicit none
  type, bind(c) :: c_ptr
    private
    integer(c_intptr_t) :: address
  end type c_ptr
  type, bind(c) :: c_funptr
    private
    integer(c_intptr_t) :: address
  end type c_funptr
  type(c_ptr), parameter :: c_null_ptr = c_ptr(0)
  type(c_funptr), parameter :: c_null_funptr = c_funptr(0)
  character(len=1), parameter :: c_null_char = achar(0), c_alert = achar(7), c_backspace = achar(8), &
    c_form_feed = achar(12), c_new_line = achar(10), c_carriage_return = achar(13), c_horizontal_tab = achar(9), &
    c_vertical_tab = achar(11)
  interface c_associated
    module procedure associated_ptr, associated_funptr
  end interface c_associated
  interface f_c_string
    module procedure with_null
  end interface f_c_string
  private :: associated_ptr, associated_funptr, with_null
contains
  pure logical function associated_ptr(c_ptr_1, c_ptr_2) result(r)
    type(c_ptr), intent(in) :: c_ptr_1
    type(c_ptr), intent(in), optional :: c_ptr_2
    r = c_ptr_1%address /= 0
    if (present(c_ptr_2)) r = r .and. c_ptr_1%address == c_ptr_2%address
  end function associated_ptr
  pure logical function associated_funptr(c_ptr_1, c_ptr_2) result(r)
    type(c_funptr), intent(in) :: c_ptr_1
    type(c_funptr), intent(in), optional :: c_ptr_2
    r = c_ptr_1%address /= 0
    if (present(c_ptr_2)) r = r .and. c_ptr_1%address == c_ptr_2%address
  end function associated_funptr
  pure function with_null(string, asis) result(r)          ! Fortran 2023
    character(len=*), intent(in) :: string
    logical, intent(in), optional :: asis
    character(len=:), allocatable :: r
    logical :: all
    all = .false.
    if (present(asis)) all = asis
    if (all) then
      r = string // c_null_char
    else
      r = trim(string) // c_null_char
    end if
  end function with_null
end module iso_c_binding

! Only a part of the intrinsic module. The bits are examined, so that no option can spoil the result, and the same is done
! on the GPU (the compiler allows functions there whose names begin with ieee_)
!@ ieee_arithmetic
module ieee_arithmetic
  implicit none
  private
  public :: ieee_is_nan, ieee_is_finite
  interface ieee_is_nan
    module procedure ieee_nan4, ieee_nan8
  end interface ieee_is_nan
  interface ieee_is_finite
    module procedure ieee_finite4, ieee_finite8
  end interface ieee_is_finite
contains
  elemental logical function ieee_nan4(x) result(r)
    real, intent(in) :: x
    r = iand(transfer(x, 0), 2147483647) > 2139095040
  end function ieee_nan4
  elemental logical function ieee_nan8(x) result(r)
    real(8), intent(in) :: x
    r = iand(transfer(x, 0_8), 9223372036854775807_8) > 9218868437227405312_8
  end function ieee_nan8
  elemental logical function ieee_finite4(x) result(r)
    real, intent(in) :: x
    r = iand(transfer(x, 0), 2139095040) /= 2139095040
  end function ieee_finite4
  elemental logical function ieee_finite8(x) result(r)
    real(8), intent(in) :: x
    r = iand(transfer(x, 0_8), 9218868437227405312_8) /= 9218868437227405312_8
  end function ieee_finite8
end module ieee_arithmetic

!@! asinh acosh atanh
module enfor_inverse
  implicit none
  private
  public :: asinh, acosh, atanh, asinh8, acosh8, atanh8
  interface asinh
    module procedure asinh8, asinh4
  end interface asinh
  interface acosh
    module procedure acosh8, acosh4
  end interface acosh
  interface atanh
    module procedure atanh8, atanh4
  end interface atanh
  integer(8), parameter :: UPPER = -134217728_8            ! keeps 26 bits of the fraction
  real(8), parameter :: LN2 = 0.6931471805599453d0
  ! asinh(x) = x + x**3 * P(x**2), atanh(x) likewise, |x| < 1/2; acosh(1 + t) = sqrt(2 t) * (1 + t * P(t))
  ! error 2**(-53.8)
  real(8), parameter :: ASINH_C(0:13) = [ &
    -0.16666666666666666d0, 0.07499999999999996d0, -0.044642857142844924d0, &
    0.030381944443186405d0, -0.022372159023147643d0, 0.01735276222988207d0, &
    -0.013964797578999641d0, 0.01155113762253544d0, -0.009754919054752259d0, &
    0.008342249736045443d0, -0.00706550647837936d0, 0.005547136554853364d0, &
    -0.0034547414832955185d0, 0.0012013032716795711d0]
  ! error 2**(-53.9)
  real(8), parameter :: ATANH_C(0:14) = [ &
    0.3333333333333333d0, 0.19999999999999934d0, 0.14285714285734208d0, 0.11111111108774245d0, &
    0.09090909234076455d0, 0.07692302426298539d0, 0.0666679262425516d0, 0.05880296593962229d0, &
    0.05286736995315698d0, 0.0456935407180027d0, 0.05468265249637926d0, -0.005783645920519892d0, &
    0.16366841241041946d0, -0.18450627783481666d0, 0.22653799107253964d0]
  ! error 2**(-53.8)
  real(8), parameter :: ACOSH_C(0:13) = [ &
    -0.08333333333333333d0, 0.01874999999999999d0, -0.0055803571428556156d0, &
    0.0018988715276991503d0, -0.0006991299694733638d0, 0.00027113690984190733d0, &
    -0.0001090999810859347d0, 4.512163133802906d-05, -1.9052576278813006d-05, &
    8.146728257856878d-06, -3.4499543351461717d-06, 1.354281385462247d-06, &
    -4.217213724725975d-07, 7.332173289059882d-08]
contains
  elemental real(8) function asinh8(x) result(r)
    real(8), intent(in) :: x
    real(8) :: a, z, p
    integer :: i
    a = abs(x)
    if (a < 0.5d0) then
      z = a * a
      p = ASINH_C(13)
      do i = 12, 0, -1
        p = p * z + ASINH_C(i)
      end do
      r = x                                                ! also -0
      if (z > 0) r = x + x * (z * p)
    else if (a < 1.0d8) then
      r = log_sum(a, 1.0d0)
      if (x < 0) r = -r
    else if (x == x) then
      r = log(a) + LN2
      if (x < 0) r = -r
    else
      r = x
    end if
  end function asinh8

  elemental real(8) function log_sum(a, s) result(r)       ! log(a + sqrt(a**2 + s)), s = 1 or -1
    real(8), intent(in) :: a, s
    real(8) :: h, p, pl, u, ul, q, d, t
    h = transfer(iand(transfer(a, 0_8), UPPER), 0.0d0)
    p = h * h
    pl = (a - h) * (a + h)
    u = p + s
    ul = pl
    if (p > 1) ul = ((p - u) + s) + pl
    if (p <= 1) ul = ((s - u) + p) + pl
    q = sqrt(u + ul)
    h = transfer(iand(transfer(q, 0_8), UPPER), 0.0d0)
    d = (((u - h * h) - (q - h) * (q + h)) + ul) / (2 * q) ! q + d is better than q
    t = a + q
    if (a > q) then
      d = ((a - t) + q) + d
    else
      d = ((q - t) + a) + d
    end if
    r = log(t) + d / t
  end function log_sum

  elemental real(8) function acosh8(x) result(r)
    real(8), intent(in) :: x
    real(8) :: t, p, h
    integer :: i
    t = x - 1
    if (t < 0) then
      r = (t - t) / (t - t)
    else if (t < 0.5d0) then
      p = ACOSH_C(13)
      do i = 12, 0, -1
        p = p * t + ACOSH_C(i)
      end do
      r = sqrt(2 * t)
      if (r > 0) then
        h = transfer(iand(transfer(r, 0_8), UPPER), 0.0d0)
        r = r + (r * (t * p) + ((2 * t - h * h) - (r - h) * (r + h)) / (2 * r))
      end if
    else if (x < 1.0d8) then
      r = log_sum(x, -1.0d0)
    else
      r = log(x) + LN2
    end if
  end function acosh8

  elemental real(8) function atanh8(x) result(r)
    real(8), intent(in) :: x
    real(8) :: a, z, p, b, bl, c, h, g
    integer :: i
    a = abs(x)
    if (a < 0.5d0) then
      z = a * a
      p = ATANH_C(14)
      do i = 13, 0, -1
        p = p * z + ATANH_C(i)
      end do
      r = x + x * (z * p)
    else if (a <= 1) then                                  ! log(b / c) / 2
      b = 1 + a
      bl = (1 - b) + a
      c = 1 - a
      p = b / c
      if (c > 0) then
        h = transfer(iand(transfer(p, 0_8), UPPER), 0.0d0)
        g = transfer(iand(transfer(c, 0_8), UPPER), 0.0d0)
        z = (((b - h * g) - h * (c - g)) - (p - h) * g) - (p - h) * (c - g)
        r = 0.5d0 * (log(p) + (z + bl) / b)
      else
        r = p
      end if
      if (x < 0) r = -r
    else
      r = (x - x) / (x - x)
    end if
  end function atanh8

  elemental real(4) function asinh4(x)
    real(4), intent(in) :: x
    asinh4 = real(asinh8(real(x, kind=8)), kind=4)
  end function asinh4
  elemental real(4) function acosh4(x)
    real(4), intent(in) :: x
    acosh4 = real(acosh8(real(x, kind=8)), kind=4)
  end function acosh4
  elemental real(4) function atanh4(x)
    real(4), intent(in) :: x
    atanh4 = real(atanh8(real(x, kind=8)), kind=4)
  end function atanh4
end module enfor_inverse

!@! erf erfc erfc_scaled
module enfor_erf
  implicit none
  private
  public :: erf, erfc, erfc_scaled, erf8, erfc8, erfc_scaled8
  interface erf
    module procedure erf8, erf4
  end interface erf
  interface erfc
    module procedure erfc8, erfc4
  end interface erfc
  interface erfc_scaled
    module procedure erfc_scaled8, erfc_scaled4
  end interface erfc_scaled
  integer(8), parameter :: UPPER = -134217728_8
  ! erf(x) = x + x * P(x**2), |x| < 1/2
  ! error 2**(-52.0)
  real(8), parameter :: ERF_C(0:11) = [ &
    0.1283791670955126d0, -0.37612638903183754d0, 0.11283791670955126d0, &
    -0.026866170645131242d0, 0.005223977625441806d0, -0.0008548327023363943d0, &
    0.00012055332969230665d0, -1.4925649162903559d-05, 1.6462038363970583d-06, &
    -1.636264690374604d-07, 1.4721521176389801d-08, -1.0958654538847351d-09]
  ! exp(x**2) * erfc(x) for x = 0.5 j + 0.75 + t, |t| <= 1/4, j = 0 ... 10: polynomials of degree 16
  ! error 2**(-52.9)
  real(8), parameter :: ERFCX_LOW(0:10) = [ &
    -5.335681035462232d-17, 1.387401093925035d-19, 8.539813023973122d-18, -5.74762364596782d-18, &
    -1.2015846532739174d-17, -6.133416339501975d-19, -1.3715647344444334d-17, &
    -1.2917508513157319d-17, -3.1774786879972914d-18, 2.7634215791419046d-18, &
    -1.7756572733539565d-18]
  ! error 2**(-52.9)
  real(8), parameter :: ERFCX_C(0:186) = [ &
    0.5069376502931449d0, -0.3679726916557954d0, 0.2309581315512983d0, -0.1298360619948811d0, &
    0.06679054252756873d0, -0.03189726203968045d0, 0.01428919866593539d0, &
    -0.006051532297346454d0, 0.00243763736079733d0, -0.000938512054126988d0, &
    0.00034675066079882706d0, -0.0001233545973934497d0, 4.237254464835813d-05, &
    -1.4084645276562734d-05, 4.5426255554213065d-06, -1.4588542973779605d-06, &
    4.4454451280847605d-07, 0.3678229164523611d0, -0.20882187596460985d0, 0.1067955714965988d0, &
    -0.05021827439590757d0, 0.022011364250857167d0, -0.009081627632934334d0, &
    0.0035531099032296734d0, -0.001325782929696137d0, 0.00047397031028387064d0, &
    -0.00016296000869999388d0, 5.405405957265021d-05, -1.734409705014864d-05, &
    5.395664977346107d-06, -1.6303828320542595d-06, 4.795305443456919d-07, &
    -1.4031485200931462d-07, 3.922408309608484d-08, 0.2849722347374364d0, -0.1309763455144852d0, &
    0.05576363008708727d0, -0.022259995241388327d0, 0.008404319207328847d0, &
    -0.0030209746514251266d0, 0.0010392045224449497d0, -0.00034353335347152476d0, &
    0.00010950528846820173d0, -3.375535519702139d-05, 1.008668333949531d-05, &
    -2.927939850032396d-06, 8.271323942973121d-07, -2.277320169120606d-07, 6.1213492882116d-08, &
    -1.6362549794891085d-08, 4.203252864005789d-09, 0.23108725873039188d0, &
    -0.08848650280874916d0, 0.03199262741070626d0, -0.011002060756440047d0, &
    0.0036189953543580788d0, -0.0011437284836537463d0, 0.0003485354220457153d0, &
    -0.00010272108115752658d0, 2.9353247360423084d-05, -8.150283236731845d-06, &
    2.2030220108448712d-06, -5.806336125882134d-07, 1.4943285718295623d-07, &
    -3.759786489720716d-08, 9.26053261473567d-09, -2.2680351990437487d-09, &
    5.365508420509416d-10, 0.1936620962790687d0, -0.06323763756063484d0, 0.019758592987322864d0, &
    -0.005934337896997976d0, 0.0017195818852892143d0, -0.00048219508498105473d0, &
    0.00013118180053043775d0, -3.469860957783254d-05, 8.940156047865741d-06, &
    -2.247373431528987d-06, 5.519758215015345d-07, -1.3262546949361376d-07, &
    3.120931617856001d-08, -7.199476183350449d-09, 1.6298057582053538d-09, &
    -3.669133889101185d-10, 8.013902206303963d-11, 0.16633534842682188d0, &
    -0.047199402321170376d0, 0.012937290883018157d0, -0.003435471300907574d0, &
    0.0008860045775342717d0, -0.00022238256956847629d0, 5.442040881224122d-05, &
    -1.3004640265343539d-05, 3.0388319874715734d-06, -6.952080678604457d-07, &
    1.558811532555303d-07, -3.4289880955961794d-08, 7.4065101079795516d-09, &
    -1.5720314199587554d-09, 3.2814844145174636d-10, -6.81364441133302d-11, &
    1.3777656328084212d-11, 0.14558972127503855d0, -0.03645625753272353d0, &
    0.008878755527325298d0, -0.00210728287016911d0, 0.00048822238209556744d0, &
    -0.00011057957492429284d0, 2.451632537648977d-05, -5.326672789273719d-06, &
    1.1353256041789131d-06, -2.376003941061975d-07, 4.886482523025476d-08, &
    -9.883146202182635d-09, 1.9671718401076926d-09, -3.8556272742369653d-10, &
    7.446269418279498d-11, -1.430935018391223d-11, 2.686502033269297d-12, 0.12934527478598792d0, &
    -0.028944331414615332d0, 0.006331866273872749d0, -0.0013559331671040983d0, &
    0.00028457515684016577d0, -5.8595500213357555d-05, 1.1848093644465379d-05, &
    -2.3546006355371618d-06, 4.6026023585824097d-07, -8.855436291427086d-08, &
    1.678083868875493d-08, -3.133781714014225d-09, 5.770445508637667d-10, &
    -1.0481895833614604d-10, 1.8792564291020148d-11, -3.353670540724864d-12, &
    5.863257662090883d-13, 0.11630270721024731d0, -0.02350344859816315d0, 0.00466132636897234d0, &
    -0.0009080988970296905d0, 0.000173928304040655d0, -3.277578113463171d-05, &
    6.08111455038479d-06, -1.11156772008687d-06, 2.002919699930713d-07, -3.559574724756517d-08, &
    6.2424341120127346d-09, -1.0807609868557878d-09, 1.8480327410183386d-10, &
    -3.1221709748308134d-11, 5.213750411360302d-12, -8.669316772009475d-13, &
    1.415567016289125d-13, 0.1056127354688918d0, -0.01944544467214865d0, 0.003524150940111397d0, &
    -0.0006291014910425433d0, 0.00011068405606902238d0, -1.9204078672070307d-05, &
    3.287547680217758d-06, -5.555581002648853d-07, 9.271691345678626d-08, &
    -1.5287623247852302d-08, 2.4913782807332546d-09, -4.014340593801274d-10, &
    6.397492129452172d-11, -1.008686948239736d-11, 1.5739741373589013d-12, &
    -2.4464050375704217d-13, 3.7415477227157086d-14, 0.09669877816971392d0, &
    -0.016343218143802483d0, 0.002725273842849635d0, -0.00044859569827805586d0, &
    7.292428887540691d-05, -1.1712414897786438d-05, 1.8593010710449665d-06, &
    -2.9183821122225305d-07, 4.53078391292554d-08, -6.95958582858915d-09, &
    1.0580441228636084d-09, -1.5924220659977882d-10, 2.373357531854181d-11, &
    -3.5036707446368503d-12, 5.124527718244579d-13, -7.468171262479501d-14, &
    1.0728153256386503d-14]
  ! the same times x * sqrt(pi) is 1 + z * P(z), z = 1 / x**2, x >= 6
  real(8), parameter :: SQRT_PI_INV = 0.5641895835477563d0
  real(8), parameter :: SQRT_PI_LOW = 7.66772980658294d-18
  ! error 2**(-49.3)
  real(8), parameter :: ERFCX_T(0:9) = [ &
    -0.4999999999999945d0, 0.749999999985352d0, -1.8749999875218137d0, 6.562495085748429d0, &
    -29.530188314273857d0, 162.28390435701473d0, -1044.4063559276442d0, 7315.894775182611d0, &
    -46567.26352922101d0, 179669.5787869045d0]
contains
  elemental real(8) function small(x)                      ! (erf(x) - x) / x
    real(8), intent(in) :: x
    real(8) :: z, p
    integer :: i
    z = x * x
    p = ERF_C(11)
    do i = 10, 0, -1
      p = p * z + ERF_C(i)
    end do
    small = p
  end function small

  elemental subroutine scaled(x, h, l)                     ! h + l = exp(x**2) * erfc(x), x >= 1/2
    real(8), intent(in) :: x
    real(8), intent(out) :: h, l
    real(8) :: t, p, r
    integer :: i, j, k
    if (x < 6) then
      j = int(2 * x) - 1
      t = x - (0.5d0 * j + 0.75d0)
      k = 17 * j
      p = ERFCX_C(k + 16)
      do i = k + 15, k + 1, -1
        p = p * t + ERFCX_C(i)
      end do
      r = ERFCX_C(k)
      l = t * p + ERFCX_LOW(j)
    else
      t = 1 / x
      t = t * t
      p = ERFCX_T(9)
      do i = 8, 0, -1
        p = p * t + ERFCX_T(i)
      end do
      r = SQRT_PI_INV
      l = SQRT_PI_INV * (t * p) + SQRT_PI_LOW
    end if
    h = r + l
    l = (r - h) + l
    if (x < 6) return
    r = h                                                  ! (h + l) / x
    h = r / x
    l = l / x
    if (h > 0) l = l + remainder(r, h, x) / x
  end subroutine scaled

  elemental real(8) function remainder(a, q, b) result(r)  ! a - q * b, exact
    real(8), intent(in) :: a, q, b
    real(8) :: qh, bh
    qh = transfer(iand(transfer(q, 0_8), UPPER), 0.0d0)
    bh = transfer(iand(transfer(b, 0_8), UPPER), 0.0d0)
    r = (((a - qh * bh) - qh * (b - bh)) - (q - qh) * bh) - (q - qh) * (b - bh)
  end function remainder

  elemental real(8) function tail(x) result(r)             ! erfc(x), 1/2 <= x
    real(8), intent(in) :: x
    real(8) :: h, l, e, g, gl
    if (x > 28) then
      r = 0
      return
    end if
    call scaled(x, g, gl)
    h = transfer(iand(transfer(x, 0_8), UPPER), 0.0d0)
    l = (x - h) * (x + h)
    gl = gl - g * (l * (1 - 0.5d0 * l * (1 - l / 3)))      ! g * exp(-l)
    if (x < 26) then
      e = exp(-(h * h))
      r = e * g
      r = r + (e * gl - remainder(r, e, g))
    else                                                   ! the result may be denormal
      e = exp(-0.5d0 * (h * h))
      r = (e * (g + gl)) * e
    end if
  end function tail

  elemental real(8) function erf8(x) result(r)
    real(8), intent(in) :: x
    if (abs(x) < 0.5d0) then
      r = x + x * small(x)
    else if (x == x) then
      r = 1
      if (abs(x) < 6) r = 1 - tail(abs(x))
      if (x < 0) r = -r
    else
      r = x
    end if
  end function erf8

  elemental real(8) function erfc8(x) result(r)
    real(8), intent(in) :: x
    if (x >= 0.5d0) then
      r = tail(x)
    else if (x > 0.25d0) then
      r = 0.5d0 - ((x - 0.5d0) + x * small(x))
    else if (x > -0.5d0) then
      r = 1 - (x + x * small(x))
    else if (x == x) then
      r = 2
      if (x > -6) r = 2 - tail(-x)
    else
      r = x
    end if
  end function erfc8

  elemental real(8) function erfc_scaled8(x) result(r)
    real(8), intent(in) :: x
    real(8) :: h, l
    if (x >= 0.5d0) then
      call scaled(x, h, l)
      r = h + l
    else if (x < -27) then
      r = 1.0d300
      r = r * r
    else if (x == x) then
      h = transfer(iand(transfer(x, 0_8), UPPER), 0.0d0)
      l = (x - h) * (x + h)
      r = erfc8(x)
      r = exp(h * h) * (r + r * (l * (1 + 0.5d0 * l * (1 + l / 3))))
    else
      r = x
    end if
  end function erfc_scaled8

  elemental real(4) function erf4(x)
    real(4), intent(in) :: x
    erf4 = real(erf8(real(x, kind=8)), kind=4)
  end function erf4
  elemental real(4) function erfc4(x)
    real(4), intent(in) :: x
    erfc4 = real(erfc8(real(x, kind=8)), kind=4)
  end function erfc4
  elemental real(4) function erfc_scaled4(x)
    real(4), intent(in) :: x
    erfc_scaled4 = real(erfc_scaled8(real(x, kind=8)), kind=4)
  end function erfc_scaled4
end module enfor_erf

!@! sind cosd tand asind acosd atand atan2d sinpi cospi tanpi asinpi acospi atanpi atan2pi
! The trigonometric functions of Fortran 2023 with angles in degrees and in half turns. The multiples of 90 degrees are
! taken away exactly, and all that follows is calculated with about 60 bits and rounded once, so that sind(30) = 0.5,
! cosd(60) = 0.5, tand(45) = 1, sind(180) = 0. The inverse functions correct a first value with sine and cosine.
module enfor_degrees
  implicit none
  private
  public :: sind, cosd, tand, asind, acosd, atand, atan2d, &
    sinpi, cospi, tanpi, asinpi, acospi, atanpi, atan2pi
  public :: sind8, cosd8, tand8, asind8, acosd8, atand8, atan2d8, &
    sinpi8, cospi8, tanpi8, asinpi8, acospi8, atanpi8, atan2pi8
  interface sind
    module procedure sind8, sind4
  end interface sind
  interface cosd
    module procedure cosd8, cosd4
  end interface cosd
  interface tand
    module procedure tand8, tand4
  end interface tand
  interface asind
    module procedure asind8, asind4
  end interface asind
  interface acosd
    module procedure acosd8, acosd4
  end interface acosd
  interface atand
    module procedure atand8, atand4, atan2d8, atan2d4
  end interface atand
  interface atan2d
    module procedure atan2d8, atan2d4
  end interface atan2d
  interface sinpi
    module procedure sinpi8, sinpi4
  end interface sinpi
  interface cospi
    module procedure cospi8, cospi4
  end interface cospi
  interface tanpi
    module procedure tanpi8, tanpi4
  end interface tanpi
  interface asinpi
    module procedure asinpi8, asinpi4
  end interface asinpi
  interface acospi
    module procedure acospi8, acospi4
  end interface acospi
  interface atanpi
    module procedure atanpi8, atanpi4, atan2pi8, atan2pi4
  end interface atanpi
  interface atan2pi
    module procedure atan2pi8, atan2pi4
  end interface atan2pi
  integer(8), parameter :: UPPER = -134217728_8            ! keeps 26 bits of the fraction
  integer, parameter :: DEGREES = 1, HALVES = 2            ! the units
  real(8), parameter :: QUARTER(2) = [90.0d0, 0.5d0]       ! a quarter of a turn
  ! radians of a unit and units of a radian, in two parts
  real(8), parameter :: RAD_H(2) = [0.017453292519943295d0, 3.141592653589793d0]
  real(8), parameter :: RAD_L(2) = [2.9486522708701687d-19, 1.2246467991473532d-16]
  real(8), parameter :: UNIT_H(2) = [57.29577951308232d0, 0.3183098861837907d0]
  real(8), parameter :: UNIT_L(2) = [-1.9878495670576283d-15, -1.9678676675182486d-17]
  real(8), parameter :: LARGE = 1.6069380442589903d60      ! 2**200
  real(8), parameter :: SIXTH_H = -0.16666666666666666d0, SIXTH_L = -9.25185853854297d-18
  ! sin(x) = x - x**3 / 6 + x**5 * P(x**2), cos(x) = 1 - x**2 / 2 + x**4 * Q(x**2), |x| <= pi / 4; errors 2**(-74), 2**(-70)
  real(8), parameter :: SIN_C(0:6) = [ &
    0.008333333333333333d0, -0.0001984126984126984d0, 2.7557319223984486d-06, -2.5052108384076068d-08, &
    1.6059043204736984d-10, -7.647013519747852d-13, 2.7937467411906347d-15]
  real(8), parameter :: COS_C(0:6) = [ &
    0.041666666666666664d0, -0.0013888888888888887d0, 2.4801587301584632d-05, -2.755731922139249d-07, &
    2.0876755787492604d-09, -1.1470460319209511d-11, 4.745838412531023d-14]
contains
  elemental real(8) function rest(a, b, p) result(r)       ! a * b - p for p = a * b, exact
    real(8), intent(in) :: a, b, p
    real(8) :: ah, bh
    ah = transfer(iand(transfer(a, 0_8), UPPER), 0.0d0)
    bh = transfer(iand(transfer(b, 0_8), UPPER), 0.0d0)
    r = (((ah * bh - p) + ah * (b - bh)) + (a - ah) * bh) + (a - ah) * (b - bh)
  end function rest

  elemental real(8) function tiny_product(x, h, l) result(r)         ! x * (h + l) for very small x, also subnormal
    real(8), intent(in) :: x, h, l
    real(8) :: y
    y = x * LARGE
    r = y * h
    r = (r + (rest(y, h, r) + y * l)) / LARGE
  end function tiny_product

  ! s + sl = sin(r), c + cl = cos(r), r in units, at most an eighth of a turn
  elemental subroutine wave(r, u, s, sl, c, cl)
    real(8), intent(in) :: r
    integer, intent(in) :: u
    real(8), intent(out) :: s, sl, c, cl
    real(8) :: h, l, z, zl, q, ql, t, tl
    h = r * RAD_H(u)
    l = rest(r, RAD_H(u), h) + r * RAD_L(u)
    z = h * h
    zl = rest(h, h, z) + 2 * h * l
    q = z * h
    ql = rest(z, h, q) + (zl * h + z * l)
    t = q * SIXTH_H
    tl = rest(q, SIXTH_H, t) + (q * SIXTH_L + ql * SIXTH_H)
    q = q * z * (SIN_C(0) + z * (SIN_C(1) + z * (SIN_C(2) + z * (SIN_C(3) + z * (SIN_C(4) + z * (SIN_C(5) &
      + z * SIN_C(6)))))))
    q = q + (tl + l)
    s = h + t
    sl = ((h - s) + t) + q
    q = z * z * (COS_C(0) + z * (COS_C(1) + z * (COS_C(2) + z * (COS_C(3) + z * (COS_C(4) + z * (COS_C(5) &
      + z * COS_C(6)))))))
    q = q - 0.5d0 * zl
    c = 1 - 0.5d0 * z
    cl = ((1 - c) - 0.5d0 * z) + q
  end subroutine wave

  elemental subroutine turn(x, u, s, sl, c, cl)            ! the same for every x
    real(8), intent(in) :: x
    integer, intent(in) :: u
    real(8), intent(out) :: s, sl, c, cl
    real(8) :: r, h
    integer :: n
    sl = 0
    cl = 0
    if (.not. abs(x) <= huge(x)) then
      s = x - x
      c = s
      return
    end if
    r = mod(x, 4 * QUARTER(u))
    n = nint(r / QUARTER(u))
    r = r - n * QUARTER(u)
    if (r == 0) then
      s = sign(0.0d0, x)
      c = 1
    else if (abs(r) < 1.0d-100) then
      s = tiny_product(r, RAD_H(u), RAD_L(u))
      c = 1
    else
      call wave(r, u, s, sl, c, cl)
    end if
    n = iand(n, 3)
    if (iand(n, 1) /= 0) then                              ! sin(r + 90) = cos(r), cos(r + 90) = -sin(r)
      h = s
      s = c
      c = -h
      h = sl
      sl = cl
      cl = -h
    end if
    if (n >= 2) then
      s = -s
      sl = -sl
      c = -c
      cl = -cl
    end if
    if (r == 0) then                                       ! the signs of 0 as in IEEE 754
      if (s == 0) s = sign(0.0d0, x)
      if (c == 0) c = 0
    end if
  end subroutine turn

  elemental real(8) function sine(x, u) result(r)
    real(8), intent(in) :: x
    integer, intent(in) :: u
    real(8) :: s, sl, c, cl
    call turn(x, u, s, sl, c, cl)
    r = s
    if (sl /= 0) r = s + sl
  end function sine

  elemental real(8) function cosine(x, u) result(r)
    real(8), intent(in) :: x
    integer, intent(in) :: u
    real(8) :: s, sl, c, cl
    call turn(x, u, s, sl, c, cl)
    r = c
    if (cl /= 0) r = c + cl
  end function cosine

  elemental real(8) function tangent(x, u) result(r)
    real(8), intent(in) :: x
    integer, intent(in) :: u
    real(8) :: s, sl, c, cl, h, p
    call turn(x, u, s, sl, c, cl)
    if (sl == 0 .and. cl == 0) then
      r = s / c
      return
    end if
    h = c + cl
    cl = (c - h) + cl
    c = h
    h = s + sl
    sl = (s - h) + sl
    s = h
    r = s / c
    p = r * c                                              ! alone in a statement: rounded, also with FMA
    r = r + ((sl - r * cl) - rest(r, c, p) + (s - p)) / c
  end function tangent

  ! r + rl = arc sine of x + xl in units, 0 <= x < 0.71
  elemental subroutine arc(x, xl, u, r, rl)
    real(8), intent(in) :: x, xl
    integer, intent(in) :: u
    real(8), intent(out) :: r, rl
    real(8) :: s, sl, c, cl
    r = asin(x) * UNIT_H(u)
    call wave(r, u, s, sl, c, cl)
    rl = ((x - s) + (xl - sl)) / c * UNIT_H(u)
  end subroutine arc

  ! the same for sqrt((1 - x) / 2), 1/2 <= x <= 1: half of the arc cosine of x
  elemental subroutine half_arc(x, u, r, rl)
    real(8), intent(in) :: x
    integer, intent(in) :: u
    real(8), intent(out) :: r, rl
    real(8) :: t, h, l, p
    t = 0.5d0 * (1 - x)
    r = 0
    rl = 0
    if (t == 0) return
    h = sqrt(t)
    p = h * h
    l = ((t - p) - rest(h, h, p)) / (2 * h)
    call arc(h, l, u, r, rl)
  end subroutine half_arc

  elemental real(8) function together(a, b, bl) result(r)  ! a + (b + bl), |a| >= |b|
    real(8), intent(in) :: a, b, bl
    r = a + b
    r = r + (((a - r) + b) + bl)
  end function together

  elemental real(8) function arc_sine(x, u) result(r)
    real(8), intent(in) :: x
    integer, intent(in) :: u
    real(8) :: a, h, l
    a = abs(x)
    if (a < 1.0d-100) then
      r = x
      if (x /= 0) r = tiny_product(x, UNIT_H(u), UNIT_L(u))
      return
    else if (a <= 0.5d0) then
      call arc(a, 0.0d0, u, h, l)
      r = h + l
    else if (a <= 1) then
      call half_arc(a, u, h, l)
      r = together(QUARTER(u), -2 * h, -2 * l)
    else
      r = (x - x) / (x - x)
    end if
    r = sign(r, x)
  end function arc_sine

  elemental real(8) function arc_cosine(x, u) result(r)
    real(8), intent(in) :: x
    integer, intent(in) :: u
    real(8) :: a, h, l
    a = abs(x)
    if (a < 1.0d-100) then
      r = QUARTER(u)
    else if (a <= 0.5d0) then
      call arc(a, 0.0d0, u, h, l)
      if (x > 0) then
        r = together(QUARTER(u), -h, -l)
      else
        r = together(QUARTER(u), h, l)
      end if
    else if (a <= 1) then
      call half_arc(a, u, h, l)
      if (x > 0) then
        r = 2 * (h + l)
      else
        r = together(2 * QUARTER(u), -2 * h, -2 * l)
      end if
    else
      r = (x - x) / (x - x)
    end if
  end function arc_cosine

  elemental real(8) function arc_tangent(y, x, u) result(r)          ! of y / x, in the quadrant of the point (x, y)
    real(8), intent(in) :: y, x
    integer, intent(in) :: u
    real(8) :: a, b, h, l, q, ql, s, sl, c, cl, p
    a = abs(y)
    b = abs(x)
    if (a /= a .or. b /= b) then
      r = a + b
      return
    end if
    if (a > huge(a)) then                                  ! infinity
      a = 1
      if (b <= huge(b)) b = 0
    end if
    if (b > huge(b)) then
      b = 1
      if (abs(y) <= huge(a)) a = 0
    end if
    if (max(a, b) > 1.0d200) then
      a = a / LARGE
      b = b / LARGE
    else if (max(a, b) < 1.0d-200) then
      a = a * LARGE
      b = b * LARGE
    end if
    h = min(a, b)
    l = max(a, b)
    if (h == 0) then
      r = 0
      if (a > b) r = QUARTER(u)
      if (a <= b .and. sign(1.0d0, x) < 0) r = 2 * QUARTER(u)
      r = sign(r, y)
      return
    end if
    q = h / l
    if (q < 1.0d-60) then
      r = QUARTER(u)
      if (a < b .and. x < 0) r = 2 * r
      if (a < b .and. x > 0) then
        if (abs(y) < 1.0d50 .and. abs(x) < 1.0d200 .and. abs(x) > 1.0d-200) then
          h = abs(y) * LARGE
          l = abs(x)
        else if (h < 1.0d50) then
          h = h * LARGE
        else                                               ! the quotient is not small enough to lose digits
          h = h / l
          r = sign(h * UNIT_H(u), y)
          return
        end if
        q = h / l
        p = q * l
        ql = ((h - p) - rest(q, l, p)) / l
        p = q * UNIT_H(u)
        r = (p + (rest(q, UNIT_H(u), p) + (q * UNIT_L(u) + ql * UNIT_H(u)))) / LARGE
      end if
      r = sign(r, y)
      return
    end if
    p = q * l
    ql = ((h - p) - rest(q, l, p)) / l
    r = atan(q) * UNIT_H(u)
    call wave(r, u, s, sl, c, cl)
    p = q * c
    p = (((p - s) + rest(q, c, p)) + ((q * cl + ql * c) - sl)) * c * UNIT_H(u)
    if (a <= b) then
      if (x > 0) then
        r = r + p
      else
        r = together(2 * QUARTER(u), -r, -p)
      end if
    else if (x > 0) then
      r = together(QUARTER(u), -r, -p)
    else
      r = together(QUARTER(u), r, p)
    end if
    r = sign(r, y)
  end function arc_tangent

  elemental real(8) function sind8(x)
    real(8), intent(in) :: x
    sind8 = sine(x, DEGREES)
  end function sind8
  elemental real(4) function sind4(x)
    real(4), intent(in) :: x
    sind4 = real(sind8(real(x, kind=8)), kind=4)
  end function sind4
  elemental real(8) function cosd8(x)
    real(8), intent(in) :: x
    cosd8 = cosine(x, DEGREES)
  end function cosd8
  elemental real(4) function cosd4(x)
    real(4), intent(in) :: x
    cosd4 = real(cosd8(real(x, kind=8)), kind=4)
  end function cosd4
  elemental real(8) function tand8(x)
    real(8), intent(in) :: x
    tand8 = tangent(x, DEGREES)
  end function tand8
  elemental real(4) function tand4(x)
    real(4), intent(in) :: x
    tand4 = real(tand8(real(x, kind=8)), kind=4)
  end function tand4
  elemental real(8) function asind8(x)
    real(8), intent(in) :: x
    asind8 = arc_sine(x, DEGREES)
  end function asind8
  elemental real(4) function asind4(x)
    real(4), intent(in) :: x
    asind4 = real(asind8(real(x, kind=8)), kind=4)
  end function asind4
  elemental real(8) function acosd8(x)
    real(8), intent(in) :: x
    acosd8 = arc_cosine(x, DEGREES)
  end function acosd8
  elemental real(4) function acosd4(x)
    real(4), intent(in) :: x
    acosd4 = real(acosd8(real(x, kind=8)), kind=4)
  end function acosd4
  elemental real(8) function atand8(x)
    real(8), intent(in) :: x
    atand8 = arc_tangent(x, 1.0d0, DEGREES)
  end function atand8
  elemental real(4) function atand4(x)
    real(4), intent(in) :: x
    atand4 = real(atand8(real(x, kind=8)), kind=4)
  end function atand4
  elemental real(8) function atan2d8(y, x)
    real(8), intent(in) :: y, x
    atan2d8 = arc_tangent(y, x, DEGREES)
  end function atan2d8
  elemental real(4) function atan2d4(y, x)
    real(4), intent(in) :: y, x
    atan2d4 = real(atan2d8(real(y, kind=8), real(x, kind=8)), kind=4)
  end function atan2d4
  elemental real(8) function sinpi8(x)
    real(8), intent(in) :: x
    sinpi8 = sine(x, HALVES)
  end function sinpi8
  elemental real(4) function sinpi4(x)
    real(4), intent(in) :: x
    sinpi4 = real(sinpi8(real(x, kind=8)), kind=4)
  end function sinpi4
  elemental real(8) function cospi8(x)
    real(8), intent(in) :: x
    cospi8 = cosine(x, HALVES)
  end function cospi8
  elemental real(4) function cospi4(x)
    real(4), intent(in) :: x
    cospi4 = real(cospi8(real(x, kind=8)), kind=4)
  end function cospi4
  elemental real(8) function tanpi8(x)
    real(8), intent(in) :: x
    tanpi8 = tangent(x, HALVES)
  end function tanpi8
  elemental real(4) function tanpi4(x)
    real(4), intent(in) :: x
    tanpi4 = real(tanpi8(real(x, kind=8)), kind=4)
  end function tanpi4
  elemental real(8) function asinpi8(x)
    real(8), intent(in) :: x
    asinpi8 = arc_sine(x, HALVES)
  end function asinpi8
  elemental real(4) function asinpi4(x)
    real(4), intent(in) :: x
    asinpi4 = real(asinpi8(real(x, kind=8)), kind=4)
  end function asinpi4
  elemental real(8) function acospi8(x)
    real(8), intent(in) :: x
    acospi8 = arc_cosine(x, HALVES)
  end function acospi8
  elemental real(4) function acospi4(x)
    real(4), intent(in) :: x
    acospi4 = real(acospi8(real(x, kind=8)), kind=4)
  end function acospi4
  elemental real(8) function atanpi8(x)
    real(8), intent(in) :: x
    atanpi8 = arc_tangent(x, 1.0d0, HALVES)
  end function atanpi8
  elemental real(4) function atanpi4(x)
    real(4), intent(in) :: x
    atanpi4 = real(atanpi8(real(x, kind=8)), kind=4)
  end function atanpi4
  elemental real(8) function atan2pi8(y, x)
    real(8), intent(in) :: y, x
    atan2pi8 = arc_tangent(y, x, HALVES)
  end function atan2pi8
  elemental real(4) function atan2pi4(y, x)
    real(4), intent(in) :: y, x
    atan2pi4 = real(atan2pi8(real(y, kind=8), real(x, kind=8)), kind=4)
  end function atan2pi4
end module enfor_degrees

!@! gamma log_gamma
module enfor_gamma
  implicit none
  private
  public :: gamma, log_gamma, gamma8, log_gamma8
  interface gamma
    module procedure gamma8, gamma4
  end interface gamma
  interface log_gamma
    module procedure log_gamma8, log_gamma4
  end interface log_gamma
  integer(8), parameter :: UPPER = -134217728_8
  real(8), parameter :: PI = 3.141592653589793d0
  ! gamma(2 + t) = 1 + t * P(t), log(gamma(2 + t)) = t * P(t), |t| <= 1/2
  ! error 2**(-55.7)
  real(8), parameter :: GAMMA_C(0:19) = [ &
    0.42278433509846713d0, 0.4118403304264397d0, 0.0815769192470858d0, 0.07424901075351413d0, &
    -0.00026698206868206766d0, 0.011154045718099517d0, -0.0028526458243686085d0, &
    0.002103933342304082d0, -0.0009195737556751735d0, 0.0004903884092456326d0, &
    -0.00024094266875000244d0, 0.00012167442301820698d0, -6.078180215145502d-05, &
    3.0448012248631827d-05, -1.5296289519910945d-05, 7.652457677804413d-06, &
    -3.609421076900372d-06, 1.8051430716886604d-06, -1.3131191509664216d-06, &
    6.566145752712689d-07]
  ! error 2**(-55.2)
  real(8), parameter :: LOG2_C(0:19) = [ &
    0.42278433509846713d0, 0.3224670334241132d0, -0.06735230105319814d0, 0.02058080842778457d0, &
    -0.0073855510286681535d0, 0.002890510330738737d0, -0.0011927539120010226d0, &
    0.0005096695248853096d0, -0.00022315475074520367d0, 9.945750909889392d-05, &
    -4.4926351103833334d-05, 2.050726741605779d-05, -9.438458716242811d-06, &
    4.374374916915131d-06, -2.0449201467015115d-06, 9.578663334114758d-07, &
    -4.303558760359961d-07, 2.0304806751615227d-07, -1.3412819758517287d-07, &
    6.379047507619774d-08]
  ! log(gamma(1 + t)) = t * P(t), log(gamma(1.5 + t)) = P(t), |t| <= 1/4;
  ! log(gamma(0.625 + t)) = P(t), |t| <= 1/8
  ! error 2**(-55.5)
  real(8), parameter :: LOG1_C(0:19) = [ &
    -0.5772156649015329d0, 0.8224670334241132d0, -0.40068563438653176d0, 0.27058080842778487d0, &
    -0.2073855510284874d0, 0.16955717699722989d0, -0.1440498968069531d0, 0.1255096695611593d0, &
    -0.11133426192355116d0, 0.10009945374190689d0, -0.09095425132658988d0, &
    0.08335406432754498d0, -0.07692408371902587d0, 0.0714248883747205d0, -0.06685559490235758d0, &
    0.06267952792218533d0, -0.056348328950397764d0, 0.05319051602021362d0, &
    -0.07029484756388002d0, 0.0668720785318785d0]
  ! error 2**(-53.7)
  real(8), parameter :: LOG15_C(0:16) = [ &
    -0.12078223763524522d0, 0.03648997397857653d0, 0.46740110027233966d0, -0.1381327740390564d0, &
    0.058712126416770156d0, -0.028952081888204487d0, 0.01543548416961521d0, &
    -0.008622603998319755d0, 0.004965728853037259d0, -0.0029209667836465245d0, &
    0.0017450332606850476d0, -0.001055026249883388d0, 0.0006437726262611913d0, &
    -0.000393885373198391d0, 0.00024368309474267566d0, -0.00016921254148073332d0, &
    0.00010582129400058809d0]
  ! error 2**(-53.4)
  real(8), parameter :: LOG06_C(0:16) = [ &
    0.36082949548894017d0, -1.4527087645765664d0, 1.700591586520204d0, -1.4780968970271864d0, &
    1.682120211811205d0, -2.116891710738192d0, 2.8058632338872704d0, -3.8397550361990813d0, &
    5.371340731197471d0, -7.636880025069023d0, 10.995835880530656d0, -15.998571682353885d0, &
    23.46441502689599d0, -34.28736177690164d0, 50.9316728690353d0, -89.4986811942985d0, &
    134.3988253714759d0]
  ! log(gamma(x)) = (x - 1/2) * (log(x) - 1) + STIRLING + P(1/x**2) / x, x >= 12
  real(8), parameter :: STIRLING = 0.4189385332046727d0
  ! error 2**(-54.0)
  real(8), parameter :: STIRLING_C(0:5) = [ &
    0.08333333333333333d0, -0.0027777777777744607d0, 0.0007936507880654139d0, &
    -0.0005952346476959902d0, 0.0008407848911823467d0, -0.0017915184788386627d0]
contains
  elemental subroutine times(h, l, x, k)                   ! h + l = (h + l) * (x + k), k is an integer
    real(8), intent(inout) :: h, l
    real(8), intent(in) :: x, k
    real(8) :: s, e, hh, sh, p, q
    s = x + k
    e = x - (s - k)
    if (abs(x) > abs(k)) e = (x - s) + k
    hh = transfer(iand(transfer(h, 0_8), UPPER), 0.0d0)
    sh = transfer(iand(transfer(s, 0_8), UPPER), 0.0d0)
    p = h * s
    q = (((hh * sh - p) + hh * (s - sh)) + (h - hh) * sh) + (h - hh) * (s - sh)
    q = q + (l * s + h * e)
    h = p + q
    l = (p - h) + q
  end subroutine times

  ! h + l = gamma(x) * scale, x is neither an integer below 1 nor very small, -184 < x < 171.7;
  ! the argument is brought to 1.5 ... 2.5
  elemental subroutine parts(x, h, l, scale)
    real(8), intent(in) :: x
    real(8), intent(out) :: h, l, scale
    real(8) :: t, p, g, gl, dh, dl, qh, bh
    integer :: n, i
    scale = 1
    n = int(abs(x - 2) + 0.5d0)
    if (x < 2) n = -n                                      ! gamma(2 + n + t)
    t = x - (2 + n)
    p = GAMMA_C(19)
    do i = 18, 0, -1
      p = p * t + GAMMA_C(i)
    end do
    p = t * p
    h = 1 + p
    l = (1 - h) + p
    do i = 1, n
      call times(h, l, x, real(-i, kind=8))
    end do
    if (n >= 0) return
    dh = 1
    if (x < -100) dh = 6.2230152778611417d-61              ! 2**(-200)
    scale = dh
    dl = 0
    do i = -n - 1, 0, -1
      call times(dh, dl, x, real(i, kind=8))
    end do
    g = h
    gl = l
    h = g / dh
    qh = transfer(iand(transfer(h, 0_8), UPPER), 0.0d0)
    bh = transfer(iand(transfer(dh, 0_8), UPPER), 0.0d0)
    p = (((g - qh * bh) - qh * (dh - bh)) - (h - qh) * bh) - (h - qh) * (dh - bh)
    l = (p + (gl - h * dl)) / dh
  end subroutine parts

  elemental real(8) function gamma8(x) result(r)
    real(8), intent(in) :: x
    real(8) :: h, l, s
    if (x /= x) then
      r = x
    else if (x > 171.624376956302725d0) then
      r = 1.0d300
      r = r * r
    else if (abs(x) < 1.0d-17) then                        ! also infinity with the sign of zero
      r = 1 / x
    else if (x < 0 .and. .not. x > aint(x) .and. .not. x < aint(x)) then
      r = 0
      r = r / r
    else if (x < -184) then
      r = 0
      if (mod(aint(x), 2.0d0) >= 0) r = -r                 ! -184.5 lies above an odd number
    else
      call parts(x, h, l, s)
      r = (h + l) * s
    end if
  end function gamma8

  elemental real(8) function log_gamma8(x) result(r)
    real(8), intent(in) :: x
    real(8) :: t, u, h, l
    if (x /= x) then
      r = x
    else if (x > 0) then
      r = positive(x)
    else if (.not. x < aint(x)) then                       ! zero, negative integers, -infinity
      r = 1.0d300
      r = r * r
    else if (x > -1.0d-17) then
      r = -log(-x)
    else if (x > -20) then
      call parts(x, h, l, t)
      r = log(abs(h)) + l / h
    else                                                   ! pi / (|x| * |sin(pi x)| * gamma(|x|))
      t = -x
      u = t - 2 * aint(0.5d0 * t)
      if (u > 1) u = u - 1
      if (u > 0.5d0) u = 1 - u
      r = log(PI / (t * sin(PI * u))) - positive(t)
    end if
  end function log_gamma8

  elemental real(8) function positive(x) result(r)         ! log(gamma(x)), x > 0
    real(8), intent(in) :: x
    real(8) :: t, p, h, l, u
    integer :: i
    if (x < 0.25d0) then
      p = LOG1_C(19)
      do i = 18, 0, -1
        p = p * x + LOG1_C(i)
      end do
      r = x * p - log(x)
    else if (x < 0.5d0) then
      r = middle(x - 0.5d0) - log(x)
    else if (x < 0.75d0) then
      t = x - 0.625d0
      p = LOG06_C(16)
      do i = 15, 0, -1
        p = p * t + LOG06_C(i)
      end do
      r = p
    else if (x < 1.25d0) then
      t = x - 1
      p = LOG1_C(19)
      do i = 18, 0, -1
        p = p * t + LOG1_C(i)
      end do
      r = 0                                                ! not -0
      if (x /= 1) r = t * p
    else if (x < 1.75d0) then
      r = middle(x - 1.5d0)
    else if (x <= 2.5d0) then
      t = x - 2
      p = LOG2_C(19)
      do i = 18, 0, -1
        p = p * t + LOG2_C(i)
      end do
      r = t * p
    else if (x < 12) then
      call parts(x, h, l, t)
      r = log(h) + l / h
    else if (x < 1.0d17) then
      t = 1 / x
      l = t * t
      p = STIRLING_C(5)
      do i = 4, 0, -1
        p = p * l + STIRLING_C(i)
      end do
      p = STIRLING + t * p
      t = x - 0.5d0
      l = log(x)
      h = transfer(iand(transfer(t, 0_8), UPPER), 0.0d0)
      u = transfer(iand(transfer(l, 0_8), UPPER), 0.0d0)
      r = t * l
      p = p + (((h * u - r) + h * (l - u)) + (t - h) * u + (t - h) * (l - u))
      l = r - t
      r = l + (((r - l) - t) + p)
    else
      r = x * (log(x) - 1)
    end if
  end function positive

  elemental real(8) function middle(t) result(p)
    real(8), intent(in) :: t
    integer :: i
    p = LOG15_C(16)
    do i = 15, 0, -1
      p = p * t + LOG15_C(i)
    end do
  end function middle

  elemental real(4) function gamma4(x)
    real(4), intent(in) :: x
    gamma4 = real(gamma8(real(x, kind=8)), kind=4)
  end function gamma4
  elemental real(4) function log_gamma4(x)
    real(4), intent(in) :: x
    log_gamma4 = real(log_gamma8(real(x, kind=8)), kind=4)
  end function log_gamma4
end module enfor_gamma

!@! bessel_j0 bessel_j1 bessel_jn bessel_y0 bessel_y1 bessel_yn
module enfor_bessel
  implicit none
  private
  public :: bessel_j0, bessel_j1, bessel_jn, bessel_y0, bessel_y1, bessel_yn
  public :: bessel_j0_2, bessel_j1_2, bessel_jn_2, bessel_y0_2, bessel_y1_2, bessel_yn_2
!repeat j0 j1 y0 y1
  interface bessel_$T
    module procedure bessel_$T_1, bessel_$T_2
  end interface bessel_$T
!end repeat
!repeat j y
  interface bessel_$Tn
    module procedure bessel_$Tn_1, bessel_$Tn_2, bessel_$Tn_3, bessel_$Tn_4
  end interface bessel_$Tn
!end repeat
  ! The error is about 2**(-53) in absolute terms, so that few digits are right close to the zeros.
  ! x < 8: polynomials of degree 14 (17) in x - (j + 1/2) for j <= x < j + 1: j0(x), j1(x) / x, y0(x), y1(x)
  ! absolute error 2**(-54.2)
  real(8), parameter :: J0_C(0:119) = [ &
    0.9384698072408129d0, -0.2422684576748739d0, -0.22696644594553256d0, 0.030176735126251433d0, &
    0.014026844085229544d0, -0.0012551426981265595d0, -0.0003874393143801017d0, &
    2.6121075309863983d-05, 6.033202325268017d-06, -3.262825533872445d-07, &
    -6.019531627364327d-08, 2.7176226346856034d-09, 4.173427832736073d-10, &
    -1.6102822553124288d-11, -2.1189577469741826d-12, 0.5118276717359181d0, &
    -0.5579365079100996d0, -0.06993499989792586d0, 0.06720189885788164d0, &
    0.0032234398908918714d0, -0.0027480962214388297d0, -7.41034035166068d-05, &
    5.6609951869810776d-05, 1.0162343457254385d-06, -7.023196417236251d-07, &
    -9.23267827684869d-09, 5.821236854147276d-09, 5.955767431720969d-11, -3.436747607455437d-11, &
    -2.855868112251164d-13, -0.048383776468198d0, -0.49709410246427405d0, 0.1236107087269538d0, &
    0.05311174651473786d0, -0.009664612932858373d0, -0.002035125361761253d0, &
    0.00029237226481920167d0, 4.025737908283209d-05, -4.7744062526623745d-06, &
    -4.858539507376185d-07, 4.903469778394684d-08, 3.947496522804613d-09, &
    -3.4661621784987283d-10, -2.2957533175286323d-11, 1.7843150273714151d-12, &
    -0.3801277399872634d0, -0.1373775273623272d0, 0.20968923104539272d0, &
    0.0010567695987541749d0, -0.014429659706793687d0, 0.0002498090095380817d0, &
    0.0004114458489197239d0, -8.549131888852716d-06, -6.484500092747272d-06, &
    1.328734840751537d-07, 6.502263367262261d-08, -1.254065912263908d-09, &
    -4.5174816447255894d-10, 8.057325391542984d-12, 2.295313672735861d-12, &
    -0.32054250898512143d0, 0.23106043192337064d0, 0.13459787316774174d0, &
    -0.04657855286448198d0, -0.007732294174034642d0, 0.0022080257945219645d0, &
    0.00019387579099694314d0, -4.85891554339639d-05, -2.776183482899523d-06, &
    6.248492230297826d-07, 2.584985970999049d-08, -5.2941398044639604d-09, &
    -1.6931981084418848d-10, 3.171247365962174d-11, 8.201692123320383d-13, &
    -0.006843869417819197d0, 0.34143821542904335d0, -0.02761790305736707d0, &
    -0.053351354642801545d0, 0.004403370351086204d0, 0.0022781493452308315d0, &
    -0.0001686116116299645d0, -4.702672610815249d-05, 3.0958574612439138d-06, &
    5.785952637753838d-07, -3.40741551097897d-08, -4.7449419552252074d-09, &
    2.5200328380621833d-10, 2.772066944053999d-11, -1.3388169665678453d-12, &
    0.2600946055816064d0, 0.15384130140997185d0, -0.14188124905310873d0, -0.01775738637266637d0, &
    0.011900042240887592d0, 0.0005146429586249141d0, -0.00037158442132679566d0, &
    -6.843158623412617d-06, 6.142776243193951d-06, 4.898989941412486d-08, &
    -6.333857851988136d-08, -1.7811692113380021d-10, 4.4785561747688367d-10, &
    8.04697444025174d-15, -2.302346913910474d-12, 0.2663396578803784d0, -0.1352484275797055d0, &
    -0.12415326710154216d0, 0.0276585914971907d0, 0.009083006748517282d0, &
    -0.0015240951806910527d0, -0.0002563500559724111d0, 3.675018768699857d-05, &
    3.91895572325176d-06, -5.001657657024655d-07, -3.7968781776544315d-08, &
    4.398945214112816d-09, 2.552043684071436d-10, -2.704026397619825d-11, &
    -1.2581900231773719d-12]
  ! absolute error 2**(-55.0)
  real(8), parameter :: J1_C(0:119) = [ &
    0.4845369153497478d0, -0.06120804691736528d0, -0.058644316922778036d0, &
    0.005073881163719726d0, 0.002403664653826403d0, -0.00015805753509154802d0, &
    -4.9579984161912875d-05, 2.6287311186009033d-06, 6.156238106722497d-07, &
    -2.7341284492586258d-08, -5.1056851356992624d-09, 1.950722561847715d-10, &
    3.0281545429841004d-11, -1.011345979051676d-12, -1.343700665647866d-13, &
    0.3719576719400664d0, -0.1547251147628098d0, -0.031253721207223396d0, 0.01223997442910394d0, &
    0.0010003377853936557d0, -0.00037047824286267185d0, -1.7194280155573248d-05, &
    6.0429369264132865d-06, 1.8529329438218756d-07, -6.197767333734399d-08, &
    -1.3710159095441466d-09, 4.375431008540584d-10, 7.399400884630252d-12, &
    -2.249831307896603d-12, -3.032873119630159d-14, 0.1988376409857096d0, &
    -0.17842362337584688d0, 0.007635353532653327d0, 0.012409239279512067d0, &
    -0.0008934449882822475d0, -0.00034431544025318865d0, 2.5005514667403078d-05, &
    5.275894141666683d-06, -3.612834095922163d-07, -5.162542873601161d-08, &
    3.2810305193809372d-09, 3.513551425413888d-10, -2.0670401434060946d-11, &
    -1.754627346358367d-12, 9.573793090243314d-14, 0.039250722103522054d0, &
    -0.13103690976980215d0, 0.03653331456386846d0, 0.006052949789516083d0, &
    -0.0020862842392018743d0, -0.00010925452980471119d0, 4.831384372243183d-05, &
    1.0177591485864264d-06, -6.324630080806929d-07, -5.075238513643852d-09, &
    5.391460247716973d-09, 8.444640465454508d-12, -3.247260801578466d-11, 6.248791874138978d-14, &
    1.4539600682585027d-13, -0.05134676264963792d0, -0.04841088526352124d0, &
    0.04181034307932604d0, -0.0024180369740416595d0, -0.0019160204441263156d0, &
    0.0001672812662543641d0, 3.8409515953386905d-05, -3.6000106866216547d-06, &
    -4.496960904120556d-07, 4.248833090079835d-08, 3.499501922907259d-09, &
    -3.261421621969991d-10, -1.952414072346264d-11, 1.7712818192588376d-12, &
    8.18907460068743d-14, -0.062079675532553336d0, 0.021330087572234088d0, &
    0.025222541155667372d0, -0.007788367738184034d0, -0.0006549779978127898d0, &
    0.000303026848653195d0, 4.756406201772493d-06, -5.367866525766467d-06, &
    2.918346871258369d-08, 5.664692418738167d-08, -8.094708983816296d-10, &
    -4.0265012482344046d-10, 7.416661089656344d-12, 2.064737225104772d-12, &
    -4.2039070139760126d-14, -0.023667892524611052d0, 0.047296983173973614d0, &
    0.0009192578375423844d0, -0.007464527200168116d0, 0.0007525096010836234d0, &
    0.00022723029644264065d0, -2.7588951704450562d-05, -3.3158858833050187d-06, &
    4.4230412166065574d-07, 2.9397179767070283d-08, -4.221216587410175d-09, &
    -1.7739740040129988d-10, 2.7282690201001057d-11, 7.774212627336542d-13, &
    -1.2806601549761333d-13, 0.018033123677294066d0, 0.030703121403438702d0, &
    -0.015157186119334774d0, -0.0028233121166312473d0, 0.001392505069344898d0, &
    1.9412702198612198d-05, -3.688853546847478d-05, 7.382519575946197d-07, &
    5.017653344842794d-07, -1.6277001490361314d-08, -4.281583364178909d-09, &
    1.6254647556107597d-10, 2.539835023936367d-11, -1.0251185901809761d-12, &
    -1.1121401135681642d-13]
  ! absolute error 2**(-55.0)
  real(8), parameter :: Y0_C(0:107) = [ &
    0.4980703596152319d0, -0.1459181379667858d0, -0.21985155221425873d0, 0.049742079610584494d0, &
    0.008262276733566712d0, -0.0007340014909850578d0, -0.0006939697886978696d0, &
    0.00017672037510586784d0, -4.4216950647594144d-05, 1.7122520628793244d-05, &
    -6.4581763092703515d-06, 2.3535564980804717d-06, -8.663085676068345d-07, &
    3.2134417772888234d-07, -1.1827822822558474d-07, 4.426795794904018d-08, &
    -1.9821689352818618d-08, 7.482905951738915d-09, 0.1890219439208265d0, &
    -0.41018841788751187d0, -0.03591262654791155d0, 0.06620419166081483d0, &
    -0.0014275027176698d0, -0.0024708857254603354d0, 5.373437977050926d-06, &
    6.722557135785847d-05, -4.295787275558377d-06, 1.3598193631466801d-07, &
    -2.006502073603836d-07, 6.20386252024461d-08, -1.5023273339522836d-08, &
    3.9319958430156546d-09, -1.05484102924992d-09, 2.829920976155215d-10, &
    -8.288391699279136d-11, 2.2372142028716527d-11, -0.19470500862950454d0, &
    -0.3009973230696546d0, 0.13079665132249166d0, 0.038000235450110505d0, &
    -0.011659069017269489d0, -0.001280584517463079d0, 0.00034429768936429533d0, &
    2.6597791157347578d-05, -6.23828115640119d-06, -1.9980788753766456d-07, &
    4.360225539506967d-08, 5.610487080970469d-09, -1.1368285444512746d-09, &
    1.3511951576711226d-10, -2.8452903271171733d-11, 6.460777213488091d-12, &
    -1.4229139834457466d-12, 2.972555410736455d-13, -0.339480592881911d0, &
    0.023758238956389618d0, 0.1675804565358292d0, -0.013985198409743898d0, &
    -0.012417938851753865d0, 0.000982046875871128d0, 0.00034989509210673925d0, &
    -2.4153862689956507d-05, -5.5939305540622396d-06, 3.55966434717221d-07, &
    5.2701413213920036d-08, -2.700869683408116d-09, -4.3942029178997637d-10, &
    2.9638570392134336d-11, 1.0950477912836177d-13, 2.2072723122953218d-13, &
    -6.234702397175849d-14, 9.791444060321543d-15, -0.17324243491898234d0, &
    0.27409127395927546d0, 0.06553727330877768d0, -0.04796153689875433d0, &
    -0.0034414066458659147d0, 0.002317501714361385d0, 6.355454993768278d-05, &
    -5.095354686900978d-05, -6.425343197112467d-07, 6.597557717358972d-07, &
    2.8885511751207893d-09, -5.503123516179902d-09, -1.4747573516321274d-11, &
    3.4522092794388685d-11, -1.9881741315447175d-13, -1.250379522050685d-13, &
    -3.356771669067147d-15, 1.056509518197549d-15, 0.11731328614820863d0, 0.25912851048611624d0, &
    -0.07593187710651207d0, -0.0390455468081785d0, 0.007353005434292563d0, &
    0.001674169274794465d0, -0.00025758322586167716d0, -3.3765964648351344d-05, &
    4.552945683184067d-06, 4.063693277787569d-07, -4.932895337068764d-08, &
    -3.2337215810881965d-09, 3.5846275746298646d-10, 1.877198938896682d-11, &
    -1.9246841812327217d-12, -7.746762788319518d-14, 7.240670197514894d-15, &
    3.1546118008873353d-16]
  ! absolute error 2**(-54.6)
  real(8), parameter :: Y1_C(0:107) = [ &
    0.1459181379667858d0, 0.43970310442851757d0, -0.14922623883175315d0, -0.03304910693428977d0, &
    0.0036700074548943066d0, 0.004163818733603536d0, -0.001237042624649039d0, &
    0.0003537355662409303d0, -0.00015410270440068666d0, 6.458232668670888d-05, &
    -2.588894805958938d-05, 1.0391104177523275d-05, -4.178357889752534d-06, &
    1.6771513294546663d-06, -6.616874078981903d-07, 2.6525488801224425d-07, &
    -1.296983615457329d-07, 5.1951917925664827d-08, 0.41018841788751187d0, 0.0718252530958231d0, &
    -0.19861257498244447d0, 0.005710010870679151d0, 0.012354428627301631d0, &
    -3.224062785929077d-05, -0.0004705789995033601d0, 3.4366298121676586d-05, &
    -1.223837455119037d-06, 2.0065032706807066d-06, -6.824246156036444d-07, &
    1.8026952084651215d-07, -5.111727840731181d-08, 1.4812850998171936d-08, &
    -4.24136606212414d-09, 1.2161690715728742d-09, -3.8407734723566446d-10, &
    1.10037685626712d-10, 0.3009973230696546d0, -0.2615933026449833d0, -0.11400070635033152d0, &
    0.046636276069077956d0, 0.006402922587315394d0, -0.002065786136185741d0, &
    -0.0001861845381014198d0, 4.9906249250354446d-05, 1.7982709876119998d-06, &
    -4.3602254159195534d-07, -6.171535579175256d-08, 1.3641841812879139d-08, &
    -1.7565643930509826d-09, 3.988057218014227d-10, -9.68834637934608d-11, &
    2.163227169322846d-11, -5.083423901935994d-12, 1.1347514137247398d-12, &
    -0.023758238956389618d0, -0.3351609130716584d0, 0.041955595229231694d0, &
    0.04967175540701546d0, -0.00491023437935564d0, -0.002099370552640435d0, &
    0.00016907703882969581d0, 4.475144443247591d-05, -3.20369791245982d-06, &
    -5.270141318211034d-07, 2.9709566562157318d-08, 5.273040909508479d-09, &
    -3.853016425366622d-10, -1.5211002551033126d-12, -3.310308542736851d-12, &
    9.683686307521597d-13, -1.6709455082106102d-13, 2.9190737384603536d-14, &
    -0.27409127395927546d0, -0.13107454661755535d0, 0.143884610696263d0, 0.013765626583463659d0, &
    -0.011587508571806926d0, -0.00038132729962609666d0, 0.0003566748280830685d0, &
    5.1402745576888805d-06, -5.937801945623248d-06, -2.8885511735424595d-08, &
    6.053435867957471d-08, 1.7697075360190875d-10, -4.4878721445222803d-10, &
    2.7840374219579282d-12, 1.8755907146740472d-12, 5.226072965013545d-14, &
    -1.7983524574928463d-14, 1.4478567222113394d-15, -0.25912851048611624d0, &
    0.15186375421302414d0, 0.11713664042453549d0, -0.029412021737170252d0, &
    -0.008370846373972325d0, 0.001545499355170063d0, 0.00023636175253845943d0, &
    -3.642356546547294d-05, -3.657323950008812d-06, 4.932895337127248d-07, 3.55709373919727d-08, &
    -4.301553137194345d-09, -2.440358620695449d-10, 2.694579840986666d-11, &
    1.162014452609773d-12, -1.1638679901890075d-13, -5.362876843676115d-15, &
    5.360807124988617d-16]
  ! x < 2: y0 = 2/pi * log(x) * j0 + P(x**2), y1 = 2/pi * (log(x) * j1 - 1/x) + x * P(x**2)
  ! error 2**(-46.9)
  real(8), parameter :: Y0_R(0:10) = [ &
    -0.07380429510868723d0, 0.17760601686906713d0, -0.016073968025938426d0, &
    0.0005386026668616536d0, -9.495005205218833d-06, 1.035847603331135d-07, &
    -7.693079877845381d-10, 4.1435646581683456d-12, -1.693239098358039d-14, &
    5.424999638379075d-17, -1.3395968265342065d-19]
  ! error 2**(-52.6)
  real(8), parameter :: Y1_R(0:10) = [ &
    -0.19605709064623894d0, 0.05434868816051024d0, -0.0029553053360798338d0, &
    7.164268749973957d-05, -9.926740619423672d-07, 8.931879621086007d-09, &
    -5.648024541832634d-11, 2.6494810504658273d-13, -9.591349353387021d-16, &
    2.759071069396995d-18, -6.2046533219234396d-21]
  real(8), parameter :: TWO_BY_PI = 0.6366197723675814d0
  ! x >= 8: sqrt(2 / (pi x)) * (P * cos(w) - Q * sin(w)), w = x - n * pi/2 - pi/4; P and x * Q for n = 0, 1
  ! error 2**(-59.1)
  real(8), parameter :: AS0P(0:13) = [ &
    1.0d0, -0.07031249999997911d0, 0.11215209952095619d0, -0.5725012713052979d0, &
    6.073907435465604d0, -109.9430014868503d0, 3010.7855299884404d0, -111690.27029462074d0, &
    4851556.339231325d0, -208222664.9135103d0, 7571711868.782929d0, -204133649888.74274d0, &
    3498251961795.373d0, -28093510580533.15d0]
  ! error 2**(-53.0)
  real(8), parameter :: AS0Q(0:13) = [ &
    -0.12499999999999999d0, 0.07324218749980707d0, -0.2271080008912197d0, 1.7277261151633136d0, &
    -24.379277796288626d0, 550.6424419355116d0, -18000.307947539815d0, 764643.4807871648d0, &
    -36444169.22484078d0, 1656696025.0301042d0, -62349713918.79957d0, 1716522761644.9797d0, &
    -29811040134749.707d0, 241548580348559.47d0]
  ! error 2**(-59.0)
  real(8), parameter :: AS1P(0:13) = [ &
    1.0d0, 0.11718749999997798d0, -0.1441955565473835d0, 0.676592430609172d0, &
    -6.883772402826661d0, 121.51975156382319d0, -3273.5044677497917d0, 120114.40941177984d0, &
    -5181992.776755344d0, 221526294.40643543d0, -8037383400.4559355d0, 216402787154.10092d0, &
    -3705489245243.8477d0, 29741932458508.777d0]
  ! error 2**(-54.4)
  real(8), parameter :: AS1Q(0:13) = [ &
    0.375d0, -0.1025390624997969d0, 0.27757644567234496d0, -1.993530273380603d0, &
    27.24750981472987d0, -603.114479688749d0, 19447.614788438575d0, -818595.7745880188d0, &
    38794930.83057043d0, -1757768746.9866276d0, 66028840745.7809d0, -1815771929467.6133d0, &
    31512514822718.848d0, -255216003222015.1d0]
contains
  pure real(8) function value(c, first, degree, t) result(p)
    real(8), intent(in) :: c(0:), t
    integer, intent(in) :: first, degree
    integer :: i
    p = c(first + degree)
    do i = first + degree - 1, first, -1
      p = p * t + c(i)
    end do
  end function value

  elemental subroutine wave(n, x, j, y)                    ! both functions of order n = 0, 1 for x >= 8
    integer, intent(in) :: n
    real(8), intent(in) :: x
    real(8), intent(out) :: j, y
    real(8) :: z, p, q, s, c, a, b
    j = 0
    y = 0
    if (x > 1.0d300) return
    z = 1 / x
    z = z * z
    if (n == 0) then
      p = value(AS0P, 0, 13, z)
      q = value(AS0Q, 0, 13, z) / x
    else
      p = value(AS1P, 0, 13, z)
      q = value(AS1Q, 0, 13, z) / x
    end if
    s = sin(x)
    c = cos(x)
    a = c + s                                              ! sqrt(2) * cos(x - pi/4) and sin(x - pi/4)
    b = s - c
    z = sqrt(0.3183098861837907d0 / x)
    if (n == 0) then
      j = z * (p * a - q * b)
      y = z * (p * b + q * a)
    else
      j = z * (p * b + q * a)
      y = z * (q * b - p * a)
    end if
  end subroutine wave

  elemental real(8) function bessel_j0_2(x) result(r)
    real(8), intent(in) :: x
    real(8) :: a, b
    integer :: k
    a = abs(x)
    if (a < 8) then
      k = int(a)
      r = value(J0_C, 15 * k, 14, a - (k + 0.5d0))
    else if (a >= 8) then
      call wave(0, a, r, b)
    else
      r = x
    end if
  end function bessel_j0_2
  elemental real(8) function bessel_j1_2(x) result(r)
    real(8), intent(in) :: x
    real(8) :: a, b
    integer :: k
    a = abs(x)
    if (a < 8) then
      k = int(a)
      r = x * value(J1_C, 15 * k, 14, a - (k + 0.5d0))
    else if (a >= 8) then
      call wave(1, a, r, b)
      if (x < 0) r = -r
    else
      r = x
    end if
  end function bessel_j1_2
  elemental real(8) function bessel_y0_2(x) result(r)
    real(8), intent(in) :: x
    real(8) :: a
    integer :: k
    if (x < 0) then
      r = 0
      r = r / r
    else if (x < 2) then
      r = TWO_BY_PI * (log(x) * bessel_j0_2(x)) + value(Y0_R, 0, 10, x * x)
    else if (x < 8) then
      k = int(x)
      r = value(Y0_C, 18 * (k - 2), 17, x - (k + 0.5d0))
    else if (x >= 8) then
      call wave(0, x, a, r)
    else
      r = x
    end if
  end function bessel_y0_2
  elemental real(8) function bessel_y1_2(x) result(r)
    real(8), intent(in) :: x
    real(8) :: a
    integer :: k
    if (x < 0) then
      r = 0
      r = r / r
    else if (x < 1.0d-20) then
      r = -TWO_BY_PI / x
    else if (x < 2) then
      r = TWO_BY_PI * (log(x) * bessel_j1_2(x) - 1 / x) + x * value(Y1_R, 0, 10, x * x)
    else if (x < 8) then
      k = int(x)
      r = value(Y1_C, 18 * (k - 2), 17, x - (k + 0.5d0))
    else if (x >= 8) then
      call wave(1, x, a, r)
    else
      r = x
    end if
  end function bessel_y1_2

  elemental real(8) function bessel_jn_2(n, x) result(r)
    integer, intent(in) :: n
    real(8), intent(in) :: x
    real(8) :: a, f, g, h, s
    integer :: m, i
    m = abs(n)
    a = abs(x)
    if (m == 0) then
      r = bessel_j0_2(x)
      return
    else if (m == 1) then
      r = bessel_j1_2(a)
    else if (x /= x) then
      r = x
      return
    else if (a > m) then                                   ! j(i+1) = 2 i / x * j(i) - j(i-1)
      f = bessel_j0_2(a)
      r = bessel_j1_2(a)
      do i = 1, m - 1
        g = (2 * i / a) * r - f
        f = r
        r = g
      end do
    else if (a < 1.0d-8) then                              ! (x/2)**n / n!
      r = 1
      do i = 1, m
        r = r * (0.5d0 * a / i)
      end do
    else                                                   ! downwards; j0 + 2 j2 + 2 j4 + ... = 1
      f = 0
      g = 1.0d-250
      s = 0
      r = 0
      i = 2 * ((m + int(sqrt(160.0d0 * m))) / 2)
      do while (i > 0)
        h = (2 * i / a) * g - f
        f = g
        g = h
        i = i - 1
        if (abs(g) > 1.0d200) then
          f = f * 1.0d-250
          g = g * 1.0d-250
          s = s * 1.0d-250
          r = r * 1.0d-250
        end if
        if (mod(i, 2) == 0 .and. i > 0) s = s + 2 * g
        if (i == m) r = g
      end do
      r = r / (s + g)
    end if
    if (mod(m, 2) == 1 .and. ((n < 0) .neqv. (x < 0))) r = -r
  end function bessel_jn_2
  elemental real(8) function bessel_yn_2(n, x) result(r)
    integer, intent(in) :: n
    real(8), intent(in) :: x
    real(8) :: f, g
    integer :: m, i
    m = abs(n)
    f = bessel_y0_2(x)
    r = f
    if (m == 0) return
    r = bessel_y1_2(x)
    do i = 1, m - 1
      if (.not. abs(r) <= huge(r)) exit
      g = (2 * i / x) * r - f
      f = r
      r = g
    end do
    if (n < 0 .and. mod(m, 2) == 1) r = -r
  end function bessel_yn_2

!repeat j0 j1 y0 y1
  elemental real(4) function bessel_$T_1(x) result(r)
    real(4), intent(in) :: x
    r = real(bessel_$T_2(real(x, kind=8)), kind=4)
  end function bessel_$T_1
!end repeat
!repeat j y
  elemental real(4) function bessel_$Tn_1(n, x) result(r)
    integer, intent(in) :: n
    real(4), intent(in) :: x
    r = real(bessel_$Tn_2(n, real(x, kind=8)), kind=4)
  end function bessel_$Tn_1
  pure function bessel_$Tn_3(n1, n2, x) result(r)          ! orders n1 to n2
    integer, intent(in) :: n1, n2
    real(4), intent(in) :: x
    real(4) :: r(max(0, n2 - n1 + 1))
    integer :: i
    do i = 1, n2 - n1 + 1
      r(i) = bessel_$Tn_1(n1 + i - 1, x)
    end do
  end function bessel_$Tn_3
  pure function bessel_$Tn_4(n1, n2, x) result(r)
    integer, intent(in) :: n1, n2
    real(8), intent(in) :: x
    real(8) :: r(max(0, n2 - n1 + 1))
    integer :: i
    do i = 1, n2 - n1 + 1
      r(i) = bessel_$Tn_2(n1 + i - 1, x)
    end do
  end function bessel_$Tn_4
!end repeat
end module enfor_bessel

!@! leadz trailz popcnt poppar shifta ishftc dshiftl dshiftr
module enfor_bits
  implicit none
  private
  public :: leadz, trailz, popcnt, poppar, shifta, ishftc, dshiftl, dshiftr
!repeat integer(4) integer(8)
  public :: leadz$N, trailz$N, popcnt$N, poppar$N, shifta$N, ishftc$N, dshiftl$N, dshiftr$N
!end repeat
  interface leadz
    module procedure leadz1, leadz2
  end interface leadz
  interface trailz
    module procedure trailz1, trailz2
  end interface trailz
  interface popcnt
    module procedure popcnt1, popcnt2
  end interface popcnt
  interface poppar
    module procedure poppar1, poppar2
  end interface poppar
  interface shifta
    module procedure shifta1, shifta2
  end interface shifta
  interface ishftc
    module procedure ishftc1, ishftc2
  end interface ishftc
  interface dshiftl
    module procedure dshiftl1, dshiftl2
  end interface dshiftl
  interface dshiftr
    module procedure dshiftr1, dshiftr2
  end interface dshiftr
contains
  elemental integer function popcnt1(i) result(n)
    integer(4), intent(in) :: i
    n = i - iand(ishft(i, -1), 1431655765)                 ! 5555...
    n = iand(n, 858993459) + iand(ishft(n, -2), 858993459) ! 3333...
    n = iand(n + ishft(n, -4), 252645135)                  ! 0F0F...
    n = n + ishft(n, -8)
    n = iand(n + ishft(n, -16), 63)
  end function popcnt1
  elemental integer function popcnt2(i) result(n)
    integer(8), intent(in) :: i
    n = popcnt1(int(ishft(ishft(i, 33), -33), kind=4)) + popcnt1(int(ishft(ishft(i, 2), -33), kind=4)) + &
        int(ishft(i, -62) - ishft(i, -63))
  end function popcnt2
!repeat integer(4) integer(8)
  elemental integer function leadz$N(i) result(n)
    $T, intent(in) :: i
    $T :: k
    integer :: s
    k = i
    n = 32 * $N
    s = 16 * $N
    do while (s > 0)                                       ! is there a bit in the upper half?
      if (ishft(k, -s) /= 0) then
        k = ishft(k, -s)
        n = n - s
      end if
      s = s / 2
    end do
    if (k /= 0) n = n - 1
  end function leadz$N
  elemental integer function trailz$N(i) result(n)
    $T, intent(in) :: i
    $T :: k
    integer :: s
    k = i
    n = 32 * $N
    s = 16 * $N
    do while (s > 0)
      if (ishft(k, s) /= 0) then
        k = ishft(k, s)
        n = n - s
      end if
      s = s / 2
    end do
    if (k /= 0) n = n - 1
  end function trailz$N
  elemental integer function poppar$N(i)
    $T, intent(in) :: i
    poppar$N = iand(popcnt$N(i), 1)
  end function poppar$N
  elemental $T function shifta$N(i, shift) result(r)
    $T, intent(in) :: i
    integer, intent(in) :: shift
    r = ishft(i, -shift)
    if (i < 0) r = not(ishft(not(i), -shift))
  end function shifta$N
  elemental $T function ishftc$N(i, shift, size) result(r) ! the lowest size bits are rotated
    $T, intent(in) :: i
    integer, intent(in) :: shift
    integer, intent(in), optional :: size
    $T :: m
    integer :: s, k
    s = 32 * $N
    if (present(size)) s = size
    m = -1
    m = not(ishft(m, s))
    k = modulo(shift, s)
    r = iand(i, m)
    r = ior(iand(i, not(m)), iand(ior(ishft(r, k), ishft(r, k - s)), m))
  end function ishftc$N
  elemental $T function dshiftl$N(i, j, shift) result(r)
    $T, intent(in) :: i, j
    integer, intent(in) :: shift
    r = ior(ishft(i, shift), ishft(j, shift - 32 * $N))
  end function dshiftl$N
  elemental $T function dshiftr$N(i, j, shift) result(r)
    $T, intent(in) :: i, j
    integer, intent(in) :: shift
    r = ior(ishft(i, 32 * $N - shift), ishft(j, -shift))
  end function dshiftr$N
!end repeat
end module enfor_bits

!@! exponent fraction scale set_exponent nearest spacing rrspacing
module enfor_model
  implicit none
  private
  public :: exponent, fraction, scale, set_exponent, nearest, spacing, rrspacing
!repeat real(4) real(8)
  public :: exponent$N, fraction$N, scale$N, set_exponent$N, spacing$N, rrspacing$N
!end repeat
  public :: nearest11, nearest12, nearest21, nearest22
  interface exponent
    module procedure exponent1, exponent2
  end interface exponent
  interface fraction
    module procedure fraction1, fraction2
  end interface fraction
  interface scale
    module procedure scale1, scale2
  end interface scale
  interface set_exponent
    module procedure set_exponent1, set_exponent2
  end interface set_exponent
  interface nearest
    module procedure nearest11, nearest12, nearest21, nearest22
  end interface nearest
  interface spacing
    module procedure spacing1, spacing2
  end interface spacing
  interface rrspacing
    module procedure rrspacing1, rrspacing2
  end interface rrspacing
  integer(8), parameter :: ONE = 4607182418800017408_8     ! the bits of 1.0d0
contains
  elemental subroutine split(x, f, e)                      ! x = f * 2**e, 1/2 <= |f| < 1
    real(8), intent(in) :: x
    real(8), intent(out) :: f
    integer, intent(out) :: e
    integer(8) :: n
    integer :: k
    f = x
    e = 0
    if (.not. abs(x) > 0) return
    k = 0
    if (abs(x) < 2.2250738585072014d-308) then
      f = x * 18014398509481984.0d0                        ! 2**54
      k = -54
    end if
    n = transfer(f, 0_8)
    e = int(ishft(ishft(n, 1), -53))
    if (e == 2047) then                                    ! infinity or not a number
      e = huge(e)
      f = x - x
      return
    end if
    f = transfer(n - ishft(int(e - 1022, kind=8), 52), 0.0d0)
    e = e - 1022 + k
  end subroutine split
  elemental real(8) function power(k)                      ! 2**k, -1022 <= k <= 1023
    integer, intent(in) :: k
    power = transfer(ONE + ishft(int(k, kind=8), 52), 0.0d0)
  end function power
  elemental real(8) function shifted(x, i) result(r)       ! x * 2**i, one rounding
    real(8), intent(in) :: x
    integer, intent(in) :: i
    integer :: k
    r = x
    k = max(-3000, min(3000, i))
    do while (k > 1000)
      r = r * power(1000)
      k = k - 1000
    end do
    if (k < -1000) then                                    ! only the last step may round
      r = r * power(max(-1000, k + 1000))
      k = k - max(-1000, k + 1000)
    end if
    do while (k < -1000)
      r = r * power(-1000)
      k = k + 1000
    end do
    r = r * power(k)
  end function shifted

!repeat real(4) real(8)
  elemental integer function exponent$N(x) result(e)
    $T, intent(in) :: x
    real(8) :: f
    call split(real(x, kind=8), f, e)
  end function exponent$N
  elemental $T function fraction$N(x) result(r)
    $T, intent(in) :: x
    real(8) :: f
    integer :: e
    call split(real(x, kind=8), f, e)
    r = real(f, kind=kind(r))
  end function fraction$N
  elemental $T function scale$N(x, i) result(r)
    $T, intent(in) :: x
    integer, intent(in) :: i
    r = real(shifted(real(x, kind=8), i), kind=kind(r))
  end function scale$N
  elemental $T function set_exponent$N(x, i) result(r)
    $T, intent(in) :: x
    integer, intent(in) :: i
    real(8) :: f
    integer :: e
    call split(real(x, kind=8), f, e)
    r = real(shifted(f, i), kind=kind(r))
  end function set_exponent$N
  elemental $T function spacing$N(x) result(r)
    $T, intent(in) :: x
    real(8) :: f
    integer :: e
    call split(real(x, kind=8), f, e)
    r = tiny(r)
    if (f /= f) r = real(f, kind=kind(r))
    if (abs(x) >= tiny(r)) r = max(r, real(shifted(1.0d0, e - 29 * $N + 5), kind=kind(r)))
  end function spacing$N
  elemental $T function rrspacing$N(x) result(r)
    $T, intent(in) :: x
    real(8) :: f
    integer :: e
    call split(real(x, kind=8), f, e)
    r = real(shifted(abs(f), 29 * $N - 5), kind=kind(r))
  end function rrspacing$N
!end repeat

  elemental real(4) function next4(x, up) result(r)
    real(4), intent(in) :: x
    logical, intent(in) :: up
    integer(4) :: n
    n = transfer(x, 0)
    if (x == 0) then
      r = transfer(1, 0.0)
      if (.not. up) r = -r
    else if (x /= x .or. (up .and. x > huge(x)) .or. (.not. up .and. x < -huge(x))) then
      r = x
    else if ((x > 0) .eqv. up) then
      r = transfer(n + 1, 0.0)
    else
      r = transfer(n - 1, 0.0)
    end if
  end function next4
  elemental real(8) function next8(x, up) result(r)
    real(8), intent(in) :: x
    logical, intent(in) :: up
    integer(8) :: n
    n = transfer(x, 0_8)
    if (x == 0) then
      r = transfer(1_8, 0.0d0)
      if (.not. up) r = -r
    else if (x /= x .or. (up .and. x > huge(x)) .or. (.not. up .and. x < -huge(x))) then
      r = x
    else if ((x > 0) .eqv. up) then
      r = transfer(n + 1, 0.0d0)
    else
      r = transfer(n - 1, 0.0d0)
    end if
  end function next8
!repeat real(4) real(8)
  elemental real(4) function nearest1$N(x, s) result(r)
    real(4), intent(in) :: x
    $T, intent(in) :: s
    r = next4(x, sign(1.0, real(s, kind=4)) > 0)
  end function nearest1$N
  elemental real(8) function nearest2$N(x, s) result(r)
    real(8), intent(in) :: x
    $T, intent(in) :: s
    r = next8(x, sign(1.0, real(s, kind=4)) > 0)
  end function nearest2$N
!end repeat
end module enfor_model

!@ mvbits
module enfor_mvbits
  implicit none
  private
  public :: mvbits
  interface mvbits
    module procedure mvbits1, mvbits2
  end interface mvbits
contains
!repeat integer(4) integer(8)
  elemental subroutine mvbits$N(from, frompos, len, to, topos)
    $T, intent(in) :: from
    integer, intent(in) :: frompos, len, topos
    $T, intent(inout) :: to
    $T :: m
    m = -1
    m = not(ishft(m, len))
    to = ior(iand(to, not(ishft(m, topos))), ishft(iand(ishft(from, -frompos), m), topos))
  end subroutine mvbits$N
!end repeat
end module enfor_mvbits

!@ merge_bits out_of_range
module enfor_merge_bits
  implicit none
  private
  public :: merge_bits, out_of_range
!repeat integer(4):1 integer(8):2
  interface merge_bits
    module procedure merge_bits$2
  end interface merge_bits
!end repeat
!repeat real(4):1 real(8):2
  interface out_of_range
    module procedure out$2_i4, out$2_i8, out$2_r4, out$2_r8
  end interface out_of_range
!end repeat
  interface out_of_range
    module procedure out3, out4
  end interface out_of_range
contains
!repeat integer(4):1 integer(8):2
  elemental $1 function merge_bits$2(i, j, mask) result(r)
    $1, intent(in) :: i, j, mask
    r = ior(iand(i, mask), iand(j, not(mask)))
  end function merge_bits$2
!end repeat
  elemental logical function outside(x, limit, round)      ! limit: 2**31 or 2**63
    real(8), intent(in) :: x, limit
    logical, intent(in), optional :: round
    real(8) :: y
    y = x
    if (abs(x) < 1.0d10) y = aint(x)
    if (present(round)) then
      if (round .and. abs(x) < 1.0d10) y = anint(x)
    end if
    outside = .not. (y >= -limit .and. y < limit)
  end function outside
!repeat real(4):1 real(8):2
  elemental logical function out$2_i4(x, mold, round)
    $1, intent(in) :: x
    integer(4), intent(in) :: mold
    logical, intent(in), optional :: round
    out$2_i4 = outside(real(x, kind=8), 2147483648.0d0, round) .and. mold == mold
  end function out$2_i4
  elemental logical function out$2_i8(x, mold, round)
    $1, intent(in) :: x
    integer(8), intent(in) :: mold
    logical, intent(in), optional :: round
    out$2_i8 = outside(real(x, kind=8), 9223372036854775808.0d0, round) .and. mold == mold
  end function out$2_i8
  elemental logical function out$2_r4(x, mold)
    $1, intent(in) :: x
    real(4), intent(in) :: mold
    real(8) :: y                                           ! infinity is a value of the type of mold
    y = abs(real(x, kind=8))
    out$2_r4 = y > real(huge(mold), kind=8) .and. y <= huge(y)
  end function out$2_r4
  elemental logical function out$2_r8(x, mold)
    $1, intent(in) :: x
    real(8), intent(in) :: mold
    out$2_r8 = x > x .and. mold > mold
  end function out$2_r8
!end repeat
  elemental logical function out3(x, mold)
    integer(8), intent(in) :: x
    integer(4), intent(in) :: mold
    out3 = x > 2147483647_8 .or. x < -2147483648_8 .and. mold == mold
  end function out3
  elemental logical function out4(x, mold)
    integer(4), intent(in) :: x
    integer(4), intent(in) :: mold
    out4 = x < x .and. mold < mold
  end function out4
end module enfor_merge_bits

!@ size lbound ubound pick_dimension
module enfor_pick
  implicit none
  private
  public :: pick_dimension
  interface pick_dimension
    module procedure pick
  end interface pick_dimension
contains
  pure integer($IX) function pick(values, dim)             ! size(array, dim) for a variable dim
    integer($IX), intent(in) :: values(:)
    integer, intent(in) :: dim
    if (dim < 1 .or. dim > size(values)) error stop 'Runtime error: dim is out of range'
    pick = values(dim)
  end function pick
end module enfor_pick

! In the following modules the names of the procedures end with the rank of the array and d if there is dim.
! Generic names with _ at the end: the compiler does the simple cases itself, see library_form

!@ iall iany iparity
module enfor_iall
  implicit none
  private
  public :: iall, iany, iparity
!repeat iall:4:iand:-1 iall:8:iand:-1 iany:4:ior:0 iany:8:ior:0 iparity:4:ieor:0 iparity:8:ieor:0
  interface $1
    module procedure $1$2_1, $1$2_2, $1$2_3, $1$2_1d, $1$2_2d, $1$2_3d
  end interface $1
!end repeat
contains
!repeat iall:4:iand:-1 iall:8:iand:-1 iany:4:ior:0 iany:8:ior:0 iparity:4:ieor:0 iparity:8:ieor:0
  pure integer($2) function $1$2_1(array, mask) result(r)
    integer($2), intent(in) :: array(:)
    logical, intent(in), optional :: mask(:)
    integer($IX) :: i
    r = $4
    if (present(mask)) then
      do i = 1, size(array, kind=$IX)
        if (mask(i)) r = $3(r, array(i))
      end do
    else
      do i = 1, size(array, kind=$IX)
        r = $3(r, array(i))
      end do
    end if
  end function $1$2_1
  pure integer($2) function $1$2_1d(array, dim, mask) result(r)
    integer($2), intent(in) :: array(:)
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:)
    if (dim /= 1) error stop 'Runtime error: dim is out of range'
    r = $1$2_1(array, mask)
  end function $1$2_1d
  pure integer($2) function $1$2_2(array, mask) result(r)
    integer($2), intent(in) :: array(:,:)
    logical, intent(in), optional :: mask(:,:)
    integer :: j
    r = $4
    do j = 1, size(array, dim=2)
      if (present(mask)) then
        r = $3(r, $1$2_1(array(:,j), mask(:,j)))
      else
        r = $3(r, $1$2_1(array(:,j)))
      end if
    end do
  end function $1$2_2
  pure integer($2) function $1$2_3(array, mask) result(r)
    integer($2), intent(in) :: array(:,:,:)
    logical, intent(in), optional :: mask(:,:,:)
    integer :: j
    r = $4
    do j = 1, size(array, dim=3)
      if (present(mask)) then
        r = $3(r, $1$2_2(array(:,:,j), mask(:,:,j)))
      else
        r = $3(r, $1$2_2(array(:,:,j)))
      end if
    end do
  end function $1$2_3
  pure function $1$2_2d(array, dim, mask) result(r)
    integer($2), intent(in) :: array(:,:)
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:,:)
    integer($2) :: r(merge(size(array, dim=2), size(array, dim=1), dim == 1))
    integer :: j
    if (dim < 1 .or. dim > 2) error stop 'Runtime error: dim is out of range'
    do j = 1, size(r)
      if (dim == 1) then
        if (present(mask)) then
          r(j) = $1$2_1(array(:,j), mask(:,j))
        else
          r(j) = $1$2_1(array(:,j))
        end if
      else if (present(mask)) then
        r(j) = $1$2_1(array(j,:), mask(j,:))
      else
        r(j) = $1$2_1(array(j,:))
      end if
    end do
  end function $1$2_2d
  pure function $1$2_3d(array, dim, mask) result(r)
    integer($2), intent(in) :: array(:,:,:)
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:,:,:)
    integer($2) :: r(merge(size(array, dim=2), size(array, dim=1), dim == 1), &
      merge(size(array, dim=2), size(array, dim=3), dim == 3))
    integer :: j
    if (dim < 1 .or. dim > 3) error stop 'Runtime error: dim is out of range'
    do j = 1, size(r, dim=2)
      if (dim == 3) then
        if (present(mask)) then
          r(:,j) = $1$2_2d(array(:,j,:), 2, mask(:,j,:))
        else
          r(:,j) = $1$2_2d(array(:,j,:), 2)
        end if
      else if (present(mask)) then
        r(:,j) = $1$2_2d(array(:,:,j), dim, mask(:,:,j))
      else
        r(:,j) = $1$2_2d(array(:,:,j), dim)
      end if
    end do
  end function $1$2_3d
!end repeat
end module enfor_iall

!@ parity norm2 norm2_
module enfor_parity
  implicit none
  private
  public :: parity, norm2_
  interface parity
    module procedure parity1, parity2, parity3, parity1d, parity2d
  end interface parity
  interface norm2_
    module procedure norm4_1d, norm4_2d, norm4_3d, norm8_1d, norm8_2d, norm8_3d
  end interface norm2_
contains
  pure logical function parity1(mask)
    logical, intent(in) :: mask(:)
    parity1 = iand(count(mask, kind=$IX), 1_$IX) == 1
  end function parity1
  pure logical function parity2(mask)
    logical, intent(in) :: mask(:,:)
    parity2 = iand(count(mask, kind=$IX), 1_$IX) == 1
  end function parity2
  pure logical function parity3(mask)
    logical, intent(in) :: mask(:,:,:)
    parity3 = iand(count(mask, kind=$IX), 1_$IX) == 1
  end function parity3
  pure logical function parity1d(mask, dim)
    logical, intent(in) :: mask(:)
    integer, intent(in) :: dim
    if (dim /= 1) error stop 'Runtime error: dim is out of range'
    parity1d = iand(count(mask, kind=$IX), 1_$IX) == 1
  end function parity1d
  pure function parity2d(mask, dim) result(r)
    logical, intent(in) :: mask(:,:)
    integer, intent(in) :: dim
    logical :: r(merge(size(mask, dim=2), size(mask, dim=1), dim == 1))
    if (dim < 1 .or. dim > 2) error stop 'Runtime error: dim is out of range'
    if (dim == 1) then
      r = mod(count(mask, dim=1), 2) == 1
    else
      r = mod(count(mask, dim=2), 2) == 1
    end if
  end function parity2d
!repeat 4 8
  pure real($T) function norm$T_1d(x, dim)
    real($T), intent(in) :: x(:)
    integer, intent(in) :: dim
    if (dim /= 1) error stop 'Runtime error: dim is out of range'
    norm$T_1d = norm2(x)
  end function norm$T_1d
  pure function norm$T_2d(x, dim) result(r)
    real($T), intent(in) :: x(:,:)
    integer, intent(in) :: dim
    real($T) :: r(merge(size(x, dim=2), size(x, dim=1), dim == 1))
    if (dim < 1 .or. dim > 2) error stop 'Runtime error: dim is out of range'
    if (dim == 1) then
      r = sqrt(sum(x**2, dim=1))
    else
      r = sqrt(sum(x**2, dim=2))
    end if
  end function norm$T_2d
  pure function norm$T_3d(x, dim) result(r)
    real($T), intent(in) :: x(:,:,:)
    integer, intent(in) :: dim
    real($T) :: r(merge(size(x, dim=2), size(x, dim=1), dim == 1), merge(size(x, dim=2), size(x, dim=3), dim == 3))
    if (dim < 1 .or. dim > 3) error stop 'Runtime error: dim is out of range'
    if (dim == 1) then
      r = sqrt(sum(x**2, dim=1))
    else if (dim == 2) then
      r = sqrt(sum(x**2, dim=2))
    else
      r = sqrt(sum(x**2, dim=3))
    end if
  end function norm$T_3d
!end repeat
end module enfor_parity

!@ sum_ product_ maxval_ minval_ count_ any_ all_
module enfor_reduction                                    ! for a variable dim
  implicit none
  private
  public :: sum_, product_, maxval_, minval_, count_, any_, all_
!repeat sum:1 sum:2 sum:3 sum:4 sum:5 sum:6 product:1 product:2 product:3 product:4 product:5 product:6
!and maxval:1 maxval:2 maxval:3 maxval:4 minval:1 minval:2 minval:3 minval:4 count:1 any:1 all:1
  interface $1_
    module procedure $1$2_2, $1$2_3
  end interface $1_
!end repeat
contains
!repeat sum:1:integer(4) sum:2:integer(8) sum:3:real(4) sum:4:real(8) sum:5:complex(4) sum:6:complex(8)
!and product:1:integer(4) product:2:integer(8) product:3:real(4) product:4:real(8) product:5:complex(4)
!and product:6:complex(8) maxval:1:integer(4) maxval:2:integer(8) maxval:3:real(4) maxval:4:real(8)
!and minval:1:integer(4) minval:2:integer(8) minval:3:real(4) minval:4:real(8)
  pure function $1$2_2(array, dim, mask) result(r)
    $3, intent(in) :: array(:,:)
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:,:)
    $3 :: r(merge(size(array, dim=2), size(array, dim=1), dim == 1))
    if (dim < 1 .or. dim > 2) error stop 'Runtime error: dim is out of range'
    if (present(mask)) then
      if (dim == 1) r = $1(array, dim=1, mask=mask)
      if (dim == 2) r = $1(array, dim=2, mask=mask)
    else
      if (dim == 1) r = $1(array, dim=1)
      if (dim == 2) r = $1(array, dim=2)
    end if
  end function $1$2_2
  pure function $1$2_3(array, dim, mask) result(r)
    $3, intent(in) :: array(:,:,:)
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:,:,:)
    $3 :: r(merge(size(array, dim=2), size(array, dim=1), dim == 1), &
            merge(size(array, dim=2), size(array, dim=3), dim == 3))
    if (dim < 1 .or. dim > 3) error stop 'Runtime error: dim is out of range'
    if (present(mask)) then
      if (dim == 1) r = $1(array, dim=1, mask=mask)
      if (dim == 2) r = $1(array, dim=2, mask=mask)
      if (dim == 3) r = $1(array, dim=3, mask=mask)
    else
      if (dim == 1) r = $1(array, dim=1)
      if (dim == 2) r = $1(array, dim=2)
      if (dim == 3) r = $1(array, dim=3)
    end if
  end function $1$2_3
!end repeat
!repeat count:1:integer any:1:logical all:1:logical
  pure function $1$2_2(mask, dim) result(r)
    logical, intent(in) :: mask(:,:)
    integer, intent(in) :: dim
    $3 :: r(merge(size(mask, dim=2), size(mask, dim=1), dim == 1))
    if (dim < 1 .or. dim > 2) error stop 'Runtime error: dim is out of range'
    if (dim == 1) r = $1(mask, dim=1)
    if (dim == 2) r = $1(mask, dim=2)
  end function $1$2_2
  pure function $1$2_3(mask, dim) result(r)
    logical, intent(in) :: mask(:,:,:)
    integer, intent(in) :: dim
    $3 :: r(merge(size(mask, dim=2), size(mask, dim=1), dim == 1), &
            merge(size(mask, dim=2), size(mask, dim=3), dim == 3))
    if (dim < 1 .or. dim > 3) error stop 'Runtime error: dim is out of range'
    if (dim == 1) r = $1(mask, dim=1)
    if (dim == 2) r = $1(mask, dim=2)
    if (dim == 3) r = $1(mask, dim=3)
  end function $1$2_3
!end repeat
end module enfor_reduction

!@ maxloc minloc maxloc_ minloc_
module enfor_maxloc
  implicit none
  private
  public :: maxloc_, minloc_
!repeat a:b:c:1 a:b:c:2 a:b:c:3 a:b:c:4
  interface maxloc_
    module procedure max$4_1, max$4_2, max$4_3, max$4_1d, max$4_2d, max$4_3d
  end interface maxloc_
  interface minloc_
    module procedure min$4_1, min$4_2, min$4_3, min$4_1d, min$4_2d, min$4_3d
  end interface minloc_
!end repeat
contains
!repeat max:>:integer(4):1 max:>:integer(8):2 max:>:real(4):3 max:>:real(8):4
!and min:<:integer(4):1 min:<:integer(8):2 min:<:real(4):3 min:<:real(8):4
  pure integer($IX) function $1$4_0(array, mask, back) result(k)
    $3, intent(in) :: array(:)
    logical, intent(in), optional :: mask(:), back
    $3 :: v
    logical :: last
    integer($IX) :: i
    last = .false.
    if (present(back)) last = back
    k = 0
    v = 0
    do i = 1, size(array, kind=$IX)
      if (present(mask)) then
        if (.not. mask(i)) cycle
      end if
      if (k > 0) then                                      ! v /= v: not a number
        if (.not. (array(i) $2 v .or. (last .and. .not. v $2 array(i)) .or. (v /= v .and. .not. last))) cycle
        if (array(i) /= array(i)) cycle
      end if
      k = i
      v = array(i)
    end do
  end function $1$4_0
  pure function $1$4_1(array, mask, back) result(r)
    $3, intent(in) :: array(:)
    logical, intent(in), optional :: mask(:), back
    integer($IX) :: r(1)
    r(1) = $1$4_0(array, mask, back)
  end function $1$4_1
  pure integer($IX) function $1$4_1d(array, dim, mask, back) result(r)
    $3, intent(in) :: array(:)
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:), back
    if (dim /= 1) error stop 'Runtime error: dim is out of range'
    r = $1$4_0(array, mask, back)
  end function $1$4_1d
  pure function $1$4_2(array, mask, back) result(r)
    $3, intent(in) :: array(:,:)
    logical, intent(in), optional :: mask(:,:), back
    integer :: r(2), k(size(array, dim=2)), j
    $3 :: v(size(array, dim=2))
    k = $1$4_2d(array, 1, mask, back)
    v = 0
    do j = 1, size(k)
      if (k(j) > 0) v(j) = array(k(j), j)
    end do
    r = 0
    j = $1$4_0(v, k > 0, back)
    if (j > 0) r = [k(j), j]
  end function $1$4_2
  pure function $1$4_3(array, mask, back) result(r)
    $3, intent(in) :: array(:,:,:)
    logical, intent(in), optional :: mask(:,:,:), back
    integer :: r(3), k(2, size(array, dim=3)), j
    $3 :: v(size(array, dim=3))
    v = 0
    do j = 1, size(array, dim=3)
      if (present(mask)) then
        k(:,j) = $1$4_2(array(:,:,j), mask(:,:,j), back)
      else
        k(:,j) = $1$4_2(array(:,:,j), back=back)
      end if
      if (k(1,j) > 0) v(j) = array(k(1,j), k(2,j), j)
    end do
    r = 0
    j = $1$4_0(v, k(1,:) > 0, back)
    if (j > 0) r = [k(1,j), k(2,j), j]
  end function $1$4_3
  pure function $1$4_2d(array, dim, mask, back) result(r)
    $3, intent(in) :: array(:,:)
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:,:), back
    integer :: r(merge(size(array, dim=2), size(array, dim=1), dim == 1)), j
    if (dim < 1 .or. dim > 2) error stop 'Runtime error: dim is out of range'
    do j = 1, size(r)
      if (dim == 1) then
        if (present(mask)) then
          r(j) = $1$4_0(array(:,j), mask(:,j), back)
        else
          r(j) = $1$4_0(array(:,j), back=back)
        end if
      else if (present(mask)) then
        r(j) = $1$4_0(array(j,:), mask(j,:), back)
      else
        r(j) = $1$4_0(array(j,:), back=back)
      end if
    end do
  end function $1$4_2d
  pure function $1$4_3d(array, dim, mask, back) result(r)
    $3, intent(in) :: array(:,:,:)
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:,:,:), back
    integer :: r(merge(size(array, dim=2), size(array, dim=1), dim == 1), &
      merge(size(array, dim=2), size(array, dim=3), dim == 3)), j
    if (dim < 1 .or. dim > 3) error stop 'Runtime error: dim is out of range'
    do j = 1, size(r, dim=2)
      if (dim == 3) then
        if (present(mask)) then
          r(:,j) = $1$4_2d(array(:,j,:), 2, mask(:,j,:), back)
        else
          r(:,j) = $1$4_2d(array(:,j,:), 2, back=back)
        end if
      else if (present(mask)) then
        r(:,j) = $1$4_2d(array(:,:,j), dim, mask(:,:,j), back)
      else
        r(:,j) = $1$4_2d(array(:,:,j), dim, back=back)
      end if
    end do
  end function $1$4_3d
!end repeat
end module enfor_maxloc

!@ findloc findloc_
module enfor_findloc
  implicit none
  private
  public :: findloc_
!repeat integer(4):1 integer(8):2 real(4):3 real(8):4
  interface findloc_
    module procedure find$2_1, find$2_2, find$2_3, find$2_1d, find$2_2d, find$2_3d
  end interface findloc_
!end repeat
contains
!repeat integer(4):1 integer(8):2 real(4):3 real(8):4
  pure integer($IX) function find$2_0(array, value, mask, back) result(k)
    $1, intent(in) :: array(:), value
    logical, intent(in), optional :: mask(:), back
    logical :: last
    integer($IX) :: i
    last = .false.
    if (present(back)) last = back
    k = 0
    do i = 1, size(array, kind=$IX)
      if (array(i) /= value) cycle
      if (present(mask)) then
        if (.not. mask(i)) cycle
      end if
      k = i
      if (.not. last) exit
    end do
  end function find$2_0
  pure function find$2_1(array, value, mask, back) result(r)
    $1, intent(in) :: array(:), value
    logical, intent(in), optional :: mask(:), back
    integer($IX) :: r(1)
    r(1) = find$2_0(array, value, mask, back)
  end function find$2_1
  pure integer($IX) function find$2_1d(array, value, dim, mask, back) result(r)
    $1, intent(in) :: array(:), value
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:), back
    if (dim /= 1) error stop 'Runtime error: dim is out of range'
    r = find$2_0(array, value, mask, back)
  end function find$2_1d
  pure function find$2_2(array, value, mask, back) result(r)
    $1, intent(in) :: array(:,:), value
    logical, intent(in), optional :: mask(:,:), back
    integer :: r(2), k, j
    logical :: last
    last = .false.
    if (present(back)) last = back
    r = 0
    do j = 1, size(array, dim=2)
      if (present(mask)) then
        k = find$2_0(array(:,j), value, mask(:,j), back)
      else
        k = find$2_0(array(:,j), value, back=back)
      end if
      if (k == 0) cycle
      r = [k, j]
      if (.not. last) exit
    end do
  end function find$2_2
  pure function find$2_3(array, value, mask, back) result(r)
    $1, intent(in) :: array(:,:,:), value
    logical, intent(in), optional :: mask(:,:,:), back
    integer :: r(3), k(2), j
    logical :: last
    last = .false.
    if (present(back)) last = back
    r = 0
    do j = 1, size(array, dim=3)
      if (present(mask)) then
        k = find$2_2(array(:,:,j), value, mask(:,:,j), back)
      else
        k = find$2_2(array(:,:,j), value, back=back)
      end if
      if (k(1) == 0) cycle
      r = [k(1), k(2), j]
      if (.not. last) exit
    end do
  end function find$2_3
  pure function find$2_2d(array, value, dim, mask, back) result(r)
    $1, intent(in) :: array(:,:), value
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:,:), back
    integer :: r(merge(size(array, dim=2), size(array, dim=1), dim == 1)), j
    if (dim < 1 .or. dim > 2) error stop 'Runtime error: dim is out of range'
    do j = 1, size(r)
      if (dim == 1) then
        if (present(mask)) then
          r(j) = find$2_0(array(:,j), value, mask(:,j), back)
        else
          r(j) = find$2_0(array(:,j), value, back=back)
        end if
      else if (present(mask)) then
        r(j) = find$2_0(array(j,:), value, mask(j,:), back)
      else
        r(j) = find$2_0(array(j,:), value, back=back)
      end if
    end do
  end function find$2_2d
  pure function find$2_3d(array, value, dim, mask, back) result(r)
    $1, intent(in) :: array(:,:,:), value
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:,:,:), back
    integer :: r(merge(size(array, dim=2), size(array, dim=1), dim == 1), &
      merge(size(array, dim=2), size(array, dim=3), dim == 3)), j
    if (dim < 1 .or. dim > 3) error stop 'Runtime error: dim is out of range'
    do j = 1, size(r, dim=2)
      if (dim == 3) then
        if (present(mask)) then
          r(:,j) = find$2_2d(array(:,j,:), value, 2, mask(:,j,:), back)
        else
          r(:,j) = find$2_2d(array(:,j,:), value, 2, back=back)
        end if
      else if (present(mask)) then
        r(:,j) = find$2_2d(array(:,:,j), value, dim, mask(:,:,j), back)
      else
        r(:,j) = find$2_2d(array(:,:,j), value, dim, back=back)
      end if
    end do
  end function find$2_3d
!end repeat
end module enfor_findloc

!@ cshift eoshift
module enfor_shift
  implicit none
  private
  public :: cshift, eoshift
!repeat integer(4):1:0 integer(8):2:0 real(4):3:0 real(8):4:0 logical:5:.false. complex(4):6:0 complex(8):7:0
  interface cshift
    module procedure cshift$2_1, cshift$2_2, cshift$2_3, cshift$2_2a
  end interface cshift
  interface eoshift
    module procedure eoshift$2_1, eoshift$2_2, eoshift$2_3, eoshift$2_2a
  end interface eoshift
!end repeat
contains
!repeat integer(4):1:0 integer(8):2:0 real(4):3:0 real(8):4:0 logical:5:.false. complex(4):6:0 complex(8):7:0
  pure function cshift$2_1(array, shift, dim) result(r)
    $1, intent(in) :: array(:)
    integer($IX), intent(in) :: shift
    integer, intent(in), optional :: dim
    $1 :: r(size(array, kind=$IX))
    integer($IX) :: i, k, n
    if (present(dim)) then
      if (dim /= 1) error stop 'Runtime error: dim is out of range'
    end if
    n = size(array, kind=$IX)
    k = modulo(shift, max(1_$IX, n))
    do i = 1, n - k
      r(i) = array(i + k)
    end do
    do i = n - k + 1, n
      r(i) = array(i + k - n)
    end do
  end function cshift$2_1
  pure function cshift$2_2(array, shift, dim) result(r)
    $1, intent(in) :: array(:,:)
    integer($IX), intent(in) :: shift
    integer, intent(in), optional :: dim
    $1 :: r(size(array, dim=1), size(array, dim=2))
    integer :: j, d
    d = 1
    if (present(dim)) d = dim
    if (d < 1 .or. d > 2) error stop 'Runtime error: dim is out of range'
    if (d == 1) then
      do j = 1, size(array, dim=2)
        r(:,j) = cshift$2_1(array(:,j), shift)
      end do
    else
      do j = 1, size(array, dim=1)
        r(j,:) = cshift$2_1(array(j,:), shift)
      end do
    end if
  end function cshift$2_2
  pure function cshift$2_2a(array, shift, dim) result(r)   ! another shift for every row or column
    $1, intent(in) :: array(:,:)
    integer($IX), intent(in) :: shift(:)
    integer, intent(in), optional :: dim
    $1 :: r(size(array, dim=1), size(array, dim=2))
    integer :: j, d
    d = 1
    if (present(dim)) d = dim
    if (d < 1 .or. d > 2) error stop 'Runtime error: dim is out of range'
    if (d == 1) then
      do j = 1, size(array, dim=2)
        r(:,j) = cshift$2_1(array(:,j), shift(j))
      end do
    else
      do j = 1, size(array, dim=1)
        r(j,:) = cshift$2_1(array(j,:), shift(j))
      end do
    end if
  end function cshift$2_2a
  pure function cshift$2_3(array, shift, dim) result(r)
    $1, intent(in) :: array(:,:,:)
    integer($IX), intent(in) :: shift
    integer, intent(in), optional :: dim
    $1 :: r(size(array, dim=1), size(array, dim=2), size(array, dim=3))
    integer :: j, d
    d = 1
    if (present(dim)) d = dim
    if (d < 1 .or. d > 3) error stop 'Runtime error: dim is out of range'
    if (d < 3) then
      do j = 1, size(array, dim=3)
        r(:,:,j) = cshift$2_2(array(:,:,j), shift, d)
      end do
    else
      do j = 1, size(array, dim=2)
        r(:,j,:) = cshift$2_2(array(:,j,:), shift, 2)
      end do
    end if
  end function cshift$2_3
  pure function eoshift$2_1(array, shift, boundary, dim) result(r)
    $1, intent(in) :: array(:)
    integer($IX), intent(in) :: shift
    $1, intent(in), optional :: boundary
    integer, intent(in), optional :: dim
    $1 :: r(size(array, kind=$IX))
    integer($IX) :: i
    if (present(dim)) then
      if (dim /= 1) error stop 'Runtime error: dim is out of range'
    end if
    r = $3
    if (present(boundary)) r = boundary
    if (abs(shift) >= size(array, kind=$IX)) return
    do i = max(1_$IX, 1 - shift), min(size(array, kind=$IX), size(array, kind=$IX) - shift)
      r(i) = array(i + shift)
    end do
  end function eoshift$2_1
  pure function eoshift$2_2(array, shift, boundary, dim) result(r)
    $1, intent(in) :: array(:,:)
    integer($IX), intent(in) :: shift
    $1, intent(in), optional :: boundary
    integer, intent(in), optional :: dim
    $1 :: r(size(array, dim=1), size(array, dim=2))
    integer :: j, d
    d = 1
    if (present(dim)) d = dim
    if (d < 1 .or. d > 2) error stop 'Runtime error: dim is out of range'
    if (d == 1) then
      do j = 1, size(array, dim=2)
        r(:,j) = eoshift$2_1(array(:,j), shift, boundary)
      end do
    else
      do j = 1, size(array, dim=1)
        r(j,:) = eoshift$2_1(array(j,:), shift, boundary)
      end do
    end if
  end function eoshift$2_2
  pure function eoshift$2_2a(array, shift, boundary, dim) result(r)
    $1, intent(in) :: array(:,:)
    integer($IX), intent(in) :: shift(:)
    $1, intent(in), optional :: boundary
    integer, intent(in), optional :: dim
    $1 :: r(size(array, dim=1), size(array, dim=2))
    integer :: j, d
    d = 1
    if (present(dim)) d = dim
    if (d < 1 .or. d > 2) error stop 'Runtime error: dim is out of range'
    if (d == 1) then
      do j = 1, size(array, dim=2)
        r(:,j) = eoshift$2_1(array(:,j), shift(j), boundary)
      end do
    else
      do j = 1, size(array, dim=1)
        r(j,:) = eoshift$2_1(array(j,:), shift(j), boundary)
      end do
    end if
  end function eoshift$2_2a
  pure function eoshift$2_3(array, shift, boundary, dim) result(r)
    $1, intent(in) :: array(:,:,:)
    integer($IX), intent(in) :: shift
    $1, intent(in), optional :: boundary
    integer, intent(in), optional :: dim
    $1 :: r(size(array, dim=1), size(array, dim=2), size(array, dim=3))
    integer :: j, d
    d = 1
    if (present(dim)) d = dim
    if (d < 1 .or. d > 3) error stop 'Runtime error: dim is out of range'
    if (d < 3) then
      do j = 1, size(array, dim=3)
        r(:,:,j) = eoshift$2_2(array(:,:,j), shift, boundary, d)
      end do
    else
      do j = 1, size(array, dim=2)
        r(:,j,:) = eoshift$2_2(array(:,j,:), shift, boundary, 2)
      end do
    end if
  end function eoshift$2_3
!end repeat
end module enfor_shift

!@ pack unpack pack_
module enfor_pack
  implicit none
  private
  public :: pack_, unpack
!repeat integer(4):1 integer(8):2 real(4):3 real(8):4 logical:5 complex(4):6 complex(8):7
  interface pack_
    module procedure pack$2_1, pack$2_2, pack$2_3
  end interface pack_
  interface unpack
    module procedure unpack$2_1, unpack$2_2, unpack$2_3, unpack$2_1a, unpack$2_2a, unpack$2_3a
  end interface unpack
!end repeat
contains
!repeat integer(4):1 integer(8):2 real(4):3 real(8):4 logical:5 complex(4):6 complex(8):7
  pure function pack$2_1(array, mask, vector) result(r)    ! without vector the compiler does it
    $1, intent(in) :: array(:), vector(:)
    logical, intent(in) :: mask(:)
    $1 :: r(size(vector, kind=$IX))
    integer($IX) :: i, n
    r = vector
    n = 0
    do i = 1, size(array, kind=$IX)
      if (.not. mask(i)) cycle
      n = n + 1
      if (n <= size(r, kind=$IX)) r(n) = array(i)
    end do
  end function pack$2_1
  pure function pack$2_2(array, mask, vector) result(r)
    $1, intent(in) :: array(:,:), vector(:)
    logical, intent(in) :: mask(:,:)
    $1 :: r(size(vector, kind=$IX))
    integer($IX) :: i, j, n
    r = vector
    n = 0
    do j = 1, size(array, dim=2)
      do i = 1, size(array, dim=1)
        if (.not. mask(i,j)) cycle
        n = n + 1
        if (n <= size(r, kind=$IX)) r(n) = array(i,j)
      end do
    end do
  end function pack$2_2
  pure function pack$2_3(array, mask, vector) result(r)
    $1, intent(in) :: array(:,:,:), vector(:)
    logical, intent(in) :: mask(:,:,:)
    $1 :: r(size(vector, kind=$IX))
    integer($IX) :: i, j, k, n
    r = vector
    n = 0
    do k = 1, size(array, dim=3)
      do j = 1, size(array, dim=2)
        do i = 1, size(array, dim=1)
          if (.not. mask(i,j,k)) cycle
          n = n + 1
          if (n <= size(r, kind=$IX)) r(n) = array(i,j,k)
        end do
      end do
    end do
  end function pack$2_3
  pure subroutine fill$2(vector, mask, r, n)
    $1, intent(in) :: vector(:)
    logical, intent(in) :: mask(:)
    $1, intent(inout) :: r(:)
    integer($IX), intent(inout) :: n
    integer($IX) :: i
    do i = 1, size(r, kind=$IX)
      if (.not. mask(i)) cycle
      n = n + 1
      if (n > size(vector, kind=$IX)) error stop "Runtime error: the vector for 'unpack' is too short"
      r(i) = vector(n)
    end do
  end subroutine fill$2
  pure function unpack$2_1(vector, mask, field) result(r)
    $1, intent(in) :: vector(:), field
    logical, intent(in) :: mask(:)
    $1 :: r(size(mask, kind=$IX))
    integer($IX) :: n
    r = field
    n = 0
    call fill$2(vector, mask, r, n)
  end function unpack$2_1
  pure function unpack$2_1a(vector, mask, field) result(r)
    $1, intent(in) :: vector(:), field(:)
    logical, intent(in) :: mask(:)
    $1 :: r(size(mask, kind=$IX))
    integer($IX) :: n
    r = field
    n = 0
    call fill$2(vector, mask, r, n)
  end function unpack$2_1a
  pure function unpack$2_2(vector, mask, field) result(r)
    $1, intent(in) :: vector(:), field
    logical, intent(in) :: mask(:,:)
    $1 :: r(size(mask, dim=1), size(mask, dim=2))
    integer($IX) :: n, j
    r = field
    n = 0
    do j = 1, size(mask, dim=2)
      call fill$2(vector, mask(:,j), r(:,j), n)
    end do
  end function unpack$2_2
  pure function unpack$2_2a(vector, mask, field) result(r)
    $1, intent(in) :: vector(:), field(:,:)
    logical, intent(in) :: mask(:,:)
    $1 :: r(size(mask, dim=1), size(mask, dim=2))
    integer($IX) :: n, j
    r = field
    n = 0
    do j = 1, size(mask, dim=2)
      call fill$2(vector, mask(:,j), r(:,j), n)
    end do
  end function unpack$2_2a
  pure function unpack$2_3(vector, mask, field) result(r)
    $1, intent(in) :: vector(:), field
    logical, intent(in) :: mask(:,:,:)
    $1 :: r(size(mask, dim=1), size(mask, dim=2), size(mask, dim=3))
    integer($IX) :: n, j, k
    r = field
    n = 0
    do k = 1, size(mask, dim=3)
      do j = 1, size(mask, dim=2)
        call fill$2(vector, mask(:,j,k), r(:,j,k), n)
      end do
    end do
  end function unpack$2_3
  pure function unpack$2_3a(vector, mask, field) result(r)
    $1, intent(in) :: vector(:), field(:,:,:)
    logical, intent(in) :: mask(:,:,:)
    $1 :: r(size(mask, dim=1), size(mask, dim=2), size(mask, dim=3))
    integer($IX) :: n, j, k
    r = field
    n = 0
    do k = 1, size(mask, dim=3)
      do j = 1, size(mask, dim=2)
        call fill$2(vector, mask(:,j,k), r(:,j,k), n)
      end do
    end do
  end function unpack$2_3a
!end repeat
end module enfor_pack

!@ reduce
module enfor_reduce
  implicit none
  private
  public :: reduce
!repeat integer(4):1 integer(8):2 real(4):3 real(8):4 logical:5 complex(4):6 complex(8):7
  interface reduce
    module procedure reduce$2_1, reduce$2_2, reduce$2_1d, reduce$2_2d
  end interface reduce
!end repeat
contains
!repeat integer(4):1 integer(8):2 real(4):3 real(8):4 logical:5 complex(4):6 complex(8):7
  pure function reduce$2_1(array, operation, mask, identity, ordered) result(r)
    $1, intent(in) :: array(:)
    interface
      pure function operation(x, y) result(z)
        $1, intent(in) :: x, y
        $1 :: z
      end function operation
    end interface
    logical, intent(in), optional :: mask(:), ordered
    $1, intent(in), optional :: identity
    $1 :: r
    integer($IX) :: i
    logical :: none
    r = array(1)
    if (present(identity)) r = identity
    none = .true.
    do i = 1, size(array, kind=$IX)
      if (present(mask)) then
        if (.not. mask(i)) cycle
      end if
      if (none) then
        r = array(i)
        none = .false.
      else
        r = operation(r, array(i))
      end if
    end do
    if (none .and. .not. present(identity)) error stop "Runtime error: 'reduce' of nothing needs identity="
    if (present(ordered)) return                           ! always in order
  end function reduce$2_1
  pure function reduce$2_1d(array, operation, dim, mask, identity, ordered) result(r)
    $1, intent(in) :: array(:)
    interface
      pure function operation(x, y) result(z)
        $1, intent(in) :: x, y
        $1 :: z
      end function operation
    end interface
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:), ordered
    $1, intent(in), optional :: identity
    $1 :: r
    if (dim /= 1) error stop 'Runtime error: dim is out of range'
    r = reduce$2_1(array, operation, mask, identity, ordered)
  end function reduce$2_1d
  pure function reduce$2_2(array, operation, mask, identity, ordered) result(r)
    $1, intent(in) :: array(:,:)
    interface
      pure function operation(x, y) result(z)
        $1, intent(in) :: x, y
        $1 :: z
      end function operation
    end interface
    logical, intent(in), optional :: mask(:,:), ordered
    $1, intent(in), optional :: identity
    $1 :: r
    if (present(mask)) then
      r = reduce$2_1(pack(array, mask), operation, identity=identity, ordered=ordered)
    else
      r = reduce$2_1(pack(array, .true.), operation, identity=identity, ordered=ordered)
    end if
  end function reduce$2_2
  pure function reduce$2_2d(array, operation, dim, mask, identity, ordered) result(r)
    $1, intent(in) :: array(:,:)
    interface
      pure function operation(x, y) result(z)
        $1, intent(in) :: x, y
        $1 :: z
      end function operation
    end interface
    integer, intent(in) :: dim
    logical, intent(in), optional :: mask(:,:), ordered
    $1, intent(in), optional :: identity
    $1 :: r(merge(size(array, dim=2), size(array, dim=1), dim == 1))
    integer :: j
    if (dim < 1 .or. dim > 2) error stop 'Runtime error: dim is out of range'
    do j = 1, size(r)
      if (dim == 1) then
        if (present(mask)) then
          r(j) = reduce$2_1(array(:,j), operation, mask(:,j), identity, ordered)
        else
          r(j) = reduce$2_1(array(:,j), operation, identity=identity, ordered=ordered)
        end if
      else if (present(mask)) then
        r(j) = reduce$2_1(array(j,:), operation, mask(j,:), identity, ordered)
      else
        r(j) = reduce$2_1(array(j,:), operation, identity=identity, ordered=ordered)
      end if
    end do
  end function reduce$2_2d
!end repeat
end module enfor_reduce

!@ system_clock date_and_time
module enfor_clock
  use, intrinsic :: iso_c_binding, only: wp => c_intptr_t
  implicit none
  private
  public :: system_clock, date_and_time
  interface
    subroutine int_at(p, a)
      import :: wp
      integer, pointer, intent(out) :: p
      integer(wp), intent(in) :: a
    end subroutine int_at
    subroutine os_clock(count, rate)                       ! the performance counter
      integer(8), intent(out) :: count, rate
    end subroutine os_clock
    integer(8) function os_syscall(number, a, b, c, d, e, f)                 ! Linux
      integer(8), intent(in) :: number, a, b, c, d, e, f
    end function os_syscall
    integer(wp) function os_address(s)
      import :: wp
      character(len=*), intent(in) :: s
    end function os_address
  end interface
!repeat 4 8
  interface system_clock
    module procedure count$T, count$T_max
    module procedure count$T_rate_i4, count$T_rate_i8, count$T_rate_r4, count$T_rate_r8
  end interface system_clock
!end repeat
  interface system_clock
    module procedure rate_i4, rate_i8                      ! real rates: not known without the kind of count
  end interface system_clock
  interface date_and_time
    module procedure date4, date8
  end interface date_and_time
contains
  ! Windows shows the time to all programs at a fixed address: low word, high word and the high word again
  integer(8) function at(address)
    integer(wp), intent(in) :: address
    integer, pointer :: low, high, again
    integer :: h, l
    call int_at(low, address)
    call int_at(high, address + 4)
    call int_at(again, address + 8)
    do
      h = high
      l = low
      if (h == again) exit
    end do
    at = ior(ishft(int(h, kind=8), 32), iand(int(l, kind=8), 4294967295_8))
  end function at
  integer(8) function now()                                ! milliseconds
    real(8) :: x
    if ($DOS) then
      call cpu_time(x)                                     ! the clock of the BIOS, from the start of the program
      now = nint(x * 1000, kind=8)
    else if ($LINUX) then
      now = seconds(4) + 11644473600000_8                  ! from 1601, too
    else
      now = at(2147352596_wp) / 10000                      ! 7FFE0014h: 100 ns units since 1601
    end if
  end function now
  ! ------------------------------------------------ Linux
  integer(8) function seconds(k)                           ! since 1970, times 1000 if k = 4
    integer, intent(in) :: k
    character(len=16) :: s
    integer(8) :: t(2), r
    r = os_syscall(228_8, 0_8, int(os_address(s), kind=8), 0_8, 0_8, 0_8, 0_8)
    t = transfer(s, t)
    seconds = t(1)
    if (k == 4) seconds = 1000 * t(1) + t(2) / 1000000
  end function seconds
  function contents(name) result(s)                        ! of a small file
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: s
    character(len=65536), allocatable :: part
    integer(8) :: h, n
    s = ''
    h = os_syscall(2_8, int(os_address(name // achar(0)), kind=8), 0_8, 0_8, 0_8, 0_8, 0_8)
    if (h < 0) return
    allocate(part)
    do
      n = os_syscall(0_8, h, int(os_address(part), kind=8), int(len(part), kind=8), 0_8, 0_8, 0_8)
      if (n <= 0) exit
      s = s // part(1:n)
      if (len(s) > 1000000) exit
    end do
    n = os_syscall(3_8, h, 0_8, 0_8, 0_8, 0_8, 0_8)
  end function contents
  integer(8) function number_at(s, k, bytes)               ! the most significant byte comes first
    character(len=*), intent(in) :: s
    integer, intent(in) :: k, bytes
    integer :: i
    number_at = 0
    if (iachar(s(k:k)) > 127) number_at = -1
    do i = k, k + bytes - 1
      number_at = ior(ishft(number_at, 8), int(iachar(s(i:i)), kind=8))
    end do
  end function number_at
  ! local time - universal time, in seconds: the variable TZ or the file /etc/localtime
  integer function offset(t)
    integer(8), intent(in) :: t
    character(len=:), allocatable :: e, z, s
    integer :: k, n
    offset = 0
    e = achar(0) // contents('/proc/self/environ')
    k = index(e, achar(0) // 'TZ=')
    if (k > 0) then
      z = e(k+4:)
      n = index(z, achar(0))
      if (n > 0) z = z(1:n-1)
      if (z == '') return
      if (z(1:1) == ':') z = z(2:)
      if (index(z, '/') /= 1) then
        s = contents('/usr/share/zoneinfo/' // z)
      else
        s = contents(z)
      end if
      if (s == '') then
        offset = by_rule(z, t)
        return
      end if
    else
      s = contents('/etc/localtime')
    end if
    if (len(s) < 88) return
    if (s(1:4) == 'TZif') offset = by_table(s, t)
  end function offset
  integer function by_table(s, t) result(r)
    character(len=*), intent(in) :: s
    integer(8), intent(in) :: t
    integer :: c(6), k, i, bytes, at_types, at_kinds, last
    r = 0
    k = 0
    bytes = 4
    do                                                     ! the second part has times with 64 bits
      do i = 1, 6                                          ! isut, isstd, leap, time, type, char
        c(i) = int(number_at(s, k + 17 + 4 * i, 4))
      end do
      if (bytes == 8 .or. s(5:5) < '2') exit
      k = k + 44 + c(4) * 5 + c(5) * 6 + c(6) + c(3) * 8 + c(2) + c(1)
      bytes = 8
      if (k + 44 > len(s)) return
    end do
    k = k + 44
    at_types = k + c(4) * bytes
    at_kinds = at_types + c(4)
    last = at_kinds + 6 * c(5) + c(6) + c(3) * (bytes + 4) + c(2) + c(1)
    i = 0
    do while (i < c(4))
      if (number_at(s, k + bytes * i + 1, bytes) > t) exit
      i = i + 1
    end do
    if (i == c(4) .and. bytes == 8 .and. last + 2 < len(s)) then             ! behind the table: a rule
      r = by_rule(s(last+2:len(s)-1), t)
      return
    end if
    if (i > 0) i = iachar(s(at_types+i:at_types+i))
    r = int(number_at(s, at_kinds + 6 * i + 1, 4))
  end function by_table
  ! like JST-9 or CET-1CEST,M3.5.0,M10.5.0/3
  integer function by_rule(z, t) result(r)
    character(len=*), intent(in) :: z
    integer(8), intent(in) :: t
    integer :: k, winter, summer, first, last
    integer(8) :: year, day
    k = 1
    r = 0
    call name(z, k)
    if (k == 1) return
    winter = -clock_time(z, k)
    r = winter
    if (k > len(z)) return
    call name(z, k)
    summer = winter + 3600
    if (k <= len(z)) then
      if (z(k:k) /= ',') summer = -clock_time(z, k)
    end if
    if (k > len(z)) return
    day = floor(real(t + winter, kind=8) / 86400)
    year = 1970 + floor(real(day, kind=8) / 365.2425d0)
    if (day_number(year + 1, 1) <= day) year = year + 1
    if (day_number(year, 1) > day) year = year - 1
    k = k + 1
    first = rule_time(z, k, year) - winter                 ! from the start of the year
    k = k + 1
    last = rule_time(z, k, year) - summer
    day = t - day_number(year, 1) * 86400
    if (first < last) then
      if (day >= first .and. day < last) r = summer
    else
      if (day >= first .or. day < last) r = summer
    end if
  end function by_rule
  subroutine name(z, k)
    character(len=*), intent(in) :: z
    integer, intent(inout) :: k
    if (k > len(z)) return
    if (z(k:k) == '<') then
      k = k + max(index(z(k:), '>'), 1)
      return
    end if
    do while (k <= len(z))
      if (verify(z(k:k), '0123456789+-,') == 0) exit
      k = k + 1
    end do
  end subroutine name
  integer function number_in(z, k) result(n)
    character(len=*), intent(in) :: z
    integer, intent(inout) :: k
    n = 0
    do while (k <= len(z))
      if (z(k:k) < '0' .or. z(k:k) > '9') exit
      n = mod(10 * n + iachar(z(k:k)) - 48, 100000)
      k = k + 1
    end do
  end function number_in
  integer function clock_time(z, k) result(n)              ! [+-]h[:m[:s]] in seconds
    character(len=*), intent(in) :: z
    integer, intent(inout) :: k
    integer :: sign, unit
    sign = 1
    if (k <= len(z)) then
      if (z(k:k) == '-') sign = -1
      if (z(k:k) == '-' .or. z(k:k) == '+') k = k + 1
    end if
    n = 0
    unit = 3600
    do
      n = n + unit * number_in(z, k)
      unit = unit / 60
      if (k > len(z) .or. unit == 0) exit
      if (z(k:k) /= ':') exit
      k = k + 1
    end do
    n = sign * n
  end function clock_time
  integer(8) function day_number(year, month)              ! of the first day of the month, 1970-1-1: 0
    integer(8), intent(in) :: year
    integer, intent(in) :: month
    integer(8) :: y, m
    y = year
    m = month - 3
    if (m < 0) then
      y = y - 1
      m = m + 12
    end if
    day_number = 365 * y + y / 4 - y / 100 + y / 400 + (153 * m + 2) / 5 - 719468
  end function day_number
  integer function rule_time(z, k, year) result(n)         ! Mm.w.d, Jn or n, /time; seconds in the year
    character(len=*), intent(in) :: z
    integer, intent(inout) :: k
    integer(8), intent(in) :: year
    integer :: month, week, day
    integer(8) :: d, next
    n = 0
    if (k > len(z)) return
    if (z(k:k) == 'M') then
      k = k + 1
      month = number_in(z, k)
      k = k + 1
      week = number_in(z, k)
      k = k + 1
      day = number_in(z, k)
      if (month < 1 .or. month > 12) return
      d = day_number(year, month)
      next = d + 31
      if (month < 12) next = day_number(year, month + 1)
      d = d + modulo(day - (d + 4), 7_8) + 7 * (week - 1)
      do while (d >= next)
        d = d - 7
      end do
      n = int(d - day_number(year, 1)) * 86400
    else if (z(k:k) == 'J') then                           ! February 29th is never counted
      k = k + 1
      day = number_in(z, k)
      n = (day - 1) * 86400
      if (day > 59 .and. day_number(year, 3) - day_number(year, 1) == 60) n = n + 86400
    else
      n = number_in(z, k) * 86400
    end if
    if (k <= len(z)) then
      if (z(k:k) == '/') then
        k = k + 1
        n = n + clock_time(z, k)
        return
      end if
    end if
    n = n + 7200
  end function rule_time
  ! integer(4): 1/1000 s; integer(8): as fine as the machine has it
  subroutine count4(count)
    integer(4), intent(out) :: count
    count = int(iand(now(), int(huge(count), kind=8)))
  end subroutine count4
  subroutine count8(count)
    integer(8), intent(out) :: count
    integer(8) :: rate
    call ticks(count, rate)
  end subroutine count8
  subroutine ticks(count, rate)
    integer(8), intent(out) :: count, rate
    if ($DOS) then
      count = now()
      rate = 1000
    else
      call os_clock(count, rate)
    end if
  end subroutine ticks
!repeat 4 8
  subroutine count$T_max(count, no_rate, count_max)        ! count_max must be a keyword
    integer($T), intent(out) :: count, count_max
    logical, intent(in), optional :: no_rate
    call count$T(count)
    count_max = huge(count)
    if (present(no_rate)) return
  end subroutine count$T_max
!end repeat
!repeat integer(4):i4 integer(8):i8 real(4):r4 real(8):r8
  subroutine count4_rate_$2(count, count_rate, count_max)
    integer(4), intent(out) :: count
    $1, intent(out) :: count_rate
    integer(4), intent(out), optional :: count_max
    call count4(count)
    count_rate = 1000
    if (present(count_max)) count_max = huge(count)
  end subroutine count4_rate_$2
  subroutine count8_rate_$2(count, count_rate, count_max)
    integer(8), intent(out) :: count
    $1, intent(out) :: count_rate
    integer(8), intent(out), optional :: count_max
    integer(8) :: rate
    call ticks(count, rate)
    count_rate = rate
    if (present(count_max)) count_max = huge(count)
  end subroutine count8_rate_$2
!end repeat
!repeat 4 8
  subroutine rate_i$T(no_count, count_rate, count_max)     ! count_rate must be a keyword
    logical, intent(in), optional :: no_count
    integer($T), intent(out) :: count_rate
    integer($T), intent(out), optional :: count_max
    integer($T) :: count
    call system_clock(count, count_rate)
    if (present(count_max)) count_max = huge(count_max)
    if (present(no_count)) return
  end subroutine rate_i$T
!end repeat
  subroutine digits(s, k, n, v)                            ! the number v in s(k:k+n-1)
    character(len=*), intent(inout) :: s
    integer, intent(in) :: k, n, v
    integer :: i, m
    m = v
    do i = k + n - 1, k, -1
      s(i:i) = achar(48 + mod(m, 10))
      m = m / 10
    end do
  end subroutine digits
  subroutine date4(date, time, zone, values)
    character(len=*), intent(out), optional :: date, time, zone
    integer, intent(out), optional :: values(:)
    character(len=10) :: s
    integer(8) :: t
    integer :: v(8), days, y, m, d, bias
    if ($LINUX) then
      t = now()
      bias = -offset(t / 1000 - 11644473600_8) / 60
    else
      bias = int(at(2147352608_wp) / 600000000)            ! 7FFE0020h: to be added to the local time
      t = now()
    end if
    t = t - bias * 60000_8
    days = int(t / 86400000)
    m = int(mod(t, 86400000_8))
    v(5) = m / 3600000
    v(6) = mod(m / 60000, 60)
    v(7) = mod(m / 1000, 60)
    v(8) = mod(m, 1000)
    v(4) = -bias
    days = days + 584694                                   ! from March 1st of the year 0 (Gregorian)
    y = (4 * days + 3) / 146097
    d = days - 146097 * y / 4
    m = (4 * d + 3) / 1461
    d = d - 1461 * m / 4
    y = 100 * y + m
    m = (5 * d + 2) / 153
    v(3) = d - (153 * m + 2) / 5 + 1
    v(2) = mod(m + 2, 12) + 1
    v(1) = y
    if (m >= 10) v(1) = y + 1
    if (present(date)) then
      s = ' '
      call digits(s, 1, 4, v(1))
      call digits(s, 5, 2, v(2))
      call digits(s, 7, 2, v(3))
      date = s
    end if
    if (present(time)) then
      s = '       .  '
      call digits(s, 1, 2, v(5))
      call digits(s, 3, 2, v(6))
      call digits(s, 5, 2, v(7))
      s(7:7) = '.'
      call digits(s, 8, 3, v(8))
      time = s
    end if
    if (present(zone)) then
      s = '+'
      if (bias > 0) s = '-'
      call digits(s, 2, 2, abs(bias) / 60)
      call digits(s, 4, 2, mod(abs(bias), 60))
      zone = s
    end if
    if (present(values)) values(1:8) = v
  end subroutine date4
  subroutine date8(date, time, zone, values)
    character(len=*), intent(out), optional :: date, time, zone
    integer(8), intent(out) :: values(:)
    integer :: v(8)
    call date4(date, time, zone, v)
    values(1:8) = v
  end subroutine date8
end module enfor_clock

!@ random_number random_seed random_init
module enfor_random
  implicit none
  private
  public :: random_number, random_seed, random_init
  interface random_number
    module procedure number4, number8
  end interface random_number
  interface random_seed
    module procedure seed
  end interface random_seed
  interface random_init
    module procedure init
  end interface random_init
  ! the generator xoroshiro128++ of D. Blackman and S. Vigna; the seed is the state in another form
  integer(8), parameter :: FIRST1 = 7809847782465536322_8, FIRST2 = 7113472399480571277_8
  integer(8) :: s1 = FIRST1, s2 = FIRST2
contains
  integer(8) function rotated(x, k)
    integer(8), intent(in) :: x
    integer, intent(in) :: k
    rotated = ior(ishft(x, k), ishft(x, k - 64))
  end function rotated
  integer(8) function next() result(r)
    integer(8) :: t
    r = rotated(s1 + s2, 17) + s1
    t = ieor(s1, s2)
    s1 = ieor(ieor(rotated(s1, 49), t), ishft(t, 21))
    s2 = rotated(t, 28)
  end function next
  impure elemental subroutine number8(harvest)             ! 0 <= harvest < 1
    real(8), intent(out) :: harvest
    harvest = real(ishft(next(), -11), kind=8) * 1.1102230246251565d-16
  end subroutine number8
  impure elemental subroutine number4(harvest)
    real(4), intent(out) :: harvest
    harvest = real(int(ishft(next(), -40), kind=4), kind=4) * 5.9604645e-8
  end subroutine number4
  subroutine start(a, b)
    integer(8), intent(in) :: a, b
    s1 = ieor(a, FIRST1)
    s2 = ieor(b, FIRST2)
    if (s1 == 0 .and. s2 == 0) s1 = 1
  end subroutine start
  subroutine by_clock()                                    ! another sequence in every run
    integer(8) :: t, k
    integer :: c, i
    real(8) :: x
    call system_clock(c)
    call cpu_time(x)
    t = c
    call start(ieor(t, s2), ieor(int(x * 1.0d7, kind=8), s1))
    do i = 1, 20
      k = next()
    end do
    s1 = ieor(s1, ishft(k, -1))
    if (s1 == 0) s1 = FIRST1
  end subroutine by_clock
  subroutine seed(size, put, get)                          ! without arguments: by the clock
    integer, intent(out), optional :: size
    integer, intent(in), optional :: put(:)
    integer, intent(out), optional :: get(:)
    integer :: v(4)
    if (present(size)) size = 4
    if (present(put)) then
      if (ubound(put, dim=1) < 4) error stop 'Runtime error: the seed for the random numbers is too short'
      v = put(1:4)
      call start(transfer(v(1:2), 0_8), transfer(v(3:4), 0_8))
    end if
    if (present(get)) then
      if (ubound(get, dim=1) < 4) error stop 'Runtime error: the seed for the random numbers is too short'
      get = 0
      get(1:2) = transfer(ieor(s1, FIRST1), v, 2)
      get(3:4) = transfer(ieor(s2, FIRST2), v, 2)
    end if
    if (.not. (present(size) .or. present(put) .or. present(get))) call by_clock()
  end subroutine seed
  subroutine init(repeatable, image_distinct)
    logical, intent(in) :: repeatable, image_distinct
    if (repeatable .or. (image_distinct .and. .false.)) then
      call start(0_8, 0_8)
    else
      call by_clock()
    end if
  end subroutine init
end module enfor_random

!@ get_command
module enfor_command
  implicit none
  private
  public :: get_command
  interface
    subroutine os_command(p)                               ! under DOS without the name of the program
      character(len=:), pointer, intent(out) :: p
    end subroutine os_command
  end interface
  interface get_command
    module procedure command_line
  end interface get_command
contains
  subroutine command_line(command, length, status, errmsg)
    character(len=*), intent(out), optional :: command
    integer, intent(out), optional :: length, status
    character(len=*), intent(inout), optional :: errmsg
    character(len=:), pointer :: p
    integer :: i, n
    call os_command(p)
    n = len(p)
    if ($LINUX) n = max(n - 1, 0)
    if (present(command)) then
      command = p
      if ($LINUX) then                                     ! there is a zero behind every argument
        do i = 1, min(len(p), len(command))
          if (p(i:i) == achar(0)) command(i:i) = ' '
        end do
      end if
    end if
    if (present(length)) length = n
    if (present(status)) status = 0
    if (.not. present(command)) return
    if (len(command) >= n) return
    if (present(status)) status = -1
    if (present(errmsg)) errmsg = 'the command line is longer than the variable'
  end subroutine command_line
end module enfor_command

!@ reshape reshape_1 reshape_2 reshape_3
module enfor_reshape
  implicit none
  private
  public :: reshape_1, reshape_2, reshape_3
!repeat integer(4):1 integer(8):2 real(4):3 real(8):4 logical:5 complex(4):6 complex(8):7
  interface reshape_1
    module procedure reshape$2_1
  end interface reshape_1
  interface reshape_2
    module procedure reshape$2_2
  end interface reshape_2
  interface reshape_3
    module procedure reshape$2_3
  end interface reshape_3
!end repeat
contains
!repeat integer(4):1 integer(8):2 real(4):3 real(8):4 logical:5 complex(4):6 complex(8):7
  pure function reshape$2_1(source, shape, pad, order) result(r)
    $1, intent(in) :: source(:)
    integer($IX), intent(in) :: shape(:)
    $1, intent(in), optional :: pad(:)
    integer, intent(in), optional :: order(:)
    $1 :: r(shape(1))
    integer($IX) :: i, k
    if (present(order)) then
      if (order(1) /= 1) error stop "Runtime error: wrong argument 'order' of 'reshape'"
    end if
    do i = 1, size(r, kind=$IX)
      if (i <= size(source, kind=$IX)) then
        r(i) = source(i)
        cycle
      end if
      k = 0
      if (present(pad)) k = size(pad, kind=$IX)
      if (k == 0) error stop "Runtime error: the source for 'reshape' is too small"
      r(i) = pad(mod(i - size(source, kind=$IX) - 1, k) + 1)
    end do
  end function reshape$2_1
  ! order(k): the dimension that varies in place k
  pure function reshape$2_3(source, shape, pad, order) result(r)
    $1, intent(in) :: source(:)
    integer($IX), intent(in) :: shape(:)
    $1, intent(in), optional :: pad(:)
    integer, intent(in), optional :: order(:)
    $1 :: r(shape(1), shape(2), shape(3))
    $1 :: v(shape(1) * shape(2) * shape(3))
    integer :: o(3)
    integer($IX) :: i(3), k
    v = reshape$2_1(source, [size(v, kind=$IX)], pad)
    o = [1, 2, 3]
    if (present(order)) o = order
    if (count(o == 1) /= 1 .or. count(o == 2) /= 1 .or. count(o == 3) /= 1) &
      error stop "Runtime error: wrong argument 'order' of 'reshape'"
    i = 1
    do k = 1, size(v, kind=$IX)
      r(i(1),i(2),i(3)) = v(k)
      i(o(1)) = i(o(1)) + 1
      if (i(o(1)) <= shape(o(1))) cycle
      i(o(1)) = 1
      i(o(2)) = i(o(2)) + 1
      if (i(o(2)) <= shape(o(2))) cycle
      i(o(2)) = 1
      i(o(3)) = i(o(3)) + 1
    end do
  end function reshape$2_3
  pure function reshape$2_2(source, shape, pad, order) result(r)
    $1, intent(in) :: source(:)
    integer($IX), intent(in) :: shape(:)
    $1, intent(in), optional :: pad(:)
    integer, intent(in), optional :: order(:)
    $1 :: r(shape(1), shape(2))
    $1 :: t(shape(1), shape(2), 1)
    if (present(order)) then
      if (size(order, kind=$IX) /= 2) error stop "Runtime error: wrong argument 'order' of 'reshape'"
      t = reshape$2_3(source, [shape(1), shape(2), 1_$IX], pad, [order(1), order(2), 3])
    else
      t = reshape$2_3(source, [shape(1), shape(2), 1_$IX], pad)
    end if
    r = t(:,:,1)
  end function reshape$2_2
!end repeat
end module enfor_reshape
