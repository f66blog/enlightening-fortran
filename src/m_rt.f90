! m_rt - procedures of the runtime library that are written in Fortran (lib/*.f90)
!
! The compiler calls the runtime library with arguments in registers. An entry is a small piece
! of code that turns such a call into a call of the Fortran procedure.
module m_rt
  use m_lex, only: NAMELEN
  use m_emit
  use m_x86
  implicit none
  private
  public :: make_entry, service_number

  ! Arguments: a b c d s i are the registers EAX, EBX, ... EDI, l an integer(8), f a real number.
  ! Small letters: the value is passed by reference; capital letters: the register holds the address
  ! (or the length) that is passed. m: function in r_math, which is called directly (call_math).
  ! Behind '>': registers that get the new values of these arguments.
  type :: entry_t
    character(len=16) :: name = ' '
    integer :: number = 0
    character(len=8) :: args = ' '
  end type entry_t
  type(entry_t), parameter :: entries(64) = [ &
    entry_t('rt_pbegin', RT_PBEGIN, ' '), entry_t('rt_pint', RT_PINT, 'a'), entry_t('rt_pr4', RT_PR4, 'f'), &
    entry_t('rt_pr8', RT_PR8, 'f'), entry_t('rt_plog', RT_PLOG, 'a'), entry_t('rt_pstr', RT_PSTR, 'AD'), &
    entry_t('rt_pend', RT_PEND, ' '), entry_t('rt_ionew', RT_IONEW, 'c'), entry_t('rt_ioset', RT_IOSET, 'cad'), &
    entry_t('rt_iogo', RT_IOGO, 'c'), entry_t('rt_rint', RT_RINT, 'A'), entry_t('rt_rr4', RT_RR4, 'A'), &
    entry_t('rt_rr8', RT_RR8, 'A'), entry_t('rt_rlog', RT_RLOG, 'A'), entry_t('rt_rstr', RT_RSTR, 'AD'), &
    entry_t('rt_plong', RT_PLONG, 'l'), entry_t('rt_rlong', RT_RLONG, 'A'), entry_t('rt_pcpx', RT_PCPX, 'ac'), &
    entry_t('rt_rcpx', RT_RCPX, 'ac'), entry_t('rt_ioinit', 108, ' '), entry_t('rt_flush', 109, ' '), &
    entry_t('rt_closeall', 110, ' '), &
    entry_t('rt_allocate', RT_ALLOCATE, 'ABcd'), entry_t('rt_pallocate', RT_PALLOCATE, 'ABcd'), &
    entry_t('rt_realloc', RT_REALLOC, 'ABcd'), entry_t('rt_grow', RT_GROW, 'Ac'), entry_t('rt_pack', RT_PACK, 'Acd'), &
    entry_t('rt_unpack', RT_UNPACK, 'Abcds'), entry_t('rt_tinit', RT_TINIT, 'acd'), entry_t('rt_tfree', RT_TFREE, 'acd'), &
    entry_t('rt_tdealloc', RT_TDEALLOC, 'acd'), entry_t('rt_tassign', RT_TASSIGN, 'abcd'), &
    entry_t('rt_tmove', RT_TMOVE, 'abcd'), entry_t('rt_chartype', RT_CHARTYPE, 'db'), &
    entry_t('rt_extends', RT_EXTENDS, 'ab'), entry_t('rt_index', RT_INDEX, 'SCIDa'), entry_t('rt_scan', RT_SCAN, 'SCIDa'), &
    entry_t('rt_verify', RT_VERIFY, 'SCIDa'), entry_t('rt_error', RT_ERROR, 'ac'), entry_t('rt_bounds', RT_BOUNDS, 'ac'), &
    entry_t('rt_stopi', RT_STOPI, 'acd'), entry_t('rt_stops', RT_STOPS, 'ADc'), entry_t('rt_argc', RT_ARGC, ' '), &
    entry_t('rt_getarg', RT_GETARG, 'aid>d'), &
    entry_t('rt_exp', RT_EXP, 'm'), entry_t('rt_log', RT_LOG, 'm'), entry_t('rt_log10', RT_LOG10, 'm'), &
    entry_t('rt_powr', RT_POWR, 'm'), entry_t('rt_sin', RT_SIN, 'm'), entry_t('rt_cos', RT_COS, 'm'), &
    entry_t('rt_tan', RT_TAN, 'm'), entry_t('rt_asin', RT_ASIN, 'm'), entry_t('rt_acos', RT_ACOS, 'm'), &
    entry_t('rt_atan', RT_ATAN, 'm'), entry_t('rt_atan2', RT_ATAN2, 'm'), entry_t('rt_sinh', RT_SINH, 'm'), &
    entry_t('rt_cosh', RT_COSH, 'm'), entry_t('rt_tanh', RT_TANH, 'm'), entry_t('rt_fmod', RT_FMOD, 'm'), &
    entry_t('rt_fmodulo', RT_FMODULO, 'm'), entry_t('rt_hypot', RT_HYPOT, 'm'), entry_t('rt_logabs', RT_LOGABS, 'm'), &
    entry_t('rt_errtext', RT_ERRTEXT, 'cad'), entry_t('rt_traceback', RT_TRACEBACK, ' ')]

  ! services in assembly language that the library calls like procedures without a body
  type(entry_t), parameter :: services(33) = [ &
    entry_t('os_write', 93), entry_t('os_read', 94), entry_t('os_seek', 95), entry_t('os_open', 96), &
    entry_t('os_close', 97), entry_t('os_delete', 98), entry_t('os_exists', 99), entry_t('os_truncate', 100), &
    entry_t('os_terminal', 101), entry_t('os_standard', 102), entry_t('os_exit', 103), &
    entry_t('int_at', 104), entry_t('real_at', 104), entry_t('double_at', 104), entry_t('text_at', 105), &
    entry_t('big_multiply', 106), entry_t('big_divide', 107), entry_t('os_getmem', 111), &
    entry_t('os_freemem', 112), entry_t('move_bytes', 113), entry_t('clear_bytes', 114), entry_t('call_with', 115), &
    entry_t('move_elements', 116), entry_t('ints_at', 117), entry_t('words_at', 118), entry_t('os_command', 119), &
    entry_t('mark_target', 120), entry_t('os_address', 121), entry_t('os_clock', 123), entry_t('os_linux', 124), &
    entry_t('os_syscall', 125), entry_t('os_frame', 126), entry_t('os_traceback', RT_TRACEBACK)]

contains

  integer function service_number(name)
    character(len=*), intent(in) :: name
    integer :: i
    service_number = 0
    do i = 1, size(services)
      if (services(i)%name == name) service_number = services(i)%number
    end do
  end function service_number

  subroutine make_entry(name, label)       ! if the procedure is one of the entries
    character(len=*), intent(in) :: name
    integer, intent(in) :: label
    integer :: i, k, n, patch
    character(len=8) :: args
    character(len=1) :: c
    do i = 1, size(entries)
      if (entries(i)%name == name) exit
    end do
    if (i > size(entries)) return
    call new_block()
    call add_entry(entries(i)%number, ncode)
    args = entries(i)%args
    if (args == 'm') then
      call jmp(label)
      return
    end if
    n = index(args, '>') - 1
    if (n < 0) n = len_trim(args)
    patch = enter_procedure()
    do k = 1, n
      select case (args(k:k))
      case ('l')
        call save_long(slot(k))
      case ('f')
        if (x64) call from_xmm8()
        call fstore(8, slot(k))
      case default
        call store_word(register(args(k:k)), slot(k))
      end select
    end do
    do k = n, 1, -1
      c = args(k:k)
      if (c >= 'A' .and. c <= 'Z') then
        call push_at(slot(k))
      else
        call push_op(slot(k))
      end if
    end do
    call calllab(label)
    do k = n + 2, len_trim(args)
      call load_word(register(args(k:k)), slot(index(args, args(k:k))))
    end do
    call leave_procedure(patch, 8 * n)
  end subroutine make_entry

  type(opnd) function slot(k)
    integer, intent(in) :: k
    slot = frame(-8 * k)
  end function slot

  integer function register(c)
    character(len=1), intent(in) :: c
    integer, parameter :: numbers(6) = [EAX, EBX, ECX, EDX, ESI, EDI]
    register = numbers(index('abcdsiABCDSI', c) - merge(0, 6, index('abcdsi', c) > 0))
  end function register
end module m_rt
