! m_macho - writes a signed Mach-O executable for macOS (Apple silicon, arm64).
! The program is placed above 4 GB (__PAGEZERO is 4 GB), is position independent and carries an ad-hoc
! code signature with a SHA-256 CodeDirectory, which macOS requires to start a self-made file.
!
! Layout (see m_emit write_mac): __DATA segments (runtime data and the program's data, writable) lie at the low
! addresses, __TEXT (the header, load commands and all the code, read and execute) lies above them. The code is in
! the same segment as the header, so the LC_MAIN entry offset, which dyld adds to the __TEXT address, is right; and
! the writable data is in its own segment, because dyld rejects a writable segment that holds the header.
module m_macho
  use, intrinsic :: iso_fortran_env, only: i8 => int64
  implicit none
  private
  public :: make_macho, sha256, mseg_t

  ! a loadable segment (besides __PAGEZERO and __LINKEDIT, which make_macho adds itself)
  type :: mseg_t
    character(len=16) :: name = ' '
    integer(i8) :: vmaddr = 0
    integer :: vmsize = 0, fileoff = 0, filesize = 0, prot = 0      ! prot: 1 read, 2 write, 4 execute
  end type mseg_t

contains

  ! --- SHA-256 of n bytes in data (1-based), result 32 bytes in hash (big-endian words)
  subroutine sha256(data, n, hash)
    character(len=1), intent(in) :: data(:)
    integer, intent(in) :: n
    character(len=1), intent(out) :: hash(32)
    integer(i8), parameter :: MASK = int(z'FFFFFFFF', kind=i8)
    integer(i8), parameter :: k(0:63) = [ &
      int(z'428a2f98', kind=i8), int(z'71374491', kind=i8), int(z'b5c0fbcf', kind=i8), int(z'e9b5dba5', kind=i8), &
      int(z'3956c25b', kind=i8), int(z'59f111f1', kind=i8), int(z'923f82a4', kind=i8), int(z'ab1c5ed5', kind=i8), &
      int(z'd807aa98', kind=i8), int(z'12835b01', kind=i8), int(z'243185be', kind=i8), int(z'550c7dc3', kind=i8), &
      int(z'72be5d74', kind=i8), int(z'80deb1fe', kind=i8), int(z'9bdc06a7', kind=i8), int(z'c19bf174', kind=i8), &
      int(z'e49b69c1', kind=i8), int(z'efbe4786', kind=i8), int(z'0fc19dc6', kind=i8), int(z'240ca1cc', kind=i8), &
      int(z'2de92c6f', kind=i8), int(z'4a7484aa', kind=i8), int(z'5cb0a9dc', kind=i8), int(z'76f988da', kind=i8), &
      int(z'983e5152', kind=i8), int(z'a831c66d', kind=i8), int(z'b00327c8', kind=i8), int(z'bf597fc7', kind=i8), &
      int(z'c6e00bf3', kind=i8), int(z'd5a79147', kind=i8), int(z'06ca6351', kind=i8), int(z'14292967', kind=i8), &
      int(z'27b70a85', kind=i8), int(z'2e1b2138', kind=i8), int(z'4d2c6dfc', kind=i8), int(z'53380d13', kind=i8), &
      int(z'650a7354', kind=i8), int(z'766a0abb', kind=i8), int(z'81c2c92e', kind=i8), int(z'92722c85', kind=i8), &
      int(z'a2bfe8a1', kind=i8), int(z'a81a664b', kind=i8), int(z'c24b8b70', kind=i8), int(z'c76c51a3', kind=i8), &
      int(z'd192e819', kind=i8), int(z'd6990624', kind=i8), int(z'f40e3585', kind=i8), int(z'106aa070', kind=i8), &
      int(z'19a4c116', kind=i8), int(z'1e376c08', kind=i8), int(z'2748774c', kind=i8), int(z'34b0bcb5', kind=i8), &
      int(z'391c0cb3', kind=i8), int(z'4ed8aa4a', kind=i8), int(z'5b9cca4f', kind=i8), int(z'682e6ff3', kind=i8), &
      int(z'748f82ee', kind=i8), int(z'78a5636f', kind=i8), int(z'84c87814', kind=i8), int(z'8cc70208', kind=i8), &
      int(z'90befffa', kind=i8), int(z'a4506ceb', kind=i8), int(z'bef9a3f7', kind=i8), int(z'c67178f2', kind=i8)]
    integer(i8) :: h(0:7), w(0:63), a, b, c, d, e, f, g, hh, t1, t2, s0, s1, ch, maj
    integer(i8), allocatable :: msg(:)
    integer :: nblocks, blk, i, j, base, bits
    h = [int(z'6a09e667', kind=i8), int(z'bb67ae85', kind=i8), int(z'3c6ef372', kind=i8), int(z'a54ff53a', kind=i8), &
         int(z'510e527f', kind=i8), int(z'9b05688c', kind=i8), int(z'1f83d9ab', kind=i8), int(z'5be0cd19', kind=i8)]
    nblocks = (n + 8) / 64 + 1
    allocate(msg(0:64 * nblocks - 1))
    msg = 0
    do i = 1, n
      msg(i - 1) = iand(int(iachar(data(i)), kind=i8), 255_i8)
    end do
    msg(n) = int(z'80', kind=i8)
    bits = n * 8
    do j = 0, 7
      msg(64 * nblocks - 1 - j) = iand(ishft(int(bits, kind=i8), -8 * j), 255_i8)
    end do
    do blk = 0, nblocks - 1
      base = 64 * blk
      do i = 0, 15
        w(i) = iand(ior(ior(ishft(msg(base + 4*i), 24), ishft(msg(base + 4*i + 1), 16)), &
                        ior(ishft(msg(base + 4*i + 2), 8), msg(base + 4*i + 3))), MASK)
      end do
      do i = 16, 63
        s0 = ieor(ieor(rotr(w(i-15), 7), rotr(w(i-15), 18)), ishft(w(i-15), -3))
        s1 = ieor(ieor(rotr(w(i-2), 17), rotr(w(i-2), 19)), ishft(w(i-2), -10))
        w(i) = iand(w(i-16) + s0 + w(i-7) + s1, MASK)
      end do
      a = h(0); b = h(1); c = h(2); d = h(3); e = h(4); f = h(5); g = h(6); hh = h(7)
      do i = 0, 63
        s1 = ieor(ieor(rotr(e, 6), rotr(e, 11)), rotr(e, 25))
        ch = ieor(iand(e, f), iand(not(e), g))
        t1 = iand(hh + s1 + ch + k(i) + w(i), MASK)
        s0 = ieor(ieor(rotr(a, 2), rotr(a, 13)), rotr(a, 22))
        maj = ieor(ieor(iand(a, b), iand(a, c)), iand(b, c))
        t2 = iand(s0 + maj, MASK)
        hh = g; g = f; f = e; e = iand(d + t1, MASK); d = c; c = b; b = a; a = iand(t1 + t2, MASK)
      end do
      h(0) = iand(h(0)+a, MASK); h(1) = iand(h(1)+b, MASK); h(2) = iand(h(2)+c, MASK); h(3) = iand(h(3)+d, MASK)
      h(4) = iand(h(4)+e, MASK); h(5) = iand(h(5)+f, MASK); h(6) = iand(h(6)+g, MASK); h(7) = iand(h(7)+hh, MASK)
    end do
    do i = 0, 7
      do j = 0, 3
        hash(4*i + j + 1) = achar(int(iand(ishft(h(i), -8 * (3 - j)), 255_i8)))
      end do
    end do
  contains
    integer(i8) function rotr(x, s)
      integer(i8), intent(in) :: x
      integer, intent(in) :: s
      rotr = iand(ior(ishft(x, -s), ishft(x, 32 - s)), MASK)
    end function rotr
  end subroutine sha256

  ! --- build the whole file. image: bytes [0, le), each segment's content already placed at its fileoff; le (= size)
  !     is where __LINKEDIT starts and must be a multiple of 16 KB. pagezero: vmsize of __PAGEZERO (4 GB). segs: the
  !     loadable segments in the order of their load commands. entry: file offset of the entry (LC_MAIN). exec_off,
  !     exec_size: the exec segment for the signature (file offset and size of the segment holding the code). syms:
  !     functions whose addresses dyld writes to the offsets sym_off of the segment data_seg; the first nsystem are those
  !     of libSystem that the runtime library uses (one with a ? in front may be absent, then the address is 0), the others
  !     are looked for in libSystem or, if there are other libraries (libs), in all of them.
  function make_macho(image, pagezero, segs, entry, exec_off, exec_size, syms, sym_off, nsystem, libs, &
                      data_seg, rebase_off, ident) result(file)
    character(len=1), intent(in) :: image(:)
    integer(i8), intent(in) :: pagezero
    type(mseg_t), intent(in) :: segs(:)
    integer, intent(in) :: entry, exec_off, exec_size, sym_off(:), nsystem, data_seg, rebase_off(:)
    character(len=*), intent(in) :: syms(:), libs(:), ident
    character(len=1), allocatable :: file(:)
    character(len=1), allocatable :: cmds(:), bind(:), rebase(:), body(:), cd(:), hdr(:)
    character(len=1) :: hash(32)
    integer :: le, so, sigoff, npages, cdlen, siglen, lesize, ncmds, i, k, p, bindlen, rebaselen, idlen, hashoff
    le = size(image)
    ! --- rebase opcodes: dyld adds the load slide to each 8-byte pointer we store in the data (its preferred address)
    rebase = [character(len=1) ::]
    if (size(rebase_off) > 0) then
      rebase = [ch(int(z'11'))]                          ! REBASE_OPCODE_SET_TYPE_IMM | POINTER
      do i = 1, size(rebase_off)
        rebase = [rebase, ch(int(z'20') + data_seg), uleb(rebase_off(i)), ch(int(z'51'))]  ! set seg+off, do 1
      end do
      rebase = [rebase, ch(0)]                           ! REBASE_OPCODE_DONE
      do while (mod(size(rebase), 8) /= 0)
        rebase = [rebase, ch(0)]
      end do
    end if
    rebaselen = size(rebase)
    ! --- bind opcodes
    bind = [character(len=1) ::]
    do i = 1, size(syms)
      k = merge(1, 0, syms(i)(1:1) == '?')               ! BIND_SYMBOL_FLAGS_WEAK_IMPORT
      bind = [bind, ch(merge(int(z'3e'), int(z'11'), i > nsystem .and. size(libs) > 0)), &    ! flat lookup, or library 1
              ch(int(z'40') + k), text('_' // trim(syms(i)(k+1:))), ch(0), &
              ch(int(z'51')), ch(int(z'70') + data_seg), uleb(sym_off(i)), ch(int(z'90'))]
    end do
    bind = [bind, ch(0)]                                 ! BIND_OPCODE_DONE
    do while (mod(size(bind), 8) /= 0)
      bind = [bind, ch(0)]
    end do
    bindlen = size(bind)
    ! --- load commands
    cmds = [character(len=1) ::]
    ncmds = 0
    call add(seg('__PAGEZERO', 0_i8, pagezero, 0, 0, 0, 0))
    do i = 1, size(segs)
      call add(seg(trim(segs(i)%name), segs(i)%vmaddr, int(segs(i)%vmsize, kind=i8), segs(i)%fileoff, segs(i)%filesize, &
                   segs(i)%prot, segs(i)%prot))
    end do
    so = le + rebaselen + bindlen
    body = [rebase, bind, text(' '), ch(0)]              ! rebase opcodes, bind opcodes, string table " \0"
    do while (mod(size(body), 16) /= 0)
      body = [body, ch(0)]
    end do
    sigoff = le + size(body)
    npages = (sigoff + 4095) / 4096
    idlen = len_trim(ident) + 1
    cdlen = 88 + idlen + 32 * npages
    siglen = 20 + cdlen
    lesize = size(body) + siglen
    call add(seg('__LINKEDIT', segs(size(segs))%vmaddr + roundup16k(segs(size(segs))%vmsize), &
                 int(roundup16k(lesize), kind=i8), le, lesize, 1, 1))
    call add(lc_dyld_info(le, rebaselen, le + rebaselen, bindlen))
    call add(lc_symtab(so, so, 2))
    call add(lc_zero(int(z'b'), 80))                     ! LC_DYSYMTAB
    call add(lc_dylinker())
    call add(lc_build_version())
    call add(lc_main(entry))
    call add(lc_load_dylib('/usr/lib/libSystem.B.dylib'))
    do i = 1, size(libs)
      call add(lc_load_dylib(trim(libs(i))))
    end do
    call add(lc_codesig(sigoff, siglen))
    ! --- header + commands at file offset 0, then the image (with the payload already in it), then the __LINKEDIT body
    hdr = [le4(int(z'feedfacf')), le4(int(z'100000c')), le4(0), le4(2), &
           le4(ncmds), le4(size(cmds)), le4(ior(ior(int(z'1'),int(z'4')),ior(int(z'80'),int(z'200000')))), le4(0)]
    allocate(file(sigoff))
    file = ch(0)
    file(1:size(image)) = image
    file(1:size(hdr)) = hdr
    file(size(hdr)+1 : size(hdr)+size(cmds)) = cmds
    file(le+1 : le+size(body)) = body
    ! --- CodeDirectory (big-endian), then the SHA-256 of every 4 KB page up to the signature
    hashoff = 88 + idlen
    cd = [be4(int(z'fade0c02')), be4(cdlen), be4(int(z'20400')), be4(int(z'20002')), &
          be4(hashoff), be4(88), be4(0), be4(npages), be4(sigoff), &
          ch(32), ch(2), ch(0), ch(12), be4(0), &
          be4(0), be4(0), be4(0), be8(0_i8), be8(int(exec_off, kind=i8)), be8(int(exec_size, kind=i8)), be8(1_i8)]
    if (size(cd) /= 88) error stop 'CodeDirectory header is not 88 bytes'
    cd = [cd, text(trim(ident)), ch(0)]
    do i = 0, npages - 1
      p = min(4096 * (i + 1), sigoff)
      call sha256(file(4096*i + 1 : p), p - 4096*i, hash)
      cd = [cd, hash]
    end do
    file = [file, be4(int(z'fade0cc0')), be4(siglen), be4(1), be4(0), be4(20), cd]
  contains
    subroutine add(x)
      character(len=1), intent(in) :: x(:)
      cmds = [cmds, x]
      ncmds = ncmds + 1
    end subroutine add
  end function make_macho

  integer function roundup16k(n)
    integer, intent(in) :: n
    roundup16k = (n + int(z'3fff')) / int(z'4000') * int(z'4000')
  end function roundup16k

  ! --- a segment_command_64 without sections
  function seg(name, va, vs, off, fs, mp, ip) result(r)
    character(len=*), intent(in) :: name
    integer(i8), intent(in) :: va, vs
    integer, intent(in) :: off, fs, mp, ip
    character(len=1) :: r(72)
    r = [le4(int(z'19')), le4(72), name16(name), le8(va), le8(vs), le8(int(off, kind=i8)), le8(int(fs, kind=i8)), &
         le4(mp), le4(ip), le4(0), le4(0)]
  end function seg

  function lc_dyld_info(rebaseoff, rebasesize, bindoff, bindsize) result(r)
    integer, intent(in) :: rebaseoff, rebasesize, bindoff, bindsize
    character(len=1) :: r(48)
    r = [le4(int(z'80000022')), le4(48), le4(rebaseoff), le4(rebasesize), le4(bindoff), le4(bindsize), &
         le4(0), le4(0), le4(0), le4(0), le4(0), le4(0)]
  end function lc_dyld_info

  function lc_symtab(symoff, stroff, strsize) result(r)
    integer, intent(in) :: symoff, stroff, strsize
    character(len=1) :: r(24)
    r = [le4(2), le4(24), le4(symoff), le4(0), le4(stroff), le4(strsize)]
  end function lc_symtab

  function lc_zero(cmd, sz) result(r)                    ! a command of sz bytes, all zero but cmd and cmdsize
    integer, intent(in) :: cmd, sz
    character(len=1), allocatable :: r(:)
    allocate(r(sz))
    r = achar(0)
    r(1:8) = [le4(cmd), le4(sz)]
  end function lc_zero

  function lc_dylinker() result(r)
    character(len=1) :: r(32)
    r = achar(0)
    r(1:12) = [le4(int(z'e')), le4(32), le4(12)]
    r(13:25) = text('/usr/lib/dyld')
  end function lc_dylinker

  function lc_build_version() result(r)
    character(len=1) :: r(24)
    r = [le4(int(z'32')), le4(24), le4(1), le4(ishft(12, 16)), le4(ishft(12, 16)), le4(0)]
  end function lc_build_version

  function lc_main(entry) result(r)
    integer, intent(in) :: entry
    character(len=1) :: r(24)
    r = [le4(int(z'80000028')), le4(24), le8(int(entry, kind=i8)), le8(0_i8)]
  end function lc_main

  function lc_load_dylib(path) result(r)
    character(len=*), intent(in) :: path
    character(len=1), allocatable :: r(:)
    integer :: n
    n = (24 + len(path) + 8) / 8 * 8
    allocate(r(n))
    r = achar(0)
    r(1:24) = [le4(int(z'c')), le4(n), le4(24), le4(2), le4(int(z'10000')), le4(int(z'10000'))]
    r(25:24+len(path)) = text(path)
  end function lc_load_dylib

  function lc_codesig(off, sz) result(r)
    integer, intent(in) :: off, sz
    character(len=1) :: r(16)
    r = [le4(int(z'1d')), le4(16), le4(off), le4(sz)]
  end function lc_codesig

  ! --- little helpers for bytes
  function ch(v) result(r)
    integer, intent(in) :: v
    character(len=1) :: r
    r = achar(iand(v, 255))
  end function ch

  function text(s) result(r)
    character(len=*), intent(in) :: s
    character(len=1) :: r(len(s))
    integer :: i
    do i = 1, len(s)
      r(i) = s(i:i)
    end do
  end function text

  function name16(s) result(r)                           ! a 16-byte name, zero padded
    character(len=*), intent(in) :: s
    character(len=1) :: r(16)
    integer :: i
    r = achar(0)
    do i = 1, min(len(s), 16)
      r(i) = s(i:i)
    end do
  end function name16

  function le4(v) result(r)
    integer, intent(in) :: v
    character(len=1) :: r(4)
    integer :: j
    do j = 0, 3
      r(j+1) = achar(iand(ishft(v, -8 * j), 255))
    end do
  end function le4

  function le8(v) result(r)
    integer(i8), intent(in) :: v
    character(len=1) :: r(8)
    integer :: j
    do j = 0, 7
      r(j+1) = achar(int(iand(ishft(v, -8 * j), 255_i8)))
    end do
  end function le8

  function be4(v) result(r)
    integer, intent(in) :: v
    character(len=1) :: r(4)
    integer :: j
    do j = 0, 3
      r(j+1) = achar(iand(ishft(v, -8 * (3 - j)), 255))
    end do
  end function be4

  function be8(v) result(r)
    integer(i8), intent(in) :: v
    character(len=1) :: r(8)
    integer :: j
    do j = 0, 7
      r(j+1) = achar(int(iand(ishft(v, -8 * (7 - j)), 255_i8)))
    end do
  end function be8

  function uleb(v) result(r)                             ! unsigned LEB128
    integer, intent(in) :: v
    character(len=1), allocatable :: r(:)
    integer :: x
    r = [character(len=1) ::]
    x = v
    do
      if (ishft(x, -7) /= 0) then
        r = [r, achar(ior(iand(x, 127), 128))]
        x = ishft(x, -7)
      else
        r = [r, achar(iand(x, 127))]
        exit
      end if
    end do
  end function uleb
end module m_macho
