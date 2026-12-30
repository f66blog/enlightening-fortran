; rt32.asm - 32-bit runtime library, placed at offset 0 of every image.
; build: nasm -f bin rt32.asm -o rt32.bin              (DOS, DPMI)
;        nasm -f bin -DWIN32 rt32.asm -o rtw32.bin     (Windows, kernel32.dll)
; DOS:     CS, DS, ES, SS are flat over the program's memory block; FS = DOS buffer.
; Windows: image base 400000h; the first 3072 bytes of the blob are the
;          initialised data at 401000h, the rest is the code at 404000h.
; Calling convention: arguments in registers / x87 stack; everything except
; EBP and ESP may be destroyed.
        bits 32
        cpu 386
%macro  extend 0
%endmacro
%ifdef WIN32
        section .rtdata start=0 vstart=401000h
        section .text start=3072 vstart=404000h
%macro  api 1+                  ; call an imported function
        call [%1]
%endmacro
%else
        org 0
%endif
CW_STD  equ 027Fh               ; 53-bit precision, nearest, all masked
CW_EXT  equ 037Fh               ; 64-bit precision
%ifdef WIN32
        jmp strict near rt_start
%else
        jmp strict near rt_start
        times 8-($-$$) db 0
h_main  dd 0                    ; 8  patched: entry of main program
h_file  dd 0                    ; 12 patched: image size in the file
h_mem   dd 0                    ; 16 patched: end of bss
ar_p    dd 0                    ; 20 string stack pointer, also used by generated code
h_fs    dw 0                    ; 24 set by the stub
h_rseg  dw 0                    ; 26
h_buf   dd 0                    ; 28
h_cmd   dd 0                    ; 32 command tail in the segment FS
h_prog  dd 0                    ; 36 program name
        dd 0                    ; 40
tbtable dd 0                    ; 44 patched: the table for the traceback, see src/m_emit.f90 (make_table)
%endif
        times 64-($-$$) db 0
%macro  ent 1
        jmp strict near %1
%endmacro
; ---- jump table: entry k at 64+5*k (see module m_emit). The entries "in_fortran" are connected with
; ---- the procedures in lib/*.f90 by the compiler
%ifdef WIN32
        times 64-($-$$) db 0CCh
%endif
        ent in_fortran          ; 0
        ent in_fortran          ; 1  eax
        ent in_fortran          ; 2  st0
        ent in_fortran          ; 3  st0
        ent in_fortran          ; 4  eax
        ent in_fortran          ; 5  eax=addr edx=len
        ent in_fortran          ; 6
        ent in_fortran          ; 7  eax=code ecx=1 for error stop, edx=1 if code given
        ent in_fortran          ; 8  eax=addr edx=len ecx=error
        ent rt_ipow             ; 9  eax**ecx
        ent rt_powi8            ; 10 st0**eax
        ent rt_powi4            ; 11
        ent rt_powr             ; 12 st1**st0
        ent rt_exp              ; 13
        ent rt_log              ; 14
        ent rt_log10            ; 15
        ent rt_sin              ; 16
        ent rt_cos              ; 17
        ent rt_tan              ; 18
        ent rt_asin             ; 19
        ent rt_acos             ; 20
        ent rt_atan             ; 21
        ent rt_atan2            ; 22 atan2(st1,st0)
        ent rt_sinh             ; 23
        ent rt_cosh             ; 24
        ent rt_tanh             ; 25
        ent rt_trunc            ; 26 st0 -> eax
        ent rt_nint             ; 27
        ent rt_floor            ; 28
        ent rt_ceil             ; 29
        ent rt_fmod             ; 30 mod(st1,st0)
        ent rt_fmodulo          ; 31
        ent rt_cmove            ; 32 edi,edx <- esi,ecx
        ent rt_ccomp            ; 33 (esi,ecx) ? (edi,edx) -> eax -1/0/1
        ent in_fortran          ; 34 eax=index ecx=line
        ent rt_cputime          ; 35 -> st0
        ent in_fortran          ; 36 eax=desc ebx=bounds ecx=rank edx=elsize -> eax status
        ent rt_dealloc          ; 37 eax=desc -> eax status
        ent rt_ashape           ; 38 eax=source desc ebx=own desc (lb preset) ecx=rank
        ent in_fortran          ; 39 eax=desc ebx=source desc ecx=rank edx=elsize -> eax status
rt_error:
        ent in_fortran          ; 40 eax=message number ecx=line
        ent rt_conform          ; 41 eax,ebx=descs ecx=rank -> eax 0 or 4
        ent in_fortran          ; 42 eax=desc ecx=rank edx=elsize -> eax contiguous copy or original
        ent in_fortran          ; 43 eax=desc ebx=address from rt_pack ecx=rank edx=elsize esi=copy back
        ent in_fortran          ; 44 eax=desc ecx=bytes in use -> eax status; doubles the storage
        ent in_fortran          ; 45 eax=address ecx=count edx=type info: default values
        ent in_fortran          ; 46 eax=address ecx=count edx=type info: free allocatable components
        ent in_fortran          ; 47 eax=to ebx=from edx=type info: deep copy
        ent in_fortran          ; 48 eax=to ebx=from edx=type info: from gives up its components
        ent in_fortran          ; 49 eax=desc ecx=rank edx=type info -> eax status
        ent rt_salloc           ; 50 eax=bytes -> eax: space on the string stack
        ent rt_srelease         ; 51 eax=mark (an earlier value of ar_p)
        ent rt_trim             ; 52 (eax,edx) -> (eax,edx)
        ent rt_adjustl          ; 53 (eax,edx) -> (eax,edx) new string
        ent rt_adjustr          ; 54
        ent rt_repeat           ; 55 (eax,edx), ecx=count -> (eax,edx)
        ent in_fortran          ; 56 (esi,ecx) in, (edi,edx) wanted, eax=back -> eax
        ent in_fortran          ; 57
        ent in_fortran          ; 58
        ent rt_sassign          ; 59 eax=descriptor (address,length) <- (esi,ecx)
        ent rt_scopy            ; 60 (eax,edx) -> eax: copy on the string stack
        ent rt_concat           ; 61 eax=pairs (address,length) ecx=count -> (eax,edx)
        ent in_fortran          ; 62 ecx=line: start of an I/O statement
        ent in_fortran          ; 63 ecx=specifier eax,edx=value
        ent in_fortran          ; 64 ecx=operation
        ent in_fortran          ; 65 eax=address
        ent in_fortran          ; 66
        ent in_fortran          ; 67
        ent in_fortran          ; 68
        ent in_fortran          ; 69 eax=address edx=length
        ent in_fortran          ; 70 -> eax: number of command arguments
        ent in_fortran          ; 71 eax=number (edi,edx)=variable or edi=0 -> eax=length edx=status
        ent rt_aint             ; 72 st0
        ent rt_anint            ; 73
        ent in_fortran          ; 74 like rt_allocate, for pointers
        ent rt_pcheck           ; 75 eax=descriptor: may its target be deallocated? status
        ent rt_associated       ; 76 eax,ebx=descriptors ecx=rank -> eax
        ent in_fortran          ; 77 eax,ebx=type infos -> eax=1 if type eax is ebx or extends it
; 64-bit integers: a in edx:eax, b in ebx:ecx, result in edx:eax
        ent in_fortran          ; 78
        ent in_fortran          ; 79 eax=address
        ent in_fortran          ; 80 eax=address of two reals of ecx bytes each
        ent in_fortran          ; 81 the same for input
        ent rt_lmul             ; 82
        ent rt_ldiv             ; 83 remainder in ebx:ecx
        ent rt_lmodulo          ; 84
        ent rt_lpow             ; 85
        ent rt_lshift           ; 86 by ecx bits to the left, or to the right if negative
        ent rt_lround           ; 87 st0, ecx=0 truncate 1 nearest 2 down 3 up
        ent rt_hypot            ; 88 st1,st0
        ent rt_powl8            ; 89 st0 ** edx:eax
        ent rt_powl4            ; 90
        ent rt_logabs           ; 91 log(hypot(st1,st0))
        ent in_fortran          ; 92 edx=length ebx=info of character -> eax=info for this length
; services for the library, see os.asm
        ent sv_write            ; 93
        ent sv_read
        ent sv_seek
        ent sv_open
        ent sv_close
        ent sv_delete
        ent sv_exists
        ent sv_truncate         ; 100
        ent sv_terminal
        ent sv_standard
        ent sv_exit
        ent sv_address
        ent sv_text             ; 105
        ent sv_multiply
        ent sv_divide
ioinit: ent in_fortran          ; 108
flush:  ent in_fortran
closeall:
        ent in_fortran          ; 110
        ent sv_getmem
        ent sv_freemem
        ent sv_move
        ent sv_clear
        ent sv_call             ; 115
        ent sv_elements
        ent sv_ints
        ent sv_words
        ent sv_command
        ent sv_mark             ; 120
        ent sv_same             ; the address of an argument
        ent in_fortran          ; 122 ecx=number eax=address edx=length or -1: text of an error
        ent sv_clock            ; 123
        ent sv_linux
        ent sv_syscall          ; 125
        ent sv_frame            ; 126
traceback:
        ent sv_traceback        ; 127 rt_traceback in lib/r_io.f90 (nothing with an old library)
in_fortran:
        int3

; ------------------------------------------------------------ start / stop
%ifdef WIN32
rt_start:
        cld
        mov ecx,[h_stack]       ; touch the stack page by page so that large
        shr ecx,12              ; frames never jump over the guard page
        mov eax,esp
.t:     sub eax,4096
        test [eax],eax
        dec ecx
        jnz .t
        push dword -12
        api GetStdHandle
        mov [herr],eax
        api GetProcessHeap
        mov [heap],eax
        call ioinit
        push dword crash
        api SetUnhandledExceptionFilter
        fninit
        fldcw [cw_std]
        call [h_main]
        xor eax,eax
exit:   push eax
        call closeall
        pop eax
quit:   push eax
        api ExitProcess
crash:  mov eax,[esp+4]         ; EXCEPTION_POINTERS*
        mov ecx,[eax+4]         ; CONTEXT: Eip, Ebp, Esp for the traceback
        mov edx,[ecx+0B8h]
        mov [tb_pc],edx
        mov edx,[ecx+0B4h]
        mov [tb_bp],edx
        mov edx,[ecx+0C4h]
        mov [tb_sp],edx
        mov eax,[eax]
        mov ebx,[eax]           ; exception code
        cmp ebx,0C00000FDh
        jne .go
        mov ecx,[tbtable]       ; after a stack overflow on a stack of its own
        jecxz .go
        mov esp,[ecx+8]
.go:    push ebx
        call flush
        pop ebx
        mov eax,m_div
        mov edx,m_divl
        cmp ebx,0C0000094h
        je .m
        cmp ebx,0C0000095h
        je .m
        mov eax,m_stk
        mov edx,m_stkl
        cmp ebx,0C00000FDh
        je .m
        mov eax,m_acc
        mov edx,m_accl
.m:     call errout
        cmp dword [tb_pc],0
        je .c
        call traceback
.c:     call closeall
        push dword 3
        api ExitProcess

%else
rt_start:
        cld
        mov edi,[h_file]
        mov ecx,[h_mem]
        sub ecx,edi
        xor eax,eax
        rep stosb
        mov word [tmp],5A5Ah
        fninit
        fnstsw [tmp]
        cmp byte [tmp],0
        jne nofpu
        fldcw [cw_std]
        call ioinit
        call getticks
        mov [t0],eax
        mov [stacktop],esp      ; for the traceback
        call [h_main]
        xor eax,eax
exit:   push eax
        call closeall
        pop eax
quit:   mov ah,4Ch
        int 21h
nofpu:
        mov eax,m_fpu
        mov edx,m_fpul
        call errout
        mov al,255
        jmp exit

%endif
errout: push dword 2
        jmp outraw
; ------------------------------------------------------------ DOS services
%ifdef WIN32
outraw: ; [esp]=2 (stderr), eax=address, edx=length
        pop ecx
        push dword 0
        push dword nwr
        push edx
        push eax
        push dword [herr]
        api WriteFile
        ret
rt_cputime:                     ; user + kernel time, 100 ns units
        push dword tuser
        push dword tkern
        push dword tdummy
        push dword tdummy
        push dword -1
        api GetProcessTimes
        fild qword [tuser]
        fild qword [tkern]
        faddp st1,st0
        fmul qword [sec100ns]
        jmp round8
sv_clock:                       ; (count, rate): the performance counter, integer(8)
        mov eax,[esp+4]
        push eax
        api QueryPerformanceCounter
        mov eax,[esp+8]
        push eax
        api QueryPerformanceFrequency
        ret
%else
sv_clock: ret                   ; not used with DOS
; outraw: [esp]=handle, eax=address, edx=length (<= 4096); unbuffered
outraw: mov esi,eax
        mov ecx,edx
        push es
        push fs
        pop es
        mov edi,[h_buf]
        rep movsb
        pop es
        pop eax
        mov ecx,edx
        jmp dosout
dosout: jecxz norun                ; eax=handle ecx=count, data in fs buffer
        mov [r_bx],eax
        mov [r_cx],ecx
        mov eax,[h_buf]
        mov [r_dx],eax
        mov dword [r_ax],4000h
        mov ax,[h_rseg]
        mov [r_ds],ax
        mov ebx,21h
rmint:  mov edi,regs
        mov dword [r_sp],0
        xor ecx,ecx
        mov eax,0300h
        int 31h
norun:  ret
getticks:                       ; BIOS tick count -> eax
        mov dword [r_ax],0
        mov ebx,1Ah
        call rmint
        mov eax,[r_cx]
        shl eax,16
        mov ax,[r_dx]
        ret
rt_cputime:
        call getticks
        sub eax,[t0]
        jns .p
        add eax,1800B0h         ; midnight
.p:     mov [tmp],eax
        fild dword [tmp]
        fmul qword [ticksec]
        jmp round8

%endif
%include "os.asm"
%include "fpu.asm"
; ------------------------------------------------------------ integer(8)
rt_powl4:
        mov bl,1
        jmp rt_powl8.a
rt_powl8:
        mov bl,0
.a:     or edx,edx              ; a negative exponent: (1/x)**n
        jns .p
        neg eax
        adc edx,0
        neg edx
        fld1
        fdivrp st1,st0
        call .r
.p:     fld1                    ; st0=result st1=x
.l:     shr edx,1
        rcr eax,1
        jnc .n
        fmul st0,st1
        call .r
.n:     mov ecx,eax
        or ecx,edx
        jz .d
        fxch
        fmul st0,st0
        call .r
        fxch
        jmp .l
.d:     fstp st1
        ret
.r:     test bl,bl
        jz .x
        fstp dword [tmp]
        fld dword [tmp]
.x:     ret
rt_lround:
        cmp ecx,1
        jb .t
        je .n
        fldcw [cw_dn]
        cmp ecx,2
        je .i
        fldcw [cw_up]
        jmp .i
.n:     fldcw [cw_ext]          ; the sum is exact enough only with 64 bits
        ftst
        fnstsw ax
        sahf
        jb .m
        fadd dword [half]
        jmp .t
.m:     fsub dword [half]
.t:     fldcw [cw_trn]
.i:     sub esp,8
        fistp qword [esp]
        fldcw [cw_std]
        pop eax
        pop edx
        ret
rt_lmul:
        imul edx,ecx
        imul ebx,eax
        lea edi,[edx+ebx]
        mul ecx
        add edx,edi
        ret
rt_ldiv:
        mov esi,edx
        xor esi,ebx
        push esi                ; sign of the quotient
        push edx                ; and of the remainder
        or edx,edx
        jns .a
        neg eax
        adc edx,0
        neg edx
.a:     or ebx,ebx
        jns .b
        neg ecx
        adc ebx,0
        neg ebx
.b:     call udiv
        pop esi
        or esi,esi
        jns .c
        neg ecx
        adc ebx,0
        neg ebx
.c:     pop esi
        or esi,esi
        jns .d
        neg eax
        adc edx,0
        neg edx
.d:     ret
udiv:   or ebx,ebx              ; unsigned; quotient edx:eax, remainder ebx:ecx
        jnz .big
        mov ebx,eax
        mov eax,edx
        xor edx,edx
        div ecx
        mov esi,eax
        mov eax,ebx
        div ecx
        mov ecx,edx
        mov edx,esi
        xor ebx,ebx
        ret
.big:   push edx                ; [esp+12] n high, +8 low, +4 d high, +0 low
        push eax
        push ebx
        push ecx
        mov edi,ecx
        bsr ecx,ebx             ; shift both until the divisor has 32 bits
        shrd edi,ebx,cl
        shr ebx,cl
        shrd edi,ebx,1
        shrd eax,edx,cl
        shr edx,cl
        shrd eax,edx,1
        shr edx,1
        div edi                 ; the quotient or one more
        mov esi,eax
        mul dword [esp]
        mov ebx,[esp+4]
        imul ebx,esi
        add edx,ebx
        jc .less
        mov ecx,[esp+8]
        mov ebx,[esp+12]
        sub ecx,eax
        sbb ebx,edx
        jnc .ok
        add ecx,[esp]
        adc ebx,[esp+4]
        dec esi
        jmp .ok
.less:  mov ecx,[esp+8]
        mov ebx,[esp+12]
        sub ecx,eax
        sbb ebx,edx
        add ecx,[esp]
        adc ebx,[esp+4]
        dec esi
.ok:    add esp,16
        mov eax,esi
        xor edx,edx
        ret
rt_lmodulo:
        push ebx
        push ecx
        call rt_ldiv
        mov eax,ecx
        mov edx,ebx
        pop ecx
        pop ebx
        mov esi,eax
        or esi,edx
        jz .r
        mov esi,edx
        xor esi,ebx
        jns .r
        add eax,ecx
        adc edx,ebx
.r:     ret
rt_lpow:                        ; edx:eax ** ebx:ecx
        or ebx,ebx
        jns .pos
        mov esi,edx             ; negative exponent: 1, -1 or 0
        or esi,esi
        jnz .m1
        cmp eax,1
        je .r
        or eax,eax
        jnz .zero
        div eax                 ; 0**negative
.m1:    and esi,eax
        inc esi
        jnz .zero
        test cl,1
        jnz .r
        mov eax,1
        xor edx,edx
.r:     ret
.zero:  xor eax,eax
        xor edx,edx
        ret
.pos:   push ebp
        push dword 0            ; result
        push dword 1
.l:     mov ebp,ebx
        or ebp,ecx
        jz .e
        shr ebx,1
        rcr ecx,1
        jnc .sq
        push ebx
        push ecx
        push edx
        push eax
        mov ecx,[esp+16]
        mov ebx,[esp+20]
        call rt_lmul
        mov [esp+16],eax
        mov [esp+20],edx
        pop eax
        pop edx
        pop ecx
        pop ebx
.sq:    mov ebp,ebx
        or ebp,ecx
        jz .e
        push ebx
        push ecx
        mov ecx,eax
        mov ebx,edx
        call rt_lmul
        pop ecx
        pop ebx
        jmp .l
.e:     pop eax
        pop edx
        pop ebp
        ret
rt_lshift:
        or ecx,ecx
        js .right
        cmp ecx,64
        jae rt_lpow.zero
        test cl,32
        jz .s1
        mov edx,eax
        xor eax,eax
.s1:    shld edx,eax,cl
        shl eax,cl
        ret
.right: neg ecx
        cmp ecx,64
        jae rt_lpow.zero
        test cl,32
        jz .s2
        mov eax,edx
        xor edx,edx
.s2:    shrd eax,edx,cl
        shr edx,cl
        ret
; ------------------------------------------------------------ characters
rt_cmove:                       ; edi,edx <- esi,ecx with blank padding
        cmp ecx,edx
        jbe .a
        mov ecx,edx
.a:     sub edx,ecx
        mov eax,edi             ; overlapping strings: copy from the end if necessary
        sub eax,esi
        cmp eax,ecx
        jae .fwd
        push edi
        add edi,ecx
        push edi
        add esi,ecx
        dec esi
        dec edi
        std
        rep movsb
        cld
        pop edi
        pop eax
        jmp .pad
.fwd:   cmp ecx,16              ; string instructions take long to start
        ja .long
        jecxz .pad
.b:     mov al,[esi]
        inc esi
        mov [edi],al
        inc edi
        dec ecx
        jnz .b
        jmp .pad
.long:  mov eax,ecx
        and eax,3
        shr ecx,2
        rep movsd
        mov ecx,eax
        rep movsb
.pad:   mov ecx,edx
        jecxz .r
        mov eax,20202020h
        and edx,3
        shr ecx,2
        jz .p
        cmp ecx,8
        ja .fill
.f:     mov [edi],eax
        add edi,4
        dec ecx
        jnz .f
        jmp .p
.fill:  rep stosd
.p:     mov ecx,edx
        jecxz .r
.q:     mov [edi],al
        inc edi
        dec ecx
        jnz .q
.r:     ret
rt_ccomp:
.l:     mov al,' '
        mov ah,' '
        mov ebx,ecx
        or ebx,edx
        jz .eq
        jecxz .b
        lodsb
        dec ecx
.b:     or edx,edx
        jz .c
        mov ah,[edi]
        inc edi
        dec edx
.c:     cmp al,ah
        je .l
        mov eax,1
        ja .r
        neg eax
.r:     ret
.eq:    xor eax,eax
        ret

; ---- string stack: a chain of blocks; block: +0 previous block, +4 its pointer, +8 its end
rt_salloc:
        add eax,3
        and eax,-4
        mov ecx,[ar_p]
        lea edx,[ecx+eax]
        cmp edx,[ar_e]
        ja .new
        mov [ar_p],edx
        mov eax,ecx
        ret
.new:   push eax
        add eax,12
        cmp eax,65536
        jae .m
        mov eax,65536
.m:     push eax
        push ebx
        push esi
        push edi
        call malloc
        pop edi
        pop esi
        pop ebx
        pop ecx
        or eax,eax
        jz .no
        mov edx,[ar_b]
        mov [eax],edx
        mov edx,[ar_p]
        mov [eax+4],edx
        mov edx,[ar_e]
        mov [eax+8],edx
        mov [ar_b],eax
        add ecx,eax
        mov [ar_e],ecx
        add eax,12
        pop ecx
        add ecx,eax
        mov [ar_p],ecx
        ret
.no:    mov eax,2
        xor ecx,ecx
        jmp rt_error
rt_srelease:
.l:     mov ecx,[ar_b]
        jecxz .r
        lea edx,[ecx+12]
        cmp eax,edx
        jb .pop
        cmp eax,[ar_e]
        ja .pop
        mov [ar_p],eax
.r:     ret
.pop:   cmp dword [ecx],0
        jne .free
        mov [ar_p],edx          ; keep the first block
        ret
.free:  push eax
        mov eax,[ecx]
        mov [ar_b],eax
        mov eax,[ecx+4]
        mov [ar_p],eax
        mov eax,[ecx+8]
        mov [ar_e],eax
        mov eax,ecx
        call mfree
        pop eax
        jmp .l
rt_trim:
        or edx,edx
        jle .z
.l:     cmp byte [eax+edx-1],' '
        jne .r
        dec edx
        jnz .l
.r:     ret
.z:     xor edx,edx
        ret
rt_scopy:
        push edx
        push eax
        mov eax,edx
        call rt_salloc
        pop esi
        pop edx
        mov edi,eax
        mov ecx,edx
        rep movsb
        ret
rt_adjustl:
        call rt_scopy
        push eax
        mov edi,eax
        mov esi,eax
        mov ecx,edx
.s:     jecxz .pad
        cmp byte [esi],' '
        jne .c
        inc esi
        dec ecx
        jmp .s
.c:     rep movsb
.pad:   pop eax
        lea ecx,[eax+edx]
        sub ecx,edi
        push eax
        mov al,' '
        rep stosb
        pop eax
        ret
rt_adjustr:
        push edx
        push eax
        call rt_trim
        mov ebx,edx             ; used length
        pop esi
        mov eax,[esp]
        call rt_salloc
        pop edx
        push eax
        mov edi,eax
        mov ecx,edx
        sub ecx,ebx
        mov al,' '
        rep stosb
        mov ecx,ebx
        rep movsb
        pop eax
        ret
rt_repeat:
        or ecx,ecx
        jns .p
        xor ecx,ecx
.p:     push ecx
        push edx
        push eax
        mov eax,edx
        imul eax,ecx
        push eax
        call rt_salloc
        pop edx                 ; total length
        pop ebx                 ; string
        pop ecx                 ; its length
        pop esi                 ; count
        push eax
        mov edi,eax
.l:     dec esi
        js .d
        push esi
        push ecx
        mov esi,ebx
        rep movsb
        pop ecx
        pop esi
        jmp .l
.d:     pop eax
        ret
rt_concat:
        push ecx
        push eax
        xor edx,edx
.s:     add edx,[eax+4]
        add eax,8
        dec ecx
        jnz .s
        push edx
        mov eax,edx
        call rt_salloc
        pop edx
        pop ebx
        pop ecx
        push eax
        mov edi,eax
.l:     push ecx
        mov esi,[ebx]
        mov ecx,[ebx+4]
        rep movsb
        pop ecx
        add ebx,8
        dec ecx
        jnz .l
        pop eax
        ret
rt_sassign:
        cmp dword [eax],0
        je .new
        cmp ecx,[eax+4]
        jne .new
        mov edi,[eax]           ; same length: keep the storage
        mov edx,ecx
        jmp rt_cmove
.new:   push eax
        push esi
        push ecx
        mov eax,ecx
        call malloc
        pop ecx
        pop esi
        pop ebx
        or eax,eax
        jz .no
        mov [ebx+4],ecx
        mov edi,eax
        rep movsb
        mov edx,[ebx]
        mov [ebx],eax
        or edx,edx
        jz .r
        mov eax,edx
        jmp mfree
.r:     ret
.no:    mov eax,2
        xor ecx,ecx
        jmp rt_error

; ------------------------------------------------------------ arrays
; array descriptor: +0 address of the first element (0 = not allocated)
;                   +4 virtual origin = address - sum(lb*stride)
;                   +8+12*(d-1): lower bound, extent, stride in bytes
; status: 0 ok, 1 already allocated, 2 out of memory, 3 not allocated, 4 shapes differ,
;   5 pointer not associated, 6 target cannot be deallocated
; The word in front of it is marked, so that
; deallocation can tell it from other targets
PMARK   equ 5A17C0D3h
rt_pcheck:
        mov edx,[eax]
        mov eax,5
        or edx,edx
        jz .r
        inc eax
        mov ecx,edx
        xor ecx,PMARK
        cmp [edx-4],ecx
        jne .r
        xor eax,eax
        mov [edx-4],eax
.r:     ret
rt_associated:                  ; same target: address, extents and strides
        mov edx,[eax]
        or edx,edx
        jz .no
        cmp edx,[ebx]
        jne .no
        jecxz .yes
.l:     mov edx,[eax+12]
        cmp edx,[ebx+12]
        jne .no
        or edx,edx
        jz .no
        dec edx
        jz .one
        mov edx,[eax+16]
        cmp edx,[ebx+16]
        jne .no
.one:   add eax,12
        add ebx,12
        dec ecx
        jnz .l
.yes:   mov eax,1
        ret
.no:    xor eax,eax
        ret
rt_dealloc:
        mov ecx,[eax]
        jecxz .no
        mov dword [eax],0
        mov eax,ecx
        call mfree
        xor eax,eax
        ret
.no:    mov eax,3
        ret
rt_ashape:
        or eax,eax              ; absent optional argument
        jnz .p0
        mov [ebx],eax
        ret
.p0:    mov esi,eax
        mov edi,ebx
        push edi
        mov edx,[esi]
        mov [edi],edx
.l:     mov ebx,[esi+12]
        mov [edi+12],ebx
        mov eax,[edi+8]
        or ebx,ebx
        jnz .p
        mov eax,1
        mov [edi+8],eax
.p:     mov ebx,[esi+16]
        mov [edi+16],ebx
        imul eax,ebx
        sub edx,eax
        add esi,12
        add edi,12
        dec ecx
        jnz .l
        pop edi
        mov [edi+4],edx
        ret
rt_conform:
.l:     mov edx,[eax+12]
        cmp edx,[ebx+12]
        jne .no
        add eax,12
        add ebx,12
        dec ecx
        jnz .l
        xor eax,eax
        ret
.no:    mov eax,4
        ret
%ifdef WIN32
malloc: add eax,8               ; eax bytes -> eax address or 0; the word at address-4 is free for
        jc .no                  ; the mark of rt_pallocate
        push eax
        push dword 0
        push dword [heap]
        api HeapAlloc
        or eax,eax
        jz .r
        mov dword [eax+4],0
        add eax,8
.r:     ret
.no:    xor eax,eax
        ret
mfree:  sub eax,8
        push eax
        push dword 0
        push dword [heap]
        api HeapFree
        ret
%else
; free list sorted by address; block: +0 size including the 8-byte header, +4 next free (or the
; mark of rt_pallocate)
malloc: add eax,15
        jc .none
        and eax,-8
        cmp eax,16
        jae .again
        mov eax,16
.again: mov esi,fhead
.s:     mov edi,[esi+4]
        or edi,edi
        jz .grow
        cmp [edi],eax
        jae .hit
        mov esi,edi
        jmp .s
.hit:   mov edx,[edi]
        sub edx,eax
        mov ecx,[edi+4]
        cmp edx,16
        jb .whole
        lea ebx,[edi+eax]       ; keep the rest free
        mov [ebx],edx
        mov [ebx+4],ecx
        mov [esi+4],ebx
        mov [edi],eax
        jmp .ok
.whole: mov [esi+4],ecx
.ok:    lea eax,[edi+8]
        ret
.grow:  push eax
        call morecore
        pop eax
        jnc .again
.none:  xor eax,eax
        ret
morecore:                       ; get at least eax bytes from the DPMI host
        cmp eax,65536
        jae .m
        mov eax,65536
.m:     add eax,4095
        and eax,-4096
        push eax
        mov ecx,eax
        shld ebx,eax,16
        mov ax,0501h
        int 31h
        pop eax
        jc .r
        shl ebx,16
        mov bx,cx
        push eax                ; size
        push ebx                ; linear address
        mov bx,ds
        mov ax,6
        int 31h
        pop ebx
        shl ecx,16
        mov cx,dx
        sub ebx,ecx             ; offset within our segment
        pop eax
        lea edx,[ebx+eax-1]     ; last byte used
        mov ecx,ds
        lsl ecx,ecx
        cmp edx,ecx
        jbe .in
        push eax
        push ebx
        mov ecx,edx
        shr ecx,16
        or edx,0FFFh
        mov bx,ds
        mov ax,8
        int 31h
        mov ax,ds               ; reload the changed descriptor
        mov ds,ax
        mov es,ax
        mov ss,ax
        pop ebx
        pop eax
.in:    mov [ebx],eax
        lea eax,[ebx+8]
        call mfree
        clc
.r:     ret
mfree:  lea edi,[eax-8]
        mov esi,fhead
.s:     mov edx,[esi+4]
        or edx,edx
        jz .ins
        cmp edx,edi
        ja .ins
        mov esi,edx
        jmp .s
.ins:   mov [edi+4],edx
        mov [esi+4],edi
        mov ecx,[edi]
        lea eax,[edi+ecx]
        cmp eax,edx
        jne .prev
        add ecx,[edx]           ; merge with the next block
        mov [edi],ecx
        mov ecx,[edx+4]
        mov [edi+4],ecx
.prev:  mov eax,[esi]
        add eax,esi
        cmp eax,edi
        jne .r
        mov ecx,[edi]           ; merge with the previous block
        add [esi],ecx
        mov ecx,[edi+4]
        mov [esi+4],ecx
.r:     ret
%endif

; ------------------------------------------------------------ data
%ifdef WIN32
        section .rtdata
h_main  dd 0                    ; 0  patched: entry of main program
h_stack dd 0                    ; 4  patched: stack size
ar_p    dd 0                    ; 8  string stack pointer, also used by generated code
        times 44-($-$$) db 0
tbtable dd 0                    ; 44 patched: the table for the traceback, see src/m_emit.f90 (make_table)
        times 64-($-$$) db 0
RVA     equ -400000h
        dd 0,0,0,dllname+RVA,iat+RVA            ; import descriptor (RVA 1040h)
        dd 0,0,0,0,0
iat:
GetStdHandle    dd n1+RVA
GetFileType     dd n2+RVA
WriteFile       dd n3+RVA
ExitProcess     dd n4+RVA
GetProcessTimes dd n5+RVA
SetUnhandledExceptionFilter dd n6+RVA
GetProcessHeap  dd n7+RVA
HeapAlloc       dd n8+RVA
HeapFree        dd n9+RVA
CreateFileA     dd n10+RVA
ReadFile        dd n11+RVA
SetFilePointer  dd n12+RVA
CloseHandle     dd n13+RVA
DeleteFileA     dd n14+RVA
SetEndOfFile    dd n15+RVA
GetFileAttributesA dd n16+RVA
GetCommandLineA dd n17+RVA
QueryPerformanceCounter   dd n18+RVA
QueryPerformanceFrequency dd n19+RVA
        dd 0
dllname db 'KERNEL32.dll',0
        align 2, db 0
n1      db 0,0,'GetStdHandle',0
        align 2, db 0
n2      db 0,0,'GetFileType',0
        align 2, db 0
n3      db 0,0,'WriteFile',0
        align 2, db 0
n4      db 0,0,'ExitProcess',0
        align 2, db 0
n5      db 0,0,'GetProcessTimes',0
        align 2, db 0
n6      db 0,0,'SetUnhandledExceptionFilter',0
        align 2, db 0
n7      db 0,0,'GetProcessHeap',0
        align 2, db 0
n8      db 0,0,'HeapAlloc',0
        align 2, db 0
n9      db 0,0,'HeapFree',0
        align 2, db 0
n10      db 0,0,'CreateFileA',0
        align 2, db 0
n11      db 0,0,'ReadFile',0
        align 2, db 0
n12      db 0,0,'SetFilePointer',0
        align 2, db 0
n13      db 0,0,'CloseHandle',0
        align 2, db 0
n14      db 0,0,'DeleteFileA',0
        align 2, db 0
n15      db 0,0,'SetEndOfFile',0
        align 2, db 0
n16      db 0,0,'GetFileAttributesA',0
        align 2, db 0
n17     db 0,0,'GetCommandLineA',0
        align 2, db 0
n18      db 0,0,'QueryPerformanceCounter',0
        align 2, db 0
n19      db 0,0,'QueryPerformanceFrequency',0
m_div   db 'Runtime error: integer division by zero or overflow',13,10
m_divl  equ $-m_div
m_stk   db 'Runtime error: stack overflow (see option -stack)',13,10
m_stkl  equ $-m_stk
m_acc   db 'Runtime error: invalid memory access',13,10
m_accl  equ $-m_acc
        align 8, db 0
sec100ns dq 1.0e-7
%endif
        align 8, db 0
ln2hi   dq 3FE62E42FEE00000h
ln2lo   dq 3DEA39EF35793C76h
ticksec dq 0.054925401154196
quarter dd 0.25
half    dd 0.5
two     dd 2.0
c50     dd 50.0
cw_std  dw CW_STD
cw_ext  dw CW_EXT
cw_trn  dw CW_EXT | 0C00h
cw_dn   dw CW_EXT | 0400h
cw_up   dw CW_EXT | 0800h
m_crlf  db 13,10
m_fpu   db 'A 387 coprocessor is required',13,10
m_fpul  equ $-m_fpu
%ifdef WIN32
        times 3072-($-$$) db 0
        absolute 401C00h        ; zero-initialised by Windows
tuser   resq 1
tkern   resq 1
tdummy  resq 1
tmp     resq 2
heap    resd 1
ar_b    resd 1
ar_e    resd 1
herr    resd 1
nwr     resd 1
args    resd 1
tb_pc   resd 1                  ; the place of a crash, for the traceback; 0: none
tb_bp   resd 1
tb_sp   resd 1
        alignb 4
BSSEND  equ $
%if BSSEND > 404000h
%error "runtime data too large"
%endif
%else
        align 4
fhead   dd 0,0
ar_b    dd 0
ar_e    dd 0
t0      dd 0
args    dd 0
stacktop dd 0                   ; the end of the stack, for the traceback
tb_pc   dd 0                    ; always 0: DOS programs have no handler of exceptions
tb_bp   dd 0
tb_sp   dd 0
regs:   times 16 db 0
r_bx    dd 0
r_dx    dd 0
r_cx    dd 0
r_ax    dd 0
r_fl    dw 0
        dw 0
r_ds    dw 0
        dw 0,0,0,0
r_sp    dw 0,0
        align 8
tmp     dq 0,0
        align 4
        align 16
%endif
