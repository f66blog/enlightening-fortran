; rtx64.asm - runtime library for 64-bit Windows programs, placed at the start of every image.
; build: nasm -f bin rtx64.asm -o rtx64.bin; nasm -f bin -DLINUX rtx64.asm -o rtl64.bin for Linux, with linux.asm;
; nasm -f bin -DLINUX -DWASM rtx64.asm -o rta64.bin for WebAssembly: without threads, signals and tests of the processor
; (-DTRACEBACK, rtb64.bin: the same with the traceback, see sv_frame)
; with -DBARE -DBASE=400000h rtq64.bin, with -DBARE -DBASE=4FF50000h -DSMALL rtp64.bin for RISC-V without an operating system
; with -DARM for AArch64, see src/m_arm64.f90 and linux.asm
; Image base 400000h; the first 3072 bytes are the initialised data at 401000h, the rest is the code
; at 404000h. Calling convention of the entries: arguments in registers, as in rt32.asm;
; words have 8 bytes, default integers are extended by their sign; an integer(8) is in rax, the second
; one in rcx; a real number is in xmm8. Everything except rbp and rsp may be destroyed.
        bits 64
%ifdef ARM
%define WASM
%define NATIVE
%endif
%ifndef WASM
%define NATIVE
%endif
%ifdef ARM
%macro  getsp 1                 ; register <- the stack pointer of the processor
        rdfsbase %1
%endmacro
%macro  unlock 1
        mfence
        mov dword %1,0
%endmacro
%else
%macro  unlock 1
        mov dword %1,0
%endmacro
%endif
%ifdef SMALL                    ; there are only some 100 KB of memory
STRINGS equ 4096
%else
STRINGS equ 65536
%endif
        default abs
%ifdef BARE                     ; RISC-V without an operating system, see src/m_riscv32.f90: BASE is the start of the program,
        section .rtdata start=0 vstart=BASE+1000h        ; the code is only there for the translation
        section .text start=3072 vstart=60000000h
%else
        section .rtdata start=0 vstart=401000h
        section .text start=3072 vstart=404000h
%endif
%ifndef LINUX
; call a function of Windows: rcx, rdx, r8, r9 are set; further arguments follow the name
; Windows may change xmm0 to xmm5, which can hold values of an expression, and r10 and r11, which can
; hold variables like r12 to r15 and xmm10 to xmm15
%macro  api 1-4
        push rbp
        mov rbp,rsp
        and rsp,-16
        sub rsp,176
        mov [rsp+160],r10
        mov [rsp+168],r11
        movapd [rsp+64],xmm0
        movapd [rsp+80],xmm1
        movapd [rsp+96],xmm2
        movapd [rsp+112],xmm3
        movapd [rsp+128],xmm4
        movapd [rsp+144],xmm5
%if %0 > 1
        mov qword [rsp+32],%2
%endif
%if %0 > 2
        mov qword [rsp+40],%3
%endif
%if %0 > 3
        mov qword [rsp+48],%4
%endif
        call [%1]
        movapd xmm0,[rsp+64]
        movapd xmm1,[rsp+80]
        movapd xmm2,[rsp+96]
        movapd xmm3,[rsp+112]
        movapd xmm4,[rsp+128]
        movapd xmm5,[rsp+144]
        mov r10,[rsp+160]
        mov r11,[rsp+168]
        mov rsp,rbp
        pop rbp
%endmacro
%endif
%macro  extend 0                ; the same instruction in two forms, so that rt/*.bin stay as they were
%ifdef LINUX
        movsxd rax,eax
%else
        cdqe
%endif
%endmacro
%macro  arg 2                   ; register <- the word that argument %2 refers to
        mov %1,[rsp+8*%2]
        mov %1,[%1]
%endmacro
%macro  argi 2                  ; the same for a default integer
        mov %1,[rsp+8*%2]
        movsxd %1,dword [%1]
%endmacro
        jmp strict near rt_start
%ifdef WASM
        jmp strict near finish
%ifdef TRACEBACK
        jmp strict near divide  ; at 10, see src/m_wasm.f90 (check_divisor)
%endif
%endif
        times 64-($-$$) db 0CCh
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
        ent x_powi8            ; 10 st0**eax
        ent x_powi4            ; 11
        ent in_fortran          ; 12 st1**st0
        ent in_fortran          ; 13
        ent in_fortran          ; 14
        ent in_fortran          ; 15
        ent in_fortran          ; 16
        ent in_fortran          ; 17
        ent in_fortran          ; 18
        ent in_fortran          ; 19
        ent in_fortran          ; 20
        ent in_fortran          ; 21
        ent in_fortran          ; 22 atan2(st1,st0)
        ent in_fortran          ; 23
        ent in_fortran          ; 24
        ent in_fortran          ; 25
        ent x_trunc            ; 26 st0 -> eax
        ent x_nint             ; 27
        ent x_floor            ; 28
        ent x_ceil             ; 29
        ent in_fortran          ; 30 mod(st1,st0)
        ent in_fortran          ; 31
        ent rt_cmove            ; 32 edi,edx <- esi,ecx
        ent rt_ccomp            ; 33 (esi,ecx) ? (edi,edx) -> eax -1/0/1
        ent in_fortran          ; 34 eax=index ecx=line
        ent x_cputime          ; 35 -> st0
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
        ent x_aint             ; 72 st0
        ent x_anint            ; 73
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
        ent x_lround           ; 87 st0, ecx=0 truncate 1 nearest 2 down 3 up
        ent in_fortran          ; 88 st1,st0
        ent x_powl8            ; 89 st0 ** edx:eax
        ent x_powl4            ; 90
        ent in_fortran          ; 91 log(hypot(st1,st0))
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
        ent in_fortran          ; 127 after a crash: where it happened (tb_pc and the others)
in_fortran:
        int3

; ------------------------------------------------------------ start / stop
%ifdef LINUX
%include "linux.asm"
%else
rt_start:
        cld
        mov ecx,[h_stack]       ; touch the stack page by page so that large
        shr ecx,12              ; frames never jump over the guard page
        mov rax,rsp
.t:     sub rax,4096
        test [rax],eax
        dec ecx
        jnz .t
        api GetProcessHeap
        mov [heap],rax
        mov rax,[gs:8]          ; the stack of the main thread, for the traceback in other threads
        mov [mainhigh],rax
        mov rax,[gs:1478h]
        mov [mainlow],rax
        call ioinit
        mov ecx,1
        mov edx,crash
        api AddVectoredExceptionHandler
        cmp dword [avx],0
        je .run
        call has_avx2
        jnz .run
        mov r10d,m_avx
        mov r11d,m_avxl
        jmp crash.m
.run:   call [h_main]
        xor eax,eax
exit:   push rax
        call closeall
        pop rax
quit:   push rax
        mov eax,[atend]
        or eax,eax
        jz .last
        mov dword [atend],0     ; it may stop the program itself
        call rax
.last:  pop rax
        mov ecx,eax
        api ExitProcess
crash:  mov rax,[rcx]           ; EXCEPTION_POINTERS*
        mov r9d,[rax]           ; exception code
        mov r10d,m_div
        mov r11d,m_divl
        cmp r9d,0C0000094h
        je .ours
        cmp r9d,0C0000095h
        je .ours
        mov r10d,m_stk
        mov r11d,m_stkl
        cmp r9d,0C00000FDh
        je .ours
        mov r10d,m_acc
        mov r11d,m_accl
        cmp r9d,0C0000005h
        je .ours
        cmp r9d,0C0000096h
        je .ours
        xor eax,eax             ; not ours: go on searching
        ret
.ours:  mov rax,[rcx+8]         ; CONTEXT: for the traceback
        or rax,rax
        jz .m
        mov rdx,[rax+0F8h]      ; Rip
        mov [tb_pc],rdx
        mov rdx,[rax+0A0h]      ; Rbp
        mov [tb_bp],rdx
        mov rdx,[rax+98h]       ; Rsp
        mov [tb_sp],rdx
        cmp r9d,0C00000FDh
        jne .m
        mov eax,[tbtable]       ; after a stack overflow on a stack of its own
        or eax,eax
        jz .m
        mov eax,[rax+8]
        or eax,eax
        jz .m
        and rax,-16
        lea rsp,[rax-8]
.m:     push r10
        push r11
        call flush
        mov ecx,-12
        api GetStdHandle
        mov rcx,rax
        pop r8
        pop rdx
        mov r9d,nwr
        api WriteFile,0
        cmp qword [tb_pc],0
        je .c
        call traceback
.c:     call closeall
        mov eax,3
        mov dword [atend],0     ; nothing with the GPU after a crash
        jmp quit
x_cputime:                      ; user + kernel time, 100 ns units
        mov rcx,-1
        mov edx,tdummy
        mov r8d,tdummy
        mov r9d,tkern
        api GetProcessTimes,tuser
        mov rax,[tuser]
        add rax,[tkern]
        cvtsi2sd xmm8,rax
        mulsd xmm8,[sec100ns]
        ret

sv_clock:                       ; (count, rate): the performance counter, integer(8)
        mov rcx,[rsp+8]
        api QueryPerformanceCounter
        mov rcx,[rsp+16]
        api QueryPerformanceFrequency
        ret

; ------------------------------------------------------------ services for lib/*.f90
; called like Fortran procedures: argument k is at [rsp+8*k]; a string is an address and a length
sv_write:                       ; (handle, string) -> eax bytes
        argi rcx,1
        mov rdx,[rsp+16]
        mov r8,[rsp+24]
        mov r9d,nwr
        mov dword [nwr],0
        api WriteFile,0
        mov eax,[nwr]
        ret
sv_read:                        ; (handle, string) -> eax bytes, at most 4096
        argi rcx,1
        mov rdx,[rsp+16]
        mov r8,[rsp+24]
        cmp r8,4096
        jbe .a
        mov r8d,4096
.a:     mov r9d,nwr
        mov dword [nwr],0
        api ReadFile,0
        mov eax,[nwr]
        ret
sv_seek:                        ; (handle, distance, whence) -> rax
        argi rcx,1
        arg rdx,2
        argi r9,3
        mov r8d,position
        api SetFilePointerEx
        mov rax,[position]
        ret
sv_open:                        ; (name, mode, create) -> eax handle or -1
        mov rcx,[rsp+8]
        argi rax,3
        mov edx,[.acc+rax*4]
        argi rax,4
        add eax,eax             ; CREATE_ALWAYS, else OPEN_EXISTING
        jnz .c
        mov eax,3
.c:     mov r8d,3               ; others may read and write
        xor r9d,r9d
        api CreateFileA,rax,128,0
        extend
        ret
.acc    dd 80000000h,40000000h,0C0000000h
sv_close:
        argi rcx,1
        api CloseHandle
        ret
sv_delete:
        mov rcx,[rsp+8]
        api DeleteFileA
        ret
sv_exists:                      ; (name) -> eax 0 or 1
        mov rcx,[rsp+8]
        api GetFileAttributesA
        cmp eax,-1
        je .no
        test al,16              ; a directory
        jnz .no
        mov eax,1
        ret
.no:    xor eax,eax
        ret
sv_truncate:
        argi rcx,1
        api SetEndOfFile
        ret
sv_terminal:                    ; (handle) -> eax 0 or 1
        argi rcx,1
        api GetFileType
        cmp eax,2
        mov eax,0
        sete al
        ret
sv_standard:                    ; (0 input 1 output 2 error) -> eax handle
        argi rcx,1
        neg ecx
        sub ecx,10
        api GetStdHandle
        extend
        ret
sv_exit:                        ; (code): files are closed already
        argi rax,1
        jmp quit
sv_linux:
        xor eax,eax
        ret
sv_syscall:
        mov rax,-38
        ret
%endif
sv_frame:                       ; (info): integer(8) info(9), see os_frame in lib/r_io.f90
        mov rax,[rsp+8]
%ifdef NATIVE
%ifdef ARM
        lea rcx,[h_main]        ; macOS moves the program (src/m_arm64.f90, write_mac): the distance
        mov edx,401h            ; 401000h, not as an address
        shl edx,12
        sub rcx,rdx
        mov [rax+64],rcx        ; for the addresses in the table
        mov edx,[tbtable]
        or edx,edx
        jz .none
        add rcx,rdx
        mov [rax+16],rcx
        mov rcx,[tb_lr]         ; x30 after a crash
        mov [rax+48],rcx
        mov rcx,[tb_pc]
%else
        mov ecx,[tbtable]
        mov [rax+16],rcx
        mov rcx,[tb_pc]
%endif
        mov [rax+8],rcx
        jrcxz .own
        mov rcx,[tb_bp]         ; after a crash
        mov [rax],rcx
        mov rcx,[tb_sp]
        mov [rax+40],rcx
        jmp .stack
.own:   mov [rax],rbp           ; that of the procedure that calls this one
        mov [rax+40],rsp
.stack:
%ifdef LINUX
        mov rcx,[stacklow]
        mov [rax+72],rcx        ; the stack of the main thread
        mov [rax+24],rcx
        add rcx,[h_stack]
        add rcx,131072
        mov [rax+80],rcx
        mov [rax+32],rcx
        mov rcx,[gs:1478h]
        cmp rcx,[stacklow]
        je .main
        mov [rax+24],rcx        ; another thread, see rt/par64.asm (spawn)
        mov rcx,[gs:1480h]
        mov [rax+32],rcx
.main:
%else
        mov rcx,[gs:16]         ; the stack of this thread: StackLimit and StackBase
        mov [rax+24],rcx
        mov rcx,[gs:8]
        mov [rax+32],rcx
        mov rcx,[mainlow]       ; that of the main thread
        mov [rax+72],rcx
        mov rcx,[mainhigh]
        mov [rax+80],rcx
%endif
        ret
%elifdef TRACEBACK              ; WebAssembly (rtb64.bin): src/m_wasm.f90 writes the frame of the caller and the return address
        mov ecx,[tbtable]       ; below the stack pointer before each call, as push rbp would
        mov [rax+16],rcx
        mov rcx,[tb_pc]
        mov [rax+8],rcx
        jrcxz .own
        mov rcx,[tb_bp]         ; after a trap, see wasm/host.js
        mov [rax],rcx
        mov rcx,[tb_sp]
        mov [rax+40],rcx
        jmp .stack
.own:   mov rcx,[rsp-8]         ; the frame of the procedure that calls this one
        mov [rax],rcx
        mov [rax+40],rsp
.stack: mov qword [rax+24],16   ; the stack ends at 0
        mov qword [rax+72],16
        mov rcx,[args]
        mov [rax+32],rcx
        mov [rax+80],rcx
        ret
%endif
%ifdef ARM
.none:
%endif
        mov qword [rax+16],0    ; no table here
        ret
%ifndef WASM
has_avx2:                       ; ZF=0: yes, and the system keeps the registers
        xor eax,eax
        cpuid
        cmp eax,7
        jb .no
        mov eax,1
        cpuid
        and ecx,18001000h       ; xgetbv possible, AVX, FMA
        cmp ecx,18001000h
        jne .no
        xor ecx,ecx
        xgetbv
        and eax,6
        cmp eax,6
        jne .no
        mov eax,7
        xor ecx,ecx
        cpuid
        test ebx,20h
        ret
.no:    xor eax,eax
        ret
%endif
sv_address:                     ; (pointer to a scalar, address)
        mov rax,[rsp+8]
        arg rcx,2
        mov [rax],rcx
        ret
sv_text:                        ; (pointer to a string, address, length); a string argument is two words
        mov rax,[rsp+8]
        arg rcx,3
        mov [rax],rcx
        arg rcx,4
        mov [rax+8],rcx
        ret
sv_multiply:                    ; (d, n, m, a): d = d * m + a -> eax the next digit
        mov rdi,[rsp+8]
        argi rcx,2
        mov rbx,[rsp+24]
        mov ebx,[rbx]
        mov rsi,[rsp+32]
        mov esi,[rsi]
.l:     mov eax,[rdi]
        imul rax,rbx
        add rax,rsi
        mov [rdi],eax
        mov rsi,rax
        shr rsi,32
        add rdi,4
        dec rcx
        jnz .l
        movsxd rax,esi
        ret
sv_divide:                      ; (d, n, m): d = d / m -> eax the remainder
        mov rdi,[rsp+8]
        argi rcx,2
        mov rbx,[rsp+24]
        mov ebx,[rbx]
        xor edx,edx
.l:     mov eax,[rdi+rcx*4-4]
        div ebx
        mov [rdi+rcx*4-4],eax
        dec rcx
        jnz .l
        movsxd rax,edx
        ret
sv_getmem:                      ; (bytes) -> rax address or 0
        arg rax,1
malloc: mov r8,rax              ; the 4 bytes in front of the result are free for the mark of pointers
        add r8,16
%ifdef NATIVE
        jo .no
        cmp r8,1048576
        jb .heap
        mov r9d,[bigget]
        or r9d,r9d
        jnz .big
%endif
.heap:
%ifdef LINUX
        call heapalloc
%else
        mov rcx,[heap]
        xor edx,edx
        api HeapAlloc
%endif
        or rax,rax
        jz .r
        mov dword [rax+12],0
        add rax,16
.r:     ret
%ifdef NATIVE
.big:   lock bts dword [biglock],0
        jc .heap                ; another thread is there: this one takes the ordinary way
        push rbx
        push rsi
        push rdi
        push r8
        push rsp                ; address of the size
        call r9
        pop rcx
        pop r8
        pop rdi
        pop rsi
        pop rbx
        unlock [biglock]
        or rax,rax
        jz .heap
        mov dword [rax+12],0
        add rax,16
        ret
.no:    xor eax,eax
        ret
%endif
sv_freemem:
        arg rax,1
mfree:  lea r8,[rax-16]
%ifdef NATIVE
        mov r9d,[bigfree]
        or r9d,r9d
        jz .heap
        test r8d,65535          ; those have addresses like that
        jnz .heap
.wait:  lock bts dword [biglock],0
        jc .wait
        push rbx
        push rsi
        push rdi
        push r8
        push rsp
        call r9
        pop rcx
        pop r8
        pop rdi
        pop rsi
        pop rbx
        unlock [biglock]
        or rax,rax
        jz .heap
        ret
%endif
.heap:
%ifdef LINUX
        jmp heapfree
%else
        mov rcx,[heap]
        xor edx,edx
        api HeapFree
        ret
%endif
sv_move:                        ; (to, from, bytes): no overlap
        arg rdi,1
        arg rsi,2
        arg rcx,3
        mov edx,ecx
        shr rcx,3
        rep movsq
        mov ecx,edx
        and ecx,7
        rep movsb
        ret
sv_clear:                       ; (to, bytes)
        arg rdi,1
        arg rcx,2
        xor eax,eax
        mov edx,ecx
        shr rcx,3
        rep stosq
        mov ecx,edx
        and ecx,7
        rep stosb
        ret
sv_call:                        ; (procedure, object): both are addresses
        arg rax,1
        arg rcx,2
        push rcx
        call rax
        pop rcx
        ret
sv_elements:                    ; (to, from, n, size, stride to, stride from)
        arg rdi,1
        arg rsi,2
        arg rbx,3
        arg r8,4
        arg rdx,5
        arg r9,6
        or rbx,rbx
        jle .r
        cmp r8,4
        je .four
        cmp r8,8
        je .eight
.l:     push rsi
        push rdi
        mov rcx,r8
        rep movsb
        pop rdi
        pop rsi
        add rsi,r9
        add rdi,rdx
        dec rbx
        jnz .l
.r:     ret
.four:  mov eax,[rsi]
        mov [rdi],eax
        add rsi,r9
        add rdi,rdx
        dec rbx
        jnz .four
        ret
.eight: mov rax,[rsi]
        mov [rdi],rax
        add rsi,r9
        add rdi,rdx
        dec rbx
        jnz .eight
        ret
sv_ints:                        ; (pointer to an array, address, n)
        mov edx,4
        jmp setptr
sv_words:
        mov edx,8
setptr: mov rax,[rsp+8]
        arg rcx,2
        mov [rax],rcx
        sub rcx,rdx
        mov [rax+8],rcx
        mov qword [rax+16],1
        argi rcx,3
        mov [rax+24],rcx
        mov [rax+32],rdx
        ret
sv_mark:                        ; (address) see rt_pcheck
        arg rdx,1
        mov ecx,edx
        xor ecx,PMARK
        mov [rdx-4],ecx
        ret
sv_same:
        mov rax,[rsp+8]
        ret
%ifndef LINUX
sv_command:                     ; (pointer to a string): the command line with the program name
        api GetCommandLineA
        mov rcx,[rsp+8]
        mov [rcx],rax
        xor edx,edx
.l:     cmp byte [rax+rdx],0
        je .r
        inc rdx
        jmp .l
.r:     mov [rcx+8],rdx
        ret

%endif
; ------------------------------------------------------------ real numbers
; the argument is in xmm8, a real result comes in xmm8; xmm0 to xmm7 are kept.
; exp, sin and the like are in lib/r_math.f90; they get the addresses of their arguments. No static memory is used,
; because several threads may be here
x_powl4:                        ; integer(8) as exponent; negative: (1/x)**n
        mov bl,1
        jmp powl
x_powl8:
        mov bl,0
powl:   or rax,rax
        jns power
        neg rax
        movsd xmm9,[one]
        divsd xmm9,xmm8
        movapd xmm8,xmm9
        test bl,bl
        jz power
        cvtsd2ss xmm8,xmm8
        cvtss2sd xmm8,xmm8
        jmp power
x_powi4:                        ; negative: 1/(x**n)
        mov bl,1
        jmp power
x_powi8:
        mov bl,0
power:  ; xmm8 ** rax; bl=1: round every product to single precision; same steps as in fpu.asm
        movsd xmm9,[one]
        mov rcx,rax
        or rax,rax
        jns .l
        neg rax
.l:     shr rax,1
        jnc .n
        mulsd xmm9,xmm8
        test bl,bl
        jz .n
        cvtsd2ss xmm9,xmm9
        cvtss2sd xmm9,xmm9
.n:     or rax,rax
        jz .d
        mulsd xmm8,xmm8
        test bl,bl
        jz .l
        cvtsd2ss xmm8,xmm8
        cvtss2sd xmm8,xmm8
        jmp .l
.d:     or rcx,rcx
        jns .r
        movsd xmm8,[one]
        divsd xmm8,xmm9
        ret
.r:     movapd xmm8,xmm9
        ret
x_trunc:
        cvttsd2si eax,xmm8
        extend
        ret
x_nint: mov ecx,1
        jmp round32
x_floor:
        mov ecx,2
        jmp round32
x_ceil: mov ecx,3
round32:
        call x_lround
        movsxd rcx,eax
        cmp rcx,rax
        je .r
        mov eax,80000000h       ; does not fit
        extend
.r:     ret
x_lround:                       ; ecx=0 truncate 1 nearest 2 down 3 up
        cvttsd2si rax,xmm8
        jecxz .r
        cvtsi2sd xmm9,rax
        cmp ecx,2
        je .dn
        ja .up
        subsd xmm8,xmm9         ; the fraction, exact
        movsd xmm9,[halfs]
        ucomisd xmm8,xmm9
        jp .r
        jae .inc
        xorpd xmm9,[sign]
        ucomisd xmm8,xmm9
        ja .r
.dec:   dec rax
.r:     ret
.dn:    ucomisd xmm9,xmm8
        ja .dec
        ret
.up:    ucomisd xmm8,xmm9
        jna .r
.inc:   inc rax
        ret
x_aint: xor ecx,ecx
        jmp whole
x_anint:
        mov ecx,1
whole:  movapd xmm9,xmm8
        andpd xmm9,[others]
        ucomisd xmm9,[two52]    ; large numbers, infinity and NaN are whole
        jp .r
        jae .r
        push rax
        movsd [rsp],xmm8
        call x_lround
        movsd xmm8,[rsp]
        lea rsp,[rsp+8]
        andpd xmm8,[sign]       ; for a negative zero
        cvtsi2sd xmm9,rax
        orpd xmm8,xmm9
.r:     ret

rt_ipow:                        ; eax**ecx
        mov ebx,eax
        mov eax,1
        or ecx,ecx
        jns .l
        cmp ebx,1               ; negative exponent
        je .r
        cmp ebx,-1
        jne .z
        test cl,1
        jz .r
        mov eax,-1
        extend
.r:     ret
.z:     xor eax,eax
        or ebx,ebx
        jnz .r
        xor edx,edx             ; 0**negative: divide error, as 1/0
        div ebx
        ret
.l:     shr ecx,1
        jnc .n
        imul eax,ebx
.n:
%ifdef WASM
        or ecx,ecx              ; the flags of shr do not survive imul everywhere
%endif
        jz .e
        imul ebx,ebx
        jmp .l
.e:     extend
        ret
; ------------------------------------------------------------ integer(8)
rt_lmul:
        imul rax,rcx
        ret
rt_ldiv:                        ; remainder in rcx
        cqo
        idiv rcx
        mov rcx,rdx
        ret
rt_lmodulo:
        mov rbx,rcx
        cqo
        idiv rcx
        mov rax,rdx
        or rax,rax
        jz .r
        xor rdx,rbx
        jns .r
        add rax,rbx
.r:     ret
rt_lpow:                        ; rax ** rcx
        mov rbx,rax
        mov eax,1
        or rcx,rcx
        jns .l
        cmp rbx,1               ; negative exponent: 1, -1 or 0
        je .r
        cmp rbx,-1
        jne .z
        test cl,1
        jz .r
        neg rax
.r:     ret
.z:     xor eax,eax
        or rbx,rbx
        jnz .r
        xor edx,edx             ; 0**negative
        div rbx
        ret
.l:     shr rcx,1
        jnc .n
        imul rax,rbx
.n:     or rcx,rcx
        jz .r
        imul rbx,rbx
        jmp .l
rt_lshift:
        or ecx,ecx
        js .right
        cmp ecx,64
        jae .zero
        shl rax,cl
        ret
.right: neg ecx
        cmp ecx,64
        jae .zero
        shr rax,cl
        ret
.zero:  xor eax,eax
        ret

; ------------------------------------------------------------ characters
rt_cmove:                       ; rdi,rdx <- rsi,rcx with blank padding
        cmp rcx,rdx
        jbe .a
        mov rcx,rdx
.a:     sub rdx,rcx
        mov rax,rdi             ; overlapping strings: copy from the end if necessary
        sub rax,rsi
        cmp rax,rcx
        jae .fwd
%ifdef WASM                     ; memory.copy does it right
        lea r8,[rdi+rcx]
        rep movsb
        mov rdi,r8
        jmp .pad
%else
        lea r8,[rdi+rcx]
        lea rdi,[r8-1]
        lea rsi,[rsi+rcx-1]
        std
        rep movsb
        cld
        mov rdi,r8
        jmp .pad
%endif
.fwd:   cmp rcx,16              ; string instructions take long to start
        ja .long
        jrcxz .pad
.b:     mov al,[rsi]
        inc rsi
        mov [rdi],al
        inc rdi
        dec rcx
        jnz .b
        jmp .pad
.long:  mov eax,ecx
        and eax,7
        shr rcx,3
        rep movsq
        mov ecx,eax
        rep movsb
.pad:   mov eax,20202020h
        cmp rdx,64
        ja .fill
.f:     sub rdx,4
        jb .p
        mov [rdi],eax
        add rdi,4
        jmp .f
.fill:  mov rcx,rdx
        rep stosb
        ret
.p:     add rdx,4
        jz .r
.q:     mov [rdi],al
        inc rdi
        dec rdx
        jnz .q
.r:     ret
rt_ccomp:                       ; (rsi,rcx) ? (rdi,rdx) -> rax -1/0/1
%ifdef WASM
.l:     mov eax,' '
        mov r8d,eax
        mov rbx,rcx
        or rbx,rdx
        jz .eq
        jrcxz .b
        movzx eax,byte [rsi]
        inc rsi
        dec rcx
.b:     or rdx,rdx
        jz .c
        movzx r8d,byte [rdi]
        inc rdi
        dec rdx
.c:     cmp eax,r8d
%else
.l:     mov al,' '
        mov ah,' '
        mov rbx,rcx
        or rbx,rdx
        jz .eq
        jrcxz .b
        lodsb
        dec rcx
.b:     or rdx,rdx
        jz .c
        mov ah,[rdi]
        inc rdi
        dec rdx
.c:     cmp al,ah
%endif
        je .l
        mov eax,1
        ja .r
        neg rax
.r:     ret
.eq:    xor eax,eax
        ret
; ---- string stack: a chain of blocks; block: +0 previous block, +8 its pointer, +16 its end
rt_salloc:                      ; rax=bytes; keeps rbx, rsi, rdi
        add rax,7
        and rax,-8
        mov rcx,[ar_p]
        lea rdx,[rcx+rax]
        cmp rdx,[ar_e]
        ja .new
        mov [ar_p],rdx
        mov rax,rcx
        ret
.new:   push rax
        add rax,24
        cmp rax,STRINGS
        jae .m
        mov eax,STRINGS
.m:     push rax
        call malloc             ; Windows keeps rbx, rsi, rdi
        pop rcx
        or rax,rax
        jz nomem
        mov rdx,[ar_b]
        mov [rax],rdx
        mov rdx,[ar_p]
        mov [rax+8],rdx
        mov rdx,[ar_e]
        mov [rax+16],rdx
        mov [ar_b],rax
        add rcx,rax
        mov [ar_e],rcx
        add rax,24
        pop rcx
        add rcx,rax
        mov [ar_p],rcx
        ret
nomem:  mov eax,2
        xor ecx,ecx
        jmp rt_error
rt_srelease:
.l:     mov rcx,[ar_b]
        jrcxz .r
        lea rdx,[rcx+24]
        cmp rax,rdx
        jb .pop
        cmp rax,[ar_e]
        ja .pop
        mov [ar_p],rax
.r:     ret
.pop:   cmp qword [rcx],0
        jne .free
        mov [ar_p],rdx          ; keep the first block
        ret
.free:  push rax
        mov rax,[rcx]
        mov [ar_b],rax
        mov rax,[rcx+8]
        mov [ar_p],rax
        mov rax,[rcx+16]
        mov [ar_e],rax
        mov rax,rcx
        call mfree
        pop rax
        jmp .l
rt_trim:
        or rdx,rdx
        jle .z
.l:     cmp byte [rax+rdx-1],' '
        jne .r
        dec rdx
        jnz .l
.r:     ret
.z:     xor edx,edx
        ret
rt_scopy:                       ; (rax,rdx) -> rax
        push rdx
        push rax
        mov rax,rdx
        call rt_salloc
        pop rsi
        pop rdx
        mov rdi,rax
        mov rcx,rdx
        rep movsb
        ret
rt_adjustl:
        call rt_scopy
        push rax
        mov rdi,rax
        mov rsi,rax
        mov rcx,rdx
.s:     jrcxz .pad
        cmp byte [rsi],' '
        jne .c
        inc rsi
        dec rcx
        jmp .s
.c:     rep movsb
.pad:   mov rax,[rsp]
        lea rcx,[rax+rdx]
        sub rcx,rdi
        mov al,' '
        rep stosb
        pop rax
        ret
rt_adjustr:
        push rdx
        push rax
        call rt_trim
        mov rbx,rdx             ; used length
        mov rax,[rsp+8]
        call rt_salloc
        pop rsi
        pop rdx
        push rax
        mov rdi,rax
        mov rcx,rdx
        sub rcx,rbx
        mov al,' '
        rep stosb
        mov rcx,rbx
        rep movsb
        pop rax
        ret
rt_repeat:                      ; (rax,rdx), rcx=count
        or rcx,rcx
        jns .p
        xor ecx,ecx
.p:     mov rsi,rax
        mov rbx,rcx
        push rdx
        mov rax,rdx
        imul rax,rcx
        push rax
        call rt_salloc
        pop rdx                 ; total length
        pop r9                  ; that of the string
        mov r8,rsi
        push rax
        mov rdi,rax
.l:     dec rbx
        js .d
        mov rsi,r8
        mov rcx,r9
        rep movsb
        jmp .l
.d:     pop rax
        ret
rt_concat:                      ; rax=pairs (address,length) rcx=count
        mov rbx,rax
        mov rsi,rcx
        xor edx,edx
.s:     add rdx,[rax+8]
        add rax,16
        dec rcx
        jnz .s
        push rdx
        mov rax,rdx
        call rt_salloc
        pop rdx
        mov r8,rsi
        push rax
        mov rdi,rax
.l:     mov rsi,[rbx]
        mov rcx,[rbx+8]
        rep movsb
        add rbx,16
        dec r8
        jnz .l
        pop rax
        ret
rt_sassign:                     ; rax=descriptor (address,length) <- (rsi,rcx)
        cmp qword [rax],0
        je .new
        cmp rcx,[rax+8]
        jne .new
        mov rdi,[rax]           ; same length: keep the storage
        mov rdx,rcx
        jmp rt_cmove
.new:   mov rbx,rax
        push rcx
        mov rax,rcx
        call malloc
        pop rcx
        or rax,rax
        jz nomem
        mov [rbx+8],rcx
        mov rdi,rax
        rep movsb
        mov rdx,[rbx]
        mov [rbx],rax
        or rdx,rdx
        jz .r
        mov rax,rdx
        jmp mfree
.r:     ret

; ------------------------------------------------------------ arrays
; descriptor: address, virtual origin, then lower bound, extent and stride of every dimension
PMARK   equ 5A17C0D3h
rt_pcheck:
        mov rdx,[rax]
        mov eax,5
        or rdx,rdx
        jz .r
        inc eax
        mov ecx,edx
        xor ecx,PMARK
        cmp [rdx-4],ecx
        jne .r
        xor eax,eax
        mov [rdx-4],eax
.r:     ret
rt_associated:                  ; same target: address, extents and strides
        mov rdx,[rax]
        or rdx,rdx
        jz .no
        cmp rdx,[rbx]
        jne .no
        jrcxz .yes
.l:     mov rdx,[rax+24]
        cmp rdx,[rbx+24]
        jne .no
        or rdx,rdx
        jz .no
        dec rdx
        jz .one
        mov rdx,[rax+32]
        cmp rdx,[rbx+32]
        jne .no
.one:   add rax,24
        add rbx,24
        dec rcx
        jnz .l
.yes:   mov eax,1
        ret
.no:    xor eax,eax
        ret
rt_dealloc:
        mov rcx,[rax]
        jrcxz .no
        mov qword [rax],0
        mov rax,rcx
        call mfree
        xor eax,eax
        ret
.no:    mov eax,3
        ret
rt_ashape:                      ; rax=source rbx=own descriptor (lower bounds preset) rcx=rank
        or rax,rax              ; absent optional argument
        jnz .p0
        mov [rbx],rax
        ret
.p0:    mov rsi,rax
        mov rdi,rbx
        mov rdx,[rsi]
        mov [rdi],rdx
.l:     mov r8,[rsi+24]
        mov [rdi+24],r8
        mov rax,[rdi+16]
        or r8,r8
        jnz .p
        mov eax,1
        mov [rdi+16],rax
.p:     mov r8,[rsi+32]
        mov [rdi+32],r8
        imul rax,r8
        sub rdx,rax
        add rsi,24
        add rdi,24
        dec rcx
        jnz .l
        mov [rbx+8],rdx
        ret
rt_conform:
.l:     mov rdx,[rax+24]
        cmp rdx,[rbx+24]
        jne .no
        add rax,24
        add rbx,24
        dec rcx
        jnz .l
        xor eax,eax
        ret
.no:    mov eax,4
        ret

; ------------------------------------------------------------ data
        section .rtdata
h_main  dq 0                    ; 0  patched: entry of main program
h_stack dq 0                    ; 8  patched: stack size
ar_p    dq 0                    ; 16 string stack pointer, also used by generated code
one     dq 1.0                  ; 24, also used by generated code, like the following
cexit   dq 0                    ; 32 Linux: address of the word with the address of exit of the C library, or 0
atend   dd 0                    ; 40 patched with -gpu: procedure that is called at the end of the program
tbtable dd 0                    ; 44 patched: the table for the traceback, see src/m_emit.f90 (make_table)
avx     dd 0                    ; 48 not 0: the program needs AVX2
bigget  dd 0                    ; 52 patched with -gpu: procedures of lib/f_gpu.f90 for large arrays
bigfree dd 0                    ; 56
biglock dd 0                    ; 60
        times 64-($-$$) db 0
sign    dq 8000000000000000h,8000000000000000h  ; 64
others  dq 7FFFFFFFFFFFFFFFh,7FFFFFFFFFFFFFFFh  ; 80
sign4   dq 8000000080000000h,8000000080000000h          ; 96 the same for single precision
others4 dq 7FFFFFFF7FFFFFFFh,7FFFFFFF7FFFFFFFh          ; 112
vsign   times 4 dq 8000000000000000h    ; 128 the same for vectors
vother  times 4 dq 7FFFFFFFFFFFFFFFh    ; 160
vsign4  times 4 dq 8000000080000000h    ; 192
vother4 times 4 dq 7FFFFFFF7FFFFFFFh    ; 224
        times 256-($-$$) db 0
%ifdef TRACEBACK
tbframe dd 0                    ; 256 WebAssembly: the frame of the innermost procedure, see src/m_wasm.f90 and wasm/host.js
        dd 0
%endif
%ifdef LINUX
%define NEWLINE 10
%else
%define NEWLINE 13,10
RVA     equ -400000h
        dd 0,0,0,dllname+RVA,iat+RVA            ; import descriptor (RVA 1100h)
        dd 0,0,0,0,0
        align 8, db 0
iat:
GetStdHandle                dq n1+RVA
GetFileType                 dq n2+RVA
WriteFile                   dq n3+RVA
ExitProcess                 dq n4+RVA
GetProcessTimes             dq n5+RVA
AddVectoredExceptionHandler dq n6+RVA
GetProcessHeap              dq n7+RVA
HeapAlloc                   dq n8+RVA
HeapFree                    dq n9+RVA
CreateFileA                 dq n10+RVA
ReadFile                    dq n11+RVA
SetFilePointerEx            dq n12+RVA
CloseHandle                 dq n13+RVA
DeleteFileA                 dq n14+RVA
SetEndOfFile                dq n15+RVA
GetFileAttributesA          dq n16+RVA
GetCommandLineA             dq n17+RVA
QueryPerformanceCounter     dq n18+RVA
QueryPerformanceFrequency   dq n19+RVA
        dq 0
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
n6      db 0,0,'AddVectoredExceptionHandler',0
        align 2, db 0
n7      db 0,0,'GetProcessHeap',0
        align 2, db 0
n8      db 0,0,'HeapAlloc',0
        align 2, db 0
n9      db 0,0,'HeapFree',0
        align 2, db 0
n10     db 0,0,'CreateFileA',0
        align 2, db 0
n11     db 0,0,'ReadFile',0
        align 2, db 0
n12     db 0,0,'SetFilePointerEx',0
        align 2, db 0
n13     db 0,0,'CloseHandle',0
        align 2, db 0
n14     db 0,0,'DeleteFileA',0
        align 2, db 0
n15     db 0,0,'SetEndOfFile',0
        align 2, db 0
n16     db 0,0,'GetFileAttributesA',0
        align 2, db 0
n17     db 0,0,'GetCommandLineA',0
        align 2, db 0
n18      db 0,0,'QueryPerformanceCounter',0
        align 2, db 0
n19      db 0,0,'QueryPerformanceFrequency',0
%endif
m_div   db 'Runtime error: integer division by zero or overflow',NEWLINE
m_divl  equ $-m_div
m_stk   db 'Runtime error: stack overflow (see option -stack)',NEWLINE
m_stkl  equ $-m_stk
m_acc   db 'Runtime error: invalid memory access',NEWLINE
m_accl  equ $-m_acc
m_avx   db 'Runtime error: this program needs a processor with AVX2 (compiler option -avx2)',NEWLINE
m_avxl  equ $-m_avx
        align 8, db 0
sec100ns dq 1.0e-7
halfs   dq 0.5
%ifdef WASM
nano    dq 1.0e-9
%endif
%ifdef ARM
signals db 4,5,7,8,11,0,0,0     ; SIGILL, SIGTRAP, SIGBUS, SIGFPE, SIGSEGV
m_other db 'Runtime error: a library or a driver has stopped the program (SIGTRAP)',NEWLINE
m_otherl equ $-m_other
%endif
two52   dq 4503599627370496.0
        times 3072-($-$$) db 0
%ifdef BARE
        absolute BASE+1C00h
%else
        absolute 401C00h        ; zero-initialised by the system
%endif
tuser   resq 1
tkern   resq 1
tdummy  resq 1
tmp     resq 2
heap    resq 1
ar_b    resq 1
ar_e    resq 1
nwr     resq 1
position resq 1
%ifdef LINUX
args    resq 1                  ; the arguments: addresses, behind their number
guard   resq 1                  ; pages below the stack
stacklow resq 1
crashed resd 1
heaplock resd 1
arena   resq 2                  ; storage for small blocks: next address, end
kept    resq 1                  ; bytes in the lists of large blocks
lists   resq 256                ; free blocks of each class
action  resq 4
stat    resb 256
%endif
        alignb 8
tb_pc   resq 1                  ; the place of a crash, for the traceback; 0: none
tb_bp   resq 1
tb_sp   resq 1
%ifndef LINUX
mainlow resq 1                  ; the stack of the main thread
mainhigh resq 1
%endif
%ifdef ARM
tb_lr   resq 1                  ; AArch64: x30, RISC-V: ra
%endif
