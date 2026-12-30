; linux.asm - the start, the end and the services of the system for Linux, included by rtx64.asm instead of the part for
; Windows. Only system calls, no other library.
; number of the call; rdi, rsi, rdx, rcx (!), r8, r9 are the arguments. Only rax and rcx are changed
; With -DWASM (WebAssembly) the environment of the program answers the same calls, see src/m_wasm.f90
; With -DARM (also defines WASM) for AArch64, see src/m_arm64.f90: this code is translated, too. The system has other
; numbers there. rsp is not the stack pointer of the processor, which stays where the system has put it
%macro  sys 1
%ifdef WASM
        mov eax,%1
        syscall
%else
        mov eax,%1
        push r10
        push r11
        mov r10,rcx
        syscall
        pop r11
        pop r10
%endif
%endmacro
%ifdef ARM
SYS_READ equ 63
SYS_WRITE equ 64
SYS_OPEN equ 56                 ; openat, newfstatat, unlinkat: with a folder in front
SYS_CLOSE equ 57
SYS_STAT equ 79
SYS_FSTAT equ 80
SYS_LSEEK equ 62
SYS_MMAP equ 222
SYS_MPROTECT equ 226
SYS_MUNMAP equ 215
SYS_SIGACTION equ 134
SYS_IOCTL equ 29
SYS_YIELD equ 124
SYS_FTRUNCATE equ 46
SYS_UNLINK equ 35
SYS_FCHMOD equ 52
SYS_UMASK equ 166
SYS_CLOCK_GETTIME equ 113
SYS_EXIT_GROUP equ 94
ST_MODE equ 16
HERE    equ -100                ; AT_FDCWD
%else
SYS_READ equ 0
SYS_WRITE equ 1
SYS_OPEN equ 2
SYS_CLOSE equ 3
SYS_STAT equ 4
SYS_FSTAT equ 5
SYS_LSEEK equ 8
SYS_MMAP equ 9
SYS_MPROTECT equ 10
SYS_MUNMAP equ 11
SYS_SIGACTION equ 13
SYS_SIGRETURN equ 15
SYS_IOCTL equ 16
SYS_YIELD equ 24
SYS_FTRUNCATE equ 77
SYS_UNLINK equ 87
SYS_FCHMOD equ 91
SYS_UMASK equ 95
SYS_SIGALTSTACK equ 131
SYS_ARCH_PRCTL equ 158
SYS_CLOCK_GETTIME equ 228
SYS_EXIT_GROUP equ 231
ST_MODE equ 24
%endif
GUARD   equ 1048576
ALTSTACK equ 65536

%ifdef ARM
rt_start:
        getsp rsp
        mov [args],rsp
        mov rsi,[h_stack]       ; as below; the stack of the system is used for signals and C functions
        add rsi,GUARD+131072
        xor edi,edi
        mov edx,3
        mov ecx,24022h
        mov r8,-1
        xor r9d,r9d
        mov rbx,rsi
        sys SYS_MMAP
        cmp rax,-4096
        ja .none
        mov [guard],rax
        lea rsp,[rax+rbx]
        sub rsp,256             ; C functions may get more words than there are, see rt/arm64.s
        mov rdi,rax
        mov esi,GUARD
        xor edx,edx
        sys SYS_MPROTECT
        mov rax,[guard]
        add rax,GUARD
        mov [stacklow],rax
        mov rsi,stacklow-1478h
        wrgsbase rsi
        lea rax,[crash]
        mov [action],rax
        mov eax,40000004h
        mov [action+8],rax
        mov rbx,signals
.s:     movzx edi,byte [rbx]
        mov rsi,action
        xor edx,edx
        mov ecx,8
        sys SYS_SIGACTION
        inc rbx
        cmp byte [rbx],0
        jne .s
        jmp .run
.none:  mov rsi,m_stk
        mov edx,m_stkl
        jmp message
.run:    call ioinit
        call [h_main]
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
        mov edi,eax
        mov rbx,[cexit]
        or rbx,rbx
        jz .now
        mov r11,[rbx]           ; the C library writes its buffers. r11: a C function
        call r11
.now:   sys SYS_EXIT_GROUP
        int3
finish: ret
crash:  getsp rsp               ; edi: number of the signal, rsi: information, rdx: state
%ifdef RISCV
        mov rax,[rdx+176]       ; ucontext: pc, x8 (rbp), x18 (rsp), ra for the traceback
        mov [tb_pc],rax
        mov rax,[rdx+176+64]
        mov [tb_bp],rax
        mov rax,[rdx+176+144]
        mov [tb_sp],rax
        mov rax,[rdx+176+8]
        mov [tb_lr],rax
%else
        mov rax,[rdx+440]       ; ucontext: pc, x29, x28, x30 for the traceback (rt/mac64.s puts them there, too)
        mov [tb_pc],rax
        mov rax,[rdx+416]
        mov [tb_bp],rax
        mov rax,[rdx+408]
        mov [tb_sp],rax
        mov rax,[rdx+424]
        mov [tb_lr],rax
%endif
        mov rax,[rsi+16]        ; the address
        mov rcx,[gs:1478h]      ; the pages below the stack of this thread
        mov rbx,rcx
        sub rbx,GUARD
        mov rsi,m_div
        mov edx,m_divl
        cmp edi,5
        jne .memory
%ifdef RISCV
        cmp dword [rax],00100073h               ; ebreak behind the test of a divisor, see src/m_riscv64.f90
        jne .trap
        cmp dword [rax+4],0DF90h
        je message
.trap:
%else
        cmp dword [rax],0D43BF200h              ; brk behind the test of a divisor, see src/m_arm64.f90
        je message
%endif
        mov rsi,m_other         ; the one of another library
        mov edx,m_otherl
        jmp message
.memory:
        mov rsi,m_acc
        mov edx,m_accl
        cmp rax,rcx
        jae message
        cmp rax,rbx
        jb message
        mov rsi,m_stk
        mov edx,m_stkl
message:
        lock bts dword [crashed],0
        jc .again
        push rsi
        push rdx
        call flush
        pop rdx
        pop rsi
        mov edi,2
        sys SYS_WRITE
        cmp qword [tb_pc],0
        je .c
        call traceback
.c:     call closeall
.again: mov edi,3               ; at once
        sys SYS_EXIT_GROUP
        int3
%elifdef WASM
rt_start:                       ; rsp: the end of the stack, where the arguments are
        mov [args],rsp
        call ioinit
        call [h_main]
        xor eax,eax
exit:   push rax
        call closeall
        pop rax
quit:   mov edi,eax
        sys SYS_EXIT_GROUP
        int3
finish: call flush              ; called after an error that stopped the program
        call closeall
        ret
%ifdef TRACEBACK
divide:                         ; a division by 0 (src/m_wasm.f90): rdi the place, rsi rbp, rdx rsp; as crash elsewhere
        mov [tb_pc],rdi
        mov [tb_bp],rsi
        mov [tb_sp],rdx
        call flush
        mov edi,2
        mov esi,m_div
        mov edx,m_divl
        sys SYS_WRITE
        call traceback
        call closeall
        mov edi,3
        sys SYS_EXIT_GROUP
        int3
%endif
%else
rt_start:
        cld
        mov [args],rsp
        ; --- a stack of its own: the pages can be used in any order, and the size does not depend on the system.
        ; from below: pages without access, stack, stack for signals
        mov rsi,[h_stack]
        add rsi,GUARD+131072+ALTSTACK
        xor edi,edi
        mov edx,3
        mov ecx,24022h          ; private, anonymous, no reserve, stack
        mov r8,-1
        xor r9d,r9d
        mov rbx,rsi
        sys SYS_MMAP
        cmp rax,-4096
        ja .none
        mov [guard],rax
        lea rsp,[rax+rbx-ALTSTACK]
        mov rdi,rax
        mov esi,GUARD
        xor edx,edx
        sys SYS_MPROTECT
        mov rdi,rsp
        call signal_stack
        mov rax,[guard]
        add rax,GUARD
        mov [stacklow],rax
        mov edi,1001h           ; ARCH_SET_GS: like Windows, every thread finds the end of its stack at gs:1478h
        mov rsi,stacklow-1478h
        sys SYS_ARCH_PRCTL
        mov qword [action],crash
        mov qword [action+8],4C000004h          ; with information, on the other stack, restorer, not blocked
        mov qword [action+16],restore
        mov ebx,signals
.s:     movzx edi,byte [rbx]
        mov esi,action
        xor edx,edx
        mov ecx,8
        sys SYS_SIGACTION
        inc ebx
        cmp byte [rbx],0
        jne .s
        call ioinit
        cmp dword [avx],0
        je .run
        call has_avx2
        jnz .run
        mov esi,m_avx
        mov edx,m_avxl
        jmp crash.m
.none:  mov esi,m_stk
        mov edx,m_stkl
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
        mov edi,eax
        mov rbx,[cexit]
        or rbx,rbx
        jz .now
        and rsp,-16             ; the C library writes its buffers
        call [rbx]
.now:
        sys SYS_EXIT_GROUP
signals db 4,7,8,11,0           ; SIGILL, SIGBUS, SIGFPE, SIGSEGV
restore:
        mov eax,SYS_SIGRETURN
        syscall
signal_stack:                   ; rdi: address of ALTSTACK bytes, for this thread
        push qword ALTSTACK
        push qword 0
        push rdi
        mov rdi,rsp
        xor esi,esi
        sys SYS_SIGALTSTACK
        add rsp,24
        ret
crash:  mov rax,[rdx+168]        ; ucontext: rip, rbp, rsp, for the traceback
        mov [tb_pc],rax
        mov rax,[rdx+120]
        mov [tb_bp],rax
        mov rax,[rdx+160]
        mov [tb_sp],rax
        mov rax,[rsi+16]        ; the address
        mov esi,m_div
        mov edx,m_divl
        cmp edi,8
        je .m
        mov esi,m_acc
        mov edx,m_accl
        mov rcx,[gs:1478h]      ; the pages below the stack of this thread
        cmp rax,rcx
        jae .m
        sub rcx,GUARD
        cmp rax,rcx
        jb .m
        mov esi,m_stk
        mov edx,m_stkl
.m:     lock bts dword [crashed],0
        jc .again
        push rsi
        push rdx
        call flush
        pop rdx
        pop rsi
        mov edi,2
        sys SYS_WRITE
        cmp qword [tb_pc],0
        je .c
        call traceback
.c:     call closeall
.again: mov edi,3               ; at once
        sys SYS_EXIT_GROUP
%endif
x_cputime:                      ; of all threads
        mov edi,2
        mov esi,tuser
        sys SYS_CLOCK_GETTIME
        cvtsi2sd xmm9,qword [tuser+8]
        mulsd xmm9,[nano]
        cvtsi2sd xmm8,qword [tuser]
        addsd xmm8,xmm9
        ret
%ifndef WASM
        align 8
nano    dq 1.0e-9
%endif
sv_clock:                       ; (count, rate): nanoseconds
        mov edi,1               ; CLOCK_MONOTONIC
        sub rsp,16
        mov rsi,rsp
        sys SYS_CLOCK_GETTIME
        pop rax
        imul rax,1000000000
        pop rcx
        add rax,rcx
        mov rcx,[rsp+8]
        mov [rcx],rax
        mov rcx,[rsp+16]
        mov qword [rcx],1000000000
        ret

; ------------------------------------------------------------ services for lib/*.f90, see rtx64.asm
sv_linux:
        mov eax,1
        ret
sv_syscall:                     ; (number, a, b, c, d, e, f) -> rax, all integer(8)
        arg rdi,2
        arg rsi,3
        arg rdx,4
        arg r8,6
        arg r9,7
        arg rcx,5
        arg rax,1
%ifdef ARM
        call arm_number
        syscall
%elifdef WASM
        syscall
%else
        push r10
        push r11
        mov r10,rcx
        syscall
        pop r11
        pop r10
%endif
        ret
%ifdef ARM
arm_number:                     ; the numbers that lib/*.f90 use, which are the ones of x86-64
%macro  other 2
        cmp eax,%1
        jne %%n
        mov eax,%2
        ret
%%n:
%endmacro
        cmp eax,2               ; open: (name, mode, permission)
        je .open
        other 0,SYS_READ
        other 1,SYS_WRITE
        other 3,SYS_CLOSE
        other 9,SYS_MMAP
        other 10,SYS_MPROTECT
        other 11,SYS_MUNMAP
        other 28,233            ; madvise
        other 204,123           ; sched_getaffinity
        other 228,SYS_CLOCK_GETTIME
        mov eax,1000            ; there is no such call
        ret
.open:  mov rcx,rdx
        mov rdx,rsi
        mov rsi,rdi
        mov rdi,HERE
        mov eax,SYS_OPEN
        ret
%endif
sv_write:                       ; (handle, string) -> eax bytes
        argi rdi,1
        mov rsi,[rsp+16]
        mov rdx,[rsp+24]
        xor ebx,ebx
%ifdef NATIVE
        cmp rdx,64
        jb .l
        cmp dword [rsi],464C457Fh
        je .x                   ; a program (for macOS: FEEDFACFh): the file gets the permission to be executed
        cmp dword [rsi],0FEEDFACFh
        jne .l
.x:     push rsi
        xor esi,esi
        mov edx,1
        sys SYS_LSEEK
        pop rsi
        mov rdx,[rsp+24]
        or rax,rax
        jnz .l
        push rdi
        push rsi
        push rdx
        xor edi,edi
        sys SYS_UMASK
        mov ebx,eax
        mov edi,eax
        sys SYS_UMASK
        not ebx
        and ebx,1FFh
        mov esi,ebx
        mov rdi,[rsp+16]
        sys SYS_FCHMOD
        pop rdx
        pop rsi
        pop rdi
        xor ebx,ebx
%endif
.l:     or rdx,rdx              ; the system can take a part only
        jz .r
        sys SYS_WRITE
        cmp rax,-4              ; interrupted by a signal
        je .l
        or rax,rax
        jle .r
        add rbx,rax
        add rsi,rax
        sub rdx,rax
        jmp .l
.r:     mov rax,rbx
        ret
sv_read:                        ; (handle, string) -> eax bytes, at most 4096
        argi rdi,1
        mov rsi,[rsp+16]
        mov rdx,[rsp+24]
        cmp rdx,4096
        jbe .a
        mov edx,4096
.a:     sys SYS_READ
        cmp rax,-4
        je .a
        or rax,rax
        jns .r
        xor eax,eax
.r:     ret
sv_seek:                        ; (handle, distance, whence) -> rax
        argi rdi,1
        arg rsi,2
        argi rdx,3
        sys SYS_LSEEK
        ret
sv_open:                        ; (name, mode, create) -> eax handle or -1
        mov rdi,[rsp+8]
        argi rsi,3
        argi rax,4
        or eax,eax
        jz .o
        or esi,240h             ; O_CREAT, O_TRUNC
.o:     mov edx,1B6h            ; rw for all; the umask of the user is subtracted
%ifdef ARM
        mov ecx,edx
        mov rdx,rsi
        mov rsi,rdi
        mov rdi,HERE
%endif
        sys SYS_OPEN
        or rax,rax
        js .no
        push rax                ; it must not be a directory
        mov edi,eax
        sub rsp,256
        mov rsi,rsp
        sys SYS_FSTAT
        mov ebx,[rsp+ST_MODE]   ; st_mode
        add rsp,256
        and ebx,0F000h
        cmp ebx,4000h
        pop rax
        je .dir
        ret
.dir:   mov edi,eax
        sys SYS_CLOSE
.no:    mov rax,-1
        ret
sv_close:
        argi rdi,1
        sys SYS_CLOSE
        ret
sv_delete:
        mov rdi,[rsp+8]
%ifdef ARM
        mov rsi,rdi
        mov rdi,HERE
        xor edx,edx
%endif
        sys SYS_UNLINK
        ret
sv_exists:                      ; (name) -> eax 0 or 1
        mov rdi,[rsp+8]
        sub rsp,256
        mov rsi,rsp
%ifdef ARM
        mov rdx,rsi
        mov rsi,rdi
        mov rdi,HERE
        xor ecx,ecx
%endif
        sys SYS_STAT
        mov ebx,[rsp+ST_MODE]
        add rsp,256
        or rax,rax
        jnz .no
        and ebx,0F000h
        cmp ebx,4000h
        je .no
        mov eax,1
        ret
.no:    xor eax,eax
        ret
sv_truncate:                    ; at the current position
        argi rdi,1
        xor esi,esi
        mov edx,1
        sys SYS_LSEEK
        or rax,rax
        js .r
        mov rsi,rax
        sys SYS_FTRUNCATE
.r:     ret
sv_terminal:                    ; (handle) -> eax 0 or 1
        argi rdi,1
        mov esi,5401h           ; TCGETS
        sub rsp,64
        mov rdx,rsp
        sys SYS_IOCTL
        add rsp,64
        cmp rax,1
        sbb rax,rax
        neg rax
        ret
sv_standard:                    ; (0 input 1 output 2 error) -> eax handle
        argi rax,1
        ret
sv_exit:                        ; (code): files are closed already
        argi rax,1
        jmp quit
sv_command:                     ; (pointer to a string): the arguments, each of them with a zero behind it
        mov rdx,[args]
        mov rcx,[rdx]           ; their number
        mov rax,[rdx+8]
        mov rdi,[rsp+8]
        mov [rdi],rax
        mov qword [rdi+8],0
        jrcxz .r
        mov rsi,[rdx+8*rcx]     ; the last one
.l:     inc rsi
        cmp byte [rsi-1],0
        jne .l
        sub rsi,rax
        mov [rdi+8],rsi
.r:     ret

; ------------------------------------------------------------ storage
; blocks have 32, 48, 64, 80, 96, 112, 128, 160 ... bytes: 4 sizes between two powers of 2. The first word is the number of
; the class; r8 bytes include it (see malloc in rtx64.asm). Free blocks are in a list for each class, large ones have
; pages of their own and go back to the system if there are many
%ifdef SMALL
LARGE   equ 4096
%else
LARGE   equ 131072
%endif
%ifdef SMALL
KEEP    equ 16384
%else
KEEP    equ 268435456
%endif
%ifdef SMALL
CHUNK   equ 8192
%else
CHUNK   equ 1048576
%endif
%macro  locked 0
%ifdef NATIVE
%%w:    lock bts dword [heaplock],0
        jnc %%y
        pause
        dec ecx
        jnz %%w
        sys SYS_YIELD
        mov ecx,1000
        jmp %%w
%%y:
%elifdef SMALL                  ; two cores of the ESP32-P4: the number is 0 again when the other one is ready; changes rax
%%w:    mov eax,1
        lock xadd [heaplock],eax
        or eax,eax
        jnz %%w
%endif
%endmacro
heapalloc:                      ; r8 bytes -> rax or 0; keeps rbx rsi rdi r10 to r15
        push rbx
        push rsi
        push rdi
        cmp r8,32
        jae .a
        mov r8d,32
.a:     add r8,15
        and r8,-16
%ifdef WASM
        mov rax,r8              ; there are only 4 GB
%ifdef ARM
        shr rax,46
%else
        shr rax,32
%endif
        jnz .none
%endif
        lea rax,[r8-1]
        bsr rcx,rax             ; number of the class: 4 * exponent + the next two bits
        lea ebx,[rcx*4]
        sub ecx,2
        shr rax,cl
        and eax,3
        add ebx,eax
        lea r8,[rax+5]
        shl r8,cl               ; its size
%ifndef WASM
        jc .none
%endif
        mov ecx,1000
        locked
        mov rax,[lists+rbx*8]
        or rax,rax
        jz .new
        mov rcx,[rax+16]
        mov [lists+rbx*8],rcx
        cmp r8,LARGE
        jb .out
        sub [kept],r8
.out:   unlock [heaplock]
.r:     pop rdi
        pop rsi
        pop rbx
        ret
.new:   cmp r8,LARGE
        jae .large
        mov rax,[arena]
        add rax,r8
        cmp rax,[arena+8]
        ja .more
.cut:   mov [arena],rax
        sub rax,r8
        mov [rax],rbx
        jmp .out
.more:  mov esi,CHUNK
        call pages
%ifdef WASM
        or rax,rax
        jz .fail
%else
        jc .fail
%endif
        lea rcx,[rax+CHUNK]
        mov [arena+8],rcx
        add rax,r8
        jmp .cut
.fail:  xor eax,eax
        jmp .out
.large: unlock [heaplock]
        mov rsi,r8
        call pages
%ifdef WASM
        or rax,rax
        jz .none
%else
        jc .none
%endif
        mov [rax],rbx
        jmp .r
.none:  xor eax,eax
        jmp .r
pages:                          ; rsi bytes from the system -> rax, CF=1: no
        push r8
        xor edi,edi
        mov edx,3
        mov ecx,22h             ; private, anonymous
        mov r8,-1
        xor r9d,r9d
        sys SYS_MMAP
        pop r8
%ifndef WASM                    ; else 0: no
        cmp rax,-4095
        cmc
%elifdef ARM
        cmp rax,-4095
        jb .r
        xor eax,eax
.r:
%endif
        ret
heapfree:                       ; r8: the block
        push rbx
        mov rbx,[r8]
        mov ecx,ebx             ; its size
        shr ecx,2
        sub ecx,2
        mov eax,ebx
        and eax,3
        add eax,5
        shl rax,cl
        cmp rax,LARGE
        jb .small
        mov rcx,[kept]
        add rcx,rax
        cmp rcx,KEEP
        ja .back
.small: mov ecx,1000
        push rax
        locked
        pop rax
        mov rcx,[lists+rbx*8]
        mov [r8+16],rcx
        mov [lists+rbx*8],r8
        cmp rax,LARGE
        jb .out
        add [kept],rax
.out:   unlock [heaplock]
        pop rbx
        ret
.back:  push rsi
        push rdi
        mov rdi,r8
        mov rsi,rax
        sys SYS_MUNMAP
        pop rdi
        pop rsi
        pop rbx
        ret
