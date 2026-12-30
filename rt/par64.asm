; par64.asm - parts of a loop on several threads; with -DLINUX for Linux, where the arguments are in the same registers
; as under Windows, except for the entries. mkrt puts the bytes into m_blob; m_par writes
; them behind the program.
; Every thread executes the ordinary code of the loop with a copy of the frame of the procedure
; With -DLINUX -DARM for AArch64, see src/m_arm64.f90: the entries for C functions return their result in rdi (x0), too;
; the places that are reached by a jump to an address have a mark
; With -DBARE for programs of the shell on the ESP32-P4, see src/m_riscv32.f90: only run and a counter; numbers that several
; threads change have 4 bytes there
%ifdef BARE
%define MARKS
%endif
%ifdef ARM
%define MARKS
%endif
%macro  landing 0
%ifdef MARKS
        endbr64
%endif
%endmacro
bits 64
default rel
; the description of the loop (rcx)
NEXT    equ 0                   ; next part
PARTS   equ 8                   ; number of parts
TURNS   equ 16                  ; number of iterations
LOW     equ 24                  ; the frame: rsp, rbp, end of the arguments
BASE    equ 32
HIGH    equ 40
ENTRY   equ 48                  ; the code of the loop
RESULT  equ 56                  ; values of the reductions: RED words for each part
RED     equ 64
PLACE   equ 72                  ; offset of the following area from rbp
; the area in the frame
BACK    equ 0                   ; where the code of the loop goes at the end
STACK   equ 8
FIRST   equ 16                  ; iterations FIRST to LAST - 1
LAST    equ 24
VALUES  equ 32                  ; place for the values of the reductions
COPY    equ 40                  ; 1: this is a copy
REGS    equ 48                  ; r10 to r15, xmm10 to xmm15

%ifdef BARE
        ret
        align 16
        mov     rcx, [rsp+8]            ; the convention of procedures in Fortran: addresses, r10 to r15 stay as they are
        mov     rdx, [rsp+16]
        jmp     strict near run
        align 16
        ret
        align 16
        ret
        align 16                ; offset 64: add(address, n) returns the value before
        mov     rcx, [rsp+16]
        mov     eax, [rcx]
        mov     rcx, [rsp+8]
        lock xadd [rcx], eax
        ret
        align 16
        ret
        align 16
        ret
%else
        jmp     strict near thread
        align 16
%ifdef LINUX
        mov     rcx, rdi                ; the convention of Linux
        mov     edx, esi
%endif
        jmp     strict near run
        align 16
; room(description): bytes of the stack that a copy of the frame would leave
%ifdef LINUX
        mov     rcx, rdi
%endif
        mov     rax, [rcx+LOW]
        sub     rax, [rcx+HIGH]
        add     rax, rsp
        sub     rax, [gs:1478h]
%ifdef ARM
        mov     rdi, rax
%endif
        ret
%ifdef LINUX
        align 16                ; offset 64: take(address), 80: give(address, n), 96: spawn(pool, storage, bytes)
        mov     rcx, rdi
        jmp     strict near take
        align 16
        mov     rcx, rdi
        mov     edx, esi
        jmp     strict near give
        align 16
        mov     rcx, rdi
        mov     r8, rdx
        mov     rdx, rsi
        jmp     strict near spawn
; a semaphore: a counter of 4 bytes
take:   mov     eax, [rcx]
.t:     or      eax, eax
        jle     .sleep
        lea     edx, [rax-1]
        lock cmpxchg [rcx], edx
        jne     .t
        ret
.sleep: push    rdi
        push    rsi
        push    rcx
        mov     rdi, rcx
        mov     esi, 128                ; FUTEX_WAIT, private
        xor     edx, edx                ; as long as it is 0
%ifdef ARM
        xor     ecx, ecx
        mov     eax, 98
%else
        xor     r10d, r10d              ; without end
        mov     eax, 202
%endif
        syscall
        pop     rcx
        pop     rsi
        pop     rdi
        jmp     take
give:   lock add [rcx], edx
        push    rdi
        push    rsi
        mov     rdi, rcx
        mov     esi, 129                ; FUTEX_WAKE, private
%ifdef ARM
        mov     eax, 98
%else
        mov     eax, 202
%endif
        syscall
        pop     rsi
        pop     rdi
        ret
; a thread; from below its storage has pages without access, the stack, 65536 bytes for signals
%ifdef ARM
spawn:  lea     r9, [rdx+r8-65536-32]   ; those 65536 bytes are the stack of the processor, for signals and C functions
        mov     [r9], rcx
        lea     rsi, [rdx+1048576]
        mov     [r9+8], rsi             ; end of the stack
        lea     rsi, [r9+32]
        mov     [r9+16], rsi            ; its start, for the traceback (gs:1480h)
        lea     rsi, [rdx+r8]
        and     rsi, -16
        mov     edi, 50F00h             ; same memory, files and signals, a thread of this process
        xor     edx, edx
        xor     ecx, ecx
        xor     r8d, r8d
        mov     eax, 220                ; clone
        syscall
        mov     rdi, rax
        or      rax, rax
        jz      .new
        ret
.new:   mov     rsp, r9
        xor     ebp, ebp
        lea     rsi, [rsp+8-1478h]
        wrgsbase rsi
        mov     rcx, [rsp]
        jmp     thread
%else
spawn:  push    rdi
        push    rsi
        lea     rsi, [rdx+r8-65536-32]
        mov     [rsi], rcx
        add     rdx, 1048576
        mov     [rsi+8], rdx            ; end of the stack
        lea     rdx, [rsi+32]
        mov     [rsi+16], rdx           ; its start, for the traceback (gs:1480h)
        mov     edi, 50F00h             ; same memory, files and signals, a thread of this process
        xor     edx, edx
        xor     r10d, r10d
        xor     r8d, r8d
        mov     eax, 56                 ; clone
        syscall
        or      rax, rax
        jz      .new
        pop     rsi
        pop     rdi
        ret
.new:   xor     ebp, ebp
        lea     rsi, [rsp+8-1478h]
        mov     edi, 1001h              ; ARCH_SET_GS, see linux.asm
        mov     eax, 158
        syscall
        mov     rbx, [rsp]
        lea     rdi, [rsp+32]
        push    qword 65536
        push    qword 0
        push    rdi
        mov     rdi, rsp
        xor     esi, esi
        mov     eax, 131                ; sigaltstack
        syscall
        add     rsp, 24-8               ; like after a call
        mov     rcx, rbx
        jmp     thread
%endif
%endif
%endif
%ifdef BARE
%define movxmm movsd              ; the other 8 bytes are never a value there
%else
%define movxmm movups
%endif
%macro  next_part 0             ; its number, to rax
        mov     eax, 1
%ifdef BARE
        lock xadd [rbx+NEXT], eax
%else
        lock xadd [rbx+NEXT], rax
%endif
%endmacro
        align 16
; run(description, limit): executes parts until there are none, or as many as limit says
run:
%ifdef BARE
        mov     edx, [rdx]
%endif
        push    rbx
        push    rbp
        push    rsi
        push    rdi
        push    r12
        push    r13
        push    r14
        push    r15
%ifdef BARE
        push    r10
        push    r11
%endif
        sub     rsp, 200
%assign i 6
%rep 10
        movxmm  [rsp + 16*(i-6) + 32], xmm%+i
%assign i i+1
%endrep
        mov     rbx, rcx
        mov     [rsp+16], rcx
        mov     [rsp+24], edx
        mov     r15, rsp
        next_part
        cmp     rax, [rbx+PARTS]
        jge     .done
        mov     r13, rax
        ; --- the copy of the frame, at the same distance from a multiple of 64
        mov     rsi, [rbx+LOW]
        mov     rcx, [rbx+HIGH]
        sub     rcx, rsi
        mov     rdx, rsp
        sub     rdx, rcx
        sub     rdx, 192
        and     rdx, -64
        mov     rax, rsi
        and     eax, 63
        add     rdx, rax
.probe: sub     rsp, 4096               ; Windows wants the pages of the stack to be used one after another
        cmp     rsp, rdx
        jb      .ready
        test    [rsp], al
        jmp     .probe
.ready: mov     rsp, rdx
        mov     rdi, rdx
        cld
        rep     movsb
        mov     rbp, [rbx+BASE]
        sub     rbp, [rbx+LOW]
        add     rbp, rdx
        mov     r14, [rbx+PLACE]
        add     r14, rbp
        lea     rax, [.back]
        mov     [r14+BACK], rax
        mov     [r14+STACK], r15
        mov     qword [r14+COPY], 1
.part:  mov     rcx, [rbx+PARTS]        ; r13: number of the part
        mov     rax, r13
        imul    rax, [rbx+TURNS]
        xor     edx, edx
        div     rcx
        mov     [r14+FIRST], rax
        lea     rax, [r13+1]
        imul    rax, [rbx+TURNS]
        xor     edx, edx
        div     rcx
        mov     [r14+LAST], rax
        mov     rax, r13
        imul    rax, [rbx+RED]
        shl     rax, 3
        add     rax, [rbx+RESULT]
        mov     [r14+VALUES], rax
        mov     rax, [rbx+ENTRY]
        mov     rcx, r14
%assign i 10
%rep 6
        movxmm  xmm%+i, [rcx + REGS + 48 + 16*(i-10)]
        mov     r%+i, [rcx + REGS + 8*(i-10)]
%assign i i+1
%endrep
        jmp     rax
.back:  landing
        mov     r14, rax                ; rax: the area in the frame
        mov     r15, [r14+STACK]
        mov     rbx, [r15+16]
        dec     dword [r15+24]
        jz      .done
        next_part
        mov     r13, rax
        cmp     rax, [rbx+PARTS]
        jl      .part
.done:  mov     rsp, r15
%assign i 6
%rep 10
        movxmm  xmm%+i, [rsp + 16*(i-6) + 32]
%assign i i+1
%endrep
        add     rsp, 200
%ifdef BARE
        pop     r11
        pop     r10
%endif
        pop     r15
        pop     r14
        pop     r13
        pop     r12
        pop     rdi
        pop     rsi
        pop     rbp
        pop     rbx
        ret

%ifndef BARE
; the pool (rcx)
SIGNAL  equ 0                   ; semaphore
WAITFOR equ 8                   ; WaitForSingleObject
LOOP_   equ 16                  ; the description
ACTIVE  equ 24                  ; threads that are not ready yet
READY   equ 32                  ; event
SETIT   equ 40                  ; SetEvent
MODE    equ 48                  ; mxcsr
thread: push    rbx
        sub     rsp, 32
        mov     rbx, rcx
%ifndef LINUX
        mov     rcx, [gs:1478h]         ; the end of the stack of this thread (TEB: DeallocationStack)
        add     rcx, 32768
        lea     rax, [rsp - 8388608]    ; with a very large stack only a part: the rest is only for deep recursion
        cmp     rcx, rax
        cmovb   rcx, rax
        mov     rdx, rsp                ; the program does not test for new pages: use them once
.touch: sub     rdx, 4096
        cmp     rdx, rcx
        jb      .wait
        test    [rdx], al
        jmp     .touch
%endif
.wait:  mov     rcx, [rbx+SIGNAL]
        mov     edx, -1
        mov     rdi, rcx                ; for Linux
        call    [rbx+WAITFOR]
        ldmxcsr [rbx+MODE]
        mov     rcx, [rbx+LOOP_]
        mov     edx, 7FFFFFFFh
        call    run
        lock dec qword [rbx+ACTIVE]
        jnz     .wait
        mov     rcx, [rbx+READY]
        mov     rdi, rcx                ; for Linux
        mov     esi, 1
        call    [rbx+SETIT]
        jmp     .wait
%endif
