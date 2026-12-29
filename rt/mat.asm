; mat.asm - c = c + matmul(a, b) for matrices of real numbers
; build: nasm -f bin mat.asm -o mm16.bin (SSE2), with -DWASM mma16.bin for WebAssembly (see src/m_wasm.f90), with -DAVX2 mm32.bin, with -DAVX2 -DFMA mmfma.bin
; The code becomes part of a 64-bit program that needs it (attach_products in m_emit).
;
; Every element of c gets its products in the order of the third subscript, as if they were added one after the
; other, so without FMA the results have the same bits as those of three simple loops. To keep the numbers near the
; processor, a is cut into blocks of MC rows and KC columns, which are copied to a buffer in strips of MR rows; the
; kernel then calculates MR rows and up to four columns of c at once and holds them in registers.
;
; Entries: 0 for real(8), 16 for real(4). rax: address of the parameters below (all of them words).
; rax, rbx, rcx, rdx, rsi, rdi, r8, r9 and v0 to v9 are destroyed
        bits 64
        default rel
%define P_C     0               ; address of c, distance of its columns; its rows are neighbours
%define P_CC    8
%define P_A     16              ; address of a, distances of rows and columns
%define P_AR    24
%define P_AC    32
%define P_B     40
%define P_BR    48
%define P_BC    56
%define P_M     64              ; rows of a and c
%define P_N     72              ; columns of b and c
%define P_K     80              ; columns of a, rows of b
%define P_BUF   88              ; 150000 bytes
KC      equ 192

%ifdef AVX2
%define W 32
%define REGS 3                  ; registers for a column of c
%else
%define W 16
%define REGS 2
%endif

%macro  names 1                 ; v0 to v15
%assign i 0
%rep 16
%ifdef AVX2
%xdefine v%[i] ymm%[i]
%else
%xdefine v%[i] xmm%[i]
%endif
%xdefine x%[i] xmm%[i]
%assign i i+1
%endrep
%endmacro
        names 0

        jmp near matmul8
        times 16-($-$$) db 0CCh
        jmp near matmul4
        times 32-($-$$) db 0CCh

; ---- operations for both kinds; ES: bytes of an element
%macro  addto 2                 ; %1 = %1 + %2
%ifdef AVX2
%if ES = 8
        vaddpd %1,%1,%2
%else
        vaddps %1,%1,%2
%endif
%elif ES = 8
        addpd %1,%2
%else
        addps %1,%2
%endif
%endmacro
%macro  load 2
%ifdef AVX2
        vmovups %1,%2
%else
        movups %1,%2
%endif
%endmacro
%macro  broadcast 2             ; number of the register, place
%ifdef AVX2
%if ES = 8
        vbroadcastsd v%1,%2
%else
        vbroadcastss v%1,%2
%endif
%elif ES = 8
        movsd x%1,%2
        unpcklpd x%1,x%1
%else
        movss x%1,%2
        shufps x%1,x%1,0
%endif
%endmacro

; ---- one row of b times one column of the strip, for column %1 of c, which is in v(REGS*%1) and up
; b: %2. 12 to 15 are free (SSE2: 8 to 15)
%macro  column 2
%assign q REGS*%1
%ifdef FMA
        broadcast 12,%2
%assign i 0
%rep REGS
%assign r q+i
%assign s 13+i
%if ES = 8
        vfmadd231pd v%[r],v%[s],v12
%else
        vfmadd231ps v%[r],v%[s],v12
%endif
%assign i i+1
%endrep
%elifdef AVX2
        broadcast 12,%2
%assign i 0
%rep REGS
%assign r q+i
%if ES = 8
        vmulpd v13,v12,[rsi+W*i]
%else
        vmulps v13,v12,[rsi+W*i]
%endif
        addto v%[r],v13
%assign i i+1
%endrep
%else
        broadcast 12,%2
        movaps v13,v12
%assign r q
%assign s q+1
%if ES = 8
        mulpd v13,v14
        mulpd v12,v15
%else
        mulps v13,v14
        mulps v12,v15
%endif
        addto v%[r],v13
        addto v%[s],v12
%endif
%endmacro

; ---- %1 columns of c. rsi: strip of a, r9: b, r8 distance of its rows, r10 and r11: once and three times the distance
; of its columns; rdx: c, rdi and rax: the same for c; rcx: columns of a
%macro  kernel 1
%ifdef WASM
        mov r10,[rsp+8+F_R10]
        mov r11,[rsp+8+F_R11]
%endif
%assign n 0
%rep %1
%if n = 0
%define at rdx
%elif n = 1
%define at rdx+rdi
%elif n = 2
%define at rdx+2*rdi
%else
%define at rdx+rax
%endif
%assign m 0
%rep REGS
%assign t REGS*n+m
        load v%[t],[at+W*m]
%assign m m+1
%endrep
%assign n n+1
%endrep
        align 16
%%next:
%ifdef FMA
        vmovaps v13,[rsi]
        vmovaps v14,[rsi+W]
        vmovaps v15,[rsi+2*W]
%elifndef AVX2
        movaps v14,[rsi]
        movaps v15,[rsi+W]
%endif
        column 0,[r9]
%if %1 > 1
        column 1,[r9+r10]
%endif
%if %1 > 2
        column 2,[r9+2*r10]
%endif
%if %1 > 3
        column 3,[r9+r11]
%endif
        add rsi,W*REGS
        add r9,r8
        dec rcx
        jnz %%next
%assign n 0
%rep %1
%if n = 0
%define at rdx
%elif n = 1
%define at rdx+rdi
%elif n = 2
%define at rdx+2*rdi
%else
%define at rdx+rax
%endif
%assign m 0
%rep REGS
%assign t REGS*n+m
        load [at+W*m],v%[t]
%assign m m+1
%endrep
%assign n n+1
%endrep
        ret
%endmacro

; ---- places in the frame, from rsp
%define F_SAVE  0               ; x10 to x15
%define F_PART  96              ; four columns of c with less than MR rows: up to 4*96 bytes
%define F_K     480             ; what is left to do, and present sizes
%define F_KC    488
%define F_M     496
%define F_MC    504
%define F_N     512
%define F_NC    520
%define F_A     528             ; present places
%define F_B     536
%define F_C     544
%define F_AI    552
%define F_CI    560
%define F_BJ    568
%define F_CJ    576
%define F_STRIP 584
%define F_ROWS  592
%define F_OLD   600
%define F_R10   608             ; with WASM
%define F_R11   616
%define F_SIZE  640

; ---- the kernel for the number of columns in r13: its address, or with WASM the number itself, because m_wasm knows calls
; through addresses only for Fortran; r10 and r11 belong to every function alone there, so they are passed in the frame
%ifdef WASM
%macro  choose 1
        mov r13d,%1
%endmacro
%macro  use_kernel 0
        mov [rsp+F_R10],r10
        mov [rsp+F_R11],r11
        cmp r13,2
        jg %%more
        je %%two
        call k%[ES]_1
        jmp %%done
%%two:  call k%[ES]_2
        jmp %%done
%%more: cmp r13,4
        je %%four
        call k%[ES]_3
        jmp %%done
%%four: call k%[ES]_4
%%done:
%endmacro
%else
%macro  choose 1
        lea r13,[k%[ES]_%1]
%endmacro
%macro  use_kernel 0
        call r13
%endmacro
%endif

%macro  product 1               ; the whole function for elements of ES = %1 bytes
%assign ES %1
%assign MR W*REGS/ES
%assign MC 768/ES
        push rbp
        push r10
        push r11
        push r12
        push r13
        push r14
        push r15
        mov rcx,rsp
        sub rsp,F_SIZE
        and rsp,-64
        mov [rsp+F_OLD],rcx
%assign i 10
%rep 6
        movaps [rsp+F_SAVE+16*(i-10)],xmm%[i]
%assign i i+1
%endrep
        mov rbp,rax             ; the parameters
        cmp qword [rbp+P_M],0
        jle %%end
        cmp qword [rbp+P_N],0
        jle %%end
        mov rax,[rbp+P_A]
        mov [rsp+F_A],rax
        mov rax,[rbp+P_B]
        mov [rsp+F_B],rax
        mov rax,[rbp+P_K]
        mov [rsp+F_K],rax
%%columns:                      ; KC columns of a
        mov rax,[rsp+F_K]
        test rax,rax
        jle %%end
        mov ecx,KC
        cmp rax,rcx
        cmovg rax,rcx
        mov [rsp+F_KC],rax
        mov rax,[rbp+P_M]
        mov [rsp+F_M],rax
        mov rax,[rsp+F_A]
        mov [rsp+F_AI],rax
        mov rax,[rbp+P_C]
        mov [rsp+F_CI],rax
%%rows:                         ; MC rows of a
        mov rax,[rsp+F_M]
        mov ecx,MC
        cmp rax,rcx
        cmovg rax,rcx
        mov [rsp+F_MC],rax
; ---- copy the block. r12: rows left, rsi: a, rdi: buffer
        mov r12,rax
        mov rsi,[rsp+F_AI]
        mov rdi,[rbp+P_BUF]
        mov r8,[rbp+P_AR]
        mov r9,[rbp+P_AC]
        add rdi,63
        and rdi,-64
%%strip:
        mov rcx,[rsp+F_KC]
        mov rdx,rsi
        cmp r12,MR
        jl %%narrow
        cmp r8,ES
        jne %%narrow
        align 16
%%whole:                        ; the usual case: neighbours
%assign i 0
%rep REGS
        load v%[i],[rdx+W*i]
        load [rdi+W*i],v%[i]
%assign i i+1
%endrep
        add rdi,W*REGS
        add rdx,r9
        dec rcx
        jnz %%whole
        jmp %%copied
%%narrow:                       ; one by one, with zeros below
        mov r13,rdx
        mov eax,MR
        mov r14,r12
%%element:
        xor r15d,r15d
        dec r14
        js %%zero
%if ES = 8
        mov r15,[r13]
%else
        mov r15d,[r13]
%endif
        add r13,r8
%%zero:
%if ES = 8
        mov [rdi],r15
%else
        mov [rdi],r15d
%endif
        add rdi,ES
        dec eax
        jnz %%element
        add rdx,r9
        dec rcx
        jnz %%narrow
%%copied:
        imul rax,r8,MR
        add rsi,rax
        sub r12,MR
        jg %%strip
; ---- four columns of b
        mov rax,[rbp+P_N]
        mov [rsp+F_N],rax
        mov rax,[rsp+F_B]
        mov [rsp+F_BJ],rax
        mov rax,[rsp+F_CI]
        mov [rsp+F_CJ],rax
        mov r8,[rbp+P_BR]
        mov r10,[rbp+P_BC]
        lea r11,[r10+2*r10]
%%four:
        mov rax,[rsp+F_N]
        cmp rax,4
        jge %%all4
        choose 1
        cmp rax,2
        jl %%chosen
        choose 2
        je %%chosen
        choose 3
        jmp %%chosen
%%all4:
        choose 4
%%chosen:
        mov rsi,[rbp+P_BUF]
        add rsi,63
        and rsi,-64
        mov r12,[rsp+F_MC]
        mov rbx,[rsp+F_CJ]
%%strips:
        mov rcx,[rsp+F_KC]
        mov r9,[rsp+F_BJ]
        cmp r12,MR
        jl %%last
        mov rdx,rbx
        mov rdi,[rbp+P_CC]
        lea rax,[rdi+2*rdi]
        use_kernel
        add rbx,W*REGS
        sub r12,MR
        jnz %%strips
        jmp %%next
%%last:                         ; less rows: with a copy of this part of c
        mov r14,rsi
        lea rdi,[rsp+F_PART]
        mov rsi,rbx
        mov r15,[rsp+F_N]
        mov eax,4
        cmp r15,rax
        cmovg r15,rax
        mov [rsp+F_NC],r15
%%in:   mov rcx,r12
        push rsi
        push rdi
%if ES = 8
        rep movsq
%else
        rep movsd
%endif
        pop rdi
        pop rsi
        add rdi,W*REGS
        add rsi,[rbp+P_CC]
        dec r15
        jnz %%in
        mov rsi,r14
        mov rcx,[rsp+F_KC]
        lea rdx,[rsp+F_PART]
        mov edi,W*REGS
        lea rax,[rdi+2*rdi]
        use_kernel
        lea rsi,[rsp+F_PART]
        mov rdi,rbx
        mov r15,[rsp+F_NC]
%%out:  mov rcx,r12
        push rsi
        push rdi
%if ES = 8
        rep movsq
%else
        rep movsd
%endif
        pop rdi
        pop rsi
        add rsi,W*REGS
        add rdi,[rbp+P_CC]
        dec r15
        jnz %%out
%%next:
        lea rax,[r10*4]
        add [rsp+F_BJ],rax
        mov rax,[rbp+P_CC]
        lea rax,[rax*4]
        add [rsp+F_CJ],rax
        sub qword [rsp+F_N],4
        jg %%four
; ---- next rows, next columns of a
        imul rax,[rbp+P_AR],MC
        add [rsp+F_AI],rax
        add qword [rsp+F_CI],MC*ES
        sub qword [rsp+F_M],MC
        jg %%rows
        imul rax,[rbp+P_AC],KC
        add [rsp+F_A],rax
        imul rax,[rbp+P_BR],KC
        add [rsp+F_B],rax
        sub qword [rsp+F_K],KC
        jg %%columns
%%end:
%ifdef AVX2
        vzeroupper
%endif
%assign i 10
%rep 6
        movaps xmm%[i],[rsp+F_SAVE+16*(i-10)]
%assign i i+1
%endrep
        mov rsp,[rsp+F_OLD]
        pop r15
        pop r14
        pop r13
        pop r12
        pop r11
        pop r10
        pop rbp
        ret
        align 16
k%[ES]_1: kernel 1
        align 16
k%[ES]_2: kernel 2
        align 16
k%[ES]_3: kernel 3
        align 16
k%[ES]_4: kernel 4
%endmacro

matmul8:
        product 8
        align 16
matmul4:
        product 4
