; vmath.asm - elementary functions of several numbers at once, for the loops of m_vec
; build: nasm -f bin vmath.asm -o vm16.bin (SSE2, 16 bytes), nasm -f bin -DAVX2 vmath.asm -o vm32.bin
; The constants are in vmath.inc, made by lib/vmtab.py from src/r_math.f90.
; The code becomes part of a program that needs it (attach_vectors in m_emit). Arguments and result: v0, v1.
; v8, v9, rax, rbx, rcx, rdx, rsi, rdi, r8 and r9 may be destroyed, but not v10 to v15 and r10 to r15.
; Every function does the same operations in the same order as its model in src/r_math.f90, so the
; bits are the same. Numbers that take a rare path there are left to the model, one by one (patch).
        bits 64
        default rel
%ifdef AVX2
%define W 32
%define FULL 15
%define v0 ymm0
%define v1 ymm1
%define v2 ymm2
%define v3 ymm3
%define v4 ymm4
%define v5 ymm5
%define v6 ymm6
%define v7 ymm7
%define v8 ymm8
%define v9 ymm9
%else
%define W 16
%define FULL 3
%define v0 xmm0
%define v1 xmm1
%define v2 xmm2
%define v3 xmm3
%define v4 xmm4
%define v5 xmm5
%define v6 xmm6
%define v7 xmm7
%define v8 xmm8
%define v9 xmm9
%endif
        section .data start=0 vstart=0
        section .text follows=.data align=1 vstart=0
; ---- three operands: destination, two sources; the second source may be in memory
%macro  op3 4
%ifdef AVX2
        v%1 %2,%3,%4
%else
%ifidni %2,%3
        %1 %2,%4
%elifidni %2,%4
%error the destination is the second source
%else
        movapd %2,%3
        %1 %2,%4
%endif
%endif
%endmacro
%macro  sym3 4                  ; the order of the sources does not matter
%ifidni %2,%4
        op3 %1,%2,%4,%3
%else
        op3 %1,%2,%3,%4
%endif
%endmacro
%macro  ADD 3
        sym3 addpd,%1,%2,%3
%endmacro
%macro  SUB 3
        op3 subpd,%1,%2,%3
%endmacro
%macro  MUL 3
        sym3 mulpd,%1,%2,%3
%endmacro
%macro  DIV 3
        op3 divpd,%1,%2,%3
%endmacro
%macro  AND 3
        sym3 andpd,%1,%2,%3
%endmacro
%macro  OR 3
        sym3 orpd,%1,%2,%3
%endmacro
%macro  XOR 3
        sym3 xorpd,%1,%2,%3
%endmacro
%macro  PADDQ 3
        sym3 paddq,%1,%2,%3
%endmacro
%macro  PSUBQ 3
        op3 psubq,%1,%2,%3
%endmacro
%macro  PSRLQ 3
        op3 psrlq,%1,%2,%3
%endmacro
%macro  PSLLQ 3
        op3 psllq,%1,%2,%3
%endmacro
%macro  CMP 4                   ; masks; the last operand: 0 =, 1 <, 2 <=
%ifdef AVX2
        vcmppd %1,%2,%3,%4
%else
%ifnidni %1,%2
        movapd %1,%2
%endif
        cmppd %1,%3,%4
%endif
%endmacro
%macro  MOVA 2
%ifdef AVX2
        vmovapd %1,%2
%else
        movapd %1,%2
%endif
%endmacro
%macro  SIGNS 2                 ; the masks as bits of an integer register
%ifdef AVX2
        vmovmskpd %1,%2
%else
        movmskpd %1,%2
%endif
%endmacro
%macro  SELECT 4                ; destination = mask ? a : b. The mask is destroyed; the destination may be a
%ifdef AVX2
        vblendvpd %1,%4,%3,%2
%else
%ifnidni %1,%3
        movapd %1,%3
%endif
        andpd %1,%2
        andnpd %2,%4
        orpd %1,%2
%endif
%endmacro
%macro  PARITY 1                ; mask from the last bit of an integer (AVX2: only its sign counts)
        PSLLQ %1,%1,63
%ifndef AVX2
        psrad %1,31
        pshufd %1,%1,0F5h
%endif
%endmacro
%define C(x) [rdx+x]
%macro  LINE 4                  ; destination = constant 1 + x * constant 2: d, x, 1, 2
        MUL %1,%2,C(%4)
        ADD %1,%1,C(%3)
%endmacro
; offsets of the rows with 2**%3 bytes in a table, from the last bits of the integers in register %1; uses v8
%macro  ROWS 3
%ifdef AVX2
        vmovq rax,xmm%1
        vpextrq rcx,xmm%1,1
        vextracti128 xmm8,ymm%1,1
        vmovq rsi,xmm8
        vpextrq rdi,xmm8,1
        and esi,%2
        and edi,%2
        shl esi,%3
        shl edi,%3
%else
        movq rax,xmm%1
        movhlps xmm8,xmm%1
        movq rcx,xmm8
%endif
        and eax,%2
        and ecx,%2
        shl eax,%3
        shl ecx,%3
%endmacro
%macro  COLUMNS 3               ; two neighbouring columns of a table into registers; uses v8
%ifdef AVX2
        vmovapd xmm%1,[rdx+rax+%3]
        vinsertf128 ymm%1,ymm%1,[rdx+rsi+%3],1
        vmovapd xmm8,[rdx+rcx+%3]
        vinsertf128 ymm8,ymm8,[rdx+rdi+%3],1
        vunpckhpd ymm%2,ymm%1,ymm8
        vunpcklpd ymm%1,ymm%1,ymm8
%else
        movapd xmm%1,[rdx+rax+%3]
        movapd xmm8,[rdx+rcx+%3]
        movapd xmm%2,xmm%1
        unpcklpd xmm%1,xmm8
        unpckhpd xmm%2,xmm8
%endif
%endmacro

; ---- the entries, two for every function: real(8) and real(4). The compiler inserts the address of the
; ---- data and the distance to the model
%macro  slot 2
        times (%2)*16-($-$$) db 0CCh
        mov edx,0
        jmp near %1
        jmp near $+5
%endmacro
%macro  slots 2                 ; name, number; same order as VECTOR_MATH in m_emit
        slot %1_8,2*%2
        slot %1_4,2*%2+1
%assign N_%1 %2
%endmacro
        slots exp,0
        slots log,1
        slots sin,2
        slots cos,3
        slots tan,4
        slots atan,5
        slots tanh,6
        slots log10,7
        slots powr,8
        slots asin,9
        slots acos,10
        slots sinh,11
        slots cosh,12
        slots atan2,13
        times 28*16-($-$$) db 0CCh

; ---- frame of a function
%define ARG 0                   ; arguments
%define RES 64                  ; results
%define KEEP 96                 ; v10 to v15
%define MODEL 288               ; address of the model, bits of the numbers that are left, number of arguments
%define LEFT 296
%define COUNT 304
%define SPILL 320
%define FRAME 512
%macro  function 2              ; name, number of arguments: real(4) with the code for real(8), then real(8)
%1_4:   push rbp
        mov rbp,rsp
        sub rsp,128
        and rsp,-32
        mov [rsp+96],rdx
        MOVA [rsp],v0
%if %2 = 2
        MOVA [rsp+32],v1
%endif
%ifdef AVX2
        vcvtps2pd v0,[rsp]
%if %2 = 2
        vcvtps2pd v1,[rsp+32]
%endif
        call %1_8
        vcvtpd2ps xmm0,ymm0
        vmovapd [rsp+64],xmm0
        vcvtps2pd v0,[rsp+16]
%if %2 = 2
        vcvtps2pd v1,[rsp+48]
%endif
        mov rdx,[rsp+96]
        call %1_8
        vcvtpd2ps xmm1,ymm0
        vmovapd xmm0,[rsp+64]
        vinsertf128 ymm0,ymm0,xmm1,1
%else
        cvtps2pd v0,[rsp]
%if %2 = 2
        cvtps2pd v1,[rsp+32]
%endif
        call %1_8
        cvtpd2ps xmm0,xmm0
        movapd [rsp+64],xmm0
        cvtps2pd v0,[rsp+8]
%if %2 = 2
        cvtps2pd v1,[rsp+40]
%endif
        mov rdx,[rsp+96]
        call %1_8
        cvtpd2ps xmm1,xmm0
        movapd xmm0,[rsp+64]
        movlhps xmm0,xmm1
%endif
        leave
        ret
%1_8:   push rbp
        mov rbp,rsp
        sub rsp,FRAME
        and rsp,-32
        MOVA [rsp+ARG],v0
%if %2 = 2
        MOVA [rsp+ARG+32],v1
%endif
%assign ARGUMENTS %2
%assign NUMBER N_%1
%endmacro
%macro  end_function 0          ; result in v0, bits of the numbers that need the model in r8d
        test r8d,r8d
        jnz %%patch
        leave
        ret
%%patch:
        lea r9,[rel $$+32*NUMBER+10]
        mov ebx,ARGUMENTS
        jmp patch
%endmacro

patch:  mov [rsp+MODEL],r9
        mov [rsp+LEFT],r8
        mov [rsp+COUNT],rbx
        MOVA [rsp+RES],v0
%assign i 0
%rep 6
%assign r 10+i
%ifdef AVX2
        vmovapd [rsp+KEEP+32*i],ymm %+ r
%else
        movapd [rsp+KEEP+32*i],xmm %+ r
%endif
%assign i i+1
%endrep
%ifdef AVX2
        vzeroupper
%endif
.next:  bsf ecx,[rsp+LEFT]
        lea rax,[rsp+ARG+8*rcx]
        cmp dword [rsp+COUNT],1
        je .one
        lea rbx,[rax+32]
        push rbx                ; by reference, the first argument last
        push rax
        call [rsp+16+MODEL]
        add rsp,16
        jmp short .done
.one:   push rax
        call [rsp+8+MODEL]
        add rsp,8
.done:  bsf ecx,[rsp+LEFT]
        movsd [rsp+RES+8*rcx],xmm0
        mov eax,[rsp+LEFT]
        lea ecx,[rax-1]
        and eax,ecx
        mov [rsp+LEFT],eax
        jnz .next
%assign i 0
%rep 6
%assign r 10+i
%ifdef AVX2
        vmovapd ymm %+ r,[rsp+KEEP+32*i]
%else
        movapd xmm %+ r,[rsp+KEEP+32*i]
%endif
%assign i i+1
%endrep
        MOVA v0,[rsp+RES]
        leave
        ret

; ---------------------------------------------------------------- exp
        function exp,1
        AND v1,v0,C(MAGNITUDE)
        CMP v1,v1,C(C708),1
        SIGNS r8d,v1
        xor r8d,FULL
        MUL v1,v0,C(PER_STEP)
        ADD v1,v1,C(SHIFTER)            ; n
        SUB v2,v1,C(SHIFTER)            ; k
        ROWS 1,63,4
        MUL v3,v2,C(STEP_HIGH)
        SUB v0,v0,v3
        MUL v3,v2,C(STEP_LOW)
        SUB v0,v0,v3                    ; t
        COLUMNS 4,5,EXP_TAB
        PSLLQ v1,v1,46
        PADDQ v4,v4,v1                  ; s
        MUL v1,v0,v0
        LINE v2,v0,EXP_C2,EXP_C3
        MUL v2,v2,v1
        LINE v3,v0,EXP_C0,EXP_C1
        ADD v2,v3,v2
        MUL v2,v2,v1
        ADD v5,v5,v0
        ADD v2,v5,v2
        MUL v2,v2,v4
        ADD v0,v4,v2
        end_function

; ---------------------------------------------------------------- log
%macro  NORMAL 0                ; r8d: which numbers are not from SMALLEST to LARGEST?
        MOVA v2,C(SMALLEST)
        CMP v2,v2,v0,2
        CMP v3,v0,C(LARGEST),2
        AND v2,v2,v3
        SIGNS r8d,v2
        xor r8d,FULL
%endmacro
; Arguments below 0 are usual in loops with an if statement. They need no model: the result is no number.
; v1: mask of these numbers, v2 and eax are destroyed
%macro  NO_NUMBER 0
        SIGNS eax,v1
        not eax
        and r8d,eax
        MOVA v2,C(NAN)
        SELECT v2,v1,v2,v0
        MOVA v0,v2
%endmacro
%macro  NEGATIVE 0
        test r8d,r8d
        jz %%skip
        MOVA v1,[rsp+ARG]
        CMP v1,v1,C(ZERO),1
        NO_NUMBER
%%skip:
%endmacro
        function log,1
        NORMAL
        SUB v1,v0,C(ONE)                ; f
        AND v3,v1,C(MAGNITUDE)
        CMP v9,v3,C(C0625),1            ; close to 1
        SIGNS r9d,v9
        cmp r9d,FULL
        je .near
        PADDQ v2,v0,C(LOG_OFF)          ; e
        PSRLQ v3,v2,45
        ROWS 3,127,5
        AND v4,v2,C(EXPONENT)
        PSUBQ v5,v0,v4
        PADDQ v5,v5,C(ONE)              ; z
        PSRLQ v2,v2,52
        OR v2,v2,C(TWO52)
        SUB v2,v2,C(TWO52B)             ; k
        COLUMNS 3,4,LOG_TAB
        COLUMNS 6,7,LOG_TAB+16
        SUB v5,v5,v3
        MUL v5,v5,v4                    ; f
        MUL v3,v2,C(LN2_HIGH)
        ADD v6,v3,v6                    ; hi
        MUL v2,v2,C(LN2_LOW)
        ADD v7,v2,v7
        ADD v3,v6,v5                    ; w
        SUB v6,v6,v3
        ADD v6,v6,v5
        ADD v6,v6,v7
        MUL v2,v5,v5                    ; z
        LINE v4,v5,LOG_A2,LOG_A3
        MUL v4,v4,v2
        LINE v7,v5,LOG_A0,LOG_A1
        ADD v4,v7,v4
        MUL v4,v4,v5
        SUB v4,v4,C(HALF)
        MUL v4,v4,v2
        ADD v6,v6,v4
        ADD v8,v3,v6
        test r9d,r9d
        jnz .near
        MOVA v0,v8
        jmp .end
.near:  MUL v2,v1,C(TWO27)
        ADD v3,v1,v2
        SUB v3,v3,v2                    ; w
        MUL v4,v3,C(HALF)
        MUL v4,v4,v3                    ; k
        SUB v5,v1,v4                    ; hi
        SUB v6,v1,v3
        MUL v6,v6,C(HALF)
        ADD v7,v1,v3
        MUL v6,v6,v7
        SUB v7,v1,v5
        SUB v7,v7,v4
        SUB v7,v7,v6
        MUL v2,v1,v1                    ; z
        MUL v3,v2,v2
        MUL v4,v2,C(LOG_N10)
        LINE v6,v1,LOG_N8,LOG_N9
        ADD v4,v6,v4
        MUL v4,v4,v3
        LINE v6,v1,LOG_N6,LOG_N7
        MUL v6,v6,v2
        LINE v0,v1,LOG_N4,LOG_N5
        ADD v6,v0,v6
        ADD v4,v6,v4
        MUL v4,v4,v3
        LINE v6,v1,LOG_N2,LOG_N3
        MUL v6,v6,v2
        LINE v0,v1,LOG_N0,LOG_N1
        ADD v6,v0,v6
        ADD v4,v6,v4
        MUL v2,v2,v1
        MUL v4,v4,v2
        ADD v7,v7,v4
        ADD v0,v5,v7
        cmp r9d,FULL
        je .end
        SELECT v0,v9,v0,v8
.end:   NEGATIVE
        end_function

; ---------------------------------------------------------------- sin, cos
; the last bits of the integers in v9: number of quarter turns; v0 + v1: the angle that is left. A small
; angle comes back unchanged (v1 = 0), only -0 as 0
%macro  REDUCE 0
        AND v1,v0,C(MAGNITUDE)
        CMP v2,v1,C(DISTANT),1
        SIGNS r8d,v2
        xor r8d,FULL
        MOVA v3,C(QUARTER)
        CMP v3,v3,v1,2
        MUL v9,v0,C(TWO_BY_PI)
        ADD v9,v9,C(SHIFTER)
        SUB v4,v9,C(SHIFTER)            ; k
        MUL v6,v4,C(PIO2_1)
        SUB v5,v0,v6                    ; r
        MUL v6,v4,C(PIO2_2)             ; t
        SUB v7,v5,v6                    ; s
        SUB v8,v7,v5                    ; d
        SUB v1,v7,v8
        SUB v5,v5,v1
        ADD v6,v6,v8
        SUB v5,v5,v6
        MUL v4,v4,C(PIO2_3)
        SUB v5,v5,v4                    ; d
        AND v1,v7,C(MAGNITUDE)                ; too close to a multiple of pi/2?
        CMP v1,v1,C(TINY),2
        AND v1,v1,v3
        SIGNS eax,v1
        or r8d,eax
        ADD v0,v7,v5                    ; a
        SUB v7,v7,v0
        ADD v1,v7,v5                    ; b
%endmacro
%macro  SINE 0                  ; v4 = the correction of sin(v0 + v1); v2 = z, v3 = z*z, v5 = z**4
        MUL v2,v0,v0
        MUL v3,v2,v2
        MUL v5,v3,v3
        LINE v4,v2,SIN_C4,SIN_C5
        MUL v4,v4,v5
        LINE v6,v2,SIN_C2,SIN_C3
        MUL v6,v6,v3
        LINE v7,v2,SIN_C0,SIN_C1
        ADD v6,v7,v6
        ADD v4,v6,v4
        MUL v6,v2,v0
        MUL v4,v4,v6
        MUL v6,v2,C(HALF)
        MOVA v7,C(ONE)
        SUB v7,v7,v6
        MUL v7,v7,v1
        ADD v4,v4,v7
%endmacro
%macro  COSINE 0                ; v3 + v2 = cos(v0 + v1), after SINE
        LINE v6,v2,COS_C4,COS_C5
        MUL v5,v5,v6
        LINE v6,v2,COS_C2,COS_C3
        MUL v6,v6,v3
        LINE v7,v2,COS_C0,COS_C1
        ADD v6,v7,v6
        ADD v5,v6,v5
        MUL v5,v5,v3                    ; t
        AND v6,v0,C(UPPER)              ; h
        MUL v7,v6,C(HALF)
        MUL v7,v7,v6                    ; w
        MOVA v3,C(ONE)
        SUB v3,v3,v7                    ; z
        MOVA v2,C(ONE)
        SUB v2,v2,v3
        SUB v2,v2,v7
        SUB v7,v0,v6
        MUL v7,v7,C(HALF)
        ADD v6,v0,v6
        MUL v7,v7,v6
        SUB v2,v2,v7
        MUL v1,v1,v0
        SUB v5,v5,v1
        ADD v2,v2,v5
%endmacro
%macro  WAVE 0
        SINE
        ADD v4,v0,v4
        COSINE
        ADD v3,v3,v2
        PSLLQ v1,v9,62
        AND v1,v1,C(SIGN)
        PARITY v9
        SELECT v0,v9,v3,v4
        XOR v0,v0,v1
%endmacro
%macro  KEEP_ZERO 0             ; f(-0) = -0; f(0) is 0 here
        MOVA v2,[rsp+ARG]
        CMP v1,v2,C(ZERO),0
        AND v1,v1,v2
        OR v0,v0,v1
%endmacro
        function sin,1
        REDUCE
        WAVE
        KEEP_ZERO
        end_function

        function cos,1
        REDUCE
        PADDQ v9,v9,C(NEXT)
        WAVE
        end_function

; ---------------------------------------------------------------- tan
%macro  REMAINDER 8             ; %1 = %1 - q * b without error: q = %2, b = %3; the others are destroyed
        AND %4,%2,C(UPPER)
        AND %5,%3,C(UPPER)
        SUB %6,%3,%5
        MUL %7,%4,%5
        SUB %1,%1,%7
        MUL %7,%4,%6
        SUB %1,%1,%7
        SUB %8,%2,%4
        MUL %7,%8,%5
        SUB %1,%1,%7
        MUL %7,%8,%6
        SUB %1,%1,%7
%endmacro
        function tan,1
        REDUCE
        MOVA [rsp+SPILL+64],v9
        SINE
        ADD v7,v0,v4                    ; sin = s + sl
        SUB v6,v0,v7
        ADD v6,v6,v4
        MOVA [rsp+SPILL],v7
        MOVA [rsp+SPILL+32],v6
        COSINE
        ADD v4,v3,v2                    ; cos = c + cl
        SUB v3,v3,v4
        ADD v3,v3,v2
        MOVA v5,[rsp+SPILL]
        MOVA v6,[rsp+SPILL+32]
        PSLLQ v9,v9,63                  ; odd: -cos / sin
%ifdef AVX2
        vpsrad v9,v9,31
        vpshufd v9,v9,0F5h
%else
        psrad v9,31
        pshufd v9,v9,0F5h
%endif
        XOR v7,v5,v4
        AND v7,v7,v9
        XOR v5,v5,v7
        XOR v4,v4,v7
        XOR v7,v6,v3
        AND v7,v7,v9
        XOR v6,v6,v7
        XOR v3,v3,v7
        AND v9,v9,C(SIGN)
        XOR v5,v5,v9
        XOR v6,v6,v9
        MOVA [rsp+SPILL],v6             ; (v5 + v6) / (v4 + v3)
        MOVA [rsp+SPILL+32],v3
        DIV v1,v5,v4
        REMAINDER v5,v1,v4,v2,v3,v6,v7,v8
        ADD v5,v5,[rsp+SPILL]
        MUL v2,v1,[rsp+SPILL+32]
        SUB v5,v5,v2
        DIV v5,v5,v4
        ADD v1,v1,v5
        MUL v2,v0,v0
        CMP v2,v2,C(C1E17),1            ; small angles
        SIGNS eax,v2
        test eax,eax
        jz .large
        MOVA v3,[rsp+SPILL+64]
        PSLLQ v3,v3,62
        PSRLQ v3,v3,2
        CMP v3,v3,C(ZERO),0
        AND v2,v2,v3
        SELECT v0,v2,v0,v1
        jmp short .zero
.large: MOVA v0,v1
.zero:  KEEP_ZERO
        end_function

; ---------------------------------------------------------------- atan
; v0 = base + low + side * atan(v2 / v3), 0 <= v2 <= v3; frame: base, low, sign of the side
%macro  ANGLE 0
        DIV v4,v2,v3                    ; q
        CMP v5,v4,C(C0625),1
        MOVA [rsp+SPILL+96],v5          ; q < 1/16
        MUL v5,v4,C(C64)
        ADD v5,v5,C(HALF)
%ifdef AVX2
        vcvttpd2dq xmm6,ymm5
        vcvtdq2pd ymm5,xmm6
        vmovq rax,xmm6
        vpextrq rsi,xmm6,1
        mov rdi,rsi
        shr rdi,32
        and esi,127
        and edi,127
        shl esi,4
        shl edi,4
%else
        cvttpd2dq xmm6,xmm5
        cvtdq2pd xmm5,xmm6
        movq rax,xmm6
%endif
        mov rcx,rax
        shr rcx,32
        and eax,127
        and ecx,127
        shl eax,4
        shl ecx,4
        MUL v5,v5,C(PART64)             ; c
        AND v6,v3,C(UPPER)
        MUL v8,v5,v6
        SUB v7,v2,v8
        SUB v8,v3,v6
        MUL v8,v8,v5
        SUB v7,v7,v8
        MUL v5,v5,v2
        ADD v5,v3,v5                    ; t = v7 / v5
        MOVA v1,v2
        MOVA [rsp+SPILL+128],v5
        REMAINDER v1,v4,v3,v2,v5,v6,v8,v9
        MOVA v5,[rsp+SPILL+128]
        MOVA v0,[rsp+SPILL+96]
        SELECT v1,v0,v1,v7              ; q < 1/16: t = v1 / v3
        MOVA v0,[rsp+SPILL+96]
        SELECT v3,v0,v3,v5
        DIV v1,v1,v3
        MUL v2,v4,v4
        MUL v3,v2,v2
        LINE v5,v2,ATAN_C4,ATAN_C5
        MUL v6,v3,v3
        MUL v5,v5,v6
        LINE v6,v2,ATAN_C2,ATAN_C3
        MUL v6,v6,v3
        LINE v7,v2,ATAN_C0,ATAN_C1
        ADD v6,v7,v6
        ADD v5,v6,v5
        MUL v6,v4,v2
        MUL v5,v5,v6                    ; l, and h = q
        MUL v2,v1,v1
        LINE v3,v2,ATAN_C1,ATAN_C2
        MUL v3,v3,v2
        ADD v3,v3,C(ATAN_C0)
        MUL v6,v1,v2
        MUL v3,v3,v6
        COLUMNS 6,7,ATAN_TAB
        ADD v3,v7,v3                    ; l, and h = v6
        MOVA v0,[rsp+SPILL+96]
        SELECT v4,v0,v4,v6
        MOVA v0,[rsp+SPILL+96]
        SELECT v5,v0,v5,v3
        ADD v1,v1,v5
        XOR v1,v1,[rsp+SPILL+64]
        XOR v4,v4,[rsp+SPILL+64]
        MOVA v2,[rsp+SPILL]
        ADD v5,v2,v4
        SUB v2,v2,v5
        ADD v2,v2,v4
        ADD v1,v1,[rsp+SPILL+32]
        ADD v2,v2,v1
        ADD v0,v5,v2
%endmacro
; y = min(|x|, 1) and x = max(|x|, 1), or pi/2 minus this
        function atan,1
        AND v1,v0,C(MAGNITUDE)
        CMP v2,v1,C(C1P17),1
        SIGNS r8d,v2
        xor r8d,FULL
        MOVA v9,C(ONE)
        CMP v9,v9,v1,1                  ; |x| > 1
        AND v4,v9,C(PIO2_HIGH)
        MOVA [rsp+SPILL],v4
        AND v4,v9,C(PIO2_LOW)
        MOVA [rsp+SPILL+32],v4
        AND v9,v9,C(SIGN)
        MOVA [rsp+SPILL+64],v9
        op3 minpd,v2,v1,C(ONE)
        op3 maxpd,v3,v1,C(ONE)
        ANGLE
        MOVA v1,[rsp+ARG]
        AND v1,v1,C(SIGN)
        XOR v0,v0,v1
        end_function

        function atan2,2                ; y, x
        AND v2,v0,C(MAGNITUDE)
        AND v3,v1,C(MAGNITUDE)
        CMP v4,v0,v1,3                  ; one of them is not a number
        SIGNS r9d,v4
        op3 maxpd,v5,v2,v3
        CMP v6,v5,C(HUGE),2
        SIGNS r8d,v6
        MOVA v6,C(MINUTE)
        CMP v6,v6,v5,2
        SIGNS eax,v6
        and r8d,eax
        xor r8d,FULL
        or r8d,r9d
        CMP v6,v3,v2,1                  ; |x| < |y|: pi/2 -+ atan(|x| / |y|)
        op3 minpd,v2,v2,v3
        MOVA v3,v5
        AND v1,v1,C(SIGN)
        AND v4,v6,C(SIGN)
        XOR v4,v4,v1
        MOVA [rsp+SPILL+64],v4
%ifdef AVX2                             ; x < 0
        vpsrad v1,v1,31
        vpshufd v1,v1,0F5h
%else
        psrad v1,31
        pshufd v1,v1,0F5h
%endif
        op3 andnpd,v4,v6,v1
        AND v5,v4,C(PI)                 ; otherwise pi - atan(|y| / |x|) or without pi
        AND v4,v4,C(PI_LOW)
        AND v7,v6,C(PIO2_HIGH)
        OR v5,v5,v7
        MOVA [rsp+SPILL],v5
        AND v6,v6,C(PIO2_LOW)
        OR v4,v4,v6
        MOVA [rsp+SPILL+32],v4
        ANGLE
        MOVA v1,[rsp+ARG]
        AND v1,v1,C(SIGN)
        XOR v0,v0,v1
        end_function

; ---------------------------------------------------------------- asin, acos
%macro  ARC 0                   ; v0 = arc(v0); needs v1 to v6
        MUL v1,v0,v0                    ; w
        MUL v2,v1,v1
        MUL v3,v2,C(ASIN_C12)
        LINE v4,v0,ASIN_C10,ASIN_C11
        MUL v4,v4,v1
        LINE v5,v0,ASIN_C8,ASIN_C9
        ADD v4,v5,v4
        ADD v3,v4,v3
        MUL v4,v2,v2
        MUL v3,v3,v4
        LINE v4,v0,ASIN_C6,ASIN_C7
        MUL v4,v4,v1
        LINE v5,v0,ASIN_C4,ASIN_C5
        ADD v4,v5,v4
        MUL v4,v4,v2
        LINE v5,v0,ASIN_C2,ASIN_C3
        MUL v5,v5,v1
        LINE v6,v0,ASIN_C0,ASIN_C1
        ADD v5,v6,v5
        ADD v4,v5,v4
        ADD v3,v4,v3
        MUL v0,v0,v3
%endmacro
; v9: |x| < 1/2, v0 = arc(x**2), v7 = x; and for the others v5 + v4 = 2 * asin(sqrt((1 - |x|) / 2))
%macro  HALF_ANGLE 0
        AND v7,v0,C(MAGNITUDE)
        CMP v2,v7,C(ONE),1
        SIGNS r8d,v2
        xor r8d,FULL
        CMP v9,v7,C(HALF),1
        MOVA v8,C(ONE)
        SUB v8,v8,v7
        MUL v8,v8,C(HALF)               ; z
        MUL v0,v7,v7
        MOVA v1,v9
        SELECT v0,v1,v0,v8
        ARC
%ifdef AVX2
        vsqrtpd v1,v8
%else
        sqrtpd v1,v8
%endif
        AND v2,v1,C(UPPER)              ; h
        MUL v4,v2,v2
        SUB v3,v8,v4
        ADD v4,v1,v2
        DIV v3,v3,v4
        MUL v4,v1,v0
        ADD v4,v3,v4                    ; l
        ADD v5,v2,v2
        ADD v4,v4,v4
        MOVA v7,[rsp+ARG]
%endmacro
        function asin,1
        HALF_ANGLE
        MUL v0,v0,v7
        ADD v0,v7,v0                    ; small ones
        MOVA v1,C(PIO2_HIGH)
        SUB v1,v1,v5                    ; t
        MOVA v2,C(PIO2_HIGH)
        SUB v2,v2,v1
        SUB v2,v2,v5
        MOVA v3,C(PIO2_LOW)
        SUB v3,v3,v4
        ADD v2,v2,v3
        ADD v1,v1,v2
        AND v7,v7,C(SIGN)
        XOR v1,v1,v7
        SELECT v0,v9,v0,v1
        end_function

        function acos,1
        HALF_ANGLE
        MUL v0,v0,v7
        MOVA v1,C(PIO2_HIGH)
        SUB v1,v1,v7                    ; small ones: t
        MOVA v2,C(PIO2_HIGH)
        SUB v2,v2,v1
        SUB v2,v2,v7
        MOVA v3,C(PIO2_LOW)
        SUB v3,v3,v0
        ADD v2,v2,v3
        ADD v0,v1,v2
        ADD v1,v5,v4                    ; x > 0
        MOVA v2,C(PI)
        SUB v2,v2,v5
        MOVA v3,C(PI)
        SUB v3,v3,v2
        SUB v3,v3,v5
        MOVA v6,C(PI_LOW)
        SUB v6,v6,v4
        ADD v3,v3,v6
        ADD v2,v2,v3
        MOVA v6,C(ZERO)
        CMP v6,v6,v7,1
        SELECT v1,v6,v1,v2
        SELECT v0,v9,v0,v1
        end_function

; ---------------------------------------------------------------- tanh
%macro  EXP_PARTS 1-2           ; v0 + v1 = e**(v0 + v1); %1 = 0: without v1; %2: change of the exponent
        MUL v2,v0,C(PER_STEP)
        ADD v2,v2,C(SHIFTER)            ; n
        SUB v3,v2,C(SHIFTER)            ; k
        ROWS 2,63,4
        MUL v4,v3,C(STEP_HIGH)
        SUB v0,v0,v4
        MUL v3,v3,C(STEP_LOW)
        SUB v0,v0,v3
%if %1
        ADD v0,v0,v1                    ; t
%endif
        COLUMNS 4,5,EXP_TAB
        PSLLQ v2,v2,46
        PADDQ v4,v4,v2                  ; s
%if %0 = 2
        PADDQ v4,v4,C(%2)
%endif
        MUL v1,v0,v0
        LINE v2,v0,EXP_C2,EXP_C3
        MUL v2,v2,v1
        LINE v3,v0,EXP_C0,EXP_C1
        ADD v2,v3,v2
        MUL v2,v2,v1
        ADD v5,v5,v0
        ADD v2,v5,v2
        MUL v2,v2,v4
        ADD v0,v4,v2
        SUB v4,v4,v0
        ADD v1,v4,v2
%endmacro
        function tanh,1
        CMP v1,v0,v0,0                  ; a number?
        SIGNS r8d,v1
        xor r8d,FULL
        AND v1,v0,C(MAGNITUDE)
        CMP v9,v1,C(HALF),1
        SIGNS r9d,v9
        test r9d,r9d
        jz .large
        MUL v1,v0,v0                    ; z
        MUL v2,v1,v1
        MUL v3,v2,v2
        LINE v4,v1,SINH_C4,SINH_C5
        MUL v4,v4,v3
        LINE v5,v1,SINH_C2,SINH_C3
        MUL v5,v5,v2
        LINE v6,v1,SINH_C0,SINH_C1
        ADD v5,v6,v5
        ADD v4,v5,v4
        MUL v4,v4,v1                    ; s
        MUL v5,v2,C(COSH_C6)
        LINE v6,v1,COSH_C4,COSH_C5
        ADD v5,v6,v5
        MUL v5,v5,v3
        LINE v6,v1,COSH_C2,COSH_C3
        MUL v6,v6,v2
        LINE v7,v1,COSH_C0,COSH_C1
        ADD v6,v7,v6
        ADD v5,v6,v5
        MUL v5,v5,v1                    ; c
        SUB v4,v4,v5
        ADD v5,v5,C(ONE)
        DIV v4,v4,v5
        MUL v4,v4,v0
        ADD v0,v0,v4
        cmp r9d,FULL
        je .end
        MOVA [rsp+SPILL],v0
.large: MOVA v0,[rsp+ARG]
        AND v0,v0,C(MAGNITUDE)
        op3 minpd,v0,v0,C(C22)          ; from here on the result is 1
        ADD v0,v0,v0
        EXP_PARTS 0
        ADD v2,v0,C(ONE)                ; d
        SUB v0,v0,v2
        ADD v0,v0,C(ONE)
        ADD v0,v0,v1                    ; l
        MOVA v3,C(TWO)
        DIV v1,v3,v2                    ; q
        MUL v0,v0,v1
        REMAINDER v3,v1,v2,v4,v5,v6,v7,v8
        SUB v3,v3,v0
        DIV v3,v3,v2
        MOVA v4,C(ONE)
        SUB v4,v4,v1                    ; s
        MOVA v5,C(ONE)
        SUB v5,v5,v4
        SUB v5,v5,v1
        SUB v5,v5,v3
        ADD v0,v4,v5
        MOVA v1,[rsp+ARG]
        AND v1,v1,C(SIGN)
        XOR v0,v0,v1
        test r9d,r9d
        jz .end
        MOVA v1,[rsp+SPILL]
        SELECT v1,v9,v1,v0
        MOVA v0,v1
.end:   end_function

; ---------------------------------------------------------------- log10, x**y
%macro  LOG_PARTS 0             ; v0 + v1 = log(v0)
        PADDQ v2,v0,C(LOG_OFF)          ; e
        PSRLQ v3,v2,45
        ROWS 3,127,5
        AND v4,v2,C(EXPONENT)
        PSUBQ v5,v0,v4
        PADDQ v5,v5,C(ONE)              ; z
        PSRLQ v2,v2,52
        OR v2,v2,C(TWO52)
        SUB v2,v2,C(TWO52B)             ; k
        COLUMNS 3,4,LOG_TAB
        COLUMNS 6,7,LOG_TAB+16
        SUB v0,v5,C(ONE)                ; close to a power of 2: f
        AND v1,v0,C(MAGNITUDE)
        CMP v9,v1,C(PART128),1
        MOVA [rsp+SPILL],v9
        SUB v5,v5,v3
        MUL v8,v5,v4
        AND v8,v8,C(UPPER)              ; t
        MUL v3,v8,v3
        SUB v5,v5,v3
        MUL v5,v5,v4                    ; p
        ADD v3,v8,v5                    ; f
        AND v1,v0,C(UPPER)              ; t
        SUB v4,v0,v1                    ; p
        SELECT v1,v9,v1,v8
        MOVA v9,[rsp+SPILL]
        SELECT v4,v9,v4,v5
        MOVA v9,[rsp+SPILL]
        SELECT v0,v9,v0,v3
        MOVA v9,[rsp+SPILL]
        op3 andnpd,v8,v9,v6
        op3 andnpd,v5,v9,v7
        MUL v6,v2,C(LN2_HIGH)
        ADD v6,v6,v8                    ; h
        MUL v7,v2,C(LN2_LOW)
        ADD v7,v7,v5                    ; l
        MUL v2,v4,C(HALF)
        ADD v2,v1,v2
        MUL v2,v2,v4
        SUB v4,v4,v2
        ADD v7,v7,v4
        ADD v2,v6,v1                    ; s
        SUB v6,v6,v2
        ADD v6,v6,v1
        ADD v7,v7,v6
        MUL v3,v1,C(HALF)
        MUL v3,v3,v1                    ; p
        SUB v4,v2,v3                    ; h
        SUB v2,v2,v4
        SUB v2,v2,v3
        ADD v7,v7,v2
        MUL v1,v0,v0                    ; z
        MUL v2,v1,C(LOG_B6)
        LINE v3,v0,LOG_B4,LOG_B5
        ADD v2,v3,v2
        MUL v3,v1,v1
        MUL v2,v2,v3
        LINE v3,v0,LOG_B2,LOG_B3
        MUL v3,v3,v1
        LINE v5,v0,LOG_B0,LOG_B1
        ADD v3,v5,v3
        ADD v2,v3,v2
        MUL v1,v1,v0
        MUL v2,v2,v1
        ADD v7,v7,v2
        ADD v0,v4,v7
        SUB v4,v4,v0
        ADD v1,v4,v7
%endmacro
        function log10,1
        NORMAL
        LOG_PARTS
        AND v2,v0,C(UPPER)              ; t
        SUB v3,v0,v2
        MUL v3,v3,C(LOG10_HIGH)
        MUL v0,v0,C(LOG10_LOW)
        ADD v3,v3,v0
        MUL v1,v1,C(LOG10_HIGH)
        ADD v3,v3,v1
        MUL v2,v2,C(LOG10_HIGH)
        ADD v0,v2,v3
        NEGATIVE
        end_function

        function powr,2
        NORMAL
        AND v1,v1,C(MAGNITUDE)
        CMP v1,v1,C(LARGEST),2
        SIGNS r9d,v1
        LOG_PARTS
        MOVA v2,[rsp+ARG+32]            ; b
        MUL v3,v2,v0                    ; p
        AND v4,v2,C(UPPER)              ; s
        AND v5,v0,C(UPPER)              ; t
        MUL v1,v1,v2
        SUB v0,v0,v5                    ; h - t
        SUB v2,v2,v4                    ; b - s
        MUL v6,v4,v5
        SUB v6,v6,v3
        MUL v4,v4,v0
        ADD v6,v6,v4
        MUL v5,v5,v2
        ADD v6,v6,v5
        MUL v2,v2,v0
        ADD v6,v6,v2
        ADD v1,v6,v1                    ; l
        AND v2,v3,C(MAGNITUDE)
        CMP v2,v2,C(C708),1
        SIGNS eax,v2
        and r9d,eax
        xor r9d,FULL
        or r8d,r9d
        MOVA v0,v3
        EXP_PARTS 1
        ADD v0,v0,v1
        test r8d,r8d
        jz .end
        MOVA v2,[rsp+ARG+32]            ; x < 0, and y is a number that is not 0
        CMP v1,v2,C(ZERO),1
        MOVA v3,C(ZERO)
        CMP v3,v3,v2,1
        OR v1,v1,v3
        MOVA v3,[rsp+ARG]
        CMP v3,v3,C(ZERO),1
        AND v1,v1,v3
        NO_NUMBER
.end:   end_function

; ---------------------------------------------------------------- sinh, cosh
; (v7 + v6) and (v0 + v1) = e**|x| / 4 and e**(-|x|) / 4, the second one is 0 from 40 on
%macro  BOTH_EXP 0
        AND v0,v0,C(MAGNITUDE)
        CMP v1,v0,C(C711),1
        SIGNS r8d,v1
        xor r8d,FULL
        MOVA [rsp+SPILL],v0
        EXP_PARTS 0,QUARTERED
        MOVA v7,v0
        MOVA v6,v1
        MOVA v0,[rsp+SPILL]
        CMP v9,v0,C(C40),1
        XOR v0,v0,C(SIGN)
        EXP_PARTS 0,QUARTERED
        AND v0,v0,v9
        AND v1,v1,v9
%endmacro
        function sinh,1
        BOTH_EXP
        SUB v2,v7,v0                    ; s
        SUB v7,v7,v2
        SUB v7,v7,v0
        SUB v6,v6,v1
        ADD v7,v7,v6
        ADD v2,v2,v7
        ADD v8,v2,v2
        MOVA v0,[rsp+ARG]
        AND v1,v0,C(SIGN)
        XOR v8,v8,v1
        MUL v1,v0,v0                    ; z
        MUL v2,v1,v1
        MUL v3,v2,v2
        LINE v4,v1,SINH_C4,SINH_C5
        MUL v4,v4,v3
        LINE v5,v1,SINH_C2,SINH_C3
        MUL v5,v5,v2
        LINE v6,v1,SINH_C0,SINH_C1
        ADD v5,v6,v5
        ADD v4,v5,v4
        MUL v5,v0,v1
        MUL v4,v4,v5
        ADD v2,v0,v4
        AND v1,v0,C(MAGNITUDE)
        CMP v1,v1,C(HALF),1
        SELECT v0,v1,v2,v8
        end_function

        function cosh,1
        BOTH_EXP
        ADD v2,v7,v0
        SUB v7,v7,v2
        ADD v7,v7,v0
        ADD v6,v6,v1
        ADD v7,v7,v6
        ADD v2,v2,v7
        ADD v0,v2,v2
        end_function

; ---------------------------------------------------------------- data
        section .data
        dd data_end
%macro  same 2
%1:     times W/8 dq %2
%endmacro
%include "vmath.inc"
        same ZERO, 0
        same ONE, 1.0
        same NEXT, 1
        same HALF, 0.5
        same NAN, 0FFF8000000000000h
        same MAGNITUDE, 7FFFFFFFFFFFFFFFh
        same SIGN, 8000000000000000h
        same EXPONENT, 0FFF0000000000000h
        same C708, 708.0
        same C0625, 0.0625
        same TWO27, 134217728.0
        same LOG_OFF, 2814749767106560
        same TWO52, 4503599627370496.0
        same TWO52B, 4503599627371519.0
        same DISTANT, 1647000.0
        same QUARTER, 0.785
        same TINY, 1.0e-9
        same C1E17, 1.0e-17
        same C1P17, 1.0e17
        same C64, 64.0
        same PART64, 0.015625
        same PART128, 0.0078125
        same C22, 22.0
        same TWO, 2.0
        same HUGE, 1.0e300
        same MINUTE, 1.0e-200
        same PI, 400921FB54442D18h
        same QUARTERED, -2 << 52
        same C711, 711.0
        same C40, 40.0
        align 32,db 0
data_end:
