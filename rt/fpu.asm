; fpu.asm - powers and elementary functions, included by rt32.asm; see lib/r_math.f90 for 64-bit programs
; Arguments and results are on the stack of the 80387. Only instructions that mean the same in 32-bit
; and 64-bit programs; extend makes a word of the default integer in eax; [tmp] has 16 bytes
; ------------------------------------------------------------ powers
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
.n:     jz .e
        imul ebx,ebx
        jmp .l
.e:     extend
        ret
; the order of operations matches the usual square-and-multiply loop
rt_powi8:
        mov ecx,eax
        or eax,eax
        jns .p
        neg eax
.p:     fld1                    ; st0=result st1=x
        shr eax,1
        jnc .t
        fstp st0
        fld st0
.t:     or eax,eax
        jz .d
        fxch
        fmul st0,st0
        fxch
        shr eax,1
        jnc .t
        fmul st0,st1
        jmp .t
.d:     fstp st1
        or ecx,ecx
        jns .r
        fld1
        fdivrp st1,st0
.r:     ret
rt_powi4:
        mov ecx,eax
        or eax,eax
        jns .p
        neg eax
.p:     fld1
        shr eax,1
        jnc .t
        fstp st0
        fld st0
.t:     or eax,eax
        jz .d
        fxch
        fmul st0,st0
        fstp dword [tmp]
        fld dword [tmp]
        fxch
        shr eax,1
        jnc .t
        fmul st0,st1
        fstp dword [tmp]
        fld dword [tmp]
        jmp .t
.d:     fstp st1
        or ecx,ecx
        jns .r
        fld1
        fdivrp st1,st0
.r:     ret
rt_powr:                        ; x**y: st1=x st0=y
        fldcw [cw_ext]
        ftst
        fnstsw ax
        sahf
        jne .y
        fstp st0
        fstp st0
        fld1
        jmp round8
.y:     fxch                    ; st0=x st1=y
        ftst
        fnstsw ax
        sahf
        jne .x
        fstp st0                ; 0**y
        ftst
        fnstsw ax
        fstp st0
        sahf
        fldz
        ja round8
        fld1
        fdivrp st1,st0          ; +inf
        jmp round8
.x:     fyl2x                   ; y*log2(x)
        jmp exp2
; 2**st0, extended precision inside, result rounded to double
exp2:   fld st0
        fstp tword [tmp]
        mov ax,[tmp+8]
        and ax,7FFFh
        cmp ax,3FFFh+14         ; |arg| >= 16384
        jb .ok
        cmp ax,7FFFh
        jne .big
        cmp dword [tmp+4],80000000h
        jne .done               ; NaN
.big:   fstp st0
        test byte [tmp+9],80h
        fldz
        jnz .done
        fld1
        fdivrp st1,st0
        jmp .done
.ok:    fld st0
        frndint
        fsub st1,st0
        fxch
        f2xm1
        fld1
        faddp st1,st0
        fscale
        fstp st1
.done:
round8: fldcw [cw_std]
        fstp qword [tmp]
        fld qword [tmp]
        ret

; ------------------------------------------------------------ elementary functions
rt_exp: fldcw [cw_ext]
        call expx
        jmp round8
expx:   ; e**st0 in extended precision
        fld st0
        fstp tword [tmp]
        mov ax,[tmp+8]
        and ax,7FFFh
        cmp ax,3FFFh+13
        jb .ok
        cmp ax,7FFFh
        jne .big
        cmp dword [tmp+4],80000000h
        jne .done
.big:   fstp st0
        test byte [tmp+9],80h
        fldz
        jnz .done
        fld1
        fdivrp st1,st0
        jmp .done
.ok:    fldl2e
        fmul st0,st1
        frndint                 ; n, x
        fld qword [ln2hi]
        fmul st0,st1
        fsubp st2,st0           ; n, x-n*hi
        fld qword [ln2lo]
        fmul st0,st1
        fsubp st2,st0           ; n, r
        fxch
        fldl2e
        fmulp st1,st0
        f2xm1
        fld1
        faddp st1,st0
        fscale
        fstp st1
.done:  ret
rt_log: fldcw [cw_ext]
        fldln2
        fxch
        fyl2x
        jmp round8
rt_log10:
        fldcw [cw_ext]
        fldlg2
        fxch
        fyl2x
        jmp round8
rt_sin: fldcw [cw_ext]
        fsin
        jmp round8
rt_cos: fldcw [cw_ext]
        fcos
        jmp round8
rt_tan: fldcw [cw_ext]
        fptan
        fstp st0
        jmp round8
rt_atan:
        fldcw [cw_ext]
        fld1
        fpatan
        jmp round8
rt_atan2:
        fldcw [cw_ext]
        fpatan
        jmp round8
csq:    ; push sqrt((1-x)(1+x))
        fld1
        fsub st0,st1
        fld1
        fadd st0,st2
        fmulp st1,st0
        fsqrt
        ret
rt_asin:
        fldcw [cw_ext]
        call csq
        fpatan
        jmp round8
rt_acos:
        fldcw [cw_ext]
        call csq
        fxch
        fpatan
        jmp round8
; small: CF=1 if |st0| < 0.25
small:  fld st0
        fabs
        fcomp dword [quarter]
        fnstsw ax
        sahf
        ret
expm1s: ; e**st0-1 for |st0| <= 0.5
        fldl2e
        fmulp st1,st0
        f2xm1
        ret
rt_sinh:
        fldcw [cw_ext]
        call small
        jb .s
        call expx
        fld1
        fdiv st0,st1
        fsubp st1,st0
.h:     fmul dword [half]
        jmp round8
.s:     call expm1s             ; t -> (t + t/(t+1))/2
        fld1
        fadd st0,st1
        fdivr st0,st1
        faddp st1,st0
        jmp .h
rt_cosh:
        fldcw [cw_ext]
        call expx
        fld1
        fdiv st0,st1
        faddp st1,st0
        fmul dword [half]
        jmp round8
rt_tanh:
        fldcw [cw_ext]
        call small
        fadd st0,st0
        jb .s
        fld st0
        fabs
        fcomp dword [c50]
        fnstsw ax
        sahf
        jp .g
        jbe .g
        ftst                    ; |2x| > 50: +-1
        fnstsw ax
        fstp st0
        fld1
        sahf
        ja round8
        fchs
        jmp round8
.g:     call expx
        fld1
        fsubp st1,st0
        jmp .q
.s:     call expm1s
.q:     fld st0                 ; t/(t+2)
        fadd dword [two]
        fdivp st1,st0
        jmp round8

; ------------------------------------------------------------ real -> integer
rt_anint:                       ; half away from zero
        fld st0
        call rt_aint
        fxch
        fsub st0,st1            ; the fraction is exact in any precision
        fld st0
        fabs
        fcomp dword [half]
        fnstsw ax
        sahf
        jb .n
        ftst
        fnstsw ax
        fstp st0
        fld1
        sahf
        jae .p
        fchs
.p:     faddp st1,st0
        ret
.n:     fstp st0
        ret
rt_aint:
        fldcw [cw_trn]
        frndint
        fldcw [cw_std]
        ret
rt_trunc:
        fldcw [cw_trn]
toint:  fistp dword [tmp]
        fldcw [cw_std]
        mov eax,[tmp]
        extend
        ret
rt_floor:
        fldcw [cw_dn]
        jmp toint
rt_ceil:
        fldcw [cw_up]
        jmp toint
rt_nint:
        fldcw [cw_trn]          ; 64-bit precision, truncation
        ftst
        fnstsw ax
        sahf
        jb .n
        fadd dword [half]
        jmp toint
.n:     fsub dword [half]
        jmp toint
rt_logabs:
        fldcw [cw_ext]
        fldln2
        fxch st2                ; x y ln2
        fld st0
        fmul st0,st0
        fld st2
        fmul st0,st0
        faddp st1,st0           ; x*x+y*y x y ln2
        fld st0
        fld1
        fsubp st1,st0
        fabs
        fcomp dword [quarter]
        fnstsw ax
        sahf
        jbe .near
        fstp st1
        fstp st1                ; the square, ln2
        fyl2x
        jmp .e
.near:  fstp st0                ; close to 1: (x-1)*(x+1)+y*y
        fld1
        fadd st0,st1
        fld1
        fsubp st2,st0           ; x+1 x-1 y ln2
        fmulp st1,st0
        fxch
        fmul st0,st0
        faddp st1,st0
        fyl2xp1
.e:     fmul dword [half]
        fldcw [cw_std]
        ret
rt_hypot:
        fldcw [cw_ext]          ; no overflow: the registers have more exponent bits
        fmul st0,st0
        fxch
        fmul st0,st0
        faddp st1,st0
        fsqrt
        fldcw [cw_std]
        ret
rt_fmod:
        fxch
.l:     fprem
        fnstsw ax
        sahf
        jp .l
        fstp st1
        ret
rt_fmodulo:
        fxch                    ; st0=a st1=p
.l:     fprem
        fnstsw ax
        sahf
        jp .l
        ftst
        fnstsw ax
        sahf
        je .d
        fld st0                 ; signs differ -> add p
        fmul st0,st2
        ftst
        fnstsw ax
        fstp st0
        sahf
        jae .d
        fadd st0,st1
.d:     fstp st1
        ret

