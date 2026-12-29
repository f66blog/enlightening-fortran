# bare32.s - pieces of code for RISC-V (32 bit) that the translated x64 code calls, see src/m_riscv32.f90; with soft64.c
# and bare32.c. Build: sh bare32.sh
#
# Registers of x64 here:
#   rax s1, rcx s2, rdx s3, rbx s4, rsp sp, rbp s0, rsi s5, rdi s6, r8-r12 s7-s11, r13 a6, r14 a7, r15 t6; upper halves at gp,
#   that of rax in a5. The numbers in place of the flags: t3, t4, t5, tp. All these must not be changed here.
        .option norvc
        .option norelax
        .section .text.first, "ax"
        .globl  _start
_start: j       move
        j       fill
        .irp    f, system_call, d_add, d_sub, d_mul, d_div, d_sqrt, d_cmp, d_min, d_max, d_from_int, d_from_long, d_from_single, d_to_single, s_from_long, d_to_long, d_to_int, s_to_long, l_shl, l_shr, l_sar, l_div, l_udiv, l_highest, l_lowest
        j       \f
        .endr
        .org    104
        j       boot
        j       app_entry               # 108, 112: for programs that run as a task of another one (option -app)
        j       app_abort
        .globl  flash_at                # 116: written by tools/p4flash.py
flash_at: .word 0
        .org    128
        .globl  info
info:   .zero   64                      # filled in by the compiler, see write_bare in src/m_emit.f90

# rep movs: t1 bytes from s5 to s6; both registers are behind the bytes at the end. The areas may overlap
move:   sub     t0, s6, s5
        bltu    t0, t1, 7f              # to a higher address in the area itself: from the end
        or      t0, s5, s6
        andi    t0, t0, 3
        bnez    t0, 5f
        addi    t1, t1, -16
        bltz    t1, 3f
2:      lw      t0, 0(s5)
        lw      t2, 4(s5)
        lw      a0, 8(s5)
        lw      a1, 12(s5)
        addi    s5, s5, 16
        sw      t0, 0(s6)
        sw      t2, 4(s6)
        sw      a0, 8(s6)
        sw      a1, 12(s6)
        addi    s6, s6, 16
        addi    t1, t1, -16
        bgez    t1, 2b
3:      addi    t1, t1, 12
        bltz    t1, 4f
1:      lw      t0, 0(s5)
        addi    s5, s5, 4
        sw      t0, 0(s6)
        addi    s6, s6, 4
        addi    t1, t1, -4
        bgez    t1, 1b
4:      addi    t1, t1, 4
5:      beqz    t1, 6f
        lbu     t0, 0(s5)
        addi    s5, s5, 1
        sb      t0, 0(s6)
        addi    s6, s6, 1
        addi    t1, t1, -1
        j       5b
6:      ret
7:      add     s5, s5, t1
        add     s6, s6, t1
        mv      a0, s5
        mv      a1, s6
8:      addi    a0, a0, -1
        lbu     t0, 0(a0)
        addi    a1, a1, -1
        sb      t0, 0(a1)
        addi    t1, t1, -1
        bnez    t1, 8b
        ret

# rep stos: t1 bytes at s6 with the pattern t2, a0 (8 bytes)
fill:   li      t0, 8                   # word by word if that is possible
        bltu    t1, t0, 3f
        andi    t0, s6, 3
        bnez    t0, 3f
1:      addi    t1, t1, -8
        bltz    t1, 2f
        sw      t2, 0(s6)
        sw      a0, 4(s6)
        addi    s6, s6, 8
        j       1b
2:      addi    t1, t1, 8
3:      beqz    t1, 4f
        sb      t2, 0(s6)
        slli    a1, t2, 24              # the pattern is turned by one byte
        srli    t2, t2, 8
        slli    t0, a0, 24
        or      t2, t2, t0
        srli    a0, a0, 8
        or      a0, a0, a1
        addi    s6, s6, 1
        addi    t1, t1, -1
        andi    t0, s6, 3
        bnez    t0, 3b
        li      t0, 8
        bgeu    t1, t0, 1b              # the rest is long
        j       3b
4:      ret
