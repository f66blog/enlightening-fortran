# riscv64.s - pieces of code for RISC-V (64 bit) that the translated x64 code calls, see src/m_riscv64.f90
# build: riscv64-linux-gnu-as -march=rv64g -mno-relax riscv64.s -o riscv64.o && riscv64-linux-gnu-objcopy -O binary riscv64.o riscv64.bin
#
# Registers of x64 here:
#   rax a7, rcx a3, rdx a2, rbx s1, rsp s2, rbp s0, rsi a1, rdi a0, r8 a4, r9 a5, r10 a6, r11 t6, r12-r15 s3-s6,
#   xmm0-xmm7 fa0-fa7, xmm8 ft8, xmm9 ft9, xmm10-xmm15 fs2-fs7; so the arguments of C functions are in the right places.
#   s7: data of the thread (gs); free for the translator: t0-t5, s8, ft0-ft2, ft11.
# sp is only used by C functions and signals.
        .option norvc
        .text
        j       move
        j       fill
        j       ccall
        j       centry
        j       lowest
        j       highest

# rep movs: t1 bytes from a1 to a0; both registers are behind the bytes at the end. The areas may overlap.
# Changes t0 to t5
move:   sub     t2, a0, a1
        bltz    t2, 1f                  # to a lower address: forward
        bge     t2, t1, 1f              # behind the end: forward
        add     t3, a1, t1              # else from the end
        add     t4, a0, t1
        mv      t5, t1
        or      t2, t3, t4
        andi    t2, t2, 7
        bnez    t2, 7f
8:      addi    t5, t5, -8
        bltz    t5, 6f
        ld      t2, -8(t3)
        addi    t3, t3, -8
        sd      t2, -8(t4)
        addi    t4, t4, -8
        j       8b
6:      addi    t5, t5, 8
7:      beqz    t5, 9f
        lbu     t2, -1(t3)
        addi    t3, t3, -1
        sb      t2, -1(t4)
        addi    t4, t4, -1
        addi    t5, t5, -1
        j       7b
9:      add     a0, a0, t1
        add     a1, a1, t1
        ret
1:      li      t3, 16
        bltu    t1, t3, 5f
        xor     t2, a0, a1              # the same distance from a multiple of 8?
        andi    t2, t2, 7
        bnez    t2, 5f
2:      andi    t2, a0, 7
        beqz    t2, 3f
        lbu     t2, 0(a1)
        addi    a1, a1, 1
        sb      t2, 0(a0)
        addi    a0, a0, 1
        addi    t1, t1, -1
        j       2b
3:      addi    t1, t1, -32
        bltz    t1, 4f
        ld      t2, 0(a1)
        ld      t3, 8(a1)
        ld      t4, 16(a1)
        ld      t5, 24(a1)
        addi    a1, a1, 32
        sd      t2, 0(a0)
        sd      t3, 8(a0)
        sd      t4, 16(a0)
        sd      t5, 24(a0)
        addi    a0, a0, 32
        j       3b
4:      addi    t1, t1, 32
10:     addi    t1, t1, -8
        bltz    t1, 11f
        ld      t2, 0(a1)
        addi    a1, a1, 8
        sd      t2, 0(a0)
        addi    a0, a0, 8
        j       10b
11:     addi    t1, t1, 8
5:      beqz    t1, 12f
        lbu     t2, 0(a1)
        addi    a1, a1, 1
        sb      t2, 0(a0)
        addi    a0, a0, 1
        addi    t1, t1, -1
        j       5b
12:     ret

# rep stos: t1 bytes at a0 from t2, which holds copies of the value
fill:   andi    t3, a0, 7
        beqz    t3, 2f
        beqz    t1, 9f
        sb      t2, 0(a0)
        srli    t3, t2, 8               # the next byte
        slli    t2, t2, 56
        or      t2, t2, t3
        addi    a0, a0, 1
        addi    t1, t1, -1
        j       fill
2:      addi    t1, t1, -32
        bltz    t1, 3f
        sd      t2, 0(a0)
        sd      t2, 8(a0)
        sd      t2, 16(a0)
        sd      t2, 24(a0)
        addi    a0, a0, 32
        j       2b
3:      addi    t1, t1, 32
4:      addi    t1, t1, -8
        bltz    t1, 5f
        sd      t2, 0(a0)
        addi    a0, a0, 8
        j       4b
5:      addi    t1, t1, 8
6:      beqz    t1, 9f
        sb      t2, 0(a0)
        srli    t2, t2, 8
        addi    a0, a0, 1
        addi    t1, t1, -1
        j       6b
9:      ret

# the C function at t0. x64 has six registers for arguments and the others on the stack, here are eight; 16 words
# are taken as if they were arguments
ccall:  addi    sp, sp, -128
        sd      ra, 112(sp)
        ld      a6, 0(s2)
        ld      a7, 8(s2)
        .set    n, 0
        .rept   14
        ld      t1, 16+n(s2)
        sd      t1, n(sp)
        .set    n, n+8
        .endr
        jalr    t0
        ld      ra, 112(sp)
        addi    sp, sp, 128
        mv      a7, a0                  # the result
        mv      a2, a1
        ret

# a C function calls the procedure at t0 (which starts by saving ra on the stack of the program). That stack may be
# anywhere now: 256 KB of the one of the system are used
centry: addi    sp, sp, -208
        sd      ra, 0(sp)
        sd      s0, 8(sp)
        sd      s1, 16(sp)
        sd      s2, 24(sp)
        sd      s3, 32(sp)
        sd      s4, 40(sp)
        sd      s5, 48(sp)
        sd      s6, 56(sp)
        sd      s7, 64(sp)
        sd      s8, 72(sp)
        fsd     fs0, 80(sp)
        fsd     fs1, 88(sp)
        fsd     fs2, 96(sp)
        fsd     fs3, 104(sp)
        fsd     fs4, 112(sp)
        fsd     fs5, 120(sp)
        fsd     fs6, 128(sp)
        fsd     fs7, 136(sp)
        fsd     fs8, 144(sp)
        fsd     fs9, 152(sp)
        fsd     fs10, 160(sp)
        fsd     fs11, 168(sp)
        addi    t1, sp, 208             # the arguments on the stack behind those in registers
        addi    sp, sp, -112
        .set    n, 0
        .rept   12
        ld      t2, n(t1)
        sd      t2, 16+n(sp)
        .set    n, n+8
        .endr
        sd      a6, 0(sp)
        sd      a7, 8(sp)
        mv      s2, sp
        li      t1, 262144
        sub     sp, sp, t1
        li      t1, 16384
        add     t1, sp, t1              # the end of this stack
        sd      t1, 0(sp)
        li      t1, 0x1478              # gs:1478h
        sub     s7, sp, t1
        lla     ra, 1f
        jr      t0
1:      li      t1, 262144
        add     sp, sp, t1
        addi    sp, sp, 112
        mv      a0, a7
        mv      a1, a2
        ld      ra, 0(sp)
        ld      s0, 8(sp)
        ld      s1, 16(sp)
        ld      s2, 24(sp)
        ld      s3, 32(sp)
        ld      s4, 40(sp)
        ld      s5, 48(sp)
        ld      s6, 56(sp)
        ld      s7, 64(sp)
        ld      s8, 72(sp)
        fld     fs0, 80(sp)
        fld     fs1, 88(sp)
        fld     fs2, 96(sp)
        fld     fs3, 104(sp)
        fld     fs4, 112(sp)
        fld     fs5, 120(sp)
        fld     fs6, 128(sp)
        fld     fs7, 136(sp)
        fld     fs8, 144(sp)
        fld     fs9, 152(sp)
        fld     fs10, 160(sp)
        fld     fs11, 168(sp)
        addi    sp, sp, 208
        ret

# bsf: the number of the lowest bit of t1 that is set
lowest: neg     t2, t1
        and     t1, t1, t2
# bsr: of the highest one
highest:
        li      t2, 0
        .irp    n, 32, 16, 8, 4, 2, 1
        srli    t3, t1, \n
        beqz    t3, 1f
        mv      t1, t3
        addi    t2, t2, \n
1:
        .endr
        mv      t1, t2
        ret
