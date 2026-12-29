// arm64.s - pieces of code for AArch64 that the translated x64 code calls, see src/m_arm64.f90
// build: aarch64-linux-gnu-as arm64.s -o arm64.o && aarch64-linux-gnu-objcopy -O binary arm64.o arm64.bin
//
// Registers of x64 here:
//   rax x8, rcx x3, rdx x2, rbx x19, rsp x28, rbp x29, rsi x1, rdi x0, r8 x4, r9 x5, r10 x9, r11 x10, r12-r15 x20-x23,
//   xmm0-xmm7 v0-v7, xmm8 v16, xmm9 v17, xmm10-xmm15 v10-v15; so the arguments of C functions are in the right places.
//   x27: data of the thread (gs), d8: 2.0**63, d9: 2.0**31; free for the translator: x11-x17, v18-v31.
// sp is only used by C functions and signals.
        .text
        b       move
        b       fill
        b       ccall
        b       centry
        b       constants

// rep movs: x17 bytes from x1 to x0; both registers are behind the bytes at the end. The areas may overlap.
// Changes x11, x15 to x17, v18, v19, not the flags
move:   sub     x15, x0, x1
        tbnz    x15, #63, 1f            // to a lower address: forward
        sub     x16, x15, x17
        tbz     x16, #63, 1f            // behind the end: forward
        add     x15, x1, x17            // else from the end
        add     x16, x0, x17
        add     x11, x17, #0
        cbz     x11, 9f
8:      sub     x11, x11, #16
        tbnz    x11, #63, 7f
        ldr     q18, [x15, #-16]!
        str     q18, [x16, #-16]!
        cbnz    x11, 8b
        b       9f
7:      add     x11, x11, #16
6:      cbz     x11, 9f
        ldrb    w12, [x15, #-1]!
        strb    w12, [x16, #-1]!
        sub     x11, x11, #1
        b       6b
9:      add     x0, x0, x17
        add     x1, x1, x17
        ret
1:      sub     x17, x17, #32
        tbnz    x17, #63, 2f
        ldp     q18, q19, [x1], #32
        stp     q18, q19, [x0], #32
        b       1b
2:      tbz     x17, #4, 3f             // the last 0 to 31 bytes
        ldr     q18, [x1], #16
        str     q18, [x0], #16
3:      tbz     x17, #3, 4f
        ldr     x15, [x1], #8
        str     x15, [x0], #8
4:      tbz     x17, #2, 5f
        ldr     w15, [x1], #4
        str     w15, [x0], #4
5:      tbz     x17, #1, 6f
        ldrh    w15, [x1], #2
        strh    w15, [x0], #2
6:      tbz     x17, #0, 7f
        ldrb    w15, [x1], #1
        strb    w15, [x0], #1
7:      ret

// rep stos: x17 bytes at x0 from v18, which holds copies of the value
fill:   sub     x17, x17, #32
        tbnz    x17, #63, 2f
        stp     q18, q18, [x0], #32
        b       fill
2:      tbz     x17, #4, 3f
        str     q18, [x0], #16
3:      tbz     x17, #3, 4f
        str     d18, [x0], #8
4:      tbz     x17, #2, 5f
        str     s18, [x0], #4
5:      tbz     x17, #1, 6f
        str     h18, [x0], #2
6:      tbz     x17, #0, 7f
        str     b18, [x0], #1
7:      ret

// the C function at x16. x64 has six registers for arguments and the others on the stack, here are eight; 16 words
// are taken as if they were arguments
ccall:  stp     x29, x30, [sp, #-16]!
        sub     sp, sp, #112
        ldp     x6, x7, [x28]
        ldp     q18, q19, [x28, #16]
        stp     q18, q19, [sp]
        ldp     q18, q19, [x28, #48]
        stp     q18, q19, [sp, #32]
        ldp     q18, q19, [x28, #80]
        stp     q18, q19, [sp, #64]
        ldr     q18, [x28, #112]
        str     q18, [sp, #96]
        blr     x16
        add     sp, sp, #112
        ldp     x29, x30, [sp], #16
        mov     x8, x0                  // the result
        mov     x2, x1
        ret

// a C function calls the procedure at x16 (which starts by saving x30 on the stack of the program). That stack may be
// anywhere now: 256 KB of the one of the system are used
centry: stp     x29, x30, [sp, #-192]!
        stp     x19, x20, [sp, #16]
        stp     x21, x22, [sp, #32]
        stp     x23, x24, [sp, #48]
        stp     x25, x26, [sp, #64]
        stp     x27, x28, [sp, #80]
        stp     d8, d9, [sp, #96]
        stp     d10, d11, [sp, #112]
        stp     d12, d13, [sp, #128]
        stp     d14, d15, [sp, #144]
        ldp     q18, q19, [sp, #192]    // the arguments on the stack behind those in registers
        ldp     q20, q21, [sp, #224]
        ldp     q22, q23, [sp, #256]
        stp     q22, q23, [sp, #-32]!
        stp     q20, q21, [sp, #-32]!
        stp     q18, q19, [sp, #-32]!
        stp     x6, x7, [sp, #-16]!
        mov     x28, sp
        sub     sp, sp, #64, lsl #12
        add     x17, sp, #4, lsl #12    // the end of this stack
        str     x17, [sp]
        mov     x27, sp
        sub     x27, x27, #1, lsl #12   // gs:1478h
        sub     x27, x27, #0x478
        adr     x30, 1f
        str     x30, [sp, #-16]!
        bl      constants
        ldr     x30, [sp], #16
        br      x16
1:      add     sp, sp, #64, lsl #12
        add     sp, sp, #112
        mov     x0, x8
        mov     x1, x2
        ldp     x19, x20, [sp, #16]
        ldp     x21, x22, [sp, #32]
        ldp     x23, x24, [sp, #48]
        ldp     x25, x26, [sp, #64]
        ldp     x27, x28, [sp, #80]
        ldp     d8, d9, [sp, #96]
        ldp     d10, d11, [sp, #112]
        ldp     d12, d13, [sp, #128]
        ldp     d14, d15, [sp, #144]
        ldp     x29, x30, [sp], #192
        ret

constants:
        movz    x17, #0x43E0, lsl #48   // 2.0**63
        fmov    d8, x17
        movz    x17, #0x41E0, lsl #48   // 2.0**31
        fmov    d9, x17
        ret
