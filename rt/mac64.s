// mac64.s, mac64.c - the calls of the system for macOS (-mac): the translated code makes the system calls of Linux for
// AArch64, and this turns them into calls of functions of libSystem, whose addresses dyld writes into a table.
// build: aarch64-linux-gnu-gcc, see src/Makefile (blob). There are no relocations and no data; m_emit writes the distance
// of the table into the second word.
        .text
        .global _start
        .hidden enfor_mac
_start: b       shim
table:  .word   0                       // address of the table - address of this word

        .set    SAVED, 672              // x0 to x17, flags, x30, q0 to q31
        .set    HANDLER, 8*63           // place in the table: the handler of the program for signals
        .set    OURS, 8*62              // the one below
        .set    CREATE, 8*20            // pthread_create

        .macro  get_table r, t
        adr     \r, table
        ldrsw   \t, [\r]
        add     \r, \r, \t
        .endm

// like svc #0 of Linux: x8 number, x0 to x5 arguments, x0 result; nothing else changes but x16 and x30
shim:   sub     x16, sp, x28            // x16 is free. While a signal is handled, the program has its stack (x28) just
        lsr     x16, x16, #15           // below sp; then go on below that
        cbnz    x16, call
        sub     x16, x28, #32
        and     x16, x16, #-16
        str     x30, [x16, #8]
        mov     x30, sp
        str     x30, [x16]
        mov     sp, x16
        bl      call
        ldp     x16, x30, [sp]
        mov     sp, x16
        ret
call:   sub     sp, sp, #SAVED
        stp     x0, x1, [sp]
        stp     x2, x3, [sp, #16]
        stp     x4, x5, [sp, #32]
        stp     x6, x7, [sp, #48]
        stp     x8, x9, [sp, #64]
        stp     x10, x11, [sp, #80]
        stp     x12, x13, [sp, #96]
        stp     x14, x15, [sp, #112]
        stp     x16, x17, [sp, #128]
        mrs     x16, nzcv
        stp     x16, x30, [sp, #144]
        stp     q0, q1, [sp, #160]
        stp     q2, q3, [sp, #192]
        stp     q4, q5, [sp, #224]
        stp     q6, q7, [sp, #256]
        stp     q8, q9, [sp, #288]
        stp     q10, q11, [sp, #320]
        stp     q12, q13, [sp, #352]
        stp     q14, q15, [sp, #384]
        stp     q16, q17, [sp, #416]
        stp     q18, q19, [sp, #448]
        stp     q20, q21, [sp, #480]
        stp     q22, q23, [sp, #512]
        stp     q24, q25, [sp, #544]
        stp     q26, q27, [sp, #576]
        stp     q28, q29, [sp, #608]
        stp     q30, q31, [sp, #640]
        get_table x9, x10
        cmp     x8, #220
        b.eq    clone
        adr     x11, signal
        str     x11, [x9, #OURS]
        mov     x7, x5
        mov     x6, x4
        mov     x5, x3
        mov     x4, x2
        mov     x3, x1
        mov     x2, x0
        mov     x1, x8
        mov     x0, x9
        bl      enfor_mac
        str     x0, [sp]
restore:
        ldp     x16, x30, [sp, #144]
        msr     nzcv, x16
        ldp     q0, q1, [sp, #160]
        ldp     q2, q3, [sp, #192]
        ldp     q4, q5, [sp, #224]
        ldp     q6, q7, [sp, #256]
        ldp     q8, q9, [sp, #288]
        ldp     q10, q11, [sp, #320]
        ldp     q12, q13, [sp, #352]
        ldp     q14, q15, [sp, #384]
        ldp     q16, q17, [sp, #416]
        ldp     q18, q19, [sp, #448]
        ldp     q20, q21, [sp, #480]
        ldp     q22, q23, [sp, #512]
        ldp     q24, q25, [sp, #544]
        ldp     q26, q27, [sp, #576]
        ldp     q28, q29, [sp, #608]
        ldp     q30, q31, [sp, #640]
        ldp     x0, x1, [sp]
        ldp     x2, x3, [sp, #16]
        ldp     x4, x5, [sp, #32]
        ldp     x6, x7, [sp, #48]
        ldp     x8, x9, [sp, #64]
        ldp     x10, x11, [sp, #80]
        ldp     x12, x13, [sp, #96]
        ldp     x14, x15, [sp, #112]
        ldp     x16, x17, [sp, #128]
        add     sp, sp, #SAVED
        ret

// a thread, which returns from here, too, with 0; x1: end of its stack. The saved registers are copied there
clone:  sub     x3, x1, #SAVED
        mov     x10, sp
        mov     x11, x3
        mov     x12, #(SAVED / 16)
1:      ldp     x13, x14, [x10], #16
        stp     x13, x14, [x11], #16
        subs    x12, x12, #1
        b.ne    1b
        str     xzr, [x3]
        sub     sp, sp, #16
        mov     x0, sp                  // the thread
        mov     x1, xzr
        adr     x2, thread
        ldr     x16, [x9, #CREATE]
        blr     x16
        add     sp, sp, #16
        neg     w0, w0                  // the number of an error, or 0
        sxtw    x0, w0
        cbnz    x0, 2f
        mov     x0, #1
2:      str     x0, [sp]
        b       restore
thread: mov     sp, x0
        b       restore

// a signal: (number, information, state). The program gets the number and the information as under Linux, and x27, where
// it has the data of the thread; for the traceback x28, x29, x30 and pc where Linux has them in its state
signal: ldr     x9, [x2, #48]
        ldr     x27, [x9, #(16 + 27 * 8)]
        ldr     x10, [x1, #24]          // the address
        ldr     x12, [x9, #(16 + 32 * 8)]
        cmp     w0, #5                  // SIGTRAP: that of the instruction
        csel    x10, x12, x10, eq
        sub     sp, sp, #480
        str     x10, [sp, #16]
        mov     x1, sp
        add     x2, sp, #32
        str     x12, [x2, #440]
        ldp     x10, x11, [x9, #(16 + 28 * 8)]
        stp     x10, x11, [x2, #408]
        ldr     x10, [x9, #(16 + 30 * 8)]
        str     x10, [x2, #424]
        mov     w11, #7
        cmp     w0, #10                 // SIGBUS
        csel    w0, w11, w0, eq
        get_table x9, x10
        ldr     x16, [x9, #HANDLER]
        br      x16
