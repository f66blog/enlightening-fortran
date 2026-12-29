// macOS entry prologue for -mac (emitted at the LC_MAIN entry before the runtime start). dyld calls the entry as
// main(argc=x0, argv=x1, envp=x2, ...) on a valid, 16-aligned stack. The runtime expects a Linux-style block that
// sp points at: [argc][argv0]..[argv n-1][NULL][envp NULL]. We build that on the current stack (which has room below,
// unlike the kernel arg area just under argc) and leave sp pointing at it. Clobbers x9-x12 (dead at entry); keeps
// x0/x1. No ret: it falls through to the constants helper and rt_start. Assemble with clang; keep all words.
        .text
        .global _f
_f:
        add     x9, x0, #3              // slots: argc + (argc argv ptrs) + NULL + envp-NULL, rounded up
        lsl     x9, x9, #3
        add     x9, x9, #15
        and     x9, x9, #0xfffffffffffffff0
        sub     sp, sp, x9
        str     x0, [sp]                // [sp] = argc
        mov     x10, #0
1:      cmp     x10, x0                 // copy argv[0..argc-1] to [sp+8 ..]
        b.ge    2f
        ldr     x11, [x1, x10, lsl #3]
        add     x12, x10, #1
        str     x11, [sp, x12, lsl #3]
        add     x10, x10, #1
        b       1b
2:      add     x12, x0, #1             // NULL after the last argv
        str     xzr, [sp, x12, lsl #3]
        add     x12, x0, #2             // an empty environment (NULL)
        str     xzr, [sp, x12, lsl #3]
