/* lin32.c - in place of bare32.c for Linux on RISC-V with 32 bits: the services for the runtime library, which uses the numbers
   of x86-64, and the start of the program. It works without registers for real numbers: rt/bare32.s has the pieces for
   real(4), see `soft` in src/m_riscv32.f90. No C library. All addresses stay below 80000000h. */
#include "soft64.c"

struct info {                                   /* written by the compiler, as in bare32.c */
    u32 first, finish, stack_low, stack_size, heap, gp, clear[4], far, busy, program, program_end, late_bytes, late_sum;
};
extern const volatile struct info info;

struct state {                                  /* at gp */
    u32 upper[64];                              /* upper halves of the registers */
    u32 single[32];                             /* gp + 100h: the registers for real numbers */
    u32 args[4], saved[12];                     /* gp + 180h, gp + 190h: see bare32.s */
    u32 at, crashed, message;                   /* where the next memory is looked for */
};
register struct state *g asm("gp");

#define W32(a) (*(volatile u32 *)(a))
enum { ENOENT = -2, ENOSYS = -38, HERE = -100 };

static s32 call6(u32 number, u32 a, u32 b, u32 c, u32 d, u32 e, u32 f) {
    register u32 a7 asm("a7") = number;
    register u32 a0 asm("a0") = a;
    register u32 a1 asm("a1") = b;
    register u32 a2 asm("a2") = c;
    register u32 a3 asm("a3") = d;
    register u32 a4 asm("a4") = e;
    register u32 a5 asm("a5") = f;
    asm volatile("ecall" : "+r"(a0) : "r"(a1), "r"(a2), "r"(a3), "r"(a4), "r"(a5), "r"(a7) : "memory");
    return a0;
}
#define call(n, a, b, c) call6(n, (u32)(a), (u32)(b), (u32)(c), 0, 0, 0)

static void __attribute__((noreturn)) stop(u32 code) { for (;;) call(94, code, 0, 0); }
static void put_text(const char *s) {
    u32 n = 0;
    while (s[n]) n++;
    call(64, 2, s, n);
}

static u32 get_memory(u32 n) {
    u32 first = info.heap, at, tries;
    if (!n || n > 0x7FFFF000) return 0;
    n = (n + 4095) & ~4095u;
    if (g->at < first) g->at = first;
    for (tries = 0; tries < 256; tries++) {
        if (g->at >= 0x7F000000 || n > 0x7F000000 - g->at) {         /* from the start again, there may be holes */
            if (tries && g->at == first) return 0;
            g->at = first;
            if (n > 0x7F000000 - first) return 0;
        }
        at = call6(222, g->at, n, 3, 0x22, -1, 0);                   /* the address is a wish */
        if (at > (u32)-4096) return 0;
        if (at < 0x7F000000 && n <= 0x7F000000 - at) { g->at = at + n; return at; }
        call(215, at, n, 0);
        g->at += 0x800000;
    }
    return 0;
}

static s32 kind_of(u32 fd, const char *name, u32 flags, u32 to) {    /* the runtime library only wants the kind of the file */
    u32 b[64];
    s32 r = call6(291, fd, (u32)name, flags, 1, (u32)b, 0);          /* statx */
    if (r < 0) return r;
    W32(to + 24) = b[7] & 0xFFFF;
    return 0;
}

s32 system_call(u32 number, u32 a, u32 b, u32 c) {
    u32 where[2];
    s32 r;
    switch (number) {
    case 0: return call(63, a, b, c);
    case 1: return call(64, a, b, c);
    case 2: return call6(56, HERE, a, b | 0x8000, c, 0, 0);
    case 3: return call(57, a, 0, 0);
    case 4: return kind_of(HERE, (const char *)a, 0, b);
    case 5: return kind_of(a, "", 0x1000, b);
    case 8:                                     /* files up to 2 GB */
        r = call6(62, a, (s32)b >> 31, b, (u32)where, c, 0);
        return r < 0 ? r : where[1] || where[0] >> 31 ? -75 : (s32)where[0];
    case 9: return get_memory(b);              /* 0: no memory, as in bare32.c */
    case 11: return call(215, a, (b + 4095) & ~4095u, 0);
    case 16: return call(29, a, b, c);
    case 24: return call(124, 0, 0, 0);
    case 60: case 231: stop(a & 255);
    case 77: return call(46, a, b, 0);
    case 79: return call(17, a, b, 0);
    case 87: return call(35, HERE, a, 0);
    case 91: return call(52, a, b, 0);
    case 95: return call(166, a, 0, 0);
    case 228: return call(403, a, b, 0);
    }
    return ENOSYS;
}

static void __attribute__((noreturn, noinline)) run(u32 sp, u32 at, u32 back) {
    asm volatile("mv sp, %0\n mv ra, %2\n jr %1" :: "r"(sp), "r"(at), "r"(back));
    __builtin_unreachable();
}

static void __attribute__((noreturn, used)) ended(void) {            /* after an error, when all files are closed */
    put_text((const char *)g->message);
    stop(3);
}

static void on_signal(s32 number, u32 *about, void *context) {
    const char *text = "Runtime error: invalid memory access\n";
    u32 at = about[3];
    asm volatile("mv gp, %0" :: "r"(info.gp));
    if (number == 5) text = "Runtime error: integer division by zero or overflow\n";
    else if (number == 4) text = "Runtime error: unknown instruction\n";
    else if (at < info.stack_low && at >= info.stack_low - 0x400000) text = "Runtime error: stack overflow (see option -stack)\n";
    if (g->crashed) { put_text(text); stop(3); }
    g->crashed = 1;
    g->message = (u32)text;                     /* what could be written is written, then the message comes */
    run(info.stack_low + info.stack_size - 4096, info.finish, (u32)ended);
}

void __attribute__((noreturn, used)) boot_c(u32 *start) {            /* start: number of arguments, arguments, 0, environment, 0 */
    u32 gp = info.gp, k, n, size = 0, block, *words;
    u64 *list;
    u32 act[4], stack[3];
    if (call6(222, gp & ~4095u, 4096, 3, 0x32, -1, 0) != (s32)(gp & ~4095u) ||
        call6(222, info.stack_low, info.stack_size, 3, 0x4032, -1, 0) != (s32)info.stack_low) {
        put_text("Runtime error: no memory for the start of the program\n");
        stop(3);
    }
    asm volatile("mv gp, %0" :: "r"(gp));
    g->at = info.heap;
    words = start + 1;
    for (n = start[0] + 1; words[n]; n++) ;      /* n: all of them with the 0 between, without the last 0 */
    for (k = 0; k < n; k++) if (words[k]) for (const char *p = (const char *)words[k]; size++, *p; p++) ;
    block = get_memory(size + 16384);            /* the texts below 80000000h, too; behind them the stack for signals */
    if (!block || 8 * n + 65536 > info.stack_size) {
        put_text("Runtime error: no memory for the arguments\n");
        stop(3);
    }
    list = (u64 *)((info.stack_low + info.stack_size - 4096 - 8 * (n + 4)) & ~15u);
    list[0] = start[0];
    char *to = (char *)block;
    for (k = 0; k < n; k++) {
        list[k + 1] = words[k] ? (u32)to : 0;
        if (words[k]) for (const char *p = (const char *)words[k]; (*to++ = *p++); ) ;
    }
    list[n + 1] = list[n + 2] = list[n + 3] = 0;
    stack[0] = ((u32)to + 15) & ~15u;
    stack[1] = 0;
    stack[2] = 16384 - 16;
    call(132, stack, 0, 0);
    act[0] = (u32)on_signal;
    act[1] = 0x48000004;                        /* with details, on its own stack, can come again */
    act[2] = act[3] = 0;
    call6(134, 4, (u32)act, 0, 8, 0, 0);
    call6(134, 5, (u32)act, 0, 8, 0, 0);
    call6(134, 7, (u32)act, 0, 8, 0, 0);
    call6(134, 11, (u32)act, 0, 8, 0, 0);
    run((u32)list, info.first, 0);
}

/* ---- real(4): with the 53 bits of a real(8) and rounded again every result is the right one */
#define D(x) d_from_single(x)
u32 s_add(u32 a, u32 b) { return d_to_single(d_add(D(a), D(b))); }
u32 s_sub(u32 a, u32 b) { return d_to_single(d_sub(D(a), D(b))); }
u32 s_mul(u32 a, u32 b) { return d_to_single(d_mul(D(a), D(b))); }
u32 s_div(u32 a, u32 b) { return d_to_single(d_div(D(a), D(b))); }
u32 s_sqrt(u32 a) { return d_to_single(d_sqrt(D(a))); }
static inline s32 order(u32 a) { return (s32)a < 0 ? (s32)(0x80000000u - a) : (s32)a; }          /* -0 is 0 */
static inline int no_number(u32 a, u32 b) { return (a & 0x7FFFFFFF) > 0x7F800000 || (b & 0x7FFFFFFF) > 0x7F800000; }
u32 s_le(u32 a, u32 b) { return !no_number(a, b) && order(a) <= order(b); }
u32 s_lt(u32 a, u32 b) { return !no_number(a, b) && order(a) < order(b); }
u32 s_eq(u32 a, u32 b) { return !no_number(a, b) && order(a) == order(b); }
u32 s_from_int(s32 a) { return d_to_single(d_from_int(a)); }
s32 s_to_int(u32 a) { return d_to_int(D(a)); }

asm(".text\n .globl boot\n"
    "boot:   mv a0, sp\n andi sp, sp, -16\n j boot_c\n");
