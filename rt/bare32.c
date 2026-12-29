/* bare32.c - a RISC-V processor with 32 bits without an operating system: the start, the services of the system that the
   runtime library asks for (calls with the numbers of Linux for x86-64, see rt/linux.asm), errors. For the computer `virt` of
   QEMU: qemu-system-riscv32 -M virt -bios none -nographic -kernel program

   Memory: address v of the program is at RAM + v. The first 4 MB are missing for the program, so that wrong addresses are
   found; in RAM the page table and the stack of the error handler are there. Below the stack of the program 4 MB are
   missing, too. The processor starts in machine mode, the program runs in supervisor mode, all traps lead back here.
   Everything is in one piece without data of its own; it can run at both addresses.

   With -DP4 for the ESP32-P4 of Espressif: the program is in the internal memory (from 4FF40000h, 384 KB that neither the
   program in ROM nor the second cache needs, in all revisions of the chip), in machine mode without address translation;
   input and output through the USB Serial/JTAG controller. tools/p4run.py loads and starts a program. The wrong addresses
   below 20000000h and the 256 KB below the stack are forbidden by the memory protection. */
#include "soft64.c"

#ifdef P4
#define USB 0x500D2000u
#define SYSTIMER 0x500E2000u
#define LP_WDT 0x50116000u
#define TIMG0 0x500C2000u
#define TIMG1 0x500C3000u
#define MEMORY_END 0x4FFA0000u
#define PSRAM_START 0x48000000u
#define DWDT_KEY 0x50D83AA1u
#endif

#define RAM 0x80000000u
#define DEVICES 0xF0000000u                     /* addresses of the devices for the program: 4 MB at 10000000h, 4 MB at 0 */
#define UART 0x10000000u
#define TEST 0x100000u
#define RTC 0x101000u
#ifdef P4
#define TICKS 16000000u                         /* per second */
#else
#define TICKS 10000000u
#endif

enum { ENOENT = -2, EBADF = -9, ENOTTY = -25, EMFILE = -24, ESPIPE = -29, ENOSPC = -28, ENOSYS = -38 };

struct info {                                   /* written by the compiler */
    u32 first, finish;                          /* start of the program; end after an error */
    u32 stack_low, stack_size;                  /* for QEMU multiples of 4 MB; 4 MB below are not there. Option -app: 0, end of the memory */
    u32 heap;                                   /* first free address */
    u32 gp;                                     /* upper halves of the registers and struct state */
    u32 clear[4];                               /* two areas (start, end) that are 0 at the start */
    u32 far;                                    /* P4: start of the free external memory; 0: it is not necessary */
    u32 busy;                                   /* 0 there: no statement for input or output is being executed */
    u32 program, program_end;                   /* the procedures of the program, without the library */
    u32 late_bytes, late_sum;                   /* P4: they are outside and come when the memory there works */
};
extern const volatile struct info info;
#ifdef P4
extern const volatile u32 flash_at;             /* written by tools/p4flash.py: where the second part is; 0: it comes by USB */
#endif

#define NFREE 128
#define NFILES 32
struct file { u32 name, data, size, room; };    /* name: address of the text, 0: free */
struct handle { u32 file, at; };                /* number of the file + 1 */
struct state {                                  /* at gp */
    u32 upper[64];
    u32 device;                                 /* address of the serial port */
    u32 other;                                  /* of the device area at 0 */
    u32 free, end;                              /* memory never used */
    u32 files, handles, holes;                  /* tables */
    u32 nholes;
    u32 crashed, message;
    u32 starting, late, clock;                         /* P4: the external memory is being started; something was not ready */
    u32 line, line_at, line_end;                /* input: the text that was typed */
    u32 began_low, began_high;
    u32 quiet;                                  /* what is typed is not shown, the other side does it */
    u32 deaf;                                   /* P4: nobody reads the output */
    u32 far, far_end;                           /* P4: external memory never used */
#ifdef P4
    u32 room[224 - 86];
    /* gp + 380h: tasks, see samples/tasks.f90. next: context to go on with after the interrupt, 0: the same one, 1: error;
     * now: where the present one belongs; ready: this is a place where the program can be interrupted for longer;
     * at: its stack pointer */
    u32 next, now, ready, at;
    /* gp + 390h: programs with the option -app, see samples/apps.f90. call: the words for requests of the present task;
     * apps_from, apps_to: the memory of these programs, each has APP_ROOM bytes */
    u32 call, apps_from, apps_to;
    u32 locked;                                 /* the memory: only one thread may change the tables */
    /* gp + 3A0h: the second core, see second_core in samples/tasks.f90. one_start: 1 wakes it up; one_page: 4096 bytes for it;
     * one_next: the context that it shall go on with after an interrupt; one_now: the one that is there now, 0: it sleeps */
    u32 one_start, one_page, one_next, one_now;
    u32 mhz, from_flash;                        /* gp + 3B0h: of the processor; started from the flash memory */
    u32 room2[18];
    u32 on_interrupt[64];                       /* gp + 400h: procedures of the program, see samples/interrupts.f90 */
#endif
};
#ifdef P4
_Static_assert(__builtin_offsetof(struct state, on_interrupt) == 1024, "samples/interrupts.f90 knows this place");
#endif
#ifdef P4
/* the program of the shell has a second thread for do concurrent, see lib/f_par.f90. It has its own upper halves, so gp is another
 * address there; everything else belongs to both. mine: the words for requests of the second thread, 0 in the first one */
struct own { u32 upper[64]; u32 mine; };
register struct own *own asm("gp");
#define g ((struct state *)info.gp)
#else
register struct state *g asm("gp");
#endif

#define W8(a) (*(volatile unsigned char *)(a))
#define W32(a) (*(volatile u32 *)(a))
#define CSRR(name) ({ u32 v_; asm volatile("csrr %0, " #name : "=r"(v_)); v_; })
#define CSRW(name, v) asm volatile("csrw " #name ", %0" :: "r"(v))

#ifdef P4
/* ---- a program with the option -app asks the system for everything: it writes a number and up to 6 words to the place that
 * belongs to its task and causes an interrupt; the number becomes 0 when it is done */
enum { APP_SLEEP = 1, APP_WRITE, APP_EXIT, APP_SIZE, APP_LOAD, APP_SAVE = 9, APP_READ, APP_DELETE };
#define APP (info.stack_low == 0)
#define APP_ROOM 0x200000u
static s32 request(u32 number, u32 a, u32 b, u32 c, u32 d) {
    volatile u32 *w = (volatile u32 *)(own->mine && (u32)own != info.gp ? own->mine : W32(info.gp - 2048 + 8));  /* written by samples/apps.f90 */
    w[1] = a;
    w[2] = b;
    w[3] = c;
    w[4] = d;
    w[0] = number;
    W32(0x500E5010) = 1;
    while (w[0]) ;
    return w[1];
}

static u64 ticks(void);
#ifdef KEEP                                     /* sh bare32.sh with T=-DKEEP: all output and the steps of the start stay in the */
#define KEPT 0x50108000u                        /* memory of the small processor, which a reset does not clear; the next start */
#define KEPT_SIZE 16000u                        /* shows them, see tools/p4log.py */
static void keep(int c) {
    u32 n = W32(KEPT + 4), at = KEPT + 16 + (n & ~3u), s = 8 * (n & 3);
    if (n >= KEPT_SIZE || W32(KEPT) != 0xDF90CAFE) return;
    W32(at) = (s ? W32(at) & ~(0xFFFFFFFFu << s) : 0) | (u32)(c & 255) << s;
    W32(KEPT + 4) = n + 1;
}
static void step_kept(const char *t, u32 v) {
    for (; *t; t++) keep(*t);
    for (int k = 28; k >= 0; k -= 4) keep("0123456789ABCDEF"[v >> k & 15]);
    keep(10);
}
#endif
static void put_char(u32 uart, int c) {         /* up to 64 bytes are collected, see put_end */
#ifdef KEEP
    if (!APP) keep(c == 4 ? '#' : c);
#endif
    if (!(W32(USB + 4) & 2)) {                  /* full: wait, but not forever if there is no program that reads */
        u64 t = ticks();
        W32(USB + 4) = 1;
        while (!(W32(USB + 4) & 2)) if (g->deaf || ticks() - t > TICKS / 2) { g->deaf = 1; return; }
    }
    g->deaf = 0;
    W32(USB) = c;
}
static void put_end(void) { W32(USB + 4) = 1; }
static int get_char(u32 uart) {
    while (!(W32(USB + 4) & 4)) ;
    return W32(USB) & 255;
}
#else
static void put_char(u32 uart, int c) {
    while (!(W8(uart + 5) & 0x20)) ;
    W8(uart) = c;
}
static void put_end(void) { }
static int get_char(u32 uart) {
    while (!(W8(uart + 5) & 1)) ;
    return W8(uart);
}
#endif
static void put_text(u32 uart, const char *s) {
#ifdef P4
    if (APP) {
        u32 n;
        for (n = 0; s[n]; n++) ;
        request(APP_WRITE, (u32)s, n, 0, 0);
        return;
    }
#endif
    for (; *s; s++) {
        if (*s == '\n') put_char(uart, '\r');
        put_char(uart, *s);
    }
    put_end();
}
static void put_hex(u32 uart, u32 v) {
    for (int k = 28; k >= 0; k -= 4) put_char(uart, "0123456789ABCDEF"[v >> k & 15]);
}

#ifdef P4
static void save_all(void);
#endif
static void __attribute__((noreturn)) stop(u32 test, u32 code) {
#ifdef P4
    if (APP) { save_all(); for (;;) request(APP_EXIT, code, 0, 0, 0); }
    put_char(0, 4);                             /* for tools/p4run.py: the end and the code */
    put_char(0, code);
    put_end();
#else
    W32(test) = code ? code << 16 | 0x3333 : 0x5555;
#endif
    for (;;) asm volatile("wfi");
}

/* ---- memory: whole pages */
struct hole { u32 at, size; };
#ifdef P4
static void lock(void) { while (APP && __atomic_exchange_n(&g->locked, 1, __ATOMIC_ACQUIRE)) ; }
static void unlock(void) { __atomic_store_n(&g->locked, 0, __ATOMIC_RELEASE); }
#else
#define lock()
#define unlock()
#endif
static u32 take_memory(u32 n) {
    struct hole *h = (struct hole *)g->holes;
    u32 k, at;
    if (n > 0x7FFFF000) return 0;
    n = (n + 4095) & ~4095u;
    for (k = 0; k < g->nholes; k++) {
        if (h[k].size < n) continue;
        at = h[k].at;
        h[k].at += n;
        h[k].size -= n;
        if (!h[k].size) h[k] = h[--g->nholes];
        for (k = at; k < at + n; k += 4) W32(k) = 0;
        return at;
    }
#ifdef P4
    if (n > g->end - g->free) {                 /* the internal memory is faster, but small */
        if (n > g->far_end - g->far) return 0;
        at = g->far;
        g->far += n;
    } else
#else
    if (n > g->end - g->free) return 0;
#endif
    {
        at = g->free;
        g->free += n;
    }
#ifdef P4
    for (k = at; k < at + n; k += 4) W32(k) = 0;
#endif
    return at;
}
static u32 get_memory(u32 n) {
    lock();
    n = take_memory(n);
    unlock();
    return n;
}
static void give_memory(u32 at, u32 n) {
    struct hole *h = (struct hole *)g->holes;
    u32 k;
    n = (n + 4095) & ~4095u;
again:
    for (k = 0; k < g->nholes; k++) {           /* neighbours belong together */
        if (h[k].at + h[k].size != at && at + n != h[k].at) continue;
        if (h[k].at < at) at = h[k].at;
        n += h[k].size;
        h[k] = h[--g->nholes];
        goto again;
    }
    if (g->nholes == NFREE) return;             /* it is lost */
    h[g->nholes].at = at;
    h[g->nholes++].size = n;
}
static void free_memory(u32 at, u32 n) {
    lock();
    give_memory(at, n);
    unlock();
}

/* ---- files: in memory, they are gone at the end */
static int same(const char *a, const char *b) {
    while (*a && *a == *b) { a++; b++; }
    return *a == *b;
}
static void copy(u32 to, u32 from, u32 n) {
    if (!((to | from) & 3)) for (; n > 3; n -= 4, to += 4, from += 4) *(u32 *)to = *(u32 *)from;
    for (; n; n--) W8(to++) = W8(from++);
}
static struct file *file_named(const char *name) {
    struct file *f = (struct file *)g->files;
    for (int k = 0; k < NFILES; k++) if (f[k].name && same((char *)f[k].name, name)) return f + k;
    return 0;
}
static int grow(struct file *f, u32 room) {
    u32 at;
    if (room <= f->room) return 1;
    if (room < 2 * f->room) room = 2 * f->room;
    room = (room + 4095) & ~4095u;
    at = get_memory(room);
    if (!at) return 0;
    copy(at, f->data, f->size);
    if (f->room) free_memory(f->data, f->room);
    f->data = at;
    f->room = room;
    return 1;
}
#ifdef P4
#define CHANGED(f) W32(g->files + 1536 + 4 * ((f) - (struct file *)g->files))   /* option -app: it must be saved */
static void forget_file(struct file *f) {
    if (f->room) free_memory(f->data, f->room);
    free_memory(f->name, 4096);
    f->name = 0;
    CHANGED(f) = 0;
}
static void save_all(void) {                    /* files that were not closed, at the end of the program */
    struct file *f = (struct file *)g->files;
    u32 k, n;
    for (k = 0; f && k < NFILES; k++, f++) {
        if (!f->name || !CHANGED(f)) continue;
        CHANGED(f) = 0;
        for (n = 0; W8(f->name + n); n++) ;
        request(APP_SAVE, f->name, n, f->data, f->size);
    }
}
#else
#define CHANGED(f) g->late
#endif
static void clear(u32 from, u32 to) { for (; from < to; from++) W8(from) = 0; }

static s32 open_file(const char *name, u32 flags) {
    struct file *f = file_named(name), *t = (struct file *)g->files;
    struct handle *h = (struct handle *)g->handles;
    int k, n;
    s32 outside = -1;                           /* the size of a file of the system */
    if (!f) {
#ifdef P4
        for (n = 0; name[n]; n++) ;
        if (APP && !(flags & 0x200)) outside = request(APP_SIZE, (u32)name, n, 0, 0);
#endif
        if (!(flags & 0x40) && outside < 0) return ENOENT;
        for (k = 0; k < NFILES && t[k].name; k++) ;
        if (k == NFILES) return EMFILE;
        for (n = 0; name[n]; n++) ;
        if (n > 4095) return ENOENT;
        f = t + k;
        f->name = get_memory(4096);
        if (!f->name) return ENOSPC;
        copy(f->name, (u32)name, n + 1);
        f->size = 0;
        f->room = 0;
        CHANGED(f) = outside < 0;
#ifdef P4
        if (outside > 0) {
            if (grow(f, outside + 511) && request(APP_LOAD, (u32)name, n, f->data, outside) == outside) f->size = outside;
            else {
                if (f->room) free_memory(f->data, f->room);
                free_memory(f->name, 4096);
                f->name = 0;
                return ENOSPC;
            }
        }
#endif
    } else if (flags & 0x200) { f->size = 0; CHANGED(f) = 1; }
    for (k = 3; k < NFILES && h[k].file; k++) ;
    if (k == NFILES) return EMFILE;
    h[k].file = f - t + 1;
    h[k].at = 0;
    return k;
}
static s32 write_file(struct file *f, struct handle *h, u32 from, u32 n) {
    u32 end = h->at + n;
    if (!grow(f, end)) return ENOSPC;
    if (h->at > f->size) clear(f->data + f->size, f->data + h->at);
    copy(f->data + h->at, from, n);
    h->at = end;
    if (end > f->size) f->size = end;
    CHANGED(f) = 1;
    return n;
}

/* ---- a line from the keyboard */
static s32 read_line(u32 to, u32 n) {
    u32 uart = g->device, c;
    if (g->line_at == g->line_end) {
        g->line_at = g->line_end = 0;
        for (;;) {
            put_end();
            c = get_char(uart);
            if (c == 5) { g->quiet = 1; continue; }         /* tools/p4run.py */
            if (c == 4) {                       /* ctrl-d: the end */
                if (!g->line_end) return 0;
                break;
            }
            if (c == 8 || c == 127) {
                if (g->line_end) { g->line_end--; if (!g->quiet) put_text(uart, "\b \b"); }
                continue;
            }
            if (c == '\r') c = '\n';
            if (g->line_end == 4095 && c != '\n') continue;
            W8(g->line + g->line_end++) = c;
            if (!g->quiet) {
                if (c == '\n') put_char(uart, '\r');
                put_char(uart, c);
            }
            if (c == '\n') break;
        }
    }
    if (n > g->line_end - g->line_at) n = g->line_end - g->line_at;
    copy(to, g->line + g->line_at, n);
    g->line_at += n;
    return n;
}

#ifdef P4
static u64 ticks(void) {
    u32 k = 0;
    W32(SYSTIMER + 4) = 1u << 30;
    while (!(W32(SYSTIMER + 4) & 1u << 29) && ++k < 1000) ;
    return PAIR(W32(SYSTIMER + 0x40) & 0xFFFFF, W32(SYSTIMER + 0x44));
}
#else
static u64 ticks(void) {
    u32 h, l, h2;
    do {
        h = CSRR(timeh);
        l = CSRR(time);
        h2 = CSRR(timeh);
    } while (h != h2);
    return PAIR(h, l);
}
#endif

s32 system_call(u32 number, u32 a, u32 b, u32 c) {
    struct handle *h = 0;
    struct file *f = 0;
    u32 k;
    u64 t, r;
    if (a > 2 && a < NFILES) {
        h = (struct handle *)g->handles + a;
        if (h->file) f = (struct file *)g->files + (h->file - 1);
    }
    if (number == 1) {                          /* write */
        if (a == 1 || a == 2) {
#ifdef P4
            if (APP) { request(APP_WRITE, b, c, 0, 0); return c; }
#endif
            for (k = 0; k < c; k++) {
                if (W8(b + k) == '\n') put_char(g->device, '\r');
                put_char(g->device, W8(b + k));
            }
            put_end();
            return c;
        }
        return f ? write_file(f, h, b, c) : EBADF;
    }
    if (number == 0) {                          /* read */
#ifdef P4
        if (a == 0 && APP) return request(APP_READ, b, c, 0, 0);
#endif
        if (a == 0) return read_line(b, c);
        if (!f) return EBADF;
        k = h->at < f->size ? f->size - h->at : 0;
        if (c > k) c = k;
        copy(b, f->data + h->at, c);
        h->at += c;
        return c;
    }
    if (number == 9) return get_memory(b);
    if (number == 11) { free_memory(a, b); return 0; }
    if (number == 228) {                        /* clock_gettime: 0 date, 1 any start, 2 time of the program */
#ifndef P4
        u32 rtc = g->other + RTC;
#endif
#ifndef P4                                      /* there is no clock with the date */
        if (a == 0) {
            k = W32(rtc);
            t = PAIR(W32(rtc + 4), k);
            t = l_udiv(t, 1000000000, &r);
            *(u64 *)b = t;
            *(u64 *)(b + 8) = r;
        } else
#endif
        {
            t = ticks();
            if (a == 2) t -= PAIR(g->began_high, g->began_low);
            *(u64 *)b = l_udiv(t, TICKS, &r);
            *(u64 *)(b + 8) = LO(r) * (1000000000 / TICKS);
        }
        return 0;
    }
    if (number == 2) return open_file((const char *)a, b);
    if (number == 3) {
        if (!f) return EBADF;
        h->file = 0;
#ifdef P4
        if (APP) {                              /* the last one who uses it: back to the card */
            h = (struct handle *)g->handles;
            for (k = 0; k < NFILES; k++) if (h[k].file == f - (struct file *)g->files + 1) return 0;
            for (k = 0; W8(f->name + k); k++) ;
            if (CHANGED(f) && (s32)request(APP_SAVE, f->name, k, f->data, f->size) < 0) return -5;
            forget_file(f);
        }
#endif
        return 0;
    }
    if (number == 8) {                          /* lseek */
        if (!f) return a <= 2 ? ESPIPE : EBADF;
        if (c == 1) b += h->at;
        if (c == 2) b += f->size;
        h->at = b;
        return b;
    }
    if (number == 77) {                         /* ftruncate */
        if (!f) return EBADF;
        if (!grow(f, b)) return ENOSPC;
        if (b > f->size) clear(f->data + f->size, f->data + b);
        f->size = b;
        CHANGED(f) = 1;
        return 0;
    }
    if (number == 4 || number == 5) {           /* stat: only the kind of the file is looked at */
        if (number == 4 && !file_named((const char *)a)) {
#ifdef P4
            for (k = 0; W8(a + k); k++) ;
            if (!APP || (s32)request(APP_SIZE, a, k, 0, 0) < 0)
#endif
            return ENOENT;
        }
        W32(b + 24) = 0x81A4;
        return 0;
    }
    if (number == 87) {                         /* unlink */
        f = file_named((const char *)a);
#ifdef P4
        if (APP) {
            for (k = 0; W8(a + k); k++) ;
            if ((s32)request(APP_DELETE, a, k, 0, 0) < 0 && !f) return ENOENT;
            if (f) forget_file(f);
            return 0;
        }
#endif
        if (!f) return ENOENT;
        if (f->room) free_memory(f->data, f->room);
        free_memory(f->name, 4096);
        f->name = 0;
        return 0;
    }
    if (number == 16) return a <= 2 ? 0 : ENOTTY;
    if (number == 24 || number == 91 || number == 95) return 0;
    if (number == 60 || number == 231) stop(g->other + TEST, a & 255);
    return ENOSYS;
}

/* ---- in supervisor mode, at the end of the stack of the program */
static void __attribute__((noreturn, noinline)) run(u32 sp, u32 at, u32 back) {
    asm volatile("mv sp, %0\n mv ra, %2\n jr %1" :: "r"(sp), "r"(at), "r"(back));
    __builtin_unreachable();
}

/* the text of -append: the arguments, divided by blanks; as at the start of a Linux program */
static u32 arguments(u32 from, u32 top) {
    u32 text = top + 2048, to = text, n = 0;
    u64 *list = (u64 *)top;
    const char *p = (const char *)from, *q = "program";
    list[++n] = to;
    while ((W8(to++) = *q++)) ;
    while (n < 200) {
        while (*p == ' ') p++;
        if (!*p) break;
        list[++n] = to;
        for (int quoted = 0; *p && (quoted || *p != ' ') && to < text + 1900; p++) {
            if (*p == '"') quoted = !quoted;
            else W8(to++) = *p;
        }
        W8(to++) = 0;
    }
    list[0] = n;
    list[n+1] = 0;                              /* no environment either */
    list[n+2] = 0;
    list[n+3] = 0;
    return top;
}

static void __attribute__((noreturn, used)) begin(void) {
    u32 top = info.stack_low + info.stack_size - 4096;
    u32 append;
    u64 t = ticks();
    g->began_low = LO(t);
    g->began_high = HI(t);
    append = g->files;                          /* see boot_c */
    g->files = get_memory(4096);
    g->handles = g->files + 1024;
    g->holes = g->files + 2048;
    g->line = get_memory(4096);
    if (append) copy(g->line, append, 4000);
#ifdef P4
    if (info.stack_low < PSRAM_START + 0x4000000) free_memory(0x4FF40000, 0x10000);        /* the usual place of the stack */
#endif
    run(arguments(g->line, top), info.first, 0);
}

static void __attribute__((noreturn, used)) ended(void) {  /* after an error, when all files are closed */
    put_text(g->device, (const char *)g->message);
    stop(g->other + TEST, 3);
}

#ifndef P4
asm(".text\n .globl app_entry\n .globl app_abort\napp_entry: app_abort: j boot\n");    /* only for the ESP32-P4 */
/* ---- machine mode, without address translation */
static void enter(u32 at, u32 sp, u32 back) {   /* supervisor mode */
    CSRW(mepc, at);
    CSRW(mstatus, 0x2800);                      /* FS, MPP */
    asm volatile("mv sp, %0\n mv ra, %1\n mret" :: "r"(sp), "r"(back));
    __builtin_unreachable();
}

void __attribute__((used)) trap_c(void) {
    u32 cause = CSRR(mcause), at = CSRR(mepc), value = CSRR(mtval);
    const char *text = 0;
    struct state *s = (struct state *)(info.gp + RAM);
    asm volatile("mv gp, %0" :: "r"(info.gp));
    if (cause == 3 && at < 0x70000000 && W32(at + RAM + 4) == 0xDF90)
        text = "Runtime error: integer division by zero or overflow\n";
    else if (cause == 12 || cause == 13 || cause == 15 || (cause >= 4 && cause <= 7) || cause == 1)
        text = value < info.stack_low && value >= info.stack_low - 0x400000 ?
               "Runtime error: stack overflow (see option -stack)\n" : "Runtime error: invalid memory access\n";
    if (!text || s->crashed) {
        if (!text) text = "Runtime error: unexpected trap\n";
        put_text(UART, text);
        put_text(UART, "cause ");
        put_hex(UART, cause);
        put_text(UART, " at ");
        put_hex(UART, at);
        put_text(UART, " value ");
        put_hex(UART, value);
        put_text(UART, "\n");
        stop(TEST, 3);
    }
    s->crashed = 1;
    s->message = (u32)text - RAM;               /* what could be written is written, then the message comes */
    enter(info.finish, info.stack_low + info.stack_size - 4096, (u32)ended - RAM);
}

static u32 big(u32 a) { return W8(a) << 24 | W8(a + 1) << 16 | W8(a + 2) << 8 | W8(a + 3); }

void __attribute__((used)) boot_c(u32 tree) {   /* the description of the computer */
    struct state *s = (struct state *)(info.gp + RAM);
    u32 size = 128u << 20, append = 0, k;
    u32 *table = (u32 *)(RAM + 4096);
    if (tree && big(tree) == 0xD00DFEED) {
        u32 p = tree + big(tree + 8), names = tree + big(tree + 12), memory = 0;
        for (;;) {
            u32 token = big(p);
            p += 4;
            if (token == 1) {                   /* a node */
                const char *a = (const char *)p, *b = "memory@";
                while (*b && *a == *b) { a++; b++; }
                memory = !*b;
                while (W8(p)) p++;
                p = (p + 4) & ~3u;
            } else if (token == 3) {
                u32 n = big(p);
                const char *name = (const char *)(names + big(p + 4));
                p += 8;
                if (memory && same(name, "reg") && n >= 16) size = big(p + 12);
                if (same(name, "bootargs") && n > 1) append = p;
                p = (p + n + 3) & ~3u;
            } else if (token != 2 && token != 4) break;
        }
    }
    if (size > 0x70000000) size = 0x70000000;
    if (info.heap + 65536 > size) {
        put_text(UART, "the program needs more memory (option -m of qemu)\n");
        stop(TEST, 3);
    }
    for (k = 0; k < 1024; k++) table[k] = 0;
    for (k = 1; k < size >> 22; k++) table[k] = (RAM >> 12 | k << 10) << 10 | 0xCF;        /* 4 MB, everything allowed */
    table[(info.stack_low >> 22) - 1] = 0;
    table[DEVICES >> 22] = (UART >> 12) << 10 | 0xC7;
    table[(DEVICES >> 22) + 1] = 0xC7;
    for (k = 0; k < sizeof(struct state); k += 4) W32((u32)s + k) = 0;
    s->device = DEVICES;
    s->other = DEVICES + 0x400000;
    s->free = info.heap;
    s->end = size & ~0x3FFFFFu;
    if (append) {
        for (k = 0; k < 4000 && W8(append + k); k++) W8(RAM + 8192 + k) = W8(append + k);
        W8(RAM + 8192 + k) = 0;
        copy(info.stack_low + RAM, RAM + 8192, 4096);
        s->files = info.stack_low;
    }
    asm volatile("mv gp, %0" :: "r"(info.gp));
    enter((u32)begin - RAM, info.stack_low + info.stack_size - 4096, 0);
}

asm(".text\n .option arch, +f\n .globl boot\n"
    "boot:   lla t0, trap\n csrw mtvec, t0\n li sp, 0x80010000\n csrw mscratch, sp\n"
    " li t0, -1\n csrw pmpaddr0, t0\n li t0, 31\n csrw pmpcfg0, t0\n"
    " csrw medeleg, zero\n csrw mideleg, zero\n csrw mie, zero\n li t0, 7\n csrw mcounteren, t0\n csrw scounteren, t0\n"
    " li t0, 0x2000\n csrs mstatus, t0\n csrw fcsr, zero\n"
    " li t0, 0x80080001\n csrw satp, t0\n sfence.vma\n"
    " mv a0, a1\n j boot_c\n"
    " .balign 4\n"
    "trap:   csrrw sp, mscratch, sp\n li sp, 0x80010000\n j trap_c\n .option arch, -f\n");

#else
/* ---- ESP32-P4: everything in machine mode */
#include "psram.c"

struct frame { u32 x[32], f[32]; };

/* loads and stores whose address is not a multiple of 4: byte by byte */
static int misaligned(struct frame *r, u32 word, u32 at) {
    u32 op = word & 127, kind = word >> 12 & 7, d = word >> 7 & 31, s = word >> 20 & 31, v = 0;
    u32 n = kind == 2 ? 4 : 2, k;
    if (kind != 2 && kind != 1 && kind != 5) return 0;
    if (op == 3 || op == 7) {
        for (k = 0; k < n; k++) v |= W8(at + k) << 8 * k;
        if (kind == 1) v = (s32)(v << 16) >> 16;
        if (op == 7) r->f[d] = v; else if (d) r->x[d] = v;
        return 1;
    }
    if (op == 35 || op == 39) {
        v = op == 39 ? r->f[s] : r->x[s];
        for (k = 0; k < n; k++) W8(at + k) = v >> 8 * k;
        return 1;
    }
    return 0;
}

/* a procedure in Fortran without arguments, with another stack; it may change all registers that the program uses. Its own
   traps (addresses that are not a multiple of 4) must not touch what is on the stack here */
void call_there(u32 address, u32 stack);
asm(".text\n .globl call_there\n"
    "call_there: addi sp, sp, -96\n"
    " .irp n, 1, 3, 4, 8, 9, 15, 16, 17, 18, 19, 20, 21, 22, 23\n sw x\\n, 4*\\n(sp)\n .endr\n"
    " sw s8, 0(sp)\n sw s9, 8(sp)\n sw s10, 20(sp)\n sw s11, 24(sp)\n sw t3, 28(sp)\n sw t4, 40(sp)\n sw t5, 44(sp)\n sw t6, 48(sp)\n"
    " csrr t0, mscratch\n sw t0, 52(sp)\n csrw mscratch, sp\n"
    " mv t0, sp\n mv sp, a1\n sw t0, 0(sp)\n jalr a0\n lw sp, 0(sp)\n"
    " lw t0, 52(sp)\n csrw mscratch, t0\n"
    " lw s8, 0(sp)\n lw s9, 8(sp)\n lw s10, 20(sp)\n lw s11, 24(sp)\n lw t3, 28(sp)\n lw t4, 40(sp)\n lw t5, 44(sp)\n lw t6, 48(sp)\n"
    " .irp n, 1, 3, 4, 8, 9, 15, 16, 17, 18, 19, 20, 21, 22, 23\n lw x\\n, 4*\\n(sp)\n .endr\n"
    " addi sp, sp, 96\n ret\n");

struct context { struct frame r; u32 upper[64], mepc, fcsr, strings[3]; };      /* 133 words, samples/tasks.f90 makes the first ones */
#define STRINGS(k) W32(info.clear[0] + ((k) ? 40 + 8 * (k) : 16 - 0xC00))       /* ar_p, ar_b, ar_e in rt/rtx64.asm */

static void switch_to(struct frame *r, struct context *to, struct context *from) {
    u32 k;
    from->r = *r;
    from->mepc = CSRR(mepc);
    from->fcsr = CSRR(fcsr);
    for (k = 0; k < 64; k++) { from->upper[k] = g->upper[k]; g->upper[k] = to->upper[k]; }
    for (k = 0; k < 3; k++) { from->strings[k] = STRINGS(k); STRINGS(k) = to->strings[k]; }
    *r = to->r;
    CSRW(mepc, to->mepc);
    CSRW(fcsr, to->fcsr);
}

/* ---- the second core. It only runs programs with the option -app; the first one decides which. There the caches for code are
 * separate, that for data is the same one, so both see the same memory */
#define FROM_CPU_1 0x500E5014u
void one_entry(void);
static void start_one(void) {
    change(0x50115200, 0xFFu << 16, 0xFFu << 16);       /* PMU: not stalled */
    change(0x500E6014, 0, 1u << 4 | 1u << 1);           /* clocks */
    change(0x500E60C0, 1u << 8, 0);                     /* no reset */
    asm volatile("fence");
    W32(0x50110164) = (u32)one_entry;                   /* its program in the ROM waits for this address */
}

void __attribute__((noreturn, used)) one_c(void) {
    u32 k;
    W32(0x50110164) = 0;                                /* for the next start: it must wait again */
    for (k = 0; k < 48; k++) W32(0x20801000 + 4 * k) = 0x1FC00000;
    W32(0x500D6800 + 0x140) = 19;
    W32(0x20801000 + 4 * 19) = 0x3FC00100;
    CSRW(0x347, 0);
    g->one_next = 0;
    asm volatile("fence");
    g->one_now = g->one_page + 2048;                    /* the context of this loop */
    asm volatile("csrsi mstatus, 8");
    for (;;) asm volatile("nop\n nop\n nop\n nop");
}

void __attribute__((used)) one_trap_c(struct frame *r) {
    u32 cause = CSRR(mcause) & 0xFFF, at = CSRR(mepc), value = CSRR(mtval), place = r->x[3] & -APP_ROOM;
    volatile u32 *w;
    if (CSRR(mcause) >> 31) {
        struct context *to, *from;
        asm volatile("mv gp, %0" :: "r"(info.gp));
        W32(FROM_CPU_1) = 0;
        (void)W32(FROM_CPU_1);
        asm volatile("fence");
        to = (struct context *)g->one_next;
        from = (struct context *)g->one_now;
        if (!to || to == from) return;
        from->r = *r;
        from->mepc = at;
        from->fcsr = CSRR(fcsr);
        *r = to->r;
        CSRW(mepc, to->mepc);
        CSRW(fcsr, to->fcsr);
        asm volatile("fence");
        g->one_now = (u32)to;
        return;
    }
    if ((cause == 4 || cause == 6) && misaligned(r, W32(at), value)) {
        CSRW(mepc, at + 4);
        return;
    }
    w = (volatile u32 *)W32(place + 8);
    if (r->x[3] != place + 2048) w = (volatile u32 *)((struct own *)r->x[3])->mine;      /* the second thread */
    w[9] = cause == 3 && W32(at + 4) == 0xDF90 ? 100 : cause;
    w[10] = at - place;
    w[11] = value;
    r->x[2] = place + APP_ROOM - 64;
    CSRW(mepc, W32(place));
}

/* 0: nobody waits for this interrupt. The procedure works on the stack of the program, 512 bytes below what is in use */
static int interrupt(struct frame *r, u32 number) {
    u32 mcause = CSRR(mcause), mepc = CSRR(mepc), mstatus = CSRR(mstatus), fcsr = CSRR(fcsr);
    u32 *kept = (u32 *)((r->x[2] - 512 - 256) & ~15u), k, handler;
    asm volatile("mv gp, %0" :: "r"(info.gp));
    handler = number < 64 ? g->on_interrupt[number] : 0;
    if (!handler) return 0;
    if (g->one_start == 1) {
        g->one_start = 2;
        start_one();
    }
    g->next = 0;
    g->at = r->x[2];
    g->ready = (mepc >= info.program && mepc < info.program_end && !W32(info.busy)) || (mepc >= g->apps_from && mepc < g->apps_to);
    for (k = 0; k < 64; k++) kept[k] = g->upper[k];
    call_there(handler, (u32)kept - 16);
    for (k = 0; k < 64; k++) g->upper[k] = kept[k];
    CSRW(fcsr, fcsr);
    CSRW(mstatus, mstatus);
    CSRW(mepc, mepc);
    CSRW(mcause, mcause);
    if (g->next == 1) return 2;
    if (g->next) switch_to(r, (struct context *)g->next, (struct context *)g->now);
    return 1;
}

void __attribute__((used)) trap_c(struct frame *r) {
    u32 cause = CSRR(mcause) & 0xFFF, at = CSRR(mepc), value = CSRR(mtval);
    const char *text = 0;
    if (CSRR(mcause) >> 31) {
        u32 what = interrupt(r, cause);
        if (what == 1) return;
        if (what == 2) text = "Runtime error: stack overflow in a task\n";
        cause |= 0x80000000u;
    }
    if (!text && (cause == 4 || cause == 6) && misaligned(r, W32(at), value)) {
        CSRW(mepc, at + 4);
        return;
    }
    asm volatile("mv gp, %0" :: "r"(info.gp));
    if (!text && r->x[3] >= g->apps_from && r->x[3] < g->apps_to) {       /* it goes on in app_abort, with a new stack */
        u32 *w = (u32 *)g->call, place = r->x[3] & -APP_ROOM;
        w[9] = cause == 3 && W32(at + 4) == 0xDF90 ? 100 : cause;
        w[10] = at - place;
        w[11] = value;
        r->x[2] = place + APP_ROOM - 64;
        CSRW(mepc, W32(place));
        return;
    }
    if (cause == 3 && W32(at + 4) == 0xDF90) text = "Runtime error: integer division by zero or overflow\n";
    else if (cause == 1 || (cause >= 4 && cause <= 7))
        text = value < info.stack_low && value >= info.stack_low - 0x40000 ?
               "Runtime error: stack overflow (see option -stack)\n" : "Runtime error: invalid memory access\n";
    if (!text || g->crashed || g->starting) {
        if (!text) text = "Runtime error: unexpected trap\n";
        put_text(0, g->starting ? "\nerror at the start of the external memory\n" : text);
        put_text(0, "cause ");
        put_hex(0, cause);
        put_text(0, " at ");
        put_hex(0, at);
        put_text(0, " value ");
        put_hex(0, value);
        put_text(0, "\n");
        stop(0, 3);
    }
    g->crashed = 1;
    g->message = (u32)text;                     /* what could be written is written, then the message comes */
    run(info.stack_low + info.stack_size - 4096, info.finish, (u32)ended);
}

static int second_part(void) {                  /* is it complete? Then the processor shall find it */
    u32 k, sum = 0;
    for (k = 0; k < info.late_bytes; k += 4) sum += W32(info.program + k);
    if (sum != info.late_sum) return 0;
    W32(CACHE + 0xA0) = info.program;           /* from the first cache to the second one, where the processor looks for code */
    W32(CACHE + 0xA4) = (info.late_bytes + 63) & ~63u;
    W32(CACHE + 0x9C) = 0x10;
    change(CACHE + 0x98, 15 << 5, 0);
    change(CACHE + 0x98, 0, 4);
    wait_bits(CACHE + 0x98, 16, 16);
    forget(3, 0, 0);
    asm volatile("fence.i");
    return 1;
}

static int receive(void) {                      /* the part of the program that belongs into the external memory */
    u32 k, asked = 0;
    u64 t = ticks();
    if (flash_at) {
        for (;;) {
            for (k = 0; k < 5; k++) {
                if (read_flash(flash_at, info.program, info.late_bytes) && second_part()) return 1;
                wait_us(20000);
            }
            put_text(0, "\nthe second part in the flash memory is not readable\n");
            wait_us(2000000);
        }
    }
    for (k = 0; k < info.late_bytes; ) {
        if (asked && W32(USB + 4) & 4) {
            W8(info.program + k) = W32(USB);
            k++;
            if (!(k & 1023)) t = ticks();
        } else if (ticks() - t > 5 * TICKS) return 0;
        else if (!k && ticks() - t >= asked * (TICKS / 4)) {      /* please; again if nobody has heard it */
            put_char(0, 2);
            put_end();
            asked++;
        }
    }
    return second_part();
}

void __attribute__((used)) boot_c(void) {
    u32 k, size, why = 0;
    for (k = 0; k < sizeof(struct state); k += 4) W32(info.gp + k) = 0;
    asm volatile("mv gp, %0" :: "r"(info.gp));
#ifdef KEEP
    W32(SYSTIMER) |= 1u << 31 | 1u << 30;
    if (W32(KEPT) == 0xDF90CAFE) {
        u32 n = W32(KEPT + 4);
        W32(KEPT) = 0;
        put_text(0, "\n<<<<<< kept from the starts before\n");
        for (k = 0; k < n; k++) put_char(0, W32(KEPT + 16 + (k & ~3u)) >> 8 * (k & 3) & 255);
        put_text(0, "\n>>>>>> end of what was kept\n");
        W32(KEPT + 8) += 1;
    } else W32(KEPT + 8) = 1;
    if (!g->deaf || W32(KEPT + 4) >= KEPT_SIZE || W32(KEPT + 8) == 1) W32(KEPT + 4) = 0;   /* somebody has read it */
    W32(KEPT) = 0xDF90CAFE;
    STEP("\n=== start number", W32(KEPT + 8));
    STEP("reset cause", W32(LP_CLOCK + 0x10));
    STEP("nobody reads", g->deaf);
    STEP("root clock", W32(LP_CLOCK + 0x40));
#endif
    W32(LP_WDT + 0x18) = DWDT_KEY;              /* no watchdogs */
    W32(LP_WDT) = 0;
    W32(LP_WDT + 0x18) = 0;
    W32(LP_WDT + 0x20) = DWDT_KEY;
    W32(LP_WDT + 0x1C) |= 1u << 18;
    W32(LP_WDT + 0x20) = 0;
    for (k = TIMG0; k <= TIMG1; k += TIMG1 - TIMG0) {
        W32(k + 0x64) = DWDT_KEY;
        W32(k + 0x48) = 1u << 22;               /* taken over, not enabled */
        W32(k + 0x64) = 0;
    }
    W32(SYSTIMER) |= 1u << 31 | 1u << 30;
    g->starting = 1;
    g->mhz = full_speed();
    for (k = 0; k < 5 && !(size = start_psram(&why)); k++) wait_us(20000);
    g->starting = 0;
    STEP("psram size", size);
    STEP("MHz", g->mhz);
    g->from_flash = flash_at;
    if (!size || (info.far & 0x7FFFFFF) > size - 65536) {
again:
        put_text(0, size ? "the external memory is too small for the program\n" : "the external memory does not work, code ");
        if (!size) {
            put_hex(0, why);
            put_text(0, info.far > PSRAM ? "; the program needs it\n" : "; the program goes on without it\n");
        }
        if (flash_at && (size || info.far > PSRAM)) { wait_us(2000000); goto again; }     /* perhaps somebody looks later */
        if (size || info.far > PSRAM) stop(0, 3);
    } else {
        g->far = info.far;
        g->far_end = PSRAM + size;
    }
    for (k = info.clear[0]; k < info.clear[1]; k++) W8(k) = 0;
    for (k = info.clear[2]; k & 3; k++) W8(k) = 0;
    for (; k < info.clear[3]; k += 4) W32(k) = 0;
    if (info.late_bytes && !receive()) {
        put_text(0, "\nthe second part of the program did not arrive: the newest tools/p4run.py is necessary\n");
        stop(0, 3);
    }
    g->free = info.heap;
    g->end = MEMORY_END;
    CSRW(pmpaddr0, ((info.stack_low - 0x40000) >> 2) | 0x7FFF);     /* forbidden: 256 KB below the stack; 0 to 1FFFFFFFh */
    CSRW(pmpaddr1, 0x03FFFFFF);
    asm volatile("csrs pmpcfg0, %0" :: "r"(0x9898));
    for (k = 0; k < 48; k++) W32(0x20801000 + 4 * k) = 0x1FC00000;  /* interrupts: all off; machine mode, lowest level */
    CSRW(0x347, 0);
    asm volatile("csrsi mstatus, 8");
    STEP("begin", 0);
    begin();
}

#define TRAP(LABEL, HANDLER) \
    " .balign 64\n" \
    LABEL ": csrrw sp, mscratch, sp\n addi sp, sp, -256\n" \
    " .irp n, 1, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31\n" \
    " sw x\\n, 4*\\n(sp)\n .endr\n csrr t0, mscratch\n sw t0, 8(sp)\n" \
    " .irp n, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31\n" \
    " fsw f\\n, 128+4*\\n(sp)\n .endr\n" \
    " addi t0, sp, 256\n csrw mscratch, t0\n mv a0, sp\n call " HANDLER "\n" \
    " .irp n, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31\n" \
    " flw f\\n, 128+4*\\n(sp)\n .endr\n" \
    " .irp n, 1, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31\n" \
    " lw x\\n, 4*\\n(sp)\n .endr\n lw sp, 8(sp)\n mret\n"

asm(".text\n .option arch, +f\n .globl boot\n"
    "boot:   csrw mie, zero\n csrci mstatus, 8\n fence.i\n"
    " lla t0, trap\n csrw mtvec, t0\n ori t0, t0, 3\n csrw mtvec, t0\n"            /* 3: the only way of the P4 */
    " lla t0, info\n lw t1, 20(t0)\n csrw mscratch, t1\n"                         /* the stack for traps ends at gp */
    " li sp, 0x4FF4F000\n"                                                       /* until the program starts */
    " li t0, 0x2000\n csrs mstatus, t0\n csrw fcsr, zero\n j boot_c\n"
    TRAP("trap", "trap_c")
    "one_entry: csrw mie, zero\n csrci mstatus, 8\n fence.i\n"
    " lla t0, one_trap\n csrw mtvec, t0\n ori t0, t0, 3\n csrw mtvec, t0\n"
    " lla t0, info\n lw gp, 20(t0)\n lw sp, 0x3A4(gp)\n addi sp, sp, 2047\n addi sp, sp, 1\n csrw mscratch, sp\n"
    " lw sp, 0x3A4(gp)\n lui t0, 1\n add sp, sp, t0\n"
    " li t0, 0x2000\n csrs mstatus, t0\n csrw fcsr, zero\n j one_c\n"
    TRAP("one_trap", "one_trap_c")
    " .option arch, -f\n");

/* ---- option -app: a task of another program starts at app_entry, with its own stack */
void __attribute__((noreturn, used)) app_c(u32 sp) {
    u32 k, top = (sp - 4096) & ~15u;
    u64 t = ticks();
    for (k = 0; k < sizeof(struct state); k += 4) W32(info.gp + k) = 0;
    for (k = info.clear[0]; k < info.clear[1]; k++) W8(k) = 0;
    for (k = info.clear[2]; k < info.clear[3]; k++) W8(k) = 0;
    g->free = info.heap;
    g->end = info.stack_size;
    g->began_low = LO(t);
    g->began_high = HI(t);
    g->files = get_memory(4096);
    g->handles = g->files + 1024;
    g->holes = g->files + 2048;
    g->line = get_memory(4096);
    run(arguments(info.gp - 2048 + 16, top), info.first, 0);     /* the system has written the arguments there */
}
void __attribute__((noreturn, used)) app_stop(void) { g->files = 0; stop(0, 3); }        /* nothing is saved after such an error */

asm(".text\n .globl app_entry\n .globl app_abort\n"
    "app_entry: lla t0, info\n lw gp, 20(t0)\n csrw fcsr, zero\n mv a0, sp\n j app_c\n"
    "app_abort: j app_stop\n");
#endif
