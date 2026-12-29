/* mac64.c - see mac64.s: enfor_mac(table, number, arguments) does what the system call of Linux (AArch64) with this number
   does and returns the same, minus the number of the error if there is one. Without data and without calls of functions that
   the C compiler adds. Functions with a variable number of arguments want those on the stack under macOS, so there are eight
   others in front of them, which are in the registers */
typedef long (*fn)();
enum { MMAP, MUNMAP, MPROTECT, WRITE, READ, OPEN, CLOSE, LSEEK, STAT, FSTAT, FTRUNCATE, UNLINK, CLOCK, ISATTY, EXIT, ERROR,
       FCHMOD, UMASK, YIELD, SIGACTION, CREATE, SYSCONF, WAIT, WAKE_ONE, WAKE_ALL, ENVIRON,      /* as in m_emit, write_mac */
       PLACE = 61, OURS = 62, HANDLER = 63 };
#define ENVIRONMENT 1000000                             /* as the number of a file */
#define MOST 1073741824                                 /* macOS does not take 2 GB at once */

static int same(const char *a, const char *b) {
  while (*a && *a == *b) { a++; b++; }
  return *a == *b;
}

static long environment(fn *f, long *place, char *to, long n) {      /* the file /proc/self/environ */
  char **e = *(char ***)f[ENVIRON]();
  long at = 0, done = 0;
  for (; *e; e++)
    for (const char *s = *e;; s++) {
      if (at++ >= *place) {
        if (done == n) goto end;
        to[done++] = *s;
      }
      if (!*s) break;
    }
end:
  *place += done;
  return done;
}

static void mode_of(const unsigned char *from, unsigned *to) { to[4] = from[4] | from[5] << 8; }

long enfor_mac(fn *f, long number, long a, long b, long c, long d, long e, long g) {
  long r, done, part;
  unsigned char info[256];
  switch (number) {
  case 63:                                              /* read, write */
  case 64:
    if (a == ENVIRONMENT) return environment(f, (long *)f + PLACE, (char *)b, c);
    for (done = 0;;) {
      part = c - done > MOST ? MOST : c - done;
      r = f[number == 63 ? READ : WRITE](a, b + done, part);
      if (r > 0) done += r;
      if (r != part || done == c) break;
    }
    if (done) return done;
    break;
  case 56:                                              /* openat */
    if (same((const char *)b, "/proc/self/environ")) {
      ((long *)f)[PLACE] = 0;
      return ENVIRONMENT;
    }
    r = (c & 3) | (c & 0x40 ? 0x200 : 0) | (c & 0x80 ? 0x800 : 0) | (c & 0x200 ? 0x400 : 0) | (c & 0x400 ? 8 : 0);
    r = (int)f[OPEN](b, r, 0L, 0L, 0L, 0L, 0L, 0L, d);
    break;
  case 57:
    if (a == ENVIRONMENT) return 0;
    r = (int)f[CLOSE](a);
    break;
  case 62: r = f[LSEEK](a, b, c); break;
  case 46: r = (int)f[FTRUNCATE](a, b); break;
  case 35: r = (int)f[UNLINK](b); break;
  case 52: r = (int)f[FCHMOD](a, b); break;
  case 166: return f[UMASK](a) & 0xffff;
  case 79:                                              /* newfstatat, fstat */
    r = (int)f[STAT](b, info);
    if (!r) mode_of(info, (unsigned *)c);
    break;
  case 80:
    r = (int)f[FSTAT](a, info);
    if (!r) mode_of(info, (unsigned *)b);
    break;
  case 29: return (int)f[ISATTY](a) ? 0 : -25;          /* only used for this */
  case 222:                                             /* always private; without a file */
    r = f[MMAP](a, b, c, 0x1002L | (d & 0x10), -1L, 0L);
    break;
  case 226: r = (int)f[MPROTECT](a, b, c); break;
  case 215: r = (int)f[MUNMAP](a, b); break;
  case 233: return 0;                                   /* madvise: only for large pages */
  case 113:                                             /* clocks: 0 the time, 1 since the start, 2 of the process */
    r = (int)f[CLOCK](a == 0 ? 0L : a == 2 ? 12L : 6L, b);
    break;
  case 124: f[YIELD](); return 0;
  case 94: f[EXIT](a); return 0;
  case 134: {                                           /* sigaction */
    struct { fn handler; unsigned mask; int flags; } action;
    f[HANDLER] = *(fn *)b;
    action.handler = f[OURS];
    action.mask = 0;
    action.flags = 0x40;                                /* with information */
    r = (int)f[SIGACTION](a == 7 ? 10L : a, &action, 0L);
    break;
  }
  case 98:                                              /* futex */
    if (b & 1) {
      if (f[WAIT]) f[c == 1 ? WAKE_ONE : WAKE_ALL](a, 4L, 0L);
      return 0;
    }
    if (f[WAIT]) f[WAIT](a, c & 0xffffffff, 4L, 0L);
    else f[YIELD]();                                    /* before macOS 14.4 there are no such functions */
    return 0;
  case 123: {                                           /* sched_getaffinity: a bit for every processor */
    long n = f[SYSCONF](58L);
    if (n < 1) n = 1;
    if (n > 8 * b) n = 8 * b;
    for (r = 0; r < n; r++) {
      if (r % 8 == 0) ((unsigned char *)c)[r / 8] = 0;
      ((unsigned char *)c)[r / 8] |= 1 << r % 8;
    }
    return (n + 7) / 8;
  }
  case 1000: return a + (long)f - 0x400000;             /* see lib/f_par.f90: where is this address of the program now? */
  default: return -38;
  }
  if (r != -1) return r;
  r = *(int *)f[ERROR]();
  return r == 35 ? -11 : -r;
}
