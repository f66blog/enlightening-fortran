/* Runs a program made with enfor -mac under Linux (AArch64, or qemu-aarch64-static), to test the translation without a
   Mac: does what dyld does (maps the segments of the Mach-O file, moved by SLIDE, hexadecimal, a multiple of 4000; corrects
   the addresses; looks for the functions) and has the functions of libSystem that rt/mac64.c uses, with the numbers and
   structures of macOS. Other functions come from the C library of Linux.
   With fake_metal.c it also has Metal and the Objective-C runtime, for programs made with -gpu.
   build: gcc -O1 -o macload macload.c -Wl,--no-as-needed -lm -lpthread -ldl          usage: [SLIDE=1234000] macload program arguments */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <linux/futex.h>
#include <pthread.h>
#include <sched.h>
#include <signal.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <time.h>
#include <ucontext.h>
#include <unistd.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>

#define WORD(p) (*(uint32_t *)(p))
#define LONG(p) (*(uint64_t *)(p))
#define PAGES(n) (((n) + 16383) & ~16383ull)

/* ---- libSystem */
static void *m_mmap(void *a, size_t n, int prot, int flags, int fd, long off) {
  if (flags & ~0x1012) { fprintf(stderr, "macload: flags of mmap\n"); _exit(99); }
  return mmap(a, n, prot, (flags & 0x12) | (flags & 0x1000 ? MAP_ANONYMOUS : 0) | MAP_NORESERVE, fd, off);
}
/* int open(const char *, int, ...): the third one is on the stack */
static int m_open(const char *name, int flags, long c, long d, long e, long f, long g, long h, long mode) {
  int l = (flags & 3) | (flags & 0x200 ? O_CREAT : 0) | (flags & 0x800 ? O_EXCL : 0) | (flags & 0x400 ? O_TRUNC : 0) |
          (flags & 8 ? O_APPEND : 0);
  if (flags & ~0xe0b) { fprintf(stderr, "macload: flags of open\n"); _exit(99); }
  return open(name, l, (int)mode);
}
static int mac_stat(int r, struct stat *s, unsigned char *to) {
  memset(to, 0x55, 144);
  *(uint16_t *)(to + 4) = s->st_mode;
  return r;
}
static int m_stat(const char *name, unsigned char *to) { struct stat s; return mac_stat(stat(name, &s), &s, to); }
static int m_fstat(int fd, unsigned char *to) { struct stat s; return mac_stat(fstat(fd, &s), &s, to); }
static int m_clock(int id, struct timespec *t) { return clock_gettime(id == 0 ? 0 : id == 6 ? 1 : id == 12 ? 2 : 99, t); }
static __thread int number;
static int *m_error(void) { number = errno == EAGAIN ? 35 : errno; return &number; }
static long m_sysconf(int n) { return n == 58 ? sysconf(_SC_NPROCESSORS_ONLN) : -1; }
static char ***m_environ(void) { return &environ; }
static int m_wait(void *a, uint64_t v, size_t n, unsigned f) { return syscall(SYS_futex, a, FUTEX_WAIT_PRIVATE, (int)v, 0, 0, 0); }
static int m_one(void *a, size_t n, unsigned f) { return syscall(SYS_futex, a, FUTEX_WAKE_PRIVATE, 1, 0, 0, 0); }
static int m_all(void *a, size_t n, unsigned f) { return syscall(SYS_futex, a, FUTEX_WAKE_PRIVATE, 1 << 30, 0, 0, 0); }
struct mac_action { void (*handler)(int, void *, void *); uint32_t mask; int flags; };
static struct mac_action actions[64];
static void receive(int sig, siginfo_t *info, void *context) {
  ucontext_t *u = context;
  uint64_t state[40] = {0}, uc[8] = {0}, about[13] = {0};
  about[3] = (uint64_t)info->si_addr;
  for (int i = 0; i < 31; i++) state[2 + i] = u->uc_mcontext.regs[i];
  state[34] = u->uc_mcontext.pc;
  if (sig == SIGTRAP) about[3] = 0;
  uc[6] = (uint64_t)state;
  actions[sig].handler(sig == SIGBUS ? 10 : sig, about, uc);
}
static int m_sigaction(int sig, const struct mac_action *a, void *old) {
  struct sigaction l = {0};
  if (sig == 10) sig = SIGBUS;
  actions[sig] = *a;
  l.sa_sigaction = receive;
  l.sa_flags = SA_SIGINFO;
  if (a->flags != 0x40) { fprintf(stderr, "macload: flags of sigaction\n"); _exit(99); }
  return sigaction(sig, &l, 0);
}
#include "fake_metal.c"
static void m_exit(int code) { f_end(); _exit(code); }
static void m_libc_exit(int code) { f_end(); exit(code); }
static struct { const char *name; void *f; } own[] = {
  {"_dlopen", m_dlopen}, {"_dlsym", m_dlsym}, {"__exit", m_exit}, {"_exit", m_libc_exit},
  {"_mmap", m_mmap}, {"_open", m_open}, {"_stat", m_stat}, {"_fstat", m_fstat}, {"_clock_gettime", m_clock},
  {"___error", m_error}, {"_sysconf", m_sysconf}, {"__NSGetEnviron", m_environ}, {"_os_sync_wait_on_address", m_wait},
  {"_os_sync_wake_by_address_any", m_one}, {"_os_sync_wake_by_address_all", m_all}, {"_sigaction", m_sigaction}, {0, 0}};

static void *find(const char *name, int weak) {
  for (int i = 0; own[i].name; i++)
    if (!strcmp(own[i].name, name)) return getenv("OLD") && weak ? 0 : own[i].f;
  void *f = dlsym(RTLD_DEFAULT, name + 1);
  if (!f && !weak) { fprintf(stderr, "macload: no function %s\n", name); exit(99); }
  return f;
}

int main(int argc, char **argv) {
  uint64_t slide = getenv("SLIDE") ? strtoull(getenv("SLIDE"), 0, 16) : 0x5a4000;
  FILE *f = argc > 1 ? fopen(argv[1], "rb") : 0;
  if (!f) { fprintf(stderr, "usage: macload program arguments\n"); return 99; }
  fseek(f, 0, SEEK_END);
  long n = ftell(f);
  rewind(f);
  char *file = malloc(n);
  if (fread(file, 1, n, f) != (size_t)n || WORD(file) != 0xfeedfacf) { fprintf(stderr, "not a Mach-O file\n"); return 99; }
  char *at[16] = {0}, *text = 0, *p = file + 32;
  uint64_t size[16] = {0}, text_size = 0, entry = 0;
  uint32_t rebase = 0, rebase_size = 0, bind = 0, bind_size = 0;
  int segments = 0, code = -1;
  for (uint32_t i = 0; i < WORD(file + 16); i++, p += WORD(p + 4)) {
    if (WORD(p) == 0x19 && segments < 16) {                                   /* LC_SEGMENT_64 */
      int k = segments++;
      if (!strcmp(p + 8, "__PAGEZERO") || !strcmp(p + 8, "__LINKEDIT")) continue;
      size[k] = PAGES(LONG(p + 32));
      at[k] = mmap((void *)(LONG(p + 24) + slide), size[k], PROT_READ | PROT_WRITE,
                   MAP_FIXED | MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
      if (at[k] == MAP_FAILED) { perror("macload"); return 99; }
      memcpy(at[k], file + LONG(p + 40), LONG(p + 48));
      if (!strcmp(p + 8, "__TEXT")) { code = k; text = at[k]; text_size = LONG(p + 48); }
    }
    if (WORD(p) == 0x80000022) { rebase = WORD(p + 8); rebase_size = WORD(p + 12);          /* LC_DYLD_INFO_ONLY */
                                 bind = WORD(p + 16); bind_size = WORD(p + 20); }
    if (WORD(p) == 0x80000028) entry = LONG(p + 8);                                      /* LC_MAIN */
  }
  unsigned char *r = (unsigned char *)file + rebase, *end = r + rebase_size;
  int k = 0;
  uint64_t off = 0;
  while (r < end && *r) {
    int op = *r & 0xf0, low = *r++ & 15, s = 0;
    if (op == 0x20) {                                                         /* segment and offset */
      k = low;
      off = 0;
      do { off |= (uint64_t)(*r & 127) << s; s += 7; } while (*r++ & 128);
    } else if (op == 0x50) {
      while (low-- > 0) { LONG(at[k] + off) += slide; off += 8; }
    }
  }
  r = (unsigned char *)file + bind;
  end = r + bind_size;
  const char *name = "";
  int weak = 0;
  while (r < end && *r) {
    int op = *r & 0xf0, low = *r++ & 15, s = 0;
    if (op == 0x40) {                                                         /* name */
      weak = low & 1;
      name = (char *)r;
      r += strlen(name) + 1;
    } else if (op == 0x70) {                                                  /* segment and offset */
      k = low;
      off = 0;
      do { off |= (uint64_t)(*r & 127) << s; s += 7; } while (*r++ & 128);
    } else if (op == 0x90) {
      LONG(at[k] + off) = (uint64_t)find(name, weak);
      off += 8;
    }
  }
  mprotect(text, size[code], PROT_READ | PROT_EXEC);
  __builtin___clear_cache(text, text + text_size);
  return ((int (*)(long, char **))(text + entry))(argc - 1, argv + 1);
}
