/* runpe - maps a enfor Windows EXE (PE32) as its headers say and runs it on Linux/x86,
   supplying the few kernel32 functions it imports. For testing without Windows.
   build: gcc -m32 -no-pie -Wl,-Ttext-segment=0x10000000 runpe.c -o runpe */
#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <malloc.h>
#include <signal.h>
#include <unistd.h>
#include <fcntl.h>
#include <sys/stat.h>
#include <ucontext.h>
#include <sys/mman.h>
#include <sys/resource.h>
#include <time.h>
#include <sys/syscall.h>
#include <asm/ldt.h>
#define API __attribute__((stdcall, force_align_arg_pointer))
typedef unsigned u32;
static API u32 GetStdHandle(int n) { return n == -10 ? 0 : n == -11 ? 1 : 2; }
static API u32 GetFileType(u32 h) { return 3; }
static API u32 WriteFile(u32 h, void *p, u32 n, u32 *w, void *o) { *w = write(h, p, n); return 1; }
static API u32 ReadFile(u32 h, void *p, u32 n, u32 *r, void *o) { int k = read(h, p, n); *r = k < 0 ? 0 : k; return k >= 0; }
static API u32 CreateFileA(char *nm, u32 acc, u32 sh, void *sec, u32 disp, u32 fl, u32 t) {
  int m = acc == 0x80000000u ? O_RDONLY : acc == 0x40000000u ? O_WRONLY : O_RDWR;
  if (disp != 2 && disp != 3) { fprintf(stderr, "CreateFile: disposition %u\n", disp); exit(93); }
  return open(nm, disp == 2 ? m | O_CREAT | O_TRUNC : m, 0666); }
static API u32 SetFilePointer(u32 h, int d, int *hi, u32 w) { return lseek(h, d, w); }
static API u32 SetEndOfFile(u32 h) { return ftruncate(h, lseek(h, 0, 1)) == 0; }
static API u32 CloseHandle(u32 h) { return close(h) == 0; }
static API u32 DeleteFileA(char *nm) { return unlink(nm) == 0; }
static API u32 GetFileAttributesA(char *nm) { struct stat s; if (stat(nm, &s)) return -1; return S_ISDIR(s.st_mode) ? 16 : 128; }
static char cmdline[4096];
static API char *GetCommandLineA(void) { return cmdline; }
static u32 heapnow, heapmax;
static int live;   /* blocks not freed; shown if LEAK is set */
static API void ExitProcess(u32 c) { if (getenv("LEAK")) fprintf(stderr, "live blocks: %d, most memory in use: %u\n", live, heapmax); _exit(c); }
static API u32 GetProcessTimes(u32 h, void *a, void *b, unsigned long long *k, unsigned long long *u) {
  struct rusage r; getrusage(RUSAGE_SELF, &r);
  *k = r.ru_stime.tv_sec * 10000000ull + r.ru_stime.tv_usec * 10;
  *u = r.ru_utime.tv_sec * 10000000ull + r.ru_utime.tv_usec * 10; return 1; }
static API u32 QueryPerformanceFrequency(long long *f) { *f = 10000000; return 1; }
static API u32 QueryPerformanceCounter(long long *c) {
  struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t); *c = t.tv_sec * 10000000ll + t.tv_nsec / 100; return 1; }
static API u32 (*filter)(void **);
static API u32 SetUnhandledExceptionFilter(void *f) { filter = f; return 0; }
static API u32 GetProcessHeap(void) { return 77; }
static API void *HeapAlloc(u32 h, u32 f, u32 n) { if (h != 77) abort(); void *p = malloc(n); if (p) { live++; heapnow += malloc_usable_size(p); if (heapnow > heapmax) heapmax = heapnow; } if (p) memset(p, 0xCC, n); return p; }
static API u32 HeapFree(u32 h, u32 f, void *p) { if (p) { live--; heapnow -= malloc_usable_size(p); } free(p); return 1; }
static u32 guard;
static u32 teb[8];   /* fs: the stack of the thread at 4 (StackBase) and 8 (StackLimit), as in Windows */
static void trap(int s, siginfo_t *i, void *v) {
  u32 a = (u32)i->si_addr;
  u32 code = s == SIGFPE ? 0xC0000094u : (a - guard < 4096 ? 0xC00000FDu : 0xC0000005u);
  static unsigned char context[716];               /* CONTEXT: Ebp, Eip, Esp for the traceback */
  greg_t *r = ((ucontext_t *)v)->uc_mcontext.gregs;
  *(u32 *)(context + 0xB4) = r[REG_EBP]; *(u32 *)(context + 0xB8) = r[REG_EIP]; *(u32 *)(context + 0xC4) = r[REG_ESP];
  void *p[2] = { &code, context }; filter(p); }
#define CHECK(c) do { if (!(c)) { fprintf(stderr, "bad PE: %s\n", #c); exit(95); } } while (0)
/* the page of Windows with the time (100 ns units since 1601) and the time zone; it stands still here */
static void shared_page(void) {
  unsigned *m = mmap((void *)0x7FFE0000, 4096, 3, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED_NOREPLACE, -1, 0);
  if (m != (void *)0x7FFE0000) return;
  struct timespec t; clock_gettime(CLOCK_REALTIME, &t);
  unsigned long long w = (t.tv_sec + 11644473600ull) * 10000000 + t.tv_nsec / 100;
  m[5] = w; m[6] = m[7] = w >> 32;
  struct tm l; localtime_r(&t.tv_sec, &l);
  long long b = -l.tm_gmtoff * 10000000ll;
  m[8] = b; m[9] = m[10] = b >> 32;
}
int main(int argc, char **argv) {
  shared_page();
  static unsigned char f[1 << 24];
  for (int i = 1; i < argc; i++) sprintf(cmdline + strlen(cmdline), strchr(argv[i], ' ') || !*argv[i] ? "\"%s\" " : "%s ", argv[i]);
  FILE *h = fopen(argv[1], "rb"); CHECK(h);
  u32 n = fread(f, 1, sizeof f, h), pe = *(u32 *)(f + 60);
  CHECK(f[0] == 'M' && f[1] == 'Z' && !memcmp(f + pe, "PE\0\0", 4));
  u32 *o = (u32 *)(f + pe + 24);
  int ns = *(unsigned short *)(f + pe + 6); u32 base = o[7], next = 4096;
  unsigned char *m = mmap((void *)base, o[14], 3, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED_NOREPLACE, -1, 0);
  CHECK((u32)m == base); CHECK(*(unsigned short *)(f + pe + 20) == 224);
  CHECK(pe + 24 + 224 + 40 * ns <= o[15]);
  unsigned char *s0 = f + pe + 24 + 224;
  for (int i = 0; i < ns; i++) { u32 *s = (u32 *)(s0 + 40 * i);
    CHECK(s[2] > 0); CHECK(s[3] == next); CHECK(s[4] % 512 == 0 && s[5] % 512 == 0); CHECK(s[5] + s[4] <= n);
    memcpy(m + s[3], f + s[5], s[4] < ((s[2] + 4095) & ~4095u) ? s[4] : ((s[2] + 4095) & ~4095u));
    next = s[3] + ((s[2] + 4095) & ~4095u); }
  CHECK(next == o[14]);
  for (u32 *d = (u32 *)(m + o[26]); d[3]; d += 5) { CHECK(!strcmp((char *)m + d[3], "KERNEL32.dll"));
    for (u32 *t = (u32 *)(m + d[4]); *t; t++) { char *nm = (char *)m + *t + 2;
#define T(x) if (!strcmp(nm, #x)) { *t = (u32)x; continue; }
      T(GetStdHandle) T(GetFileType) T(WriteFile) T(ExitProcess) T(GetProcessTimes) T(QueryPerformanceCounter) T(QueryPerformanceFrequency) T(SetUnhandledExceptionFilter)
      T(GetProcessHeap) T(HeapAlloc) T(HeapFree) T(CreateFileA) T(ReadFile) T(SetFilePointer) T(CloseHandle)
      T(DeleteFileA) T(SetEndOfFile) T(GetFileAttributesA) T(GetCommandLineA)
      fprintf(stderr, "unknown import %s\n", nm); return 94; } }
  for (int i = 0; i < ns; i++) { u32 *s = (u32 *)(s0 + 40 * i);
    mprotect(m + s[3], (s[2] + 4095) & ~4095u, (s[9] >> 30 & 1) | (s[9] >> 31 ? 2 : 0) | (s[9] >> 29 & 1 ? 4 : 0)); }
  u32 rs = o[18]; unsigned char *st = mmap(0, rs + 4096, 3, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  mprotect(st, 4096, 0); guard = (u32)st;
  teb[1] = (u32)st + rs + 4096; teb[2] = (u32)st + 4096;
  struct user_desc d; memset(&d, 0, sizeof d);
  d.entry_number = 0; d.base_addr = (u32)teb; d.limit = sizeof teb - 1; d.seg_32bit = 1; d.useable = 1;
  if (syscall(SYS_modify_ldt, 1, &d, sizeof d)) { perror("modify_ldt"); return 93; }
  stack_t ss = { .ss_sp = malloc(65536), .ss_size = 65536 }; sigaltstack(&ss, 0);
  struct sigaction sa; memset(&sa, 0, sizeof sa); sa.sa_sigaction = trap; sa.sa_flags = SA_SIGINFO | SA_ONSTACK;
  sigaction(SIGSEGV, &sa, 0); sigaction(SIGFPE, &sa, 0); sigaction(SIGBUS, &sa, 0);
  __asm__ volatile("mov $7,%%eax\n mov %%ax,%%fs\n mov %0,%%esp\n call *%1\n" :: "r"(st + rs + 4096 - 64), "r"(base + o[4]) : "eax");
  return 0;
}
