/* runpe64 - maps a enfor Windows EXE (PE32+) as its headers say and runs it on Linux/x64,
   supplying the few kernel32 functions it imports. For testing without Windows.
   build: gcc -O1 -pie runpe64.c -o runpe64 */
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
#define API __attribute__((ms_abi))
typedef unsigned u32; typedef unsigned long long u64;
#define ALIGNED if ((u64)__builtin_frame_address(0) % 16) { fprintf(stderr, "stack not aligned\n"); _exit(96); }
static API u64 GetStdHandle(int n) { ALIGNED return n == -10 ? 0 : n == -11 ? 1 : 2; }
static API u32 GetFileType(u64 h) { return 3; }
static API u32 WriteFile(u64 h, void *p, u32 n, u32 *w, void *o) { ALIGNED *w = write(h, p, n); return 1; }
static API u32 ReadFile(u64 h, void *p, u32 n, u32 *r, void *o) { int k = read(h, p, n); *r = k < 0 ? 0 : k; return k >= 0; }
static API u64 CreateFileA(char *nm, u32 acc, u32 sh, void *sec, u32 disp, u32 fl, u64 t) {
  int m = acc == 0x80000000u ? O_RDONLY : acc == 0x40000000u ? O_WRONLY : O_RDWR;
  if (disp != 2 && disp != 3) { fprintf(stderr, "CreateFile: disposition %u\n", disp); exit(93); }
  return open(nm, disp == 2 ? m | O_CREAT | O_TRUNC : m, 0666); }
static API u32 SetFilePointerEx(u64 h, long d, long *p, u32 w) { *p = lseek(h, d, w); return *p >= 0; }
static API u32 SetEndOfFile(u64 h) { return ftruncate(h, lseek(h, 0, 1)) == 0; }
static API u32 CloseHandle(u64 h) { return close(h) == 0; }
static API u32 DeleteFileA(char *nm) { return unlink(nm) == 0; }
static API u32 GetFileAttributesA(char *nm) { struct stat s; if (stat(nm, &s)) return -1; return S_ISDIR(s.st_mode) ? 16 : 128; }
static char cmdline[4096];
static API char *GetCommandLineA(void) { return cmdline; }
static u32 heapnow, heapmax;
static int live;   /* blocks not freed; shown if LEAK is set */
static void forget(void);
static API void ExitProcess(u32 c) { if (getenv("LEAK")) fprintf(stderr, "live blocks: %d, most memory in use: %u\n", live, heapmax); forget(); _exit(c); }
static API u32 GetProcessTimes(long h, void *a, void *b, unsigned long long *k, unsigned long long *u) {
  struct rusage r; getrusage(RUSAGE_SELF, &r);
  *k = r.ru_stime.tv_sec * 10000000ull + r.ru_stime.tv_usec * 10;
  *u = r.ru_utime.tv_sec * 10000000ull + r.ru_utime.tv_usec * 10; return 1; }
static API u32 QueryPerformanceFrequency(long long *f) { *f = 10000000; return 1; }
static API u32 QueryPerformanceCounter(long long *c) {
  struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t); *c = t.tv_sec * 10000000ll + t.tv_nsec / 100; return 1; }
static API u32 (*filter)(void **);
static API void *AddVectoredExceptionHandler(u32 first, void *f) { filter = f; return f; }
static API u64 GetProcessHeap(void) { return 77; }
static API void *HeapAlloc(u64 h, u32 f, u64 n) { ALIGNED if (h != 77) abort(); void *p = malloc(n); if (p) { live++; heapnow += malloc_usable_size(p); if (heapnow > heapmax) heapmax = heapnow; } if (p) memset(p, 0xCC, n); return p; }
static API u32 HeapFree(u64 h, u32 f, void *p) { if (p) { live--; heapnow -= malloc_usable_size(p); } free(p); return 1; }
static u64 guard;
/* what coarrays need: common memory, events and processes */
#include <sys/wait.h>
#include <linux/futex.h>
static int named(char *nm, long size) {
  char s[80]; snprintf(s, sizeof s, "/dev/shm/%s", nm);
  int h = open(s, O_RDWR | O_CREAT, 0600); struct stat t; if (h < 0 || fstat(h, &t)) return -1;
  if (t.st_size < size && ftruncate(h, size)) return -1;
  return h; }
static char gone[80][80]; static int ngone;   /* to be removed by the first process */
static void remember(char *nm) { if (!getenv("ENFOR_IMAGE")) snprintf(gone[ngone++], 80, "/dev/shm/%s", nm); }
static void forget(void) { while (ngone) unlink(gone[--ngone]); }
static int only_reserved;
static API u64 CreateFileMappingA(long f, void *a, u32 protect, u32 high, u32 low, char *nm) { ALIGNED
  if (f != -1 || (protect & ~0x4000000) != 4) return 0;
  only_reserved = protect != 4;                /* see VirtualAlloc */
  int h = named(nm, (long)high << 32 | low); remember(nm); return h < 0 ? 0 : h; }
static API u64 MapViewOfFile(u64 h, u32 access, u32 high, u32 low, u64 n) {
  struct stat t; fstat(h, &t); void *p = mmap(0, t.st_size, only_reserved ? 0 : 3, MAP_SHARED | MAP_NORESERVE, h, 0);
  return p == MAP_FAILED ? 0 : (u64)p; }
/* commits reserved addresses; here every process must do it for itself, which is stricter than Windows */
static API u64 VirtualAlloc(u64 at, u64 n, u32 kind, u32 protect) {
  u64 first = at & ~4095ul, last = (at + n + 4095) & ~4095ul;
  return kind == 4096 && protect == 4 && !mprotect((void *)first, last - first, 3) ? first : 0; }
static API u64 CreateEventA(void *a, u32 manual, u32 first, char *nm) { ALIGNED
  int h = named(nm, 4096); remember(nm); void *p = mmap(0, 4096, 3, MAP_SHARED, h, 0); close(h); return (u64)p; }
static API u32 SetEvent(u64 h) { __atomic_store_n((int *)h, 1, __ATOMIC_SEQ_CST); syscall(SYS_futex, h, FUTEX_WAKE, 1, 0, 0, 0); return 1; }
static API u32 WaitForMultipleObjects(u32 n, u64 *h, u32 all, u32 ms) { ALIGNED
  if (h[0] >> 32) { while (!__atomic_exchange_n((int *)h[0], 0, __ATOMIC_SEQ_CST)) syscall(SYS_futex, h[0], FUTEX_WAIT, 0, 0, 0, 0); return 0; }
  siginfo_t i; if (waitid(P_ALL, 0, &i, WEXITED | WNOWAIT)) return -1;
  for (u32 k = 0; k < n; k++) if (h[k] == (u64)i.si_pid) return k;
  return -1; }
static API u64 OpenProcess(u32 access, u32 inherit, u32 id) { return id; }
static API u32 GetCurrentProcessId(void) { return getpid(); }
static API u32 GetExitCodeProcess(u64 h, u32 *c) { int s; if (waitpid(h, &s, 0) != (int)h) return 0; *c = WIFEXITED(s) ? WEXITSTATUS(s) : 255; return 1; }
static API u32 TerminateProcess(u64 h, u32 c) { return kill(h, SIGKILL) == 0; }
static API u32 GetModuleFileNameA(u64 h, char *s, u32 n) { strcpy(s, "x.exe"); return 5; }
static API u32 CreateProcessA(char *f, char *line, void *a, void *b, u32 inherit, u32 flags, void *env, void *dir, u32 *startup, u64 *info) { ALIGNED
  if (strcmp(f, "x.exe") || line != cmdline || startup[0] != 104) return 0;
  static char s[4096]; char *v[64]; int n = 0, h = open("/proc/self/cmdline", O_RDONLY), k = read(h, s, sizeof s); close(h);
  for (char *p = s; p < s + k; p += strlen(p) + 1) v[n++] = p;
  v[n] = 0; int id = fork(); if (!id) { execv("/proc/self/exe", v); _exit(99); }
  info[0] = id; info[1] = 0; info[2] = id; return id > 0; }
static API u32 GetEnvironmentVariableA(char *nm, char *v, u32 n) {
  char *s = getenv(nm); if (!s) return 0; if (strlen(s) >= n) return strlen(s) + 1; strcpy(v, s); return strlen(s); }
static API u32 SetEnvironmentVariableA(char *nm, char *v) { return setenv(nm, v, 1) == 0; }
static u64 teb[8];   /* gs: the stack of the thread at 8 (StackBase) and 16 (StackLimit), as in Windows */
static void trap(int s, siginfo_t *i, void *v) {
  u64 a = (u64)i->si_addr;
  u32 code = s == SIGFPE ? 0xC0000094u : (a - guard < 4096 ? 0xC00000FDu : 0xC0000005u);
  static unsigned char context[1232] __attribute__((aligned(16)));   /* CONTEXT: Rsp, Rbp, Rip */
  mcontext_t *m = &((ucontext_t *)v)->uc_mcontext;
  *(u64 *)(context + 0x98) = m->gregs[REG_RSP]; *(u64 *)(context + 0xA0) = m->gregs[REG_RBP];
  *(u64 *)(context + 0xF8) = m->gregs[REG_RIP];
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
  CHECK(f[pe + 24] == 0x0B && f[pe + 25] == 2 && *(unsigned short *)(f + pe + 4) == 0x8664);
  CHECK(f[0] == 'M' && f[1] == 'Z' && !memcmp(f + pe, "PE\0\0", 4));
  u32 *o = (u32 *)(f + pe + 24);
  int ns = *(unsigned short *)(f + pe + 6); u32 base = o[6], next = 4096;
  unsigned char *m = mmap((void *)(u64)base, o[14], 3, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED_NOREPLACE, -1, 0);
  CHECK((u64)m == base); CHECK(*(unsigned short *)(f + pe + 20) == 240);
  CHECK(pe + 24 + 240 + 40 * ns <= o[15]);
  unsigned char *s0 = f + pe + 24 + 240;
  for (int i = 0; i < ns; i++) { u32 *s = (u32 *)(s0 + 40 * i);
    CHECK(s[2] > 0); CHECK(s[3] == next); CHECK(s[4] % 512 == 0 && s[5] % 512 == 0); CHECK(s[5] + s[4] <= n);
    memcpy(m + s[3], f + s[5], s[4] < ((s[2] + 4095) & ~4095u) ? s[4] : ((s[2] + 4095) & ~4095u));
    next = s[3] + ((s[2] + 4095) & ~4095u); }
  CHECK(next == o[14]);
  for (u32 *d = (u32 *)(m + o[30]); d[3]; d += 5) { CHECK(!strcasecmp((char *)m + d[3], "KERNEL32.dll"));
    for (u64 *t = (u64 *)(m + d[4]); *t; t++) { char *nm = (char *)m + *t + 2;
#define T(x) if (!strcmp(nm, #x)) { *t = (u64)x; continue; }
      T(GetStdHandle) T(GetFileType) T(WriteFile) T(ExitProcess) T(GetProcessTimes) T(QueryPerformanceCounter) T(QueryPerformanceFrequency) T(AddVectoredExceptionHandler)
      T(GetProcessHeap) T(HeapAlloc) T(HeapFree) T(CreateFileA) T(ReadFile) T(SetFilePointerEx) T(CloseHandle)
      T(DeleteFileA) T(SetEndOfFile) T(GetFileAttributesA) T(GetCommandLineA)
      T(CreateFileMappingA) T(VirtualAlloc) T(MapViewOfFile) T(CreateEventA) T(SetEvent) T(WaitForMultipleObjects) T(OpenProcess)
      T(GetCurrentProcessId) T(GetExitCodeProcess) T(TerminateProcess) T(GetModuleFileNameA) T(CreateProcessA)
      T(GetEnvironmentVariableA) T(SetEnvironmentVariableA)
      fprintf(stderr, "unknown import %s\n", nm); return 94; } }
  for (int i = 0; i < ns; i++) { u32 *s = (u32 *)(s0 + 40 * i);
    mprotect(m + s[3], (s[2] + 4095) & ~4095u, (s[9] >> 30 & 1) | (s[9] >> 31 ? 2 : 0) | (s[9] >> 29 & 1 ? 4 : 0)); }
  u32 rs = o[18]; unsigned char *st = mmap(0, rs + 4096, 3, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  mprotect(st, 4096, 0); guard = (u64)st;
  teb[1] = (u64)st + rs + 4096; teb[2] = (u64)st + 4096;
  syscall(SYS_arch_prctl, 0x1001, teb);   /* ARCH_SET_GS */
  stack_t ss = { .ss_sp = malloc(65536), .ss_size = 65536 }; sigaltstack(&ss, 0);
  struct sigaction sa; memset(&sa, 0, sizeof sa); sa.sa_sigaction = trap; sa.sa_flags = SA_SIGINFO | SA_ONSTACK;
  sigaction(SIGSEGV, &sa, 0); sigaction(SIGFPE, &sa, 0); sigaction(SIGBUS, &sa, 0);
  __asm__ volatile("mov %0,%%rsp\n call *%1\n" :: "r"(st + rs + 4096 - 64), "r"((u64)base + o[4]));
  return 0;
}
