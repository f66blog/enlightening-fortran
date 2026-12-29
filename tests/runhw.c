/* runhw - runs the 32-bit image of a enfor EXE directly on a Linux x86 CPU.
   Emulates the few DPMI/DOS calls the runtime makes, so that the real x87 is used.
   build: gcc -m32 -O1 runhw.c -o runhw */
#define _GNU_SOURCE
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <signal.h>
#include <unistd.h>
#include <fcntl.h>
#include <sys/stat.h>
#include <time.h>
#include <ucontext.h>
#include <sys/mman.h>
#include <sys/syscall.h>
#include <asm/ldt.h>
static unsigned char *mem, *low;
static unsigned memsize;
static void seg(int n, void *base, unsigned limit, int code) {
  struct user_desc d; memset(&d, 0, sizeof d);
  d.entry_number = n; d.base_addr = (unsigned)base; d.limit = limit >> 12;
  d.seg_32bit = 1; d.limit_in_pages = 1; d.useable = 1; d.contents = code ? 2 : 0;
  if (syscall(SYS_modify_ldt, 1, &d, sizeof d)) { perror("modify_ldt"); exit(99); }
}
static void dos(unsigned *q) {                    /* the DOS file functions, registers as in DPMI 0300h */
  unsigned fn = q[7] >> 8 & 255, al = q[7] & 255, bx = q[4] & 0xFFFF, cx = q[6] & 0xFFFF, dx = q[5] & 0xFFFF;
  int r = 0; char *p = (char *)low + dx; struct stat s;
  if (dx < 256 && (fn == 0x40 || fn == 0x3F) && cx) { fprintf(stderr, "bad buffer\n"); _exit(94); }
  if (cx > 4096 && fn >= 0x3F && fn <= 0x40) { fprintf(stderr, "bad count\n"); _exit(94); }
  switch (fn) {
  case 0x3C: r = open(p, O_RDWR | O_CREAT | O_TRUNC, 0666); break;
  case 0x3D: r = open(p, al == 0 ? O_RDONLY : al == 1 ? O_WRONLY : O_RDWR); break;
  case 0x3E: r = close(bx); break;
  case 0x3F: r = read(bx, p, cx); break;
  case 0x40: r = cx ? write(bx, p, cx) : ftruncate(bx, lseek(bx, 0, 1)); break;
  case 0x41: r = unlink(p); break;
  case 0x42: r = lseek(bx, (int)(cx << 16 | dx), al); q[5] = (unsigned)r >> 16; break;
  case 0x43: r = stat(p, &s); if (!r) q[6] = S_ISDIR(s.st_mode) ? 16 : 32; break;
  default: fprintf(stderr, "unknown DOS function %x\n", fn); _exit(97); }
  *(unsigned short *)(q + 8) = r < 0; q[7] = r < 0 ? 5 : r & 0xFFFF;
}
static void trap(int sig, siginfo_t *si, void *v) {
  greg_t *r = ((ucontext_t *)v)->uc_mcontext.gregs;
  unsigned char *ip = mem + r[REG_EIP];
  unsigned ax = r[REG_EAX];
  if (r[REG_CS] != 7 || ip[0] != 0xCD) {
    fprintf(stderr, "crash: signal %d at %x\n", sig, (unsigned)r[REG_EIP]); _exit(98);
  }
  if (ip[1] == 0x21 && (ax >> 8 & 255) == 0x4C) _exit(ax & 255);
  if (ip[1] == 0x21 && (ax & 0xFFFF) == 0x4400) { r[REG_EDX] = 0; r[REG_EFL] &= ~1; }
  else if (ip[1] == 0x31 && (ax & 0xFFFF) == 0x0300) {
    unsigned *q = (unsigned *)(mem + r[REG_EDI]);
    if ((r[REG_EBX] & 255) == 0x21) dos(q);
    else { unsigned t = clock() / (CLOCKS_PER_SEC / 18.2065); q[6] = t >> 16; q[5] = t & 0xFFFF; }
    r[REG_EFL] &= ~1;
  } else if (ip[1] == 0x31 && (ax & 0xFFFF) == 0x0501) {      /* allocate memory */
    static unsigned char *next; unsigned n = r[REG_EBX] << 16 | (r[REG_ECX] & 0xFFFF);
    if (!next) next = mem + memsize;
    unsigned char *p = n > 0x40000000 ? MAP_FAILED : mmap(next, n, 3, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (p == MAP_FAILED) r[REG_EFL] |= 1;
    else { next = p + n; r[REG_EBX] = (unsigned)p >> 16; r[REG_ECX] = (unsigned)p & 0xFFFF; r[REG_EFL] &= ~1; }
  } else if (ip[1] == 0x31 && (ax & 0xFFFF) == 6) {           /* get segment base */
    r[REG_ECX] = (unsigned)mem >> 16; r[REG_EDX] = (unsigned)mem & 0xFFFF; r[REG_EFL] &= ~1;
  } else if (ip[1] == 0x31 && (ax & 0xFFFF) == 8) {           /* set limit */
    seg(1, mem, r[REG_ECX] << 16 | (r[REG_EDX] & 0xFFFF), 0); r[REG_EFL] &= ~1;
  } else { fprintf(stderr, "unknown int %x ax=%x\n", ip[1], ax); _exit(97); }
  r[REG_EIP] += 2;
}
int main(int argc, char **argv) {
  unsigned h[4]; FILE *f = fopen(argv[1], "rb");
  if (!f) return 96;
  fseek(f, 36, SEEK_SET); if (fread(h, 4, 3, f) != 3) return 96;
  memsize = (h[2] + 4095) & ~4095u;
  mem = mmap((void *)0x20000000, h[2], 7, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  low = calloc(1, 65536);
  fseek(f, h[0], SEEK_SET); if (fread(mem, 1, h[1], f) != h[1]) return 96;
  seg(0, mem, h[2], 1); seg(1, mem, h[2], 0); seg(2, low, 65535, 0);
  *(unsigned short *)(mem + 24) = 2 * 8 + 7; *(unsigned *)(mem + 28) = 256;
  *(unsigned *)(mem + 32) = 8192; *(unsigned *)(mem + 36) = 8448; strcpy((char *)low + 8448, argv[1]);
  for (int i = 2; i < argc; i++) { strcat((char *)low + 8192, " "); strcat((char *)low + 8192, argv[i]); }
  stack_t ss = { .ss_sp = malloc(65536), .ss_size = 65536 }; sigaltstack(&ss, 0);
  struct sigaction sa; memset(&sa, 0, sizeof sa);
  sa.sa_sigaction = trap; sa.sa_flags = SA_SIGINFO | SA_ONSTACK | SA_NODEFER;
  sigaction(SIGSEGV, &sa, 0); sigaction(SIGFPE, &sa, 0); sigaction(SIGILL, &sa, 0); sigaction(SIGBUS, &sa, 0);
  unsigned top = h[2];
  __asm__ volatile("mov %0,%%eax\n mov $0x17,%%edx\n mov %%dx,%%fs\n mov $0xF,%%edx\n"
    "mov %%dx,%%ds\n mov %%dx,%%es\n mov %%dx,%%ss\n mov %%eax,%%esp\n push $7\n push $0\n lret\n"
    :: "r"(top) : "eax", "edx");
  return 0;
}
