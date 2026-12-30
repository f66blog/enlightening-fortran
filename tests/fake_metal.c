/* fake_metal.c - Metal and the Objective-C runtime for tests without a Mac, a part of tests/macload.c. A program made with
   enfor -mac -gpu looks for Metal with dlopen and dlsym; here it finds these functions instead. They know the methods
   that lib/f_metal.f90 uses, and are strict where a Mac would be: an unknown method (or one for another kind of object),
   a message to a released object, a release too many, autorelease without a pool, an MTLSize that is not passed by its
   address, a buffer of the wrong length or index, a dispatch without its buffers, results read before the GPU has
   finished: each stops the program with "fake metal:" and exit code 97. At the end the objects that are left are counted
   (with FAKE_METAL_REPORT=1 always): a leak of an object that should be temporary is an error too.
   The program for the GPU (MSL) is translated with g++ for AArch64 (FAKE_METAL_CXX) and tests/msl_shim.h, and run on
   the CPU by tests/msl_run.cpp. FAKE_METAL_SHIM: the folder tests (with msl_shim.h, msl_run.cpp and msl/metal_stdlib).
   Other variables: FAKE_METAL_NODEVICE=1 (no GPU), FAKE_METAL_FAIL=1 (the GPU fails), FAKE_METAL_OLD=1 (macOS before
   15: no setMathMode:). Written from Apple's descriptions of the methods; nothing of Apple is in it. */
#include <stdarg.h>

#define F_MAX 4096
enum { O_CLASS = 1, O_STRING, O_OPTIONS, O_DEVICE, O_ARRAY, O_QUEUE, O_LIBRARY, O_FUNCTION, O_PIPELINE, O_BUFFER,
       O_COMMANDS, O_ENCODER, O_ERROR, O_KINDS };
static const char *f_kind_name[O_KINDS] = {"?", "class", "NSString", "MTLCompileOptions", "MTLDevice", "NSArray",
  "MTLCommandQueue", "MTLLibrary", "MTLFunction", "MTLComputePipelineState", "MTLBuffer", "MTLCommandBuffer",
  "MTLComputeCommandEncoder", "NSError"};
typedef int (*f_run_t)(void **, const unsigned *, const unsigned long *, const unsigned long *);
struct f_dispatch { uint64_t grid[3], size[3]; void *buffer[31]; unsigned char bytes[16]; };
#define F_MAGIC 0x4d65744dU
struct f_obj {
  unsigned magic;
  int kind, refs, dead, pooled;
  const char *class_name;                    /* of a class */
  char *text; size_t length;                 /* string; buffer: length */
  char *contents, *map; size_t mapped;       /* buffer */
  int math_mode, fast_math, functions;       /* options: -1 not set */
  void *so; f_run_t run; unsigned needs;     /* library, function, pipeline; needs: the numbers of its buffers */
  int borrowed;                              /* buffer: memory of the program (newBufferWithBytesNoCopy) */
  struct f_obj *owner;                       /* function: its library; pipeline: its function; commands: the queue */
  struct f_obj *pipeline;                    /* encoder */
  struct f_obj *buffer[31]; uint64_t offset[31]; unsigned char bytes[31][16]; int bytes_set[31];
  struct f_obj *encoder, *commands, *error;  /* commands: its encoder; encoder: its commands */
  int state;                                 /* encoder 1 ended; commands 1 committed, 2 completed */
  struct f_dispatch *dispatch; int ndispatch;
  struct f_obj *list[4]; int nlist;          /* array */
};
static struct f_obj **f_all;
static int f_count, f_pool_depth, f_graphics, f_dispatches, f_kernels;
static struct f_obj *f_pooled[F_MAX * 4];
static int f_pooled_depth[F_MAX * 4], f_npooled;
static char *f_sel[512];
static int f_nsel;
static char f_dir[256];

static void f_fail(const char *f, ...) {
  va_list a;
  va_start(a, f);
  fprintf(stderr, "fake metal: ");
  vfprintf(stderr, f, a);
  fprintf(stderr, "\n");
  va_end(a);
  _exit(97);
}
static struct f_obj *f_new(int kind) {
  if (f_count % 1024 == 0) f_all = realloc(f_all, (f_count + 1024) * sizeof *f_all);
  struct f_obj *o = calloc(1, sizeof *o);
  o->magic = F_MAGIC;
  o->kind = kind;
  o->refs = 1;
  o->math_mode = o->fast_math = o->functions = -1;
  f_all[f_count++] = o;
  return o;
}
static struct f_obj *f_check(uint64_t p, int kind, const char *what) {
  struct f_obj *o = (struct f_obj *)p;
  if (p < 0x10000 || (p & 7) || o->magic != F_MAGIC) f_fail("%s: 0x%llx is no object", what, (unsigned long long)p);
  if (o->dead) f_fail("%s: the %s has been released", what, f_kind_name[o->kind]);
  if (kind && o->kind != kind) f_fail("%s: a %s instead of a %s", what, f_kind_name[o->kind], f_kind_name[kind]);
  return o;
}
static struct f_obj *f_autorelease(struct f_obj *o) {
  if (f_pool_depth == 0) f_fail("autorelease of a %s without a pool", f_kind_name[o->kind]);
  if (f_npooled == F_MAX * 4) f_fail("too many objects in pools (is there no objc_autoreleasePoolPop?)");
  f_pooled[f_npooled] = o;
  f_pooled_depth[f_npooled++] = f_pool_depth;
  o->pooled++;
  return o;
}
static void f_release(struct f_obj *o, const char *what) {
  if (o->kind == O_CLASS) return;
  if (o->refs <= 0) f_fail("%s: a release too many of a %s", what, f_kind_name[o->kind]);
  if (--o->refs > 0) return;
  o->dead = 1;
  if (o->kind == O_BUFFER && o->map && !o->borrowed) mprotect(o->map, o->mapped, PROT_NONE);   /* the contents are gone */
  if (o->kind == O_FUNCTION || o->kind == O_PIPELINE) f_release(o->owner, "the end of an object");
  if (o->kind == O_COMMANDS && o->error) f_release(o->error, "the end of an object");
}
static struct f_obj *f_string(const char *s, size_t n) {
  struct f_obj *o = f_new(O_STRING);
  o->text = malloc(n + 1);
  memcpy(o->text, s, n);
  o->text[n] = 0;
  o->length = n;
  return o;
}
static struct f_obj *f_error(const char *message) {
  struct f_obj *o = f_new(O_ERROR);
  o->text = strdup(message);
  return o;
}
static int f_is(const char *sel, const char *name) { return strcmp(sel, name) == 0; }
static uint64_t f_bool(int yes) { return yes ? 0x5a5a01 : 0x5a5a00; }          /* only the lowest byte is a BOOL */
static void f_size(uint64_t p, uint64_t to[3], const char *what) {
  if (p < 0x10000 || (p & 7)) f_fail("%s: an MTLSize must be passed by its address, not 0x%llx", what, (unsigned long long)p);
  memcpy(to, (void *)p, 24);
  for (int i = 0; i < 3; i++)
    if (to[i] == 0 || to[i] > 0x7fffffff) f_fail("%s: MTLSize(%llu,%llu,%llu)", what, (unsigned long long)to[0],
                                                 (unsigned long long)to[1], (unsigned long long)to[2]);
}

/* ---- the program for the GPU */
static struct f_obj *f_translate(struct f_obj *text, struct f_obj *options, uint64_t *error) {
  const char *shim = getenv("FAKE_METAL_SHIM"), *cxx = getenv("FAKE_METAL_CXX");
  char name[400], command[2000];
  if (!shim) f_fail("FAKE_METAL_SHIM is not set");
  if (options->math_mode == -1 && options->fast_math != 0) f_fail("newLibraryWithSource: fast math is on");
  if (options->math_mode > 0) f_fail("newLibraryWithSource: the math mode is not safe");
  if (strncmp(text->text, "#define E_CLOSE ", 16) || (text->text[16] != '0' && text->text[16] != '1'))
    f_fail("newLibraryWithSource: the first line is not #define E_CLOSE 0 or 1");
  if (strlen(text->text) != text->length) f_fail("newLibraryWithSource: a 0 inside of the text");
  if (!f_dir[0]) {
    strcpy(f_dir, "/tmp/fakemetalXXXXXX");
    if (!mkdtemp(f_dir)) f_fail("no folder for the programs");
  }
  int k = ++f_kernels;
  snprintf(name, sizeof name, "%s/k%d.metal", f_dir, k);
  FILE *f = fopen(name, "w");
  fputs(text->text, f);
  fclose(f);
  /* without contract(off) (-fast), multiplications and additions may become fma, as on the GPU */
  const char *contract = strstr(text->text, "\n#pragma METAL fp contract(off)\n") ? "off" : "fast";
  snprintf(command, sizeof command, "%s -std=c++20 -O1 -ffp-contract=%s -fno-fast-math -fPIC -shared -w -I%s/msl "
           "-DKERNEL='\"%s\"' %s/msl_run.cpp -o %s/k%d.so > %s/k%d.txt 2>&1", cxx ? cxx : "aarch64-linux-gnu-g++",
           contract, shim, name, shim, f_dir, k, f_dir, k);
  if (system(command) != 0) {
    char message[20000] = "program_source: ";
    snprintf(name, sizeof name, "%s/k%d.txt", f_dir, k);
    f = fopen(name, "r");
    size_t n = f ? fread(message + 16, 1, sizeof message - 17, f) : 0;
    message[16 + n] = 0;
    if (f) fclose(f);
    if (error) *error = (uint64_t)f_autorelease(f_error(message));
    return 0;
  }
  snprintf(name, sizeof name, "%s/k%d.so", f_dir, k);
  struct f_obj *o = f_new(O_LIBRARY);
  o->so = dlopen(name, RTLD_NOW | RTLD_LOCAL);
  if (!o->so) f_fail("dlopen %s: %s", name, dlerror());
  o->run = (f_run_t)dlsym(o->so, "e_run");
  for (const char *t = text->text; (t = strstr(t, "[[buffer(")); t++) {
    int b = atoi(t + 9);
    if (b < 0 || b > 30) f_fail("newLibraryWithSource: buffer(%d)", b);
    o->needs |= 1u << b;
  }
  o->text = strdup(text->text);
  return o;
}

static void f_execute(struct f_obj *c) {
  for (int i = 0; i < c->ndispatch; i++) {
    struct f_dispatch *d = &c->dispatch[i];
    c->pipeline->run(d->buffer, (unsigned *)d->bytes, (unsigned long *)d->grid, (unsigned long *)d->size);
    f_dispatches++;
  }
}

/* ---- objc_msgSend */
static uint64_t f_send(uint64_t self, const char *sel, uint64_t a, uint64_t b, uint64_t c, uint64_t d) {
  int known = 0;
  for (int i = 0; i < f_nsel; i++) known |= f_sel[i] == sel;
  if (!known) f_fail("a selector that sel_registerName has not made");
  if (self == 0) return 0;                   /* like Objective-C */
  struct f_obj *o = f_check(self, 0, sel);
  if (f_is(sel, "retain")) { o->refs++; return self; }
  if (f_is(sel, "release")) { f_release(o, "release"); return 0; }
  if (f_is(sel, "autorelease")) { f_autorelease(o); return self; }
  switch (o->kind) {
  case O_CLASS:
    if (f_is(sel, "alloc")) {
      if (!strcmp(o->class_name, "NSString")) return (uint64_t)f_new(O_STRING);
      if (!strcmp(o->class_name, "MTLCompileOptions")) return (uint64_t)f_new(O_OPTIONS);
    }
    break;
  case O_STRING:
    if (f_is(sel, "initWithBytes:length:encoding:")) {
      if (o->text) f_fail("initWithBytes: twice");
      if (c != 4) f_fail("initWithBytes: the encoding is not UTF-8");
      if (b > 100000000 || (b && a < 0x10000)) f_fail("initWithBytes: 0x%llx, %llu bytes", (unsigned long long)a,
                                                       (unsigned long long)b);
      o->text = malloc(b + 1);
      memcpy(o->text, (void *)a, b);
      o->text[b] = 0;
      o->length = b;
      return self;
    }
    if (f_is(sel, "UTF8String")) return (uint64_t)o->text;
    if (f_is(sel, "length")) return o->length;
    break;
  case O_OPTIONS:
    if (f_is(sel, "init")) return self;
    if (f_is(sel, "respondsToSelector:")) {
      const char *s = (const char *)a;
      return f_bool(!getenv("FAKE_METAL_OLD") && (f_is(s, "setMathMode:") || f_is(s, "setMathFloatingPointFunctions:")));
    }
    if (f_is(sel, "setMathMode:") && !getenv("FAKE_METAL_OLD")) {
      if (a > 2) f_fail("setMathMode: %llu", (unsigned long long)a);
      o->math_mode = a;
      return 0;
    }
    if (f_is(sel, "setMathFloatingPointFunctions:") && !getenv("FAKE_METAL_OLD")) {
      if (a > 1) f_fail("setMathFloatingPointFunctions: %llu", (unsigned long long)a);
      o->functions = a;
      return 0;
    }
    if (f_is(sel, "setFastMathEnabled:")) { o->fast_math = a & 255; return 0; }
    break;
  case O_DEVICE:
    if (f_is(sel, "name")) return (uint64_t)f_autorelease(f_string("enfor fake Metal (the CPU, see tests/fake_metal.c)", 50));
    if (f_is(sel, "newCommandQueue")) { struct f_obj *q = f_new(O_QUEUE); q->owner = o; return (uint64_t)q; }
    if (f_is(sel, "maxBufferLength")) return 1ull << 30;
    if (f_is(sel, "newBufferWithLength:options:")) {
      if (b != 0) f_fail("newBufferWithLength: options 0x%llx instead of shared memory", (unsigned long long)b);
      if (a == 0 || a > (1ull << 30)) f_fail("newBufferWithLength: %llu bytes", (unsigned long long)a);
      struct f_obj *n = f_new(O_BUFFER);
      size_t page = 65536, size = (a + page - 1) / page * page;
      n->mapped = size + page;               /* behind the buffer a page that cannot be used */
      n->map = mmap(0, n->mapped, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
      if (n->map == MAP_FAILED) f_fail("no memory for a buffer");
      mprotect(n->map + size, page, PROT_NONE);
      n->contents = n->map + size - ((a + 15) & ~15ull);
      memset(n->contents, 0x55, a);
      n->length = a;
      return (uint64_t)n;
    }
    if (f_is(sel, "newBufferWithBytesNoCopy:length:options:deallocator:")) {
      if (a == 0 || (a & 16383) || b == 0 || (b & 16383))
        f_fail("newBufferWithBytesNoCopy: 0x%llx, %llu bytes (multiples of 16384)", (unsigned long long)a,
               (unsigned long long)b);
      if (c != 0) f_fail("newBufferWithBytesNoCopy: options 0x%llx instead of shared memory", (unsigned long long)c);
      if (d != 0) f_fail("newBufferWithBytesNoCopy: a deallocator");
      for (int i = 0; i < f_count; i++)      /* the same memory twice at the same time */
        if (!f_all[i]->dead && f_all[i]->kind == O_BUFFER && f_all[i]->borrowed && f_all[i]->contents < (char *)a + b &&
            (char *)a < f_all[i]->contents + f_all[i]->length) f_fail("newBufferWithBytesNoCopy: this memory is lent already");
      struct f_obj *n = f_new(O_BUFFER);
      n->contents = n->map = (char *)a;
      n->length = n->mapped = b;
      n->borrowed = 1;
      volatile char x = n->contents[0] + n->contents[b - 1];    /* the memory must exist */
      (void)x;
      return (uint64_t)n;
    }
    if (f_is(sel, "newLibraryWithSource:options:error:")) {
      struct f_obj *t = f_check(a, O_STRING, sel), *p = f_check(b, O_OPTIONS, sel);
      if (c && (c < 0x10000 || (c & 7))) f_fail("newLibraryWithSource: the address for the error");
      if (c) *(uint64_t *)c = 0;
      return (uint64_t)f_translate(t, p, (uint64_t *)c);
    }
    if (f_is(sel, "newComputePipelineStateWithFunction:error:")) {
      struct f_obj *f = f_check(a, O_FUNCTION, sel), *p = f_new(O_PIPELINE);
      if (b && (b < 0x10000 || (b & 7))) f_fail("newComputePipelineState: the address for the error");
      p->run = f->run;
      p->needs = f->needs;
      p->owner = f;
      f->refs++;
      return (uint64_t)p;
    }
    break;
  case O_ARRAY:
    if (f_is(sel, "count")) return o->nlist;
    if (f_is(sel, "objectAtIndex:")) {
      if (a >= (uint64_t)o->nlist) f_fail("objectAtIndex: %llu of %d", (unsigned long long)a, o->nlist);
      return (uint64_t)o->list[a];
    }
    break;
  case O_LIBRARY:
    if (f_is(sel, "newFunctionWithName:")) {
      struct f_obj *s = f_check(a, O_STRING, sel);
      if (strcmp(s->text, "enfor_main") || !strstr(o->text, "kernel void enfor_main(")) return 0;
      struct f_obj *f = f_new(O_FUNCTION);
      f->run = o->run;
      f->needs = o->needs;
      f->owner = o;
      o->refs++;
      return (uint64_t)f;
    }
    break;
  case O_PIPELINE:
    if (f_is(sel, "maxTotalThreadsPerThreadgroup")) return 1024;
    if (f_is(sel, "threadExecutionWidth")) return 32;
    break;
  case O_BUFFER:
    if (f_is(sel, "contents")) return (uint64_t)o->contents;
    if (f_is(sel, "length")) return o->length;
    break;
  case O_QUEUE:
    if (f_is(sel, "commandBuffer")) {
      struct f_obj *n = f_new(O_COMMANDS);
      n->owner = o;
      return (uint64_t)f_autorelease(n);
    }
    break;
  case O_COMMANDS:
    if (f_is(sel, "computeCommandEncoder")) {
      if (o->state || (o->encoder && o->encoder->state == 0)) f_fail("computeCommandEncoder: at the wrong time");
      struct f_obj *e = f_new(O_ENCODER);
      e->commands = o;
      o->encoder = e;
      return (uint64_t)f_autorelease(e);
    }
    if (f_is(sel, "commit")) {
      if (o->state) f_fail("commit: twice");
      if (o->encoder && o->encoder->state == 0) f_fail("commit: before endEncoding");
      o->state = 1;
      if (getenv("FAKE_METAL_FAIL")) o->error = f_error("Execution of the command buffer was aborted (a test)");
      else if (o->encoder) {
        o->pipeline = o->encoder->pipeline;
        o->dispatch = o->encoder->dispatch;
        o->ndispatch = o->encoder->ndispatch;
        if (o->pipeline) f_execute(o);
      }
      return 0;
    }
    if (f_is(sel, "waitUntilCompleted")) {
      if (o->state == 0) f_fail("waitUntilCompleted: before commit");
      o->state = 2;
      return 0;
    }
    if (f_is(sel, "status")) {
      if (o->state != 2) f_fail("status: before waitUntilCompleted");
      return o->error ? 5 : 4;
    }
    if (f_is(sel, "error")) return (uint64_t)o->error;
    break;
  case O_ENCODER:
    if (o->state) f_fail("%s: after endEncoding", sel);
    if (f_is(sel, "setComputePipelineState:")) { o->pipeline = f_check(a, O_PIPELINE, sel); return 0; }
    if (f_is(sel, "setBuffer:offset:atIndex:")) {
      if (c > 30) f_fail("setBuffer: index %llu", (unsigned long long)c);
      struct f_obj *n = a ? f_check(a, O_BUFFER, sel) : 0;
      if (n && b >= n->length) f_fail("setBuffer: offset %llu of %zu bytes", (unsigned long long)b, n->length);
      o->buffer[c] = n;
      o->offset[c] = b;
      o->bytes_set[c] = 0;
      return 0;
    }
    if (f_is(sel, "setBytes:length:atIndex:")) {
      if (c > 30 || b == 0 || b > 16 || a < 0x10000) f_fail("setBytes: %llu bytes, index %llu", (unsigned long long)b,
                                                         (unsigned long long)c);
      memset(o->bytes[c], 0, 16);
      memcpy(o->bytes[c], (void *)a, b);
      o->bytes_set[c] = b;
      o->buffer[c] = 0;
      return 0;
    }
    if (f_is(sel, "dispatchThreadgroups:threadsPerThreadgroup:")) {
      struct f_dispatch x = {0};
      f_size(a, x.grid, sel);
      f_size(b, x.size, sel);
      if (x.size[0] * x.size[1] * x.size[2] > 1024) f_fail("dispatchThreadgroups: too many threads in a group");
      if (!o->pipeline) f_fail("dispatchThreadgroups: no pipeline");
      for (int i = 0; i < 31; i++) {
        if (!(o->pipeline->needs >> i & 1)) continue;
        if (i == 30 && o->bytes_set[30] != 16) f_fail("dispatchThreadgroups: the 16 bytes of buffer 30 are missing");
        if (i < 30 && !o->buffer[i]) f_fail("dispatchThreadgroups: buffer %d is missing", i);
        if (i < 30 && o->buffer[i]->dead) f_fail("dispatchThreadgroups: buffer %d has been released", i);
        if (i < 30) x.buffer[i] = o->buffer[i]->contents + o->offset[i];
      }
      memcpy(x.bytes, o->bytes[30], 16);
      o->dispatch = realloc(o->dispatch, (o->ndispatch + 1) * sizeof x);
      o->dispatch[o->ndispatch++] = x;
      return 0;
    }
    if (f_is(sel, "endEncoding")) { o->state = 1; return 0; }
    break;
  case O_ERROR:
    if (f_is(sel, "localizedDescription")) return (uint64_t)f_autorelease(f_string(o->text, strlen(o->text)));
    break;
  }
  if (f_is(sel, "respondsToSelector:")) return f_bool(0);
  f_fail("-[%s %s]: unrecognized selector", o->kind == O_CLASS ? o->class_name : f_kind_name[o->kind], sel);
  return 0;
}

static const char *f_register(const char *name) {
  for (int i = 0; i < f_nsel; i++)
    if (!strcmp(f_sel[i], name)) return f_sel[i];
  if (f_nsel == 512) f_fail("too many selectors");
  return f_sel[f_nsel++] = strdup(name);
}
static struct f_obj *f_classes[2];
static uint64_t f_get_class(const char *name) {
  const char *known[2] = {"NSString", "MTLCompileOptions"};
  for (int i = 0; i < 2; i++)
    if (!strcmp(name, known[i])) {
      if (!f_classes[i]) {
        f_classes[i] = f_new(O_CLASS);
        f_classes[i]->class_name = known[i];
      }
      return (uint64_t)f_classes[i];
    }
  fprintf(stderr, "fake metal: objc_getClass(%s) is nil\n", name);
  return 0;
}
static uint64_t f_push(void) { return ++f_pool_depth; }
static void f_pop(uint64_t token) {
  if (token == 0 || token > (uint64_t)f_pool_depth) f_fail("objc_autoreleasePoolPop: %llu of %d", (unsigned long long)token,
                                                           f_pool_depth);
  while (f_npooled > 0 && f_pooled_depth[f_npooled - 1] >= (int)token) {
    struct f_obj *o = f_pooled[--f_npooled];
    o->pooled--;
    f_release(o, "objc_autoreleasePoolPop");
  }
  f_pool_depth = token - 1;
}
static struct f_obj *f_device;
static uint64_t f_default_device(void) {
  if (getenv("FAKE_METAL_NODEVICE")) return 0;
  if (!f_graphics) return 0;                 /* a program without Core Graphics gets no device (Apple says) */
  if (!f_device) { f_device = f_new(O_DEVICE); f_device->refs = 0; }
  f_device->refs++;
  return (uint64_t)f_device;
}
static uint64_t f_all_devices(void) {
  struct f_obj *a = f_new(O_ARRAY);
  if (!getenv("FAKE_METAL_NODEVICE")) {
    if (!f_device) { f_device = f_new(O_DEVICE); f_device->refs = 0; }
    a->list[a->nlist++] = f_device;
    f_device->refs++;                        /* the array has it */
  }
  return (uint64_t)a;
}

/* ---- dlopen and dlsym of macOS */
static char f_lib[4];
static const char *f_paths[4] = {"/System/Library/Frameworks/Metal.framework/Metal", "/usr/lib/libobjc.A.dylib",
  "/System/Library/Frameworks/CoreGraphics.framework/CoreGraphics", "/System/Library/Frameworks/Foundation.framework/Foundation"};
static void *m_dlopen(const char *path, int mode) {
  for (int i = 0; i < 4; i++)
    if (path && !strcmp(path, f_paths[i])) {
      if (i == 2) f_graphics = 1;
      return &f_lib[i];
    }
  return dlopen(path, (mode & 3) | (mode & 8 ? RTLD_GLOBAL : 0));
}
static void *m_dlsym(void *handle, const char *name) {
  if (handle == &f_lib[0]) {
    if (!strcmp(name, "MTLCreateSystemDefaultDevice")) return f_default_device;
    if (!strcmp(name, "MTLCopyAllDevices")) return f_all_devices;
    return 0;
  }
  if (handle == &f_lib[1]) {
    if (!strcmp(name, "objc_msgSend")) return f_send;
    if (!strcmp(name, "sel_registerName")) return f_register;
    if (!strcmp(name, "objc_getClass")) return f_get_class;
    if (!strcmp(name, "objc_autoreleasePoolPush")) return f_push;
    if (!strcmp(name, "objc_autoreleasePoolPop")) return f_pop;
    return 0;
  }
  if (handle == &f_lib[2] || handle == &f_lib[3]) return 0;
  return dlsym(handle == (void *)-2 ? RTLD_DEFAULT : handle, name);
}

static void f_end(void) {                    /* what is left */
  int n[O_KINDS] = {0}, wrong = 0;
  for (int i = 0; i < f_count; i++)          /* references that objects have to others do not count */
    f_all[i]->pooled = f_all[i]->refs;
  for (int i = 0; i < f_count; i++)
    if (!f_all[i]->dead && (f_all[i]->kind == O_PIPELINE || f_all[i]->kind == O_FUNCTION)) f_all[i]->owner->pooled--;
  for (int i = 0; i < f_count; i++)
    if (!f_all[i]->dead && f_all[i]->kind != O_CLASS && !f_all[i]->borrowed) n[f_all[i]->kind] += f_all[i]->pooled > 0;
  int lent = 0;                              /* blocks that the program has not freed before its end */
  for (int i = 0; i < f_count; i++) lent += !f_all[i]->dead && f_all[i]->borrowed;
  for (int k = O_STRING; k < O_KINDS; k++)
    if (n[k] && k != O_DEVICE && k != O_QUEUE && k != O_PIPELINE && k != O_BUFFER) wrong = 1;
  if (f_npooled) wrong = 1;
  if (n[O_DEVICE] > 1 || n[O_QUEUE] > 1 || n[O_BUFFER] > 3) wrong = 1;
  if (f_count == 0 || (!wrong && !getenv("FAKE_METAL_REPORT"))) return;
  fprintf(stderr, "fake metal: %s %d programs translated, %d dispatches; left:", wrong ? "LEAK" : "end:", f_kernels,
          f_dispatches);
  for (int k = O_STRING; k < O_KINDS; k++)
    if (n[k]) fprintf(stderr, " %d %s", n[k], f_kind_name[k]);
  if (lent) fprintf(stderr, " (and %d lent)", lent);
  if (f_npooled) fprintf(stderr, " (%d in pools)", f_npooled);
  fprintf(stderr, "\n");
}
