// msl_run.cpp - runs a program in MSL (made by src/m_msl.f90) on a CPU, for tests/fake_metal.c. Translated like this:
//   g++ -std=c++20 -O1 -ffp-contract=off -fPIC -shared -I tests/msl -DKERNEL='"k.metal"' tests/msl_run.cpp -o k.so
// e_run does what dispatchThreadgroups:threadsPerThreadgroup: does: every thread of every group calls enfor_main. The
// groups follow each other; the threads of a group run at the same time if the program waits for the others
// (threadgroup_barrier), otherwise one after the other. Like Apple's GPUs (seen with M4), the CPU takes subnormal
// numbers as 0 and makes 0 of them (FZ in FPCR of AArch64), unless FAKE_METAL_SUBNORMAL is set.
#include <barrier>
#include <cstdlib>
#include <thread>
#include <vector>
#include KERNEL

static void one(void **b, const metal::uint4 &u, metal::uint3 g, uint l, metal::uint3 i, metal::uint3 n) {
  (void)l; (void)i; (void)n;
  E_RUN(b, u, g, l, i, n);                 // the buffers by their numbers, see src/m_msl.f90
}

#undef kernel
#undef device
#undef constant
#undef thread
#undef threadgroup

static thread_local std::barrier<> *group_barrier;
static void wait_for_group() { group_barrier->arrive_and_wait(); }


extern "C" int e_run(void **b, const unsigned *words, const unsigned long *grid, const unsigned long *size) {
  metal::uint4 u(words[0], words[1], words[2], words[3]);
  metal::uint3 n(grid[0], grid[1], grid[2]);
  unsigned all = size[0] * size[1] * size[2];
  metal::e_barrier = wait_for_group;
#ifdef __aarch64__
  unsigned long old_fpcr;
  asm volatile("mrs %0, fpcr" : "=r"(old_fpcr));
  if (!getenv("FAKE_METAL_SUBNORMAL")) asm volatile("msr fpcr, %0" : : "r"(old_fpcr | (1ul << 24)));
#endif
#ifndef E_BARRIERS
  for (unsigned gz = 0; gz < grid[2]; gz++)
    for (unsigned gy = 0; gy < grid[1]; gy++)
      for (unsigned gx = 0; gx < grid[0]; gx++)
        for (unsigned l = 0; l < all; l++) {
          unsigned x = l % size[0], y = l / size[0] % size[1], z = l / size[0] / size[1];
          one(b, u, metal::uint3(gx * size[0] + x, gy * size[1] + y, gz * size[2] + z), l,
              metal::uint3(gx, gy, gz), n);
        }
#endif
#ifdef E_BARRIERS
  // every thread of a group is a thread of the CPU, for all groups one after the other: two barriers around each group,
  // in between the first thread makes the barrier for threadgroup_barrier (those that have finished leave it)
  std::barrier<> outer(all);
  std::barrier<> *inner = nullptr;
  std::vector<std::thread> threads;
  unsigned long groups = grid[0] * grid[1] * grid[2];
  for (unsigned l = 0; l < all; l++)
    threads.emplace_back([&, l] {
#ifdef __aarch64__
      unsigned long f;
      asm volatile("mrs %0, fpcr" : "=r"(f));
      if (!getenv("FAKE_METAL_SUBNORMAL")) asm volatile("msr fpcr, %0" : : "r"(f | (1ul << 24)));
#endif
      for (unsigned long k = 0; k < groups; k++) {
        if (l == 0) { delete inner; inner = new std::barrier<>(all); }
        outer.arrive_and_wait();
        unsigned gx = k % grid[0], gy = k / grid[0] % grid[1], gz = k / grid[0] / grid[1];
        unsigned x = l % size[0], y = l / size[0] % size[1], z = l / size[0] / size[1];
        group_barrier = inner;
        one(b, u, metal::uint3(gx * size[0] + x, gy * size[1] + y, gz * size[2] + z), l,
            metal::uint3(gx, gy, gz), n);
        inner->arrive_and_drop();
        outer.arrive_and_wait();
      }
    });
  for (auto &t : threads) t.join();
  delete inner;
#endif
#ifdef __aarch64__
  asm volatile("msr fpcr, %0" : : "r"(old_fpcr));
#endif
  return 0;
}
