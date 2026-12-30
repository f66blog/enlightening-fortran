// msl_shim.h - enough of the Metal Shading Language (MSL) to translate the text that src/m_msl.f90 makes with g++ and
// to run it on a CPU, without a Mac: see tests/msl_run.cpp and tests/fake_metal.c. Written from the description of the
// language (it is C++ with address spaces, vector types and a few functions); nothing of Apple is in it.
// MSL is stricter than this in many ways, so a test with it proves less than one with Metal itself.
#pragma once
#include <cstdint>
#include <cstring>
#include <cmath>
#include <atomic>
#include <array>
#include <type_traits>

#define kernel
#define device
#define constant const
#define thread
#define threadgroup
#define E_SHARED static                    // variables of a group: the threads of one group run at the same time

typedef unsigned int uint;
typedef unsigned long ulong;            // 64 bits, as long

namespace metal {
template <class T, int N> struct vec;
template <class T> struct vec<T, 2> {
  T x, y;
  vec() = default;
  vec(T a, T b) : x(a), y(b) {}
  T &operator[](int i) { return (&x)[i]; }
  const T &operator[](int i) const { return (&x)[i]; }
};
template <class T> struct vec<T, 3> {
  T x, y, z;
  vec() = default;
  vec(T a, T b, T c) : x(a), y(b), z(c) {}
  T &operator[](int i) { return (&x)[i]; }
  const T &operator[](int i) const { return (&x)[i]; }
};
template <class T> struct vec<T, 4> {
  T x, y, z, w;
  vec() = default;
  vec(T a, T b, T c, T d) : x(a), y(b), z(c), w(d) {}
  T &operator[](int i) { return (&x)[i]; }
  const T &operator[](int i) const { return (&x)[i]; }
};
typedef vec<int, 2> int2;
typedef vec<int, 3> int3;
typedef vec<int, 4> int4;
typedef vec<uint, 2> uint2;
typedef vec<uint, 3> uint3;
typedef vec<uint, 4> uint4;
typedef vec<float, 2> float2;
typedef vec<float, 3> float3;
typedef vec<float, 4> float4;
typedef vec<bool, 2> bool2;
typedef vec<bool, 3> bool3;
typedef vec<bool, 4> bool4;
using std::array;

template <class T, class S> inline T as_type(const S &s) {
  static_assert(sizeof(T) == sizeof(S), "as_type: different sizes");
  T t;
  std::memcpy(&t, &s, sizeof t);
  return t;
}
template <class T> inline T select(T a, T b, bool c) { return c ? b : a; }
template <class T> inline T min(T a, T b) {
  if constexpr (std::is_floating_point_v<T>) return std::fmin(a, b);
  else return b < a ? b : a;
}
template <class T> inline T max(T a, T b) {
  if constexpr (std::is_floating_point_v<T>) return std::fmax(a, b);
  else return b > a ? b : a;
}
template <class T> inline T abs(T x) { return x < 0 ? -x : x; }
template <class T> inline T fabs(T x) { return std::fabs(x); }
template <class T> inline T sign(T x) { return x > 0 ? T(1) : x < 0 ? T(-1) : x == x ? x : T(0); }
template <class T> inline T rint(T x) { return std::nearbyint(x); }
template <class T> inline T trunc(T x) { return std::trunc(x); }
template <class T> inline T floor(T x) { return std::floor(x); }
template <class T> inline T ceil(T x) { return std::ceil(x); }
template <class T> inline T sqrt(T x) { return std::sqrt(x); }
template <class T> inline T rsqrt(T x) { return T(1) / std::sqrt(x); }
template <class T> inline T fma(T a, T b, T c) { return std::fma(a, b, c); }
template <class T> inline T fmod(T a, T b) { return std::fmod(a, b); }

typedef std::atomic<int> atomic_int;
typedef std::atomic<uint> atomic_uint;
using std::memory_order_relaxed;
using std::atomic_load_explicit;
using std::atomic_store_explicit;
using std::atomic_fetch_add_explicit;
using std::atomic_fetch_and_explicit;
using std::atomic_fetch_or_explicit;
using std::atomic_fetch_xor_explicit;
using std::atomic_compare_exchange_weak_explicit;
template <class T> inline T atomic_fetch_min_explicit(std::atomic<T> *a, T v, std::memory_order o) {
  T old = a->load(o);
  while (v < old && !a->compare_exchange_weak(old, v, o)) {}
  return old;
}
template <class T> inline T atomic_fetch_max_explicit(std::atomic<T> *a, T v, std::memory_order o) {
  T old = a->load(o);
  while (v > old && !a->compare_exchange_weak(old, v, o)) {}
  return old;
}
enum mem_flags { mem_none = 0, mem_device = 1, mem_threadgroup = 2 };
inline void (*e_barrier)() = nullptr;      // set by tests/msl_run.cpp
inline void threadgroup_barrier(mem_flags) { e_barrier(); }
}  // namespace metal
