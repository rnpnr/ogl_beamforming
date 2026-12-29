/* See LICENSE for license details. */
#ifndef BASE_INTRINSICS_H
#define BASE_INTRINSICS_H

#include "base_compiler.h"
#include "base_types.h"

#define function      static
#define global        static
#define local_persist static

#if COMPILER_MSVC
  #define thread_static __declspec(thread)
#elif COMPILER_CLANG || COMPILER_GCC
  #define thread_static __thread
#else
  #error thread_static not defined for this compiler
#endif

#ifndef asm
  #define asm __asm__
#endif

// NOTE(rnp): C29 will have _Countof with #define countof _Countof in <stdcountof.h>
#ifndef countof
  #define countof(a)       (sizeof(a) / sizeof(*a))
#endif

#if C_VERSION >= 23
  #define no_return        [[noreturn]]
#else
  #define alignof          _Alignof
  #define static_assert(c) _Static_assert((c), "")
  #define typeof           __typeof__

  #if COMPILER_MSVC
    #define unreachable()  __assume(0)
    #define no_return      __declspec(noreturn)
  #else
    #define unreachable()  __builtin_unreachable()
    #define no_return      __attribute__((noreturn))
  #endif
#endif

#define KB(a)              ((u64)(a) << 10ULL)
#define MB(a)              ((u64)(a) << 20ULL)
#define GB(a)              ((u64)(a) << 30ULL)

#define assert_always(c) do { if (!(c)) debugbreak(); } while (0)

#if COMPILER_CLANG || COMPILER_GCC
  #define force_inline inline __attribute__((always_inline))
  #define no_inline    __attribute__((noinline))
#elif COMPILER_MSVC
  #define force_inline __forceinline
  #define no_inline    __declspec(noinline)
#endif

// NOTE(rnp): const is all that is needed for C and is compatible
// with all major compilers. Only C++ needs extra care.
#if 0
#if COMPILER_MSVC || (COMPILER_CLANG && OS_WINDOWS)
  #pragma section(".rdata$", read)
  #define read_only __declspec(allocate(".rdata$"))
#elif COMPILER_CLANG
  #define read_only __attribute__((section(".rodata")))
#elif COMPILER_GCC
  /* TODO(rnp): how do we do this with gcc, putting it in rodata causes warnings and writing to
   * it doesn't cause a fault */
  #define read_only
#endif
#endif
#define read_only static const

#if COMPILER_MSVC
  #define alignment(n)   __declspec(align(n))
  #define pack_struct(s) __pragma(pack(push, 1)) s __pragma(pack(pop))

  #define likely(x)      (x)
  #define unlikely(x)    (x)

  #define print_format(f, va)

  #define assume(x)      __assume(x)
  #define debugbreak()   __debugbreak()

  #if ARCH_ARM64
    #define cpu_yield()   __yield()
    #define store_fence() __dmb(0x0A) // 0x0A: ishst
  #endif

  #define atomic_add_u32(ptr, n)         _InterlockedExchangeAdd((volatile u32 *)(ptr), (n))
  #define atomic_add_u64(ptr, n)         _InterlockedExchangeAdd64((volatile u64 *)(ptr), (n))
  #define atomic_and_u32(ptr, n)         _InterlockedAnd((volatile u32 *)(ptr), (n))
  #define atomic_and_u64(ptr, n)         _InterlockedAnd64((volatile u64 *)(ptr), (n))
  #define atomic_cas_u32(ptr, cptr, n)  (_InterlockedCompareExchange((volatile u32 *)(ptr),   *(cptr), (n)) == *(cptr))
  #define atomic_cas_u64(ptr, cptr, n)  (_InterlockedCompareExchange64((volatile u64 *)(ptr), *(cptr), (n)) == *(cptr))
  #define atomic_load_u32(ptr)         *((volatile u32 *)(ptr))
  #define atomic_load_u64(ptr)         *((volatile u64 *)(ptr))
  #define atomic_or_u32(ptr, n)          _InterlockedOr((volatile u32 *)(ptr), (n))
  #define atomic_store_u32(ptr, n)     *((volatile u32 *)(ptr)) = (u32)(n)
  #define atomic_store_u64(ptr, n)     *((volatile u64 *)(ptr)) = (u64)(n)
  #define atomic_swap_u32(ptr, n)        _InterlockedExchange((volatile u32 *)(ptr), n)
  #define atomic_swap_u64(ptr, n)        _InterlockedExchange64((volatile u64 *)(ptr), n)

  #define atan2_f32(y, x) atan2f(y, x)
  #define cos_f32(a)      cosf(a)
  #define sin_f32(a)      sinf(a)
  #define tan_f32(a)      tanf(a)
  #define ceil_f32(a)     ceilf(a)
  #define sqrt_f32(a)     sqrtf(a)

  #define exp_f64(a)      exp(a)
  #define sqrt_f64(a)     sqrt(a)

#else
  #define alignment(n)     __attribute__((aligned(n)))
  #define pack_struct(s) s __attribute__((packed))

  #define likely(x)        (__builtin_expect(!!(x), 1))
  #define unlikely(x)      (__builtin_expect(!!(x), 0))

  #define print_format(f, va) __attribute__((format(printf, f, va)))

  #if COMPILER_CLANG
    #define assume(x)      __builtin_assume(x)
  #else
    #if defined(__has_attribute)
      #if __has_attribute(assume)
        #define assume(x)  __attribute__((assume(x)))
      #endif
    #endif
  #endif
  #if !defined(assume)
    #define assume(x)      if (!(x)) unreachable()
  #endif
  #if ARCH_ARM64
    /* TODO? debuggers just loop here forever and need a manual PC increment (step over) */
    #define debugbreak()   asm volatile ("brk 0xf000")
    #define cpu_yield()    asm volatile ("isb")
    #define store_fence()  asm volatile ("dmb ishst" ::: "memory")
  #else
    #define debugbreak()   asm volatile ("int3; nop")
  #endif

  #define atomic_add_u64(ptr, n)        __atomic_fetch_add(ptr,  n, __ATOMIC_SEQ_CST)
  #define atomic_and_u64(ptr, n)        __atomic_and_fetch(ptr,  n, __ATOMIC_SEQ_CST)
  #define atomic_cas_u64(ptr, cptr, n)  __atomic_compare_exchange_n(ptr, cptr, n, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)
  #define atomic_load_u64(ptr)          __atomic_load_n(ptr,        __ATOMIC_SEQ_CST)
  #define atomic_or_u32(ptr, n)         __atomic_or_fetch(ptr,   n, __ATOMIC_SEQ_CST)
  #define atomic_store_u64(ptr, n)      __atomic_store_n(ptr,    n, __ATOMIC_SEQ_CST)
  #define atomic_swap_u64(ptr, n)       __atomic_exchange_n(ptr, n, __ATOMIC_SEQ_CST)
  #define atomic_add_u32                atomic_add_u64
  #define atomic_and_u32                atomic_and_u64
  #define atomic_cas_u32                atomic_cas_u64
  #define atomic_load_u32               atomic_load_u64
  #define atomic_store_u32              atomic_store_u64
  #define atomic_swap_u32               atomic_swap_u64

  #define atan2_f32(y, x) __builtin_atan2f(y, x)
  #define cos_f32(a)      __builtin_cosf(a)
  #define sin_f32(a)      __builtin_sinf(a)
  #define tan_f32(a)      __builtin_tanf(a)
  #define ceil_f32(a)     __builtin_ceilf(a)
  #define sqrt_f32(a)     __builtin_sqrtf(a)

  #define exp_f64(a)      __builtin_exp(a)
  #define sqrt_f64(a)     __builtin_sqrt(a)

  #define popcount_u64(a) (u64)__builtin_popcountll(a)
#endif

#if COMPILER_MSVC

function force_inline u32
clz_u64(u64 a)
{
	u64 result = 64, index;
	if (a) {
		_BitScanReverse64(&index, a);
		result = index;
	}
	return result;
}

function force_inline u32
ctz_u64(u64 a)
{
	u64 result = 64, index;
	if (a) {
		_BitScanForward64(&index, a);
		result = index;
	}
	return result;
}

#else /* !COMPILER_MSVC */

function force_inline u32
clz_u64(u64 a)
{
	u32 result = a ? __builtin_clzll(a) : 64;
	return result;
}

function force_inline u32
ctz_u64(u64 a)
{
	u32 result = a ? __builtin_ctzll(a) : 64;
	return result;
}

#endif

#if ARCH_ARM64
/* NOTE(rnp): we are only doing a handful of f32x4 operations so we will just use NEON and do
 * the macro renaming thing. If you are implementing a serious wide vector operation you should
 * use SVE(2) instead. The semantics are different however and the code will be written for an
 * arbitrary vector bit width. In that case you will also need x86_64 code for determining
 * the supported vector width (ideally at runtime though that may not be possible).
 */
#include <arm_neon.h>
typedef float32x4_t f32x4;
typedef int32x4_t   i32x4;
typedef uint32x4_t  u32x4;

#define add_f32x4(a, b)       vaddq_f32(a, b)
#define cvt_i32x4_f32x4(a)    vcvtq_f32_s32(a)
#define cvt_f32x4_i32x4(a)    vcvtq_s32_f32(a)
#define div_f32x4(a, b)       vdivq_f32(a, b)
#define dup_f32x4(f)          vdupq_n_f32(f)
#define floor_f32x4(a)        vrndmq_f32(a)
#define load_f32x4(a)         vld1q_f32(a)
#define load_i32x4(a)         vld1q_s32(a)
#define max_f32x4(a, b)       vmaxq_f32(a, b)
#define min_f32x4(a, b)       vminq_f32(a, b)
#define mul_f32x4(a, b)       vmulq_f32(a, b)
#define set_f32x4(a, b, c, d) vld1q_f32((f32 []){d, c, b, a})
#define sqrt_f32x4(a)         vsqrtq_f32(a)
#define store_f32x4(o, a)     vst1q_f32(o, a)
#define store_i32x4(o, a)     vst1q_s32(o, a)
#define sub_f32x4(a, b)       vsubq_f32(a, b)

#elif ARCH_X64
#include <immintrin.h>
typedef __m128  f32x4;
typedef __m128i i32x4;
typedef __m128i u32x4;

#define add_f32x4(a, b)       _mm_add_ps(a, b)
#define cvt_i32x4_f32x4(a)    _mm_cvtepi32_ps(a)
#define cvt_f32x4_i32x4(a)    _mm_cvtps_epi32(a)
#define div_f32x4(a, b)       _mm_div_ps(a, b)
#define dup_f32x4(f)          _mm_set1_ps(f)
#define floor_f32x4(a)        _mm_floor_ps(a)
#define load_f32x4(a)         _mm_loadu_ps(a)
#define load_i32x4(a)         _mm_loadu_si128((i32x4 *)a)
#define max_f32x4(a, b)       _mm_max_ps(a, b)
#define min_f32x4(a, b)       _mm_min_ps(a, b)
#define mul_f32x4(a, b)       _mm_mul_ps(a, b)
#define set_f32x4(a, b, c, d) _mm_set_ps(a, b, c, d)
#define sqrt_f32x4(a)         _mm_sqrt_ps(a)
#define store_f32x4(o, a)     _mm_storeu_ps(o, a)
#define store_i32x4(o, a)     _mm_storeu_si128((i32x4 *)o, a)
#define sub_f32x4(a, b)       _mm_sub_ps(a, b)

#define cpu_yield             _mm_pause
#define store_fence           _mm_sfence

#endif

function force_inline f32
inf32(void)
{
	union {u32 u; f32 f;} result;
	result.u = 0x7F800000u;
	return result.f;
}

#endif /* BASE_INTRINSICS_H */
