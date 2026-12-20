/* GCC calls each scalar loop in the retained list. Expectations are integers,
   independent of either compiler's conversion of the half array. */
#include <stdint-gcc.h>

typedef _Float16 half;
typedef union { uint16_t bits; half value; } sample;

#if defined(CAST_ARRAY)
#define DECLARE(fn, T) extern void fn(T *, half *, T *, half *, int)
#define CALL(fn, a, n) fn(out, a, fallback, pred, n)
#define OTHER(i) (30 + (i))
#elif defined(CAST_VALUE)
#define DECLARE(fn, T) extern void fn(T *, half *, T, half *, int)
#define CALL(fn, a, n) fn(out, a, 47, pred, n)
#define OTHER(i) 47
#elif defined(CAST_FIXED)
#define DECLARE(fn, T) extern void fn(T *, half *)
#define CALL(fn, a, n) fn(out, a)
#else
#define DECLARE(fn, T) extern void fn(T *, half *, int)
#define CALL(fn, a, n) fn(out, a, n)
#endif

#ifdef OTHER
/* A false predicate must protect even an inaccessible source. */
#define CHECK_FALSE(fn, n) do { \
    for (int j = 0; j < n; ++j) pred[j] = -0.0f16; \
    CALL(fn, (half *)0, n); \
    for (int j = 0; j < n; ++j) \
        if (out[j] != OTHER(j)) return 4; \
} while (0)
#define EXPECT(i, value) (((i) & 3) < 2 ? OTHER(i) : (value))
#else
#define CHECK_FALSE(fn, n) ((void)0)
#define EXPECT(i, value) (value)
#endif

#ifdef CAST_FIXED
#define CHECK_EMPTY(fn) ((void)0)
#else
#define CHECK_EMPTY(fn) CALL(fn, (half *)0, 0)
#endif

/* All input truncations fit T, including -0.75 for unsigned results. */
#define CHECK(fn, T, n) do { \
    DECLARE(fn, T); \
    T dest[(n) + 2], *out = dest + 1, expected[n], fallback[n]; \
    half src[n], pred[n]; \
    for (int j = 0; j < (n) + 2; ++j) dest[j] = 99; \
    for (int j = 0; j < n; ++j) { \
        int k = j & 3; \
        src[j] = fractions[k]; \
        int value = truncated[k]; \
        if (k == 2 && (T)-1 < (T)0) { \
            src[j] = -127.75f16; \
            value = -127; \
        } \
        if (j == (n) - 1) { \
            value = sizeof(T) == 1 ? ((T)-1 > 0 ? 255 : 127) : \
                    sizeof(T) == 2 && (T)-1 < (T)0 ? -32768 : 65504; \
            src[j] = sizeof(T) == 1 ? ((T)-1 > 0 ? 255.0f16 : 127.0f16) : \
                     sizeof(T) == 2 && (T)-1 < (T)0 ? -32768.0f16 : 65504.0f16; \
        } \
        fallback[j] = (T)(30 + j); \
        pred[j] = predicates[k].value; \
        expected[j] = (T)EXPECT(j, value); \
    } \
    CHECK_EMPTY(fn); \
    if (out[0] != 99) return 1; \
    CALL(fn, src, n); \
    for (int j = 0; j < n; ++j) \
        if (out[j] != expected[j]) return 2; \
    CHECK_FALSE(fn, n); \
    if (dest[0] != 99 || dest[(n) + 1] != 99) return 3; \
} while (0);

/* Half predicates cover signed zeros, a quiet NaN and a subnormal. */
static int verify(void)
{
    static const sample predicates[] = { {0}, {0x8000}, {0x7e00}, {1} };
    static const half fractions[] = { -0.75f16, 0.75f16, 1.75f16, 3.5f16 };
    static const int truncated[] = { 0, 0, 1, 3 };
#include "cast-cases.h"
    return 0;
}

/* Return the first failure to Linux without a C runtime. */
void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
