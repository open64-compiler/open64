/* Independent expected values in RNE, RTZ, RDN, RUP and RMM order. Compare
   signed integer results at full width and floating results by storage bits.
   Only finite inputs have a portable expected integer value here. */
#define SAME(x) { x, { x, x, x, x, x } }
#ifdef RESULT
#define NONFINITE
#define OUTPUT(T) DEST
#define VERIFY(T, got, want) if ((got) != (DEST)(float)(want)) return 3;
#else
#define NONFINITE SAME(__builtin_inf()), SAME(-__builtin_inf()), SAME(__builtin_nan("")),
#define OUTPUT(T) T
#define VERIFY(T, got, want) \
    if (((T##_bits){ got }).bits != ((T##_bits){ want }).bits) return 3;
#endif
#define TABLE(T, U) \
    typedef union { T value; U bits; } T##_bits; \
    static const struct { T input; T expected[5]; } T##_samples[] = { \
        SAME(0.0), SAME(-0.0), SAME(65504), SAME(-17), \
        NONFINITE \
        { 0x1p-24, { 0, 0, 0, 1, 0 } }, \
        { -0x1p-24, { -0., -0., -1, -0., -0. } }, \
        { 0.5, { 0, 0, 0, 1, 1 } }, \
        { -0.5, { -0., -0., -1, -0., -1 } }, \
        { 1.5, { 2, 1, 1, 2, 2 } }, \
        { -1.5, { -2, -1, -2, -1, -2 } }, \
        { 2.5, { 2, 2, 2, 3, 3 } }, \
        { -2.5, { -2, -2, -3, -2, -3 } }, \
        { 3.75, { 4, 3, 3, 4, 4 } }, \
        { -3.25, { -3, -3, -4, -3, -3 } } \
    };
TABLE(_Float16, unsigned short)
TABLE(float, unsigned int)
TABLE(double, unsigned long)

#if DIRECT
#define INVOKE(fn, T, n) \
    extern OUTPUT(T) fn(T); \
    dest[1] = fn(src[0]);
#elif FIXED
#define INVOKE(fn, T, n) \
    extern void fn(OUTPUT(T) *, T *); \
    fn(dest + 1, src);
#else
#define INVOKE(fn, T, n) \
    extern void fn(OUTPUT(T) *, T *, unsigned); \
    fn(dest + 1, src, 0); \
    if (dest[1] != 29) return 1; \
    fn(dest + 1, src, n);
#endif

/* Exercise all samples even for a direct call or one-element loop, guarding both ends. */
#define CHECK(fn, T, n) \
    { \
        T src[n]; \
        OUTPUT(T) dest[(n) + 2]; \
        unsigned size = sizeof(T##_samples) / sizeof(T##_samples[0]); \
        for (unsigned offset = 0; offset < size; offset += (n)) { \
            for (unsigned i = 0; i < (n); ++i) { \
                src[i] = T##_samples[(i + offset) % size].input; \
                dest[i + 1] = 29; \
            } \
            dest[0] = dest[(n) + 1] = 13; \
            INVOKE(fn, T, n) \
            if (dest[0] != 13 || dest[(n) + 1] != 13) return 2; \
            for (unsigned i = 0; i < (n); ++i) { \
                VERIFY(T, dest[i + 1], T##_samples[(i + offset) % size].expected[column]) \
            } \
        } \
    }

/* The rint family and nearbyint use the current mode. Return the first mismatch. */
static int verify(void)
{
    for (unsigned mode = 0; mode < 5; ++mode) {
        unsigned column = MODE == 5 ? mode : MODE;
        __asm__ volatile("csrw frm, %0" : : "r"(mode) : "memory");
#include "rounding-cases.h"
    }
    return 0;
}

/* Restore the caller's rounding mode before exiting without a C runtime. */
void _start(void)
{
    unsigned saved;
    __asm__ volatile("csrr %0, frm" : "=r"(saved));
    int result = verify();
    __asm__ volatile("csrw frm, %0" : : "r"(saved) : "memory");
    register long status __asm__("a0") = result;
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
