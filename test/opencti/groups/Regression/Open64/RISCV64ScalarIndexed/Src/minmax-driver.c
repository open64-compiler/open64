/* Freestanding GCC caller. Compare the two implementations against the
   ordering of binary16 encodings, independent of either FP library. */
typedef _Float16 half;
typedef unsigned short bits;
typedef union { half value; bits raw; } half_bits;

#if VARIANT == 5
extern void choose_extreme(half *, int, volatile half *, volatile half *,
                           int *, int *, half);

/* The two calls must advance different indices, preserve the argument
   across conversions and leave the unselected pointer untouched. */
static int verify(void)
{
    volatile half a = -1, b = -3;
    half out;
    int i = 0, j = 0;
    choose_extreme(&out, 1, &a, 0, &i, &j, 2);
    if (out != -1 || i != 1 || j != 0) return 1;
    choose_extreme(&out, 0, 0, &b, &i, &j, 2);
    return out != 2 || i != 1 || j != 1 ? 2 : 0;
}
#else
static const bits samples[] = {
    0, 0x8000, 1, 0x8001, 0x03ff, 0x0400, 0x3bff, 0x3c00, 0x3c01,
    0xbc00, 0x4000, 0x7bff, 0xfbff, 0x7c00, 0xfc00, 0x7e01, 0xfe02
};

/* Construct and inspect the object representation without a floating cast. */
static half from_bits(bits raw)
{
    half_bits h = { .raw = raw };
    return h.value;
}

/* All encodings past infinity in either sign are NaNs. */
static int is_nan(bits x)
{
    return (x & 0x7fff) > 0x7c00;
}

/* Order -0 before +0, reverse negative magnitudes and ignore a lone NaN. */
static bits expected(bits a, bits b)
{
    if (is_nan(a)) return b;
    if (is_nan(b)) return a;
    bits ka = a & 0x8000 ? ~a : a ^ 0x8000;
    bits kb = b & 0x8000 ? ~b : b ^ 0x8000;
    return (MAXIMUM ? ka > kb : ka < kb) ? a : b;
}

/* Compare numbers bit for bit. A pair of NaNs requires a NaN result. */
static int matches(half value, bits want)
{
    half_bits h = { .value = value };
    return is_nan(want) ? is_nan(h.raw) : h.raw == want;
}

#if VARIANT == 0
extern void test__Float16(half *, half *, int);

/* Exercise both operand orders, including signed zero and unordered pairs. */
static int verify(void)
{
    for (int i = 0; i < sizeof(samples) / sizeof(bits); ++i) {
        for (int j = 0; j < sizeof(samples) / sizeof(bits); ++j) {
            half a = from_bits(samples[i]), b = from_bits(samples[j]);
            test__Float16(&a, &b, 1);
            if (!matches(a, expected(samples[i], samples[j]))) return i + 1;
        }
    }
    return 0;
}
#else
#if VARIANT == 2
typedef half third;
#else
typedef short third;
#endif
typedef void loop(half *, half *, third *, int);
extern loop test__Float16_zero, test__Float16_one, test__Float16_two;

/* Run a selected and an unselected element in each scalar loop. Variant 2
   compares the second input to eight and reads the third as data. */
static int verify(void)
{
    static loop *const functions[] = {
        test__Float16_zero, test__Float16_one, test__Float16_two
    };
    static const bits limits[] = { 0, 0x3c00, 0x4000 };
    for (int k = 0; k < 3; ++k) {
        for (int i = 0; i < sizeof(samples) / sizeof(bits); ++i) {
            half out[2];
#if VARIANT == 2
            half y[] = { 1, 8 }, z[] = { from_bits(samples[i]), -1 };
            bits fallback = 0x4800;
#else
            half y[] = { from_bits(samples[i]), -2 };
            short z[] = { 0, 1 };
            bits fallback = VARIANT == 1 ? 0xc000 : VARIANT == 3 ? 0x4400 : 0;
#endif
            functions[k](out, y, z, 2);
            if (!matches(out[0], expected(samples[i], limits[k]))) return k + 1;
            if (!matches(out[1], fallback)) return k + 4;
        }
    }
    return 0;
}
#endif
#endif

#ifdef CHECK_UPSTREAM
/* Run the original main before the independent bit-pattern checks.
   Share the no-libc entry point and abort sink with other run fixtures. */
#define main check_half
#include "array-entry.c"
#undef main
extern int main(void);

/* Preserve any upstream failure even when the independent checks pass. */
int check_half(void)
{
    return main() ? 90 : verify();
}
#else
/* Pass the first failure to Linux without a C runtime. */
void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
#endif
