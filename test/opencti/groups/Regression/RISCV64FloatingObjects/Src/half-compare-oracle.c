/* GCC builds this freestanding caller for both sides of the OpenCTI check. */
typedef union {
    _Float16 value;
    unsigned short bits;
} Half;

#ifdef CHECK_ORIGINAL_FLOAT16

extern _Float16 foo1(_Float16, _Float16) __asm__("_Z4foo1DF16_DF16_");
extern _Float16 foo2(_Float16, _Float16) __asm__("_Z4foo2DF16_DF16_");
extern int foo3(_Float16, _Float16) __asm__("_Z4foo3DF16_DF16_");

/* Exercise every original definition while retaining its C++ mangling. */
int check(void)
{
    Half sum = {.value = foo1(1.0F16, 2.0F16)};
    Half product = {.value = foo2(2.0F16, 3.0F16)};
    Half nan = {.bits = 0x7e35};
    if (sum.bits != 0x4200 || product.bits != 0x4600)
        return 1;
    if (foo3(2.0F16, 1.0F16) != 1 || foo3(1.0F16, 2.0F16) != 0 ||
        foo3(-0.0F16, 0.0F16) != 0 || foo3(nan.value, 1.0F16) != 0 ||
        foo3(1.0F16, nan.value) != 0)
        return 2;
    return 0;
}

#else

extern int half_eq(_Float16, _Float16);
extern int half_ne(_Float16, _Float16);
extern int half_lt(_Float16, _Float16);
extern int half_le(_Float16, _Float16);
extern int half_gt(_Float16, _Float16);
extern int half_ge(_Float16, _Float16);

/* Compare all pairs in a sorted bit-pattern corpus, with NaNs at the end.
 * Use integer expectations to independently check GCC and Open64 results. */
int check(void)
{
    const unsigned short payloads[] = {
        0xfc00, 0xfbff, 0xbc00, 0x8001, 0x8000, 0x0000, 0x0001, 0x3c00,
        0x7bff, 0x7c00, 0x7e35, 0xfe35, 0x7d01
    };
    const unsigned count = sizeof(payloads) / sizeof(payloads[0]);
    int (*const predicate[])(_Float16, _Float16) = {
        half_eq, half_ne, half_lt, half_le, half_gt, half_ge
    };
    for (unsigned i = 0; i < count; ++i) {
        for (unsigned j = 0; j < count; ++j) {
            const Half lhs = {.bits = payloads[i]};
            const Half rhs = {.bits = payloads[j]};
            const int ordered = (lhs.bits & 0x7fff) <= 0x7c00 &&
                                (rhs.bits & 0x7fff) <= 0x7c00;
            const int equal = ordered && (i == j || ((lhs.bits | rhs.bits) & 0x7fff) == 0);
            const int less = ordered && !equal && i < j;
            const int greater = ordered && !equal && i > j;
            const int expected[] = {equal, !equal, less, less || equal, greater, greater || equal};
            const int signaling = (lhs.bits & 0x7fff) == 0x7d01 ||
                                  (rhs.bits & 0x7fff) == 0x7d01;
            for (unsigned op = 0; op < sizeof(expected) / sizeof(expected[0]); ++op) {
                unsigned flags;
                __asm__ volatile("csrwi fflags, 0" ::: "memory");
                const int result = predicate[op](lhs.value, rhs.value);
                __asm__ volatile("csrr %0, fflags" : "=r"(flags) : : "memory");
                if (result != expected[op])
                    return 1 + op;
                /* The widening helper can itself report a signaling NaN.
                 * For quiet NaNs only an ordered comparison raises invalid. */
                if (!signaling && flags != (!ordered && op >= 2 ? 16u : 0u))
                    return 7 + op;
            }
        }
    }
    return 0;
}

#endif
