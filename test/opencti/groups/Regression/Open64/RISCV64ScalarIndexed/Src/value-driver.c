/* Scalar RV64 callers for the GCC C kernels. Share the freestanding entry
   and run an upstream main when available. The itof main exercises only
   float, so also call its binary16 loops directly. */
#ifdef CHECK_UPSTREAM
#define main check_half
#endif
#include "array-entry.c"
#ifdef CHECK_UPSTREAM
#undef main
extern int main(void);
#endif

/* GCC emits these references for XLEN inputs. Only the test executable
   needs them. Every binary16 rounding boundary is exact in double. Check
   the results below against independent bit patterns, including overflow. */
extern _Float16 __truncdfhf2(double);
_Float16 __floatdihf(long x) { return __truncdfhf2((double)x); }
_Float16 __floatundihf(unsigned long x) { return __truncdfhf2((double)x); }

typedef _Float16 half;

/* Inspect object bits without floating equality or integer conversions. */
static unsigned bits(half x)
{
    union { half value; unsigned short payload; } u = {x};
    return u.payload;
}

#if defined(SINT) || defined(UINT) || defined(ARRAY) || defined(FALLBACK) || defined(MASKED)
#define XLEN_INPUTS 8
/* The two halfway integers round in opposite directions. The final
   element distinguishes signed from unsigned conversion of the top bit. */
static unsigned long input[] = {0, 2049, 2051, 65504, 65519, 65520, ~0ul, 1ul << 63};
static unsigned expected[] = {0, 0x6800, 0x6802, 0x7bff, 0x7bff, 0x7c00, 0x7c00, 0x7c00};

/* Verify signed and unsigned answers separately, plus masked and false lanes. */
static int verify(half *out, int is_signed)
{
    for (int i = 0; i < XLEN_INPUTS; ++i) {
        unsigned want = expected[i];
#ifdef MASKED
        if (i == 7)
            want = 0;
#else
        if (is_signed && i >= 6)
            want = i == 6 ? 0xbc00 : 0xfc00;
#endif
#if defined(ARRAY) || defined(FALLBACK)
        if (i == 0)
            want = 0xc000;
#endif
        if (bits(out[i]) != want)
            return i + 1;
    }
    return 0;
}
#endif

/* Exercise each external C signature using the same entry for both objects.
   Return a nonzero status at the first failed result. */
#ifdef CHECK_UPSTREAM
int check_half(void)
#else
int main(void)
#endif
{
#ifdef CHECK_UPSTREAM
    if (main())
        return 90;
#endif
#if defined(SINT) || defined(UINT) || defined(ARRAY) || defined(FALLBACK) || defined(MASKED)
    long signed_input[XLEN_INPUTS];
    half out[XLEN_INPUTS];
    for (int i = 0; i < XLEN_INPUTS; ++i)
        signed_input[i] = (long)input[i];
#if defined(SINT)
    extern void test_int65_to_fp16(long *, half *, unsigned);
    test_int65_to_fp16(signed_input, out, XLEN_INPUTS);
    return verify(out, 1);
#elif defined(UINT)
    extern void test_uint65_to_fp16(unsigned long *, half *, unsigned);
    test_uint65_to_fp16(input, out, XLEN_INPUTS);
    return verify(out, 0);
#elif defined(MASKED)
    extern void vfncvt_int64_t_Float16(half *, long *, int);
    extern void vfncvt_uint64_t_Float16(half *, unsigned long *, int);
    vfncvt_int64_t_Float16(out, signed_input, XLEN_INPUTS);
    if (verify(out, 1))
        return 11;
    vfncvt_uint64_t_Float16(out, input, XLEN_INPUTS);
    return verify(out, 0);
#else
    long pred[] = {0, 1, 1, 1, 1, 1, 1, 1};
    unsigned long upred[] = {0, 1, 1, 1, 1, 1, 1, 1};
#ifdef ARRAY
    half fallback[XLEN_INPUTS] = {-2};
#define FALLBACK_TYPE half *
#else
    half fallback = -2;
#define FALLBACK_TYPE half
#endif
    extern void test_int64_t_2__Float16(half *, long *, FALLBACK_TYPE, long *, int);
    extern void test_uint64_t_2__Float16(half *, unsigned long *, FALLBACK_TYPE,
                                        unsigned long *, int);
    test_int64_t_2__Float16(out, signed_input, fallback, pred, XLEN_INPUTS);
    if (verify(out, 1))
        return 12;
    test_uint64_t_2__Float16(out, input, fallback, upred, XLEN_INPUTS);
    return verify(out, 0);
#endif
#elif defined(FP_ARRAY) || defined(FP_SCALAR)
    /* All six source/destination pairs use the same predicate rules.
       Both signed zeros choose the fallback. A NaN selects the input.
       Keep the fallback ABI identical to the included kernel header. */
#ifdef FP_ARRAY
#define FP_ARG(T) T *
#define FP_ELSE fallback
#else
#define FP_ARG(T) T
#define FP_ELSE fallback[1]
#endif
#define CHECK_FP(S, D, code) do {                                           \
        extern void test_##S##_2_##D(D *, S *, FP_ARG(D), S *, int);        \
        static S pred[] = {-1, -0.0, __builtin_nan(""), 0, 1};             \
        static S src[] = {1.5, 99, -2.25, 42, 0x1p-24};                    \
        static D fallback[] = {7, -3, 9, 11, 4};                           \
        D dst[6] = {0, 0, 0, 0, 0, 5};                                    \
        test_##S##_2_##D(dst, src, FP_ELSE, pred, 5);                       \
        if (dst[0] != 1.5 || dst[1] != -3 || dst[2] != -2.25 ||             \
            dst[3] != expected || dst[4] != 0x1p-24 || dst[5] != 5)         \
            return code;                                                    \
    } while (0)
#ifdef FP_ARRAY
    const int expected = 11;
#else
    const int expected = -3;
#endif
    CHECK_FP(_Float16, float, 1);
    CHECK_FP(_Float16, double, 2);
    CHECK_FP(float, double, 3);
    CHECK_FP(float, _Float16, 4);
    CHECK_FP(double, _Float16, 5);
    CHECK_FP(double, float, 6);

    /* Distinguish direct narrowing from a double round through float. */
    extern void test_double_2__Float16(half *, double *, FP_ARG(half), double *, int);
    double a[] = {0x1.002p0, 0x1.0020000000001p0}, pred[] = {1, -1};
    half fallback[] = {0, 0}, out[2];
    test_double_2__Float16(out, a, FP_ELSE, pred, 2);
    return bits(out[0]) != 0x3c00 || bits(out[1]) != 0x3c01;
#elif defined(NARROW)
    extern void convert(half *, long *, int);
    long a[] = {0x80000003L, 2051, -1};
    half out[3];
    convert(out, a, 3);
    return bits(out[0]) != 0x4200 || bits(out[1]) != 0x6802 || bits(out[2]) != 0x7c00;
#elif defined(WIDEN)
    extern float reduc_float__Float16(half *, half *);
    extern double reduc_double__Float16(half *, half *);
    half a[] = {8, 7, 4, 3, 1, 2, 3, 4};
    half pred[] = {-0.0, 1, 0, -1, 0, 1, 0, 1};
    if (reduc_float__Float16(a, pred) != 16)
        return 2;
    return reduc_double__Float16(a, pred) != 10;
#elif defined(COND)
    extern half foo_Float16(half *, half *, int);
    half a[] = {3, 5, 7}, b[] = {3, 6, 1};
    return foo_Float16(a, b, 3) != 10;
#elif defined(LIVE)
    extern half test__Float16(half *, int, half);
    half a[] = {2, 3, -1};
    if (test__Float16(a, 3, 4) != -1)
        return 3;
    return a[0] != 8 || a[1] != 12 || a[2] != -4;
#elif defined(SUM1) || defined(EXTREMA)
    extern half reduc_max__Float16(half *, int);
    extern half reduc_min__Float16(half *, int);
    half a[] = {17, -4, 2};
#ifdef SUM1
    extern half reduc_plus__Float16(half *, int);
    if (reduc_plus__Float16(a, 3) != 15)
        return 4;
#endif
    return reduc_max__Float16(a, 3) != 17 || reduc_min__Float16(a, 3) != -4;
#elif defined(STRICT1)
    extern half reduc_plus__Float16(half *, half *);
    half a[643] = {3}, b[643] = {1};
    return reduc_plus__Float16(a, b) != 6;
#elif defined(STRICT2) || defined(SUM2)
#ifdef STRICT2
#define WIDTH 643
#else
#define WIDTH 512
#endif
    extern void reduc_plus__Float16(half (*)[WIDTH], half *, int);
    half a[2][WIDTH] = {{3}, {-4}}, out[2];
    a[1][WIDTH - 1] = 1;
    reduc_plus__Float16(a, out, 2);
    return out[0] != 3 || out[1] != -3;
#elif defined(BOUNDS)
    extern int truth(half, const half *);
    extern void update(volatile half *, int *, double);
    half a[] = {1, 7};
    int i = 0;
    if (truth(-0.0, 0) || truth(0, 0) || !truth(__builtin_nanf(""), a))
        return 5;
    /* Just above a binary16 midpoint, indistinguishable from it in F4. */
    update(a, &i, 1.0004882812500002);
    return i != 1 || bits(a[0]) != 0x3c01 || a[1] != 7;
#elif defined(HALF_MIXED)
    extern void mixed(half *, float);
    half x = 2;
    mixed(&x, 0.5f);
    return x != 2.5;
#elif defined(ARRAY_WIDE)
    extern void store_wide(half *, long);
    half x;
    store_wide(&x, -2051);
    return x != -2052;
#elif defined(ARRAY_INIT_WIDE) || defined(LOCAL_CALL_WIDE)
    extern void wide(half *, long);
    half x = 0;
    wide(&x, 2049);
    return x != 2048;
#elif defined(LOCAL_CHOICE_WIDE)
    extern void wide(half *, int, half *, long);
    half x;
    wide(&x, 0, 0, 2051);
    return x != 2052;
#elif defined(OPERAND_WIDE)
    extern int compare(half *, long);
    half x = 2048;
    return !compare(&x, 2049) || compare(&x, 2051);
#elif defined(MATH_LOSSY)
    extern void copy_lossy(half *, half *);
    half x, sign = -1;
    copy_lossy(&x, &sign);
    return x != -2048;
#elif defined(MATH_DISCARD)
    extern void discard_lossy(void);
    discard_lossy();
    return 0;
#elif defined(UPSTREAM)
    return 0;
#else
#error Missing scalar probe
#endif
}
