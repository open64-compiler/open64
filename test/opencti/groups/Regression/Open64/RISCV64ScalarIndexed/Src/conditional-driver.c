/* GCC caller for the scalar loops. Select each fixture's exact prototype
   and check both outcomes with independently computed integer answers. */
typedef _Float16 half;
typedef signed char byte;

#if ARITH && (VARIANT == 3 || VARIANT == 8)
#define FUNCTION(op) test__Float16_int8_t_##op
#else
#define FUNCTION(op) test__Float16_##op
#endif

#if !ARITH
#if !NEGATE && VARIANT == 5
#define PARAMETERS half *, half *, half *, half, half *, half *, int
#define ARGUMENTS out, x, y, 4, pred, merged, count
#else
#define PARAMETERS half *, half *, half *, half, half *, int
#define ARGUMENTS out, x, y, 4, pred, count
#endif
#elif VARIANT == 3
#define PARAMETERS half *, half *, half *, byte *, int
#define ARGUMENTS out, x, y, flags, count
#elif VARIANT == 7
#define PARAMETERS half *, half *, half, half, half *, int
#define ARGUMENTS out, x, 2, 3, pred, count
#elif VARIANT == 8
#define PARAMETERS half *, half *, half, half, half *, byte *, int
#define ARGUMENTS out, x, 2, 3, pred, aux, count
#elif VARIANT == 10
#define PARAMETERS half *, half *, half *, half *, half *, int
#define ARGUMENTS out, x, y, pred, merged, count
#else
#define PARAMETERS half *, half *, half *, half *, int
#define ARGUMENTS out, x, y, pred, count
#endif

extern void FUNCTION(add)(PARAMETERS);
extern void FUNCTION(sub)(PARAMETERS);
#if ARITH
extern void FUNCTION(mul)(PARAMETERS);
extern void FUNCTION(div)(PARAMETERS);
#endif

/* The fixed-count loop requires 128 entries. All products, quotients
   and fallback values below are exactly representable in binary16. */
static int verify(void)
{
    enum { count = 128 };
    half out[count], x[count], y[count], pred[count], merged[count];
    byte flags[count], aux[count];
    for (int i = 0; i < count; ++i) {
        x[i] = 12;
        y[i] = (i & 1) ? 3 : 2;
        merged[i] = -7;
        flags[i] = (i >> 1) & 1;
        pred[i] = flags[i] ? 1 : -0.0f16;
    }
    for (int op = 0; op < (ARITH ? 4 : 2); ++op) {
        for (int i = 0; i < count; ++i) {
            out[i] = -99;
            aux[i] = 0;
        }
        switch (op) {
        case 0: FUNCTION(add)(ARGUMENTS); break;
        case 1: FUNCTION(sub)(ARGUMENTS); break;
#if ARITH
        case 2: FUNCTION(mul)(ARGUMENTS); break;
        case 3: FUNCTION(div)(ARGUMENTS); break;
#endif
        }
        for (int i = 0; i < count; ++i) {
            int a = NEGATE ? -12 : 12;
            int b = (i & 1) ? 3 : 2;
            int rhs = ARITH ? b : b * 4;
            int active = (ARITH || VARIANT <= 3) ? !flags[i] : flags[i];
            int expected;
            if (active) {
                expected = op == 0 ? a + rhs : op == 1 ? a - rhs :
                           op == 2 ? a * rhs : a / rhs;
            } else if (ARITH) {
                expected = VARIANT == 10 ? -7 : VARIANT == 5 ? 1 : 12;
            } else {
                expected = VARIANT == 1 ? b : VARIANT == 2 ? 4 :
                           VARIANT == 3 ? 12 : VARIANT == 6 ? 5 :
                           VARIANT == 5 && !NEGATE ? -7 : 0;
            }
            if ((float)out[i] != (float)expected) return 1 + op;
            if (ARITH && VARIANT == 8 && aux[i] != 1 + (i & 1)) return 5;
        }
    }
    return 0;
}

/* Report the first failure to Linux without a target C library. */
void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
