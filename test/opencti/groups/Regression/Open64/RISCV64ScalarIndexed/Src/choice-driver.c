/* GCC caller for scalar half comparisons in the external C loops.
   Select the expected source by its ordering, then compare exact bits. */
typedef union { unsigned short bits; _Float16 value; } half_bits;
enum { LESS, SAME, GREATER, UNORDERED };
static const struct {
    unsigned short left, right;
    int order;
} pairs[] = {
    { 0x0000, 0x8000, SAME },      /* +0 and -0 */
    { 0x8000, 0x0000, SAME },
    { 0xc000, 0xbc00, LESS },      /* -2 and -1 */
    { 0x3c01, 0x3c00, GREATER },   /* consecutive normal numbers */
    { 0x8001, 0x0001, LESS },      /* opposite subnormals */
    { 0x7c00, 0xfc00, GREATER },   /* infinities */
    { 0x7e11, 0x4000, UNORDERED },
    { 0xbc00, 0xfe52, UNORDERED },
    { 0x7e11, 0xfe52, UNORDERED }
};

#if MAXIMUM
#define VARIABLE vmax__Float16
#define BY_VALUE vmaxs__Float16
#define BOUNDED(n) max__Float16##n
#else
#define VARIABLE vmin__Float16
#define BY_VALUE vmins__Float16
#define BOUNDED(n) min__Float16##n
#endif

#if FIXED
#define LENGTHS(F) F(1) F(2) F(4) F(8) F(16) F(32) F(64) F(128) \
                   F(256) F(512) F(1024) F(2048)
#if SCALAR
#define RIGHT_TYPE _Float16
#define RIGHT_ARG right[0]
#else
#define RIGHT_TYPE _Float16 *
#define RIGHT_ARG right
#endif
#define DECLARE(n) extern void BOUNDED(n)(_Float16 *, _Float16 *, RIGHT_TYPE);
LENGTHS(DECLARE)
#else
extern void VARIABLE(_Float16 *, _Float16 *, _Float16 *, int);
extern void BY_VALUE(_Float16 *, _Float16 *, _Float16, int);
#endif

/* Exercise both external signatures where present. A strict tie or
   unordered comparison always selects the right operand. */
static int verify(void)
{
    static _Float16 left[2048], right[2048], output[2050];
    _Float16 *dest = output + 1;
#if !FIXED
    dest[0] = 3.0f16;
    VARIABLE(dest, 0, 0, 0);
    BY_VALUE(dest, 0, 1.0f16, 0);
    if (dest[0] != 3.0f16) return 1;
#endif
    for (int n = 1; n <= 2048; n *= 2) {
        for (unsigned k = 0; k < sizeof pairs / sizeof pairs[0]; ++k) {
            half_bits x = { pairs[k].left }, y = { pairs[k].right };
            int take_left = pairs[k].order == (MAXIMUM ? GREATER : LESS)
                            || (INCLUSIVE && pairs[k].order == SAME);
            unsigned short expected = take_left ? x.bits : y.bits;
            for (int call = 0; call < (FIXED ? 1 : 2); ++call) {
                dest[-1] = -19.0f16;
                dest[n] = 19.0f16;
                for (int i = 0; i < n; ++i) {
                    /* Odd elements deliberately have identical operands. */
                    left[i] = i % 2 ? y.value : x.value;
                    right[i] = y.value;
                    dest[i] = 7.0f16;
                }
#if FIXED
#define CALL(n) case n: BOUNDED(n)(dest, left, RIGHT_ARG); break;
                switch (n) {
                    LENGTHS(CALL)
                    default: return 2;
                }
#else
                if (call) BY_VALUE(dest, left, y.value, n);
                else VARIABLE(dest, left, right, n);
#endif
                if (dest[-1] != -19.0f16 || dest[n] != 19.0f16) return 3;
                for (int i = 0; i < n; ++i) {
                    half_bits result = { .value = dest[i] };
                    if (result.bits != (i % 2 ? y.bits : expected))
                        return 4 + 16 * call + k;
                }
            }
        }
    }
    return 0;
}

/* Return the first failing pair to the freestanding QEMU runner. */
void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
