/* Freestanding RV64 caller for the scalar binary16 loops. GCC supplies the
   caller under each ABI, and either GCC or Open64 supplies the callee. */
#if !defined(FIXED) || (FIXED != 0 && FIXED != 1)
#error Select variable or fixed trip counts with FIXED
#endif

/* Each row gives the nearest-even binary16 results for one by-value
   operand. Raw payloads distinguish signed zero and avoid reimplementing
   the operation under test in the caller. */
static const _Float16 inputs[] = { 0x1.004p0f16, -0x1.004p0f16, 0x1p-11f16, -0.0f16 };
static const _Float16 operands[] = { -1.5f16, 0x1.004p0f16 };
#if OP == 1
#define HALF_VARIABLE vadds__Float16
#define HALF_FIXED(n) add__Float16##n
static const unsigned short expected[][4] = {
    { 0xb7fc, 0xc100, 0xbe00, 0xbe00 },
    { 0x4001, 0x0000, 0x3c02, 0x3c01 }
};
#elif OP == 2
#define HALF_VARIABLE vsubs__Float16
#define HALF_FIXED(n) sub__Float16##n
static const unsigned short expected[][4] = {
    { 0x4100, 0x37fc, 0x3e00, 0x3e00 },
    { 0x0000, 0xc001, 0xbc00, 0xbc01 }
};
#elif OP == 3
#define HALF_VARIABLE vmuls__Float16
#define HALF_FIXED(n) mul__Float16##n
static const unsigned short expected[][4] = {
    { 0xbe02, 0x3e02, 0x9200, 0x0000 },
    { 0x3c02, 0xbc02, 0x1001, 0x8000 }
};
#elif OP == 4
#define HALF_VARIABLE vdivs__Float16
#define HALF_FIXED(n) div__Float16##n
static const unsigned short expected[][4] = {
    { 0xb957, 0x3957, 0x8d55, 0x0000 },
    { 0x3c00, 0xbc00, 0x0ffe, 0x8000 }
};
#else
#error Select add, subtract, multiply or divide with OP
#endif

#if FIXED
/* The fixed loops encode their trip counts in the external C names. */
#define HALF_LENGTHS(F) F(1) F(2) F(4) F(8) F(16) F(32) F(64) F(128) \
                        F(256) F(512) F(1024) F(2048)
#define HALF_DECLARE(n) extern void HALF_FIXED(n)(_Float16 *, _Float16 *, _Float16);
HALF_LENGTHS(HALF_DECLARE)
#else
extern void HALF_VARIABLE(_Float16 *, _Float16 *, _Float16, int);
#endif

/* Guard both sides of the active destination, then verify every stored
   payload. A zero-trip variable loop must never dereference its input. */
static int verify(void)
{
    static _Float16 source[2048], output[2050];
    _Float16 *dest = output + 1;
#if !FIXED
    dest[0] = 19.0f16;
    HALF_VARIABLE(dest, 0, operands[0], 0);
    if (dest[0] != 19.0f16) return 1;
#endif
    for (int count = 1; count <= 2048; count *= 2) {
        for (int pass = 0; pass < 2; ++pass) {
            _Float16 operand = operands[pass];
            dest[-1] = -19.0f16;
            dest[count] = 19.0f16;
            for (int i = 0; i < count; ++i) {
                source[i] = inputs[i % 4];
                dest[i] = 7.0f16;
            }
#if FIXED
#define HALF_CALL(n) case n: HALF_FIXED(n)(dest, source, operand); break;
            switch (count) {
                HALF_LENGTHS(HALF_CALL)
                default: return 2;
            }
#else
            HALF_VARIABLE(dest, source, operand, count);
#endif
            if (dest[-1] != -19.0f16 || dest[count] != 19.0f16) return 3;
            for (int i = 0; i < count; ++i) {
                union { _Float16 value; unsigned short bits; } result;
                result.value = dest[i];
                if (result.bits != expected[pass][i % 4])
                    return 4 + 4 * pass + i % 4;
            }
        }
    }
    return 0;
}

/* Report the first failed check directly to QEMU through Linux exit. */
void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
