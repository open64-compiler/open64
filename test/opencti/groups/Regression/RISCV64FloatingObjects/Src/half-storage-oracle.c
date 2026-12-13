/* GCC supplies fixed-prototype ABI callers and callees for both runs. */
typedef _Float16 (*half_function)(_Float16);
typedef union { _Float16 value; unsigned short bits; } half_bits;

extern _Float16 half_local(_Float16, _Float16);
extern _Float16 half_indirect(half_function, _Float16);
extern _Float16 half_integer_slot(double, double, double, double, double, double,
                                  double, double, _Float16);
#define STACK_TYPES unsigned long, unsigned long, unsigned long, unsigned long, \
                    unsigned long, unsigned long, unsigned long, unsigned long, \
                    double, double, double, double, double, double, double, double, _Float16
extern _Float16 half_stack_slot(STACK_TYPES);
extern _Float16 half_outgoing(STACK_TYPES);

/* Return every bit of the incoming half through the ordinary ABI. */
_Float16 oracle_half(_Float16 value)
{
    return value;
}

/* Detect argument movement between the independent register banks and stack. */
_Float16 oracle_half_stack(unsigned long a, unsigned long b, unsigned long c,
                           unsigned long d, unsigned long e, unsigned long f,
                           unsigned long g, unsigned long h,
                           double i, double j, double k, double l,
                           double m, double n, double o, double p, _Float16 q)
{
    if (a + b + c + d + e + f + g + h != 36 || i + j + k + l + m + n + o + p != 100)
        return 0.0F16;
    return q;
}

#ifdef TEST_HALF_LP64
extern _Float16 half_read_unboxed(void);
__asm__(
    ".text\n"
    ".globl oracle_unboxed_half\n"
    "oracle_unboxed_half:\n"
    "  li a0,0x123456789abc7e35\n"
    "  ret\n");
#else
/* ABI callers may leave the high bits of a half in the integer bank
 * unspecified. Exercise deliberately non-boxed register and stack payloads. */
extern int half_poisoned_args(void);
__asm__(
    ".text\n"
    ".globl half_poisoned_args\n"
    "half_poisoned_args:\n"
    "  addi sp,sp,-16\n"
    "  sd ra,8(sp)\n"
    "  li a0,0x123456789abc7e35\n"
    "  call half_integer_slot\n"
    "  fmv.x.d t0,fa0\n"
    "  li t1,-33227\n"
    "  bne t0,t1,1f\n"
    "  li t0,0x123456789abc8000\n"
    "  sd t0,0(sp)\n"
    "  call half_stack_slot\n"
    "  fmv.x.d t0,fa0\n"
    "  li t1,-32768\n"
    "  bne t0,t1,1f\n"
    "  li a0,0\n"
    "  j 2f\n"
    "1: li a0,1\n"
    "2: ld ra,8(sp)\n"
    "  addi sp,sp,16\n"
    "  ret\n");

#endif

/* Check exact payloads across storage, call, register, and stack boundaries. */
int check(void)
{
    const unsigned short payloads[] = {0x0001, 0x8000, 0x3c00, 0x7c00, 0x7e35};
    for (unsigned i = 0; i < sizeof(payloads) / sizeof(payloads[0]); ++i) {
        half_bits arg = {.bits = payloads[i]};
        half_bits copy = {.value = half_local(0.0F16, arg.value)};
        half_bits indirect = {.value = half_indirect(oracle_half, arg.value)};
        half_bits reg = {.value = half_integer_slot(1, 2, 3, 4, 5, 6, 7, 8, arg.value)};
        half_bits stack = {.value = half_stack_slot(1, 2, 3, 4, 5, 6, 7, 8,
                                                   9, 10, 11, 12, 13, 14, 15, 16, arg.value)};
        half_bits call = {.value = half_outgoing(1, 2, 3, 4, 5, 6, 7, 8,
                                                9, 10, 11, 12, 13, 14, 15, 16, arg.value)};
        if (copy.bits != arg.bits || indirect.bits != arg.bits || reg.bits != arg.bits ||
            stack.bits != arg.bits || call.bits != arg.bits)
            return 1 + i;
    }
#ifdef TEST_HALF_LP64
    half_bits result = {.value = half_read_unboxed()};
    return result.bits != 0x7e35 ? 6 : 0;
#else
    return half_poisoned_args() ? 6 : 0;
#endif
}
