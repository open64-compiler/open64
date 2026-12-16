// Exercise RV32I word values across formal, local, and global storage.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

static_assert(sizeof(int) == 4 && sizeof(long) == 4 && sizeof(void *) == 4,
              "ILP32 layout");
static_assert(__riscv_xlen == 32, "RV32 frontend target");

template <class T>
__attribute__((noinline)) T Add(T left, T right)
{
    return left + right;
}

extern "C" {
volatile unsigned rv32_total = 0x7fffffffU;
volatile unsigned *rv32_total_ptr = &rv32_total;

unsigned rv32_add(unsigned left, unsigned right)
{
    return Add(left, right);
}

long rv32_sum9(long a, long b, long c, long d, long e, long f, long g,
               long h, long i)
{
    return a + b + c + d + e + f + g + h + i;
}

unsigned rv32_update(unsigned amount, signed char adjustment)
{
    volatile unsigned local = *rv32_total_ptr;
    unsigned result = Add(local, amount);
    if (adjustment < 0 && result > local)
        result = (result >> 24) + 0x12348000U;
    *rv32_total_ptr = result;
    return result;
}
short rv32_store(unsigned *output, short initial, unsigned limit)
{
    int result = initial;
    for (unsigned index = 0; index < limit; ++index)
        result = Add(result, 2);
    *output = static_cast<unsigned>(result);
    return static_cast<short>(result);
}

void rv32_clear(unsigned *output)
{
    *output = 0;
}

}
