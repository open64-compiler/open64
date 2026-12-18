// Exercise RV32I word multiply through the ordinary shared call pipeline.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

template <class Word>
static Word product(Word lhs, Word rhs)
{
    return lhs * rhs;
}

extern "C" {
unsigned variable_unsigned(unsigned lhs, unsigned rhs)
{
    return product(lhs, rhs);
}

int variable_signed(int lhs, int rhs)
{
    return product(lhs, rhs);
}

unsigned variable_pair(unsigned a, unsigned b, unsigned c, unsigned d)
{
    return a * b + c * d;
}

unsigned variable_nested(unsigned a, unsigned b, unsigned c)
{
    return (a * b) * c;
}

unsigned consume_products(unsigned, unsigned);
unsigned variable_actuals(unsigned a, unsigned b, unsigned c, unsigned d)
{
    return consume_products(a * b, c * d);
}

unsigned variable_once(unsigned *lhs, unsigned *rhs)
{
    return (*lhs)++ * (*rhs)++;
}

unsigned variable_guarded(unsigned enabled, volatile unsigned *lhs,
                          volatile unsigned *rhs)
{
    return enabled && (*lhs * *rhs != 0);
}

unsigned variable_global_lhs, variable_global_rhs, variable_global_result;
unsigned variable_global()
{
    variable_global_result = variable_global_lhs * variable_global_rhs;
    return variable_global_result;
}

unsigned *variable_address(unsigned *base, unsigned row, unsigned stride)
{
    return base + row * stride;
}
}
