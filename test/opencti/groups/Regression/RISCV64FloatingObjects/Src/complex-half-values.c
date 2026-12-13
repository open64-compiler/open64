/* Packed binary16 expressions and direct, indirect, and fallback calls. */
#include "complex-fallback.h"

typedef _Complex _Float16 abi_ch;

extern abi_ch oracle_half_complex(abi_ch);
extern abi_ch oracle_half_pressure(ABI_FPR7 abi_ch, double);

abi_ch half_complex_identity(abi_ch value)
{
    return value;
}

abi_ch half_complex_swap(abi_ch value)
{
    return __builtin_complex(__imag__ value, __real__ value);
}

abi_ch half_complex_conjugate(abi_ch value)
{
    abi_ch temporary = value;
    temporary = ~temporary;
    return temporary;
}

abi_ch half_complex_add(abi_ch lhs, abi_ch rhs)
{
    return lhs + rhs;
}

abi_ch half_complex_sub(abi_ch lhs, abi_ch rhs)
{
    return lhs - rhs;
}

abi_ch half_complex_mul(abi_ch lhs, abi_ch rhs)
{
    return lhs * rhs;
}

abi_ch half_complex_div(abi_ch lhs, abi_ch rhs)
{
    return lhs / rhs;
}

abi_ch half_complex_forward(abi_ch value)
{
    return oracle_half_complex(value);
}

abi_ch half_complex_indirect(abi_ch (*callee)(abi_ch), abi_ch value)
{
    return callee(value);
}

abi_ch half_complex_pressure(ABI_FPR7 abi_ch value, double tail)
{
    return oracle_half_pressure(ABI_FPR_VALUES value, tail);
}

extern abi_ch oracle_half_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_ch, double);

abi_ch half_complex_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_ch value, double tail)
{
    return oracle_half_stack(ABI_GPR_VALUES, g7, ABI_FPR_VALUES value, tail);
}
