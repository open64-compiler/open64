/* ABI transport tests share the same declarations with the GCC oracle. */
#include "complex-fallback.h"

abi_cf complex_fallback_swap(ABI_FPR7 abi_cf pair, double tail)
{
    return __builtin_complex(__imag__ pair, __real__ pair);
}

abi_cd complex_fallback_split(ABI_GPR7, ABI_FPR7 abi_cd pair, double tail)
{
    return __builtin_complex(__real__ pair, __imag__ pair + tail);
}

abi_cd complex_fallback_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_cd pair, double tail)
{
    return __builtin_complex(__real__ pair + tail, __imag__ pair);
}

abi_cd complex_fallback_call(ABI_GPR7, ABI_FPR7 abi_cd pair, double tail)
{
    return oracle_fallback_split(ABI_GPR_VALUES, ABI_FPR_VALUES pair, tail);
}

abi_cd complex_fallback_call_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_cd pair, double tail)
{
    return oracle_fallback_stack(ABI_GPR_VALUES, g7, ABI_FPR_VALUES pair, tail);
}

abi_cd complex_indirect(abi_cd (*callee)(abi_cd), abi_cd pair)
{
    return callee(pair);
}
