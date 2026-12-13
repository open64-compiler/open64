#include <stdarg.h>
#include "half-variadic.h"

#define MARKER 0x91d2e3f405162738UL

/* Preserve all binary16 payload bits, including a quiet NaN payload. */
static unsigned short half_bits(_Float16 value)
{
    unsigned short bits;
    __builtin_memcpy(&bits, &value, sizeof bits);
    return bits;
}

static _Float16 half_from_bits(unsigned short bits)
{
    _Float16 value;
    __builtin_memcpy(&value, &bits, sizeof value);
    return value;
}

_Float16 gcc_check_half(_Float16 tag, word marker, _Float16 value)
{
    return half_bits(tag) == 0x3c00 && marker == MARKER ? value : half_from_bits(0xffff);
}

word gcc_check_mixed(_Float16 tag, _Float16 first, word marker, _Float16 second)
{
    return half_bits(tag) == 0x3c00 && half_bits(first) == 0x8000 &&
           marker == MARKER && half_bits(second) == 0x7e55;
}

static _Float16 gcc_variadic_register(_Float16 tag, ...)
{
    va_list args;
    va_start(args, tag);
    _Float16 value = va_arg(args, _Float16);
    word marker = va_arg(args, word);
    va_end(args);
    return gcc_check_half(tag, marker, value);
}

word gcc_variadic_mixed(word a0, word a1, word a2, word a3, word a4, word a5, _Float16 tag, ...)
{
    va_list args;
    va_start(args, tag);
    _Float16 first = va_arg(args, _Float16);
    word marker = va_arg(args, word);
    _Float16 second = va_arg(args, _Float16);
    va_end(args);
    return a0 == 11 && a5 == 66 && gcc_check_mixed(tag, first, marker, second);
}

_Float16 gcc_variadic_stack(word a0, word a1, word a2, word a3, word a4,
                           word a5, word a6, word a7, word a8, _Float16 tag, ...)
{
    va_list args;
    va_start(args, tag);
    _Float16 value = va_arg(args, _Float16);
    word marker = va_arg(args, word);
    va_end(args);
    return a0 == 1 && a8 == 9 ? gcc_check_half(tag, marker, value) : half_from_bits(0xffff);
}

word gcc_check_count(int count, _Float16 value, int marker)
{
    return count == 73 && half_bits(value) == 0x7e55 && marker == -4097;
}

word gcc_variadic_count(int count, ...)
{
    va_list args;
    va_start(args, count);
    _Float16 value = va_arg(args, _Float16);
    int marker = va_arg(args, int);
    va_end(args);
    return gcc_check_count(count, value, marker);
}

int check(void)
{
    _Float16 tag = 1.0f16;
    _Float16 neg_zero = half_from_bits(0x8000);
    _Float16 subnormal = half_from_bits(0x0001);
    _Float16 qnan = half_from_bits(0x7e55);

    if (half_bits(rv_variadic_register(tag, neg_zero, MARKER)) != 0x8000)
        return 1;
    if (!rv_variadic_mixed(11, 22, 33, 44, 55, 66, tag, neg_zero, MARKER, qnan))
        return 2;
    if (half_bits(rv_variadic_stack(1, 2, 3, 4, 5, 6, 7, 8, 9, tag, subnormal, MARKER)) != 1)
        return 3;
    if (half_bits(rv_variadic_indirect(gcc_variadic_register, tag, qnan, MARKER)) != 0x7e55)
        return 4;
    if (!rv_variadic_call_mixed(tag, neg_zero, MARKER, qnan))
        return 5;
    if (half_bits(rv_variadic_call_stack(tag, subnormal, MARKER)) != 1)
        return 6;
    if (!rv_variadic_count(73, qnan, -4097))
        return 7;
    if (!rv_variadic_call_count(qnan))
        return 8;
    return 0;
}
