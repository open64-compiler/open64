#include <stdarg.h>
#include "half-variadic.h"

_Float16 rv_variadic_register(_Float16 tag, ...)
{
    va_list args;
    va_start(args, tag);
    _Float16 value = va_arg(args, _Float16);
    word marker = va_arg(args, word);
    va_end(args);
    return gcc_check_half(tag, marker, value);
}

word rv_variadic_mixed(word a0, word a1, word a2, word a3, word a4, word a5, _Float16 tag, ...)
{
    va_list args;
    va_start(args, tag);
    _Float16 first = va_arg(args, _Float16);
    word marker = va_arg(args, word);
    _Float16 second = va_arg(args, _Float16);
    va_end(args);
    return gcc_check_mixed(tag, first, marker, second);
}

_Float16 rv_variadic_stack(word a0, word a1, word a2, word a3, word a4,
                          word a5, word a6, word a7, word a8, _Float16 tag, ...)
{
    va_list args;
    va_start(args, tag);
    _Float16 value = va_arg(args, _Float16);
    word marker = va_arg(args, word);
    va_end(args);
    return gcc_check_half(tag, marker, value);
}

_Float16 rv_variadic_indirect(half_variadic_fn callee, _Float16 tag, _Float16 value, word marker)
{
    return callee(tag, value, marker);
}

word rv_variadic_call_mixed(_Float16 tag, _Float16 first, word marker, _Float16 second)
{
    return gcc_variadic_mixed(11, 22, 33, 44, 55, 66, tag, first, marker, second);
}

_Float16 rv_variadic_call_stack(_Float16 tag, _Float16 value, word marker)
{
    return gcc_variadic_stack(1, 2, 3, 4, 5, 6, 7, 8, 9, tag, value, marker);
}

word rv_variadic_count(int count, ...)
{
    va_list args;
    va_start(args, count);
    _Float16 value = va_arg(args, _Float16);
    int marker = va_arg(args, int);
    va_end(args);
    return gcc_check_count(count, value, marker);
}

word rv_variadic_call_count(_Float16 value)
{
    return gcc_variadic_count(73, value, -4097);
}
