#include <stdarg.h>

_Float16 half_va_add(_Float16 left, ...)
{
    va_list args;
    _Float16 sum;
    va_start(args, left);
    sum = left + va_arg(args, _Float16);
    va_end(args);
    return sum;
}

_Float16 half_va_sub(unsigned long a0, unsigned long a1, unsigned long a2, unsigned long a3,
                     unsigned long a4, unsigned long a5, unsigned long a6, unsigned long a7,
                     _Float16 left, ...)
{
    va_list args;
    va_start(args, left);
    _Float16 difference = left - va_arg(args, _Float16);
    va_end(args);
    return difference;
}

_Float16 half_va_mul(_Float16 left, ...)
{
    va_list args;
    va_start(args, left);
    _Float16 right = va_arg(args, _Float16);
    va_end(args);
    return left * right;
}

_Float16 half_va_div(_Float16 left, ...)
{
    va_list args;
    va_start(args, left);
    _Float16 right = va_arg(args, _Float16);
    va_end(args);
    return left / right;
}
