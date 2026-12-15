/* Consume the named half and one unnamed half, as in float16-basic.c. */
_Float16 add_variadic_half(_Float16 named, ...)
{
    __builtin_va_list args;
    __builtin_va_start(args, named);
    _Float16 result;
    result = named + __builtin_va_arg(args, _Float16);
    __builtin_va_end(args);
    return result;
}

/* Walk across a7 into the overflow area and return the last half unchanged. */
_Float16 last_variadic_half(_Float16 named, ...)
{
    __builtin_va_list args, copy;
    __builtin_va_start(args, named);
    __builtin_va_copy(copy, args);
    (void)__builtin_va_arg(copy, _Float16);
    (void)__builtin_va_arg(copy, unsigned long);
    (void)__builtin_va_arg(copy, unsigned long);
    (void)__builtin_va_arg(copy, unsigned long);
    (void)__builtin_va_arg(copy, unsigned long);
    (void)__builtin_va_arg(copy, unsigned long);
    (void)__builtin_va_arg(copy, unsigned long);
    (void)__builtin_va_arg(copy, unsigned long);
    _Float16 result = __builtin_va_arg(copy, _Float16);
    __builtin_va_end(copy);
    __builtin_va_end(args);
    return result;
}

/* The eight named integer arguments place the first unnamed half at entry sp. */
_Float16 stack_variadic_half(unsigned long a, unsigned long b, unsigned long c,
                            unsigned long d, unsigned long e, unsigned long f,
                            unsigned long g, unsigned long h, ...)
{
    __builtin_va_list args;
    __builtin_va_start(args, h);
    _Float16 result = __builtin_va_arg(args, _Float16);
    __builtin_va_end(args);
    return result;
}

volatile _Float16 variadic_observed;
volatile double variadic_marker;

/* The variadic argument rules also apply to a function returning an int. */
int store_variadic_half(int code, ...)
{
    __builtin_va_list args;
    __builtin_va_start(args, code);
    variadic_marker = __builtin_va_arg(args, double);
    variadic_observed = __builtin_va_arg(args, _Float16);
    __builtin_va_end(args);
    return code;
}
