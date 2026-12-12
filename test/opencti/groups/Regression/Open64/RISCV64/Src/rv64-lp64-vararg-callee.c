#include <stdarg.h>

unsigned long lp64_vararg_callee(unsigned long a0, unsigned long a1,
    unsigned long a2, unsigned long a3, unsigned long a4, unsigned long a5, unsigned long a6, ...) {
    va_list ap;
    va_start(ap, a6);
    unsigned long numerator = va_arg(ap, unsigned long);
    unsigned long denominator = va_arg(ap, unsigned long);
    va_end(ap);
    return numerator / denominator;
}
