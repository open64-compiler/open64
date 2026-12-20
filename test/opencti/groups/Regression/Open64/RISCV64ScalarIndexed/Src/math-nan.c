/* Test-only callee for the freestanding links. Use the LLVM libc
   prototype and let Clang construct a quiet NaN without target libm. */
#include <math.h>

/* The upstream programs use non-identifier tags "0.0" and "1.0".
   Neither requests a specific payload. */
double nan(const char *tag)
{
    (void)tag;
    return __builtin_nan("");
}
