#include <complex-prototypes.h>

#if defined(TEST_USE_WIDE)
long double use_wide(void)
{
    return __real__ wider_complex_function(0);
}
#else
_Complex double construct(double real, double imag)
{
    return __builtin_complex(real, imag);
}
#endif
