/* RV64 LP64 and LP64D complex division runtime for Open64-generated calls.
 * Finite operations widen before arithmetic. IEEE special values and zero
 * denominators use the corresponding LLVM compiler-rt entry point.
 */

#if !defined(__riscv) || __riscv_xlen != 64 || \
    (!defined(__riscv_float_abi_double) && !defined(__riscv_float_abi_soft)) || \
    __LDBL_MANT_DIG__ != 113 || __LDBL_MAX_EXP__ != 16384
#error "Open64 complex division requires RV64 LP64 or LP64D with IEEE binary128 long double"
#endif

extern float _Complex __divsc3(float, float, float, float);
extern double _Complex __divdc3(double, double, double, double);

/* Divide two complex binary32 numbers passed as four real components.
 * Binary64 can hold all binary32 products and the intermediate quotient.
 * Narrow each final lane once, after completing the finite quotient.
 */
float _Complex
__open64_divsc3(float a, float b, float c, float d)
{
    if (!__builtin_isfinite(a) || !__builtin_isfinite(b) ||
        !__builtin_isfinite(c) || !__builtin_isfinite(d) || (c == 0 && d == 0))
        return __divsc3(a, b, c, d);

    const double ar = a, ai = b, br = c, bi = d;
    const double denominator = br * br + bi * bi;
    const double real = (ar * br + ai * bi) / denominator;
    const double imag = (ai * br - ar * bi) / denominator;
    return __builtin_complex((float)real, (float)imag);
}

/* Divide two complex binary64 numbers passed as four real components.
 * IEEE binary128 has room for the full product and quotient exponent
 * ranges. The target LLVM builtins implement its arithmetic and conversion.
 */
double _Complex
__open64_divdc3(double a, double b, double c, double d)
{
    if (!__builtin_isfinite(a) || !__builtin_isfinite(b) ||
        !__builtin_isfinite(c) || !__builtin_isfinite(d) || (c == 0 && d == 0))
        return __divdc3(a, b, c, d);

    const long double ar = a, ai = b, br = c, bi = d;
    const long double denominator = br * br + bi * bi;
    const long double real = (ar * br + ai * bi) / denominator;
    const long double imag = (ai * br - ar * bi) / denominator;
    return __builtin_complex((double)real, (double)imag);
}
