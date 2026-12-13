typedef _Complex double complex_double;
typedef _Complex float complex_float;

void add_mixed_c8(complex_double *out, const complex_double *left, double right)
{
    *out = *left + right;
}

complex_double complex_add_real(complex_double z, double real) { return z + real; }
complex_double complex_real_sub(double real, complex_double z) { return real - z; }
complex_double complex_mul_real(complex_double z, double real) { return z * real; }
complex_double complex_div_real(complex_double z, double real) { return z / real; }
complex_double complex_real_div(double real, complex_double z) { return real / z; }
complex_float complex_add_literal(complex_float z) { return z + 1.25f; }
