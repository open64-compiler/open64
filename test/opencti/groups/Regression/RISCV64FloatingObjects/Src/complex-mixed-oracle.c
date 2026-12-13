typedef _Complex double complex_double;
typedef _Complex float complex_float;
typedef union { complex_double value; unsigned long bits[2]; } complex_bits;
typedef union { complex_float value; unsigned bits[2]; } complex_float_bits;

extern void add_mixed_c8(complex_double *, const complex_double *, double);
extern complex_double complex_add_real(complex_double, double);
extern complex_double complex_real_sub(double, complex_double);
extern complex_double complex_mul_real(complex_double, double);
extern complex_double complex_div_real(complex_double, double);
extern complex_double complex_real_div(double, complex_double);
extern complex_float complex_add_literal(complex_float);

/* Compare signed zeros and infinity in addition to finite numeric results. */
int check(void)
{
    const complex_bits input = {.bits = {0x4000000000000000UL, 0x8000000000000000UL}};
    const complex_bits infinity = {.bits = {0x7ff0000000000000UL, 0x4014000000000000UL}};
    complex_bits result = {.value = complex_add_real(input.value, 3.0)};
    if (__real__ result.value != 5.0 || result.bits[1] != input.bits[1])
        return 1;
    add_mixed_c8(&result.value, &result.value, 1.0);
    if (__real__ result.value != 6.0 || result.bits[1] != input.bits[1])
        return 2;
    result.value = complex_real_sub(5.0, input.value);
    if (__real__ result.value != 3.0 || result.bits[1] != 0)
        return 3;
    result.value = complex_mul_real(infinity.value, 2.0);
    if (result.bits[0] != infinity.bits[0] || __imag__ result.value != 10.0)
        return 4;
    result.value = complex_div_real(input.value, 2.0);
    if (__real__ result.value != 1.0 || result.bits[1] != input.bits[1])
        return 5;
    result.value = complex_real_div(8.0, __builtin_complex(2.0, 2.0));
    if (__real__ result.value != 2.0 || __imag__ result.value != -2.0)
        return 6;
    const complex_float_bits single = {.value = complex_add_literal(__builtin_complex(1.0f, -0.0f))};
    return __real__ single.value != 2.25f || single.bits[1] != 0x80000000u ? 7 : 0;
}
