typedef _Complex double complex_double;
typedef union { complex_double value; unsigned long bits[2]; } complex_bits;

extern complex_double complex_choose(unsigned long, complex_double);
extern complex_double complex_repeat(unsigned long, complex_double);

/* Reorder the exact complex components across an ABI call. */
complex_double oracle_complex(complex_double value)
{
    return __builtin_complex(__imag__ value, __real__ value);
}

/* Check both edges, zero iterations and multiple live-across-call iterations. */
int check(void)
{
    const complex_bits input = {.bits = {0x8000000000000000UL, 0x7ff8000000000005UL}};
    for (unsigned long n = 0; n < 6; ++n) {
        const complex_bits choice = {.value = complex_choose(n, input.value)};
        const complex_bits loop = {.value = complex_repeat(n, input.value)};
        const unsigned c = n != 0;
        const unsigned l = n & 1;
        if (choice.bits[0] != input.bits[c] || choice.bits[1] != input.bits[1 - c])
            return 1 + n;
        if (loop.bits[0] != input.bits[l] || loop.bits[1] != input.bits[1 - l])
            return 7 + n;
    }
    return 0;
}
