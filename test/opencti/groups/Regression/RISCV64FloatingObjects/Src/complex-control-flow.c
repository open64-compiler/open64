typedef _Complex double complex_double;
extern complex_double oracle_complex(complex_double);

complex_double complex_choose(unsigned long yes, complex_double value)
{
    if (yes)
        return oracle_complex(value);
    return value;
}

complex_double complex_repeat(unsigned long count, complex_double value)
{
    while (count != 0) {
        value = oracle_complex(value);
        --count;
    }
    return value;
}
