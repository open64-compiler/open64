extern double get_real(void);
extern double get_imag(void);

_Complex double construct(double real, double imag)
{
    return __builtin_complex(real, imag);
}

_Complex double construct_with_calls(void)
{
    return __builtin_complex(get_real(), get_imag());
}
