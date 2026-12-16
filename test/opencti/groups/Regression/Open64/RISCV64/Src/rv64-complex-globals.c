float _Complex complex_c4[] = {
    __builtin_complex(1.0f, 2.0f),
    __builtin_complex(-0.0f, -0x1p-149f),
    __builtin_complex(1.0f, 2.0f)
};

const double _Complex complex_c8[] = {
    __builtin_complex(-3.0, 4.0),
    __builtin_complex(-0.0, 0x1p-1074),
    __builtin_complex(-3.0, 4.0)
};

const double _Complex complex_c8_ro = __builtin_complex(-0.0, 4.0);

float c4_real(void)
{
    return __real__ complex_c4[0];
}

float c4_imag(void)
{
    return __imag__ complex_c4[1];
}

double c8_real(void)
{
    return __real__ complex_c8[0];
}

double c8_imag(void)
{
    return __imag__ complex_c8[1];
}
