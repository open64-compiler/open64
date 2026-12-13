typedef _Complex float cf;
typedef _Complex double cd;

float read_real_c4(const cf *value)
{
    return __real__ *value;
}

double read_imag_c8(const cd *value)
{
    return __imag__ *value;
}

void store_imag_c4(cf *value, float imag)
{
    __imag__ *value = imag;
}

void store_real_c8(cd *value, double real)
{
    __real__ *value = real;
}

float sum_components(const cf *left, const cf *right)
{
    return __real__ *left + __imag__ *right;
}
