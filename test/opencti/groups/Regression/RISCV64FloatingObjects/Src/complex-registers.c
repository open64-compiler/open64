typedef _Complex float cf;
typedef _Complex double cd;

cf swap_c4(cf value)
{
    return __builtin_complex(__imag__ value, __real__ value);
}

cd add_c8(cd left, cd right)
{
    return left + right;
}

cd pair_c8(long tag, double real, float padding, double imag)
{
    return __builtin_complex(real, imag);
}
