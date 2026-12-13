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

extern cd gcc_add_c8(cd, cd);

cd call_c8(cd left, cd right)
{
    return gcc_add_c8(right, left) + left;
}

cf indirect_c4(cf (*callee)(cf), cf value)
{
    return callee(value);
}

extern cd gcc_tagged_c8(unsigned, cd);

cd call_tagged_c8(unsigned tag, cd value)
{
    return gcc_tagged_c8(tag, value);
}
