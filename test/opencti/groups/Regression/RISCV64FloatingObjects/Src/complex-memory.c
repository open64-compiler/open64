typedef _Complex float cf;
typedef _Complex double cd;

#if defined(TEST_MULTIPLY)
void mul_c8(cd *out, const cd *left, const cd *right)
{
    *out = *left * *right;
}
#elif defined(TEST_BY_VALUE)
cd identity_c8(cd value)
{
    return value;
}
#elif defined(TEST_MIXED_REAL)
void add_mixed_c8(cd *out, const cd *left, double right)
{
    *out = *left + right;
}
#elif defined(TEST_VOLATILE)
void read_volatile_c8(cd *out, const volatile cd *in)
{
    *out = *in;
}
#else
void add_c4(cf *out, const cf *left, const cf *right)
{
    *out = *left + *right;
}

void sub_c8(cd *out, const cd *left, const cd *right)
{
    *out = *left - *right;
}

void copy_c8(cd *out, const cd *in)
{
    *out = *in;
}
#endif
