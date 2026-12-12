#if defined(TEST_LONG_DOUBLE)
typedef _Complex long double unsupported_complex;
#else
typedef _Complex _Float16 unsupported_complex;
#endif

unsupported_complex identity(unsupported_complex value)
{
    return value;
}
