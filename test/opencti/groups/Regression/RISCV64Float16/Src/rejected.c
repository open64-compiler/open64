_Float16 half_global = 1.5;

#if defined(TEST_ABI)
_Float16 half_variadic(_Float16 value, ...)
{
    return value;
}
#elif defined(TEST_ABI_VOLATILE)
_Float16 half_volatile(_Float16 value)
{
    volatile _Float16 copy = value;
    return copy;
}
#elif defined(TEST_EXPRESSION)
int half_compare(void)
{
    return half_global + 1.0f16 > 2.0f16;
}
#elif defined(TEST_AGGREGATE)
union half_bits {
    _Float16 value;
    unsigned short bits;
};
#elif defined(TEST_DYNAMIC)
extern float initialize_half(void);
_Float16 half_dynamic = initialize_half();
#endif
