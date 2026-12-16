_Float16 half_global = 1.5;

#if defined(TEST_ABI)
struct half_wide_argument { unsigned long first, second; };
_Float16 half_variadic(struct half_wide_argument value, ...)
{
    return 1.0f16;
}
#elif defined(TEST_ABI_PRESSURE)
_Float16 half_ninth(_Float16 a, _Float16 b, _Float16 c, _Float16 d,
                    _Float16 e, _Float16 f, _Float16 g, _Float16 h, _Float16 i)
{
    return i;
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

union half_bits return_aggregate(void);
#elif defined(TEST_DYNAMIC)
extern float initialize_half(void);
_Float16 half_dynamic = initialize_half();
#endif
