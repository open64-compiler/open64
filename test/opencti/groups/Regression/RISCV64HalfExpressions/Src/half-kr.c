/* Model the two identifier-list definitions and volatile argument reads. */
volatile _Float16 half_kr_input = 2.5f16;

_Float16 half_kr_add(value)
    _Float16 value;
{
    return value + 1;
}

_Float16 half_kr_multiply(_Float16);

_Float16 half_kr_multiply(value)
    _Float16 value;
{
    return value * 3;
}

_Float16 half_kr_call(void)
{
    _Float16 result = half_kr_add(half_kr_input);
    return half_kr_multiply(result);
}

#ifdef TEST_UNRESOLVED
_Float16 half_kr_indirect(_Float16 (*callee)(), _Float16 value)
{
    return callee(value);
}
#endif
