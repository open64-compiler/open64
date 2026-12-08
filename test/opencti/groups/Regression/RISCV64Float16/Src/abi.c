#ifdef __cplusplus
extern "C" {
#endif

extern _Float16 oracle_half(unsigned long tag, _Float16 first, _Float16 second);

_Float16 half_identity(_Float16 value)
{
    return value;
}

_Float16 half_select(unsigned long tag, double ordinary, _Float16 value)
{
    return value;
}

_Float16 half_eighth(_Float16 a, _Float16 b, _Float16 c, _Float16 d,
                     _Float16 e, _Float16 f, _Float16 g, _Float16 h)
{
    return h;
}

_Float16 half_forward(unsigned long tag, _Float16 first, _Float16 second)
{
    return oracle_half(tag, first, second);
}

_Float16 half_literal(void)
{
    return -0.0f16;
}

_Float16 half_subnormal_literal(void)
{
    return 0x1p-24f16;
}
#ifdef __cplusplus
}
#endif
