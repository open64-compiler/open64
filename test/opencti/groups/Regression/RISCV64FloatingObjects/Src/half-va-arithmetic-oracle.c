extern _Float16 half_va_add(_Float16, ...);
extern _Float16 half_va_sub(unsigned long, unsigned long, unsigned long, unsigned long,
                            unsigned long, unsigned long, unsigned long, unsigned long,
                            _Float16, ...);
extern _Float16 half_va_mul(_Float16, ...);
extern _Float16 half_va_div(_Float16, ...);

static unsigned short half_bits(_Float16 value)
{
    unsigned short bits;
    __builtin_memcpy(&bits, &value, sizeof bits);
    return bits;
}

int check(void)
{
    if (half_va_add(1.0f16, -2.5f16) != -1.5f16)
        return 1;
    if (half_bits(half_va_add(1.0f16, 0x1p-11f16)) != 0x3c00)
        return 2;
    if (half_bits(half_va_add(1.0f16, 0x1.8p-10f16)) != 0x3c02)
        return 3;
    if (half_bits(half_va_add(-0.0f16, -0.0f16)) != 0x8000)
        return 4;
    if (half_va_sub(1UL, 2UL, 3UL, 4UL, 5UL, 6UL, 7UL, 8UL, 1.25f16, 3.5f16) != -2.25f16)
        return 5;
    if (half_va_mul(-1.5f16, 2.5f16) != -3.75f16)
        return 6;
    if (half_va_div(2.5f16, 0.5f16) != 5.0f16)
        return 7;
    return 0;
}
