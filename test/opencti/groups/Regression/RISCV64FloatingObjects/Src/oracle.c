#ifdef CHECK_COPY
extern void copy_half(_Float16 *, const _Float16 *, unsigned long);
extern void copy_half_pair(_Float16 *, const _Float16 *, unsigned long);

static unsigned short bits(_Float16 value)
{
    unsigned short result;
    __builtin_memcpy(&result, &value, sizeof(result));
    return result;
}

int check(void)
{
    const unsigned short source_bits[] = {0x3c00, 0x7e35, 0x0001, 0x8000};
    _Float16 source[4];
    __builtin_memcpy(source, source_bits, sizeof(source));
    _Float16 dest[4] = {1, 2, 4, 8};
    copy_half(dest, source, 1);
    if (bits(dest[0]) != 0x3c00 || bits(dest[1]) != 0x7e35 ||
        bits(dest[2]) != 0x4400 || bits(dest[3]) != 0x4800)
        return 1;
    copy_half_pair(dest, source, 2);
    if (bits(dest[2]) != 1 || bits(dest[3]) != 0x8000)
        return 2;
    copy_half_pair(source + 1, source, 0);
    if (bits(source[1]) != 0x3c00 || bits(source[2]) != 0x3c00 ||
        bits(source[3]) != 0x8000)
        return 3;
    return 0;
}
#else
extern _Complex float c4_data;
extern _Complex double c8_data;
extern const _Complex double c8_signed_zero;
extern _Complex double c8_bss;

int check(void)
{
    unsigned int single[2];
    unsigned long pair[2];
    if (((unsigned long)&c4_data & 3) || ((unsigned long)&c8_data & 7))
        return 1;
    __builtin_memcpy(single, &c4_data, sizeof(single));
    if (single[0] != 0x80000000U || single[1] != 0x3fa00000U)
        return 2;
    __builtin_memcpy(pair, &c8_data, sizeof(pair));
    if (pair[0] != 0x3ff8000000000000UL || pair[1] != 0x4006000000000000UL)
        return 3;
    __builtin_memcpy(pair, &c8_signed_zero, sizeof(pair));
    if (pair[0] != 0 || pair[1] != 0x8000000000000000UL)
        return 4;
    __builtin_memcpy(pair, &c8_bss, sizeof(pair));
    if (pair[0] != 0 || pair[1] != 0)
        return 5;
    return 0;
}
#endif
