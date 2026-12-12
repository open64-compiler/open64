#ifdef CHECK_COMPLEX_REGISTERS
typedef _Complex float cf;
typedef _Complex double cd;

extern cf swap_c4(cf);
extern cd add_c8(cd, cd);
extern cd pair_c8(long, double, float, double);

int check(void)
{
    union { cf value; unsigned int bits[2]; } single, swapped;
    single.bits[0] = 0x80000000U;
    single.bits[1] = 0x7fc01234U;
    swapped.value = swap_c4(single.value);
    if (swapped.bits[0] != single.bits[1] || swapped.bits[1] != single.bits[0])
        return 1;
    cd sum = add_c8(__builtin_complex(1.5, -4.0), __builtin_complex(-5.5, 2.0));
    if (__real__ sum != -4.0 || __imag__ sum != -2.0)
        return 2;
    cd pair = pair_c8(71, 15.0, 81.0f, 10.0);
    if (__real__ pair != 15.0 || __imag__ pair != 10.0)
        return 3;
    return 0;
}
#elif defined(CHECK_COPY)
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
#elif defined(CHECK_COMPLEX_MEMORY)
typedef _Complex float cf;
typedef _Complex double cd;

extern void add_c4(cf *, const cf *, const cf *);
extern void sub_c8(cd *, const cd *, const cd *);
extern void copy_c8(cd *, const cd *);

int check(void)
{
    cf a = __builtin_complex(1.5f, -4.0f);
    const cf b = __builtin_complex(-5.5f, 2.0f);
    add_c4(&a, &a, &b);
    if (__real__ a != -4.0f || __imag__ a != -2.0f)
        return 1;

    const cd c = __builtin_complex(20.0, 4.0);
    cd output = __builtin_complex(5.0, -6.0);
    sub_c8(&output, &c, &output);
    if (__real__ output != 15.0 || __imag__ output != 10.0)
        return 2;

    const unsigned long exact[] = {0x7ff8000000001234UL, 0x8000000000000000UL};
    cd source;
    __builtin_memcpy(&source, exact, sizeof(source));
    copy_c8(&output, &source);
    unsigned long actual[2];
    __builtin_memcpy(actual, &output, sizeof(actual));
    if (actual[0] != exact[0] || actual[1] != exact[1])
        return 3;
    return 0;
}
#elif defined(CHECK_COMPONENTS)
typedef _Complex float cf;
typedef _Complex double cd;

extern float read_real_c4(const cf *);
extern double read_imag_c8(const cd *);
extern void store_imag_c4(cf *, float);
extern void store_real_c8(cd *, double);
extern float sum_components(const cf *, const cf *);

int check(void)
{
    cf single = __builtin_complex(-0.0f, 2.0f);
    cd pair = __builtin_complex(3.0, -0.0);
    const float real = read_real_c4(&single);
    const double imag = read_imag_c8(&pair);
    unsigned int real_bits;
    unsigned long imag_bits;
    __builtin_memcpy(&real_bits, &real, sizeof(real_bits));
    __builtin_memcpy(&imag_bits, &imag, sizeof(imag_bits));
    if (real_bits != 0x80000000U || imag_bits != 0x8000000000000000UL)
        return 1;
    if (sum_components(&single, &single) != 2.0f)
        return 2;

    store_imag_c4(&single, -4.0f);
    store_real_c8(&pair, 6.0);
    unsigned int single_bits[2];
    unsigned long pair_bits[2];
    __builtin_memcpy(single_bits, &single, sizeof(single_bits));
    __builtin_memcpy(pair_bits, &pair, sizeof(pair_bits));
    if (single_bits[0] != 0x80000000U || single_bits[1] != 0xc0800000U)
        return 3;
    if (pair_bits[0] != 0x4018000000000000UL || pair_bits[1] != 0x8000000000000000UL)
        return 4;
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
