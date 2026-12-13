#if defined(CHECK_COMPLEX_HALF_VALUES)
#include "complex-fallback.h"

typedef _Complex _Float16 abi_ch;
extern abi_ch half_complex_identity(abi_ch);
extern abi_ch half_complex_swap(abi_ch);
extern abi_ch half_complex_conjugate(abi_ch);
extern abi_ch half_complex_add(abi_ch, abi_ch);
extern abi_ch half_complex_sub(abi_ch, abi_ch);
extern abi_ch half_complex_mul(abi_ch, abi_ch);
extern abi_ch half_complex_div(abi_ch, abi_ch);
extern abi_ch half_complex_forward(abi_ch);
extern abi_ch half_complex_indirect(abi_ch (*)(abi_ch), abi_ch);
extern abi_ch half_complex_pressure(ABI_FPR7 abi_ch, double);
extern abi_ch half_complex_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_ch, double);

abi_ch oracle_half_complex(abi_ch value)
{
    return __builtin_complex(__imag__ value, __real__ value);
}

abi_ch oracle_half_pressure(ABI_FPR7 abi_ch value, double tail)
{
    if (tail != 19.0)
        return __builtin_complex(0.0F16, 0.0F16);
#ifdef TEST_PRESSURE
    if (f0 != 1.0 || f6 != 7.0)
        return __builtin_complex(0.0F16, 0.0F16);
#endif
    return oracle_half_complex(value);
}

abi_ch oracle_half_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_ch value, double tail)
{
    if (g0 != 10 || g6 != 16 || g7 != 17)
        return __builtin_complex(0.0F16, 0.0F16);
    return oracle_half_pressure(ABI_FPR_VALUES value, tail);
}

#ifdef TEST_PRESSURE
/* Call a generated function with two boxed inputs and check all 64 bits
 * of each result lane, including the signed zero and NaN payload. */
extern int oracle_half_boxes(void);
__asm__(
    ".text\n"
    ".globl oracle_half_boxes\n"
    ".type oracle_half_boxes,@function\n"
    "oracle_half_boxes:\n"
    "  addi sp,sp,-16\n"
    "  sd ra,8(sp)\n"
    "  li t0,-32768\n"
    "  fmv.d.x fa0,t0\n"
    "  li t0,-33227\n"
    "  fmv.d.x fa1,t0\n"
    "  call half_complex_swap\n"
    "  fmv.x.d t0,fa0\n"
    "  li t1,-33227\n"
    "  bne t0,t1,1f\n"
    "  fmv.x.d t0,fa1\n"
    "  li t1,-32768\n"
    "  bne t0,t1,1f\n"
    "  li a0,0\n"
    "  j 2f\n"
    "1: li a0,1\n"
    "2: ld ra,8(sp)\n"
    "  addi sp,sp,16\n"
    "  ret\n"
    ".size oracle_half_boxes,.-oracle_half_boxes\n");
#endif

int check(void)
{
    union { abi_ch value; unsigned short bits[2]; } input, output;
    input.bits[0] = 0x8000;
    input.bits[1] = 0x7e35;
    output.value = half_complex_identity(input.value);
    if (output.bits[0] != 0x8000 || output.bits[1] != 0x7e35)
        return 1;
    output.value = half_complex_swap(input.value);
    if (output.bits[0] != 0x7e35 || output.bits[1] != 0x8000)
        return 2;
    output.value = half_complex_conjugate(input.value);
    if (output.bits[0] != 0x8000 || output.bits[1] != 0xfe35)
        return 3;
    const abi_ch a = __builtin_complex(1.0F16, 2.0F16);
    const abi_ch b = __builtin_complex(3.0F16, 4.0F16);
    output.value = half_complex_add(a, b);
    if (output.bits[0] != 0x4400 || output.bits[1] != 0x4600)
        return 4;
    output.value = half_complex_sub(a, b);
    if (output.bits[0] != 0xc000 || output.bits[1] != 0xc000)
        return 5;
    output.value = half_complex_forward(input.value);
    if (output.bits[0] != 0x7e35 || output.bits[1] != 0x8000)
        return 6;
    output.value = half_complex_indirect(oracle_half_complex, input.value);
    if (output.bits[0] != 0x7e35 || output.bits[1] != 0x8000)
        return 7;
    output.value = half_complex_pressure(ABI_TEST_FLOATS input.value, 19.0);
    if (output.bits[0] != 0x7e35 || output.bits[1] != 0x8000)
        return 8;
    output.value = half_complex_stack(ABI_TEST_INTS, 17, ABI_TEST_FLOATS input.value, 19.0);
    if (output.bits[0] != 0x7e35 || output.bits[1] != 0x8000)
        return 9;
    output.value = half_complex_mul(a, b);
    if (output.bits[0] != 0xc500 || output.bits[1] != 0x4900)
        return 10;
    output.value = half_complex_div(output.value, b);
    if (output.bits[0] != 0x3c00 || output.bits[1] != 0x4000)
        return 11;
#ifdef TEST_PRESSURE
    if (oracle_half_boxes())
        return 12;
#endif
    return 0;
}
#elif defined(CHECK_COMPLEX_FALLBACK)
#include "complex-fallback.h"

abi_cd oracle_fallback_split(ABI_GPR7, ABI_FPR7 abi_cd pair, double tail)
{
    if (g0 != 10 || g6 != 16)
        return __builtin_complex(0.0, 0.0);
#ifdef TEST_PRESSURE
    if (f0 != 1.0 || f6 != 7.0)
        return __builtin_complex(0.0, 0.0);
#endif
    return __builtin_complex(__real__ pair, __imag__ pair + tail);
}

abi_cd oracle_fallback_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_cd pair, double tail)
{
    if (g7 != 17)
        return __builtin_complex(0.0, 0.0);
    return oracle_fallback_split(ABI_GPR_VALUES, ABI_FPR_VALUES pair, tail);
}

static abi_cd oracle_swap(abi_cd pair)
{
    return __builtin_complex(__imag__ pair, __real__ pair);
}

int check(void)
{
    union { abi_cf value; unsigned bits[2]; } f, r;
    f.bits[0] = 0x80000000;
    f.bits[1] = 0x7fc04321;
    r.value = complex_fallback_swap(ABI_TEST_FLOATS f.value, 11.0);
    if (r.bits[0] != f.bits[1] || r.bits[1] != f.bits[0])
        return 1;
    const abi_cd d = __builtin_complex(3.0, -8.0);
    abi_cd q = complex_fallback_split(ABI_TEST_INTS, ABI_TEST_FLOATS d, 13.0);
    if (__real__ q != 3.0 || __imag__ q != 5.0)
        return 2;
    q = complex_fallback_stack(ABI_TEST_INTS, 17, ABI_TEST_FLOATS d, 13.0);
    if (__real__ q != 16.0 || __imag__ q != -8.0)
        return 3;
    q = complex_fallback_call(ABI_TEST_INTS, ABI_TEST_FLOATS d, 13.0);
    if (__real__ q != 3.0 || __imag__ q != 5.0)
        return 4;
    q = complex_fallback_call_stack(ABI_TEST_INTS, 17, ABI_TEST_FLOATS d, 13.0);
    if (__real__ q != 3.0 || __imag__ q != 5.0)
        return 5;
    q = complex_indirect(oracle_swap, d);
    if (__real__ q != -8.0 || __imag__ q != 3.0)
        return 6;
    return 0;
}
#elif defined(CHECK_COMPLEX_REGISTERS)
typedef _Complex float cf;
typedef _Complex double cd;

extern cf swap_c4(cf);
extern cd add_c8(cd, cd);
extern cd pair_c8(long, double, float, double);
extern cd call_c8(cd, cd);
extern cf indirect_c4(cf (*)(cf), cf);
extern cd call_tagged_c8(unsigned, cd);

cd gcc_add_c8(cd left, cd right)
{
    /* Distinct coefficients reveal an outgoing argument swap. */
    return left + right + right;
}

static cf gcc_swap_c4(cf value)
{
    return __builtin_complex(__imag__ value, __real__ value);
}

cd gcc_tagged_c8(unsigned tag, cd value)
{
    return tag == 0xffffffffU ? value : __builtin_complex(0.0, 0.0);
}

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
    cd live = call_c8(__builtin_complex(1.5, -4.0), __builtin_complex(-5.5, 2.0));
    if (__real__ live != -1.0 || __imag__ live != -10.0)
        return 4;
    swapped.value = indirect_c4(gcc_swap_c4, single.value);
    if (swapped.bits[0] != single.bits[1] || swapped.bits[1] != single.bits[0])
        return 5;
    pair = call_tagged_c8(0xffffffffU, pair);
    if (__real__ pair != 15.0 || __imag__ pair != 10.0)
        return 6;
    return 0;
}
#elif defined(CHECK_COMPLEX_ARITHMETIC)
typedef _Complex float cf;
typedef _Complex double cd;

extern cf mul_c4(cf, cf), div_c4(cf, cf);
extern cd mul_c8(cd, cd), div_c8(cd, cd);
extern void mul_c8_memory(cd *, const cd *, const cd *);

int check(void)
{
    const cf a = __builtin_complex(1.0f, 2.0f);
    const cf b = __builtin_complex(3.0f, 4.0f);
    cf product = mul_c4(a, b);
    if (__real__ product != -5.0f || __imag__ product != 10.0f)
        return 1;
    cf ratio = div_c4(product, b);
    if (__real__ ratio != 1.0f || __imag__ ratio != 2.0f)
        return 2;
    const cd x = __builtin_complex(1.0, 2.0);
    const cd y = __builtin_complex(3.0, 4.0);
    cd result = mul_c8(x, y);
    if (__real__ result != -5.0 || __imag__ result != 10.0)
        return 3;
    result = div_c8(result, y);
    if (__real__ result != 1.0 || __imag__ result != 2.0)
        return 4;
    const double inf = __builtin_inf();
    result = mul_c8(__builtin_complex(inf, inf), __builtin_complex(0.0, 1.0));
    if (__real__ result != -inf || __imag__ result != inf)
        return 5;
    result = div_c8(x, __builtin_complex(0.0, 0.0));
    if (__real__ result != inf || __imag__ result != inf)
        return 6;
    result = x;
    mul_c8_memory(&result, &result, &y);
    if (__real__ result != -5.0 || __imag__ result != 10.0)
        return 7;
    const float max_f = 0x1.fffffep127f;
    const cf large_f = __builtin_complex(max_f, max_f);
    ratio = div_c4(large_f, large_f);
    if (__real__ ratio != 1.0f || __imag__ ratio != 0.0f)
        return 8;
    const double max_d = 0x1.fffffffffffffp1023;
    const cd large_d = __builtin_complex(max_d, max_d);
    result = div_c8(large_d, large_d);
    if (__real__ result != 1.0 || __imag__ result != 0.0)
        return 9;
    const cd tiny = __builtin_complex(0x1p-1074, 0x1p-1074);
    result = div_c8(tiny, tiny);
    if (__real__ result != 1.0 || __imag__ result != 0.0)
        return 10;
    return 0;
}
#elif defined(CHECK_COMPLEX_HALF_GLOBALS)
_Static_assert(sizeof(_Complex _Float16) == 4, "two binary16 components");
_Static_assert(_Alignof(_Complex _Float16) == 2, "binary16 alignment");

extern _Complex _Float16 c2_data;
extern const _Complex _Float16 c2_const;
extern _Complex _Float16 c2_bss;

int check(void)
{
    unsigned short bits[2];
    if (((unsigned long)&c2_data | (unsigned long)&c2_const | (unsigned long)&c2_bss) & 1)
        return 1;
    __builtin_memcpy(bits, &c2_data, sizeof(bits));
    if (bits[0] != 0x8000 || bits[1] != 1)
        return 2;
    __builtin_memcpy(bits, &c2_const, sizeof(bits));
    if (bits[0] != 0x3e00 || bits[1] != 0xc000)
        return 3;
    __builtin_memcpy(bits, &c2_bss, sizeof(bits));
    if (bits[0] != 0 || bits[1] != 0)
        return 4;
    return 0;
}
#elif defined(CHECK_HALF_ARITHMETIC)
extern _Float16 half_add(_Float16, _Float16);
extern _Float16 half_sub(_Float16, _Float16);
extern _Float16 half_mul(_Float16, _Float16);
extern _Float16 half_div(_Float16, _Float16);

static _Float16 half(unsigned short bits)
{
    union { unsigned short bits; _Float16 value; } data;
    data.bits = bits;
    return data.value;
}

static unsigned short bits(_Float16 value)
{
    union { unsigned short bits; _Float16 value; } data;
    data.value = value;
    return data.bits;
}

int check(void)
{
    if (bits(half_add(half(0x3c00), half(0x1000))) != 0x3c00)
        return 1;
    if (bits(half_add(half(1), half(1))) != 2)
        return 2;
    if (bits(half_add(half(0x8000), half(0x8000))) != 0x8000)
        return 3;
    if (bits(half_sub(half(0x4200), half(0x4000))) != 0x3c00)
        return 4;
    if (bits(half_mul(half(0x7bff), half(0x4000))) != 0x7c00)
        return 5;
    if (bits(half_div(half(0x3c00), half(0x4200))) != 0x3555)
        return 6;
    if (bits(half_div(half(0x3c00), half(0x8000))) != 0xfc00)
        return 7;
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
