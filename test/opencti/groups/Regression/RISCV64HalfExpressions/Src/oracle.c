#include <stdint.h>

extern _Float16 half_negate(_Float16);
extern _Float16 half_abs(_Float16);
extern _Float16 half_copy_sign(_Float16, _Float16);
extern _Float16 half_union(unsigned int);
extern _Float16 half_select(unsigned int, _Float16, _Float16);
extern _Float16 half_from_unsigned(unsigned int);
extern _Float16 half_from_double(double);
extern _Float16 half_from_negated_float(float);
extern _Float16 half_from_negated_double(double);
extern int half_to_int(_Float16);
extern double half_to_double(_Float16);
extern int half_compare(_Float16, _Float16);
extern _Float16 half_update(_Float16 *, unsigned int *, _Float16);

static _Float16 half(uint16_t bits)
{
    union { uint16_t bits; _Float16 value; } object = { .bits = bits };
    return object.value;
}

static uint16_t payload(_Float16 value)
{
    union { uint16_t bits; _Float16 value; } object = { .value = value };
    return object.bits;
}

int check_half_expressions(void)
{
    if (payload(half_negate(half(0))) != 0x8000 ||
        payload(half_negate(half(0x8000))) != 0 ||
        payload(half_negate(half(0x0001))) != 0x8001 ||
        payload(half_negate(half(0x7e29))) != 0xfe29)
        return 1;

    if (payload(half_union(0x10007e35U)) != 0x7e35 ||
        payload(half_select(1, half(0x8000), half(0x7e35))) != 0x8000 ||
        payload(half_select(0, half(0x8000), half(0x7e35))) != 0x7e35)
        return 2;

    if (payload(half_from_unsigned(2049)) != 0x6800 ||
        payload(half_from_unsigned(0x80000001U)) != 0x7c00)
        return 3;

    /* The first double is above the binary16 midpoint and rounds to it in binary32. */
    if (payload(half_from_double(0x1.0020002p0)) != 0x3c01 ||
        payload(half_from_double(-0x1.0020002p0)) != 0xbc01 ||
        payload(half_from_double(0x1.002p0)) != 0x3c00)
        return 4;

    if (half_to_int(half(0xc180)) != -2 || half_to_int(half(0x4180)) != 2 ||
        half_to_double(half(0x0001)) != 0x1p-24 ||
        half_to_double(half(0xba00)) != -0.75)
        return 5;

    if (half_compare(half(0), half(0x8000)) != 0 ||
        half_compare(half(0x7e29), half(0x7e29)) != 1 ||
        half_compare(half(0x3c00), half(0x3c01)) != 1)
        return 6;

    _Float16 values[] = { half(0x3c00), half(0x4000) };
    unsigned int index = 0;
    if (payload(half_update(values, &index, half(0x3c00))) != 0x4000 ||
        index != 1 || payload(values[0]) != 0x4000 || payload(values[1]) != 0x4000)
        return 7;

    if (payload(half_abs(half(0x8000))) != 0 ||
        payload(half_abs(half(0x8001))) != 0x0001 ||
        payload(half_abs(half(0xfe29))) != 0x7e29 ||
        payload(half_copy_sign(half(0x7e29), half(0x8000))) != 0xfe29 ||
        payload(half_copy_sign(half(0x8001), half(0))) != 0x0001)
        return 8;

    if (payload(half_from_negated_float(0.0f)) != 0x8000 ||
        payload(half_from_negated_float(-1.0f)) != 0x3c00 ||
        payload(half_from_negated_double(0.0)) != 0x8000 ||
        payload(half_from_negated_double(-0x1.0020002p0)) != 0x3c01)
        return 9;
    return 0;
}
