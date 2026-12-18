// Exercise shared low-word constant products on base RV32I.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

template <class Word, Word coefficient>
static Word product(Word value)
{
    return value * coefficient;
}

#define UNSIGNED_PRODUCT(name, coefficient) \
    extern "C" unsigned name(unsigned value) { return product<unsigned, coefficient>(value); }

UNSIGNED_PRODUCT(product_one, 1u)
UNSIGNED_PRODUCT(product_five, 5u)
UNSIGNED_PRODUCT(product_seven, 7u)
UNSIGNED_PRODUCT(product_ten, 10u)
UNSIGNED_PRODUCT(product_fifteen, 15u)
UNSIGNED_PRODUCT(product_257, 257u)
UNSIGNED_PRODUCT(product_65537, 65537u)
UNSIGNED_PRODUCT(product_dense, 0x55555555u)
UNSIGNED_PRODUCT(product_mixed, 0x12345678u)
UNSIGNED_PRODUCT(product_high_mixed, 0x80000009u)
UNSIGNED_PRODUCT(product_top_bit, 0x80000000u)
UNSIGNED_PRODUCT(product_minus_one, 0xffffffffu)
UNSIGNED_PRODUCT(product_minus_three, 0xfffffffdu)
UNSIGNED_PRODUCT(product_negative_power, 0xe0000000u)

#undef UNSIGNED_PRODUCT

extern "C" unsigned product_three_left(unsigned value)
{
    return 3u * value;
}

extern "C" int product_signed(int value)
{
    return product<int, -7>(value);
}

extern "C" unsigned product_volatile_zero(const volatile unsigned *value)
{
    return *value * 0u;
}
