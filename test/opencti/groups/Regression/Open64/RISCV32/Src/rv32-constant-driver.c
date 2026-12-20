/* Check both compilers against independent address and integer results. */
#ifdef CHECK_WORD_PRODUCTS
extern unsigned product_one(unsigned);
extern unsigned product_three_left(unsigned);
extern unsigned product_five(unsigned);
extern unsigned product_seven(unsigned);
extern unsigned product_ten(unsigned);
extern unsigned product_fifteen(unsigned);
extern unsigned product_257(unsigned);
extern unsigned product_65537(unsigned);
extern unsigned product_dense(unsigned);
extern unsigned product_mixed(unsigned);
extern unsigned product_high_mixed(unsigned);
extern unsigned product_top_bit(unsigned);
extern unsigned product_minus_one(unsigned);
extern unsigned product_minus_three(unsigned);
extern unsigned product_negative_power(unsigned);
extern int product_signed(int);
extern unsigned product_volatile_zero(const volatile unsigned *);

/* Calculate the expected low word with unsigned addition and doubling. */
static unsigned expected(unsigned value, unsigned coefficient)
{
    unsigned result = 0;
    for (; coefficient != 0; coefficient >>= 1) {
        if (coefficient & 1)
            result += value;
        value += value;
    }
    return result;
}

int rv32_test(void)
{
    static const unsigned inputs[] = {0, 1, 3, 0x76543210u, 0x80000000u, 0xffffffffu};
    static const struct {
        unsigned (*multiply)(unsigned);
        unsigned coefficient;
    } products[] = {
        {product_one, 1u}, {product_three_left, 3u}, {product_five, 5u},
        {product_seven, 7u}, {product_ten, 10u}, {product_fifteen, 15u},
        {product_257, 257u}, {product_65537, 65537u},
        {product_dense, 0x55555555u}, {product_mixed, 0x12345678u},
        {product_high_mixed, 0x80000009u}, {product_top_bit, 0x80000000u},
        {product_minus_one, 0xffffffffu}, {product_minus_three, 0xfffffffdu},
        {product_negative_power, 0xe0000000u},
    };
    volatile unsigned value = 0x6b5a4938u;
    for (unsigned i = 0; i < sizeof products / sizeof products[0]; ++i) {
        for (unsigned j = 0; j < sizeof inputs / sizeof inputs[0]; ++j) {
            if (products[i].multiply(inputs[j]) != expected(inputs[j], products[i].coefficient))
                return i + 1;
        }
    }
    if (product_signed(17) != -119 || product_signed(-29) != 203) return 30;
    if (product_volatile_zero(&value) != 0) return 31;
    return 0;
}
#else
struct Triple { unsigned char value[3]; };

extern struct Triple triples[4];
extern struct Triple *select_triple(unsigned);
extern struct Triple *advance_triple(struct Triple *, int);
extern struct Triple *select_fixed_triple(void);
extern unsigned char read_triple(const struct Triple *, int);
extern void write_triple(unsigned, unsigned char);
extern struct Triple *advance_triple_once(struct Triple *, volatile int *);

int rv32_test(void)
{
    struct Triple local[3] = {{{7, 8, 17}}, {{23, 42, 53}}, {{64, 70, 93}}};
    volatile int index = -2;

    if (select_triple(3) != &triples[3]) return 1;
    if (select_fixed_triple() != &triples[2]) return 2;
    if (advance_triple(&local[2], -1) != &local[1]) return 3;
    if (read_triple(&local[2], -2) != 17) return 4;
    triples[0].value[2] = 19;
    triples[1].value[0] = 61;
    triples[1].value[2] = 91;
    triples[2].value[0] = 113;
    write_triple(1, 47);
    if (triples[0].value[2] != 19 || triples[1].value[0] != 61 ||
        triples[1].value[1] != 47 || triples[1].value[2] != 91 ||
        triples[2].value[0] != 113) return 5;
    if (advance_triple_once(&local[2], &index) != &local[0] || index != -1) return 6;
    return 0;
}
#endif
