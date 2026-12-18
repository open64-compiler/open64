/* Independent low-word oracle for the same GCC and Open64 functions. */
extern int rv32_multiply(int, int);
extern unsigned variable_unsigned(unsigned, unsigned);
extern int variable_signed(int, int);
extern unsigned variable_pair(unsigned, unsigned, unsigned, unsigned);
extern unsigned variable_nested(unsigned, unsigned, unsigned);
extern unsigned variable_actuals(unsigned, unsigned, unsigned, unsigned);
extern unsigned variable_once(unsigned *, unsigned *);
extern unsigned variable_guarded(unsigned, volatile unsigned *, volatile unsigned *);
extern unsigned variable_global(void);
extern unsigned variable_global_lhs, variable_global_rhs, variable_global_result;
extern unsigned *variable_address(unsigned *, unsigned, unsigned);

unsigned consume_products(unsigned lhs, unsigned rhs)
{
    return lhs ^ rhs;
}

static unsigned expected(unsigned lhs, unsigned rhs)
{
    unsigned result = 0;
    for (; rhs != 0; rhs >>= 1) {
        if (rhs & 1)
            result += lhs;
        lhs <<= 1;
    }
    return result;
}

int rv32_test(void)
{
    static const unsigned values[] = {0u, 1u, 3u, 65537u, 0x80000000u, 0xffffffffu};
    for (unsigned i = 0; i < sizeof values / sizeof values[0]; ++i) {
        for (unsigned j = 0; j < sizeof values / sizeof values[0]; ++j) {
            if (variable_unsigned(values[i], values[j]) != expected(values[i], values[j]))
                return 1;
        }
    }
    if (rv32_multiply(-9, 13) != -117 || variable_signed(13, -9) != -117 ||
        variable_signed(-7, -9) != 63) return 2;
    if (variable_pair(0xffffffffu, 3u, 65537u, 65537u) != 0x1fffeu) return 3;
    if (variable_nested(0x80000001u, 3u, 5u) != 0x8000000fu) return 4;
    if (variable_actuals(11u, 13u, 19u, 7u) != (143u ^ 133u)) return 5;
    unsigned left = 17, right = 19;
    if (variable_once(&left, &right) != 323 || left != 18 || right != 20) return 6;
    volatile unsigned a = 3, b = 5, zero = 0;
    if (variable_guarded(0, 0, 0) || !variable_guarded(1, &a, &b) ||
        variable_guarded(1, &a, &zero)) return 7;
    variable_global_lhs = 0xffffffffu;
    variable_global_rhs = 5;
    if (variable_global() != 0xfffffffbu || variable_global_result != 0xfffffffbu) return 8;
    unsigned local[8];
    if (variable_address(local, 2, 3) != &local[6]) return 9;
    return 0;
}
