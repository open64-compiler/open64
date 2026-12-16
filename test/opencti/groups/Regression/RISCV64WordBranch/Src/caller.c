unsigned signed_words(int, int);
unsigned unsigned_words(unsigned, unsigned);
unsigned signed_narrowed(unsigned long, unsigned long);
unsigned unsigned_narrowed(unsigned long, unsigned long);
unsigned literal_words(int, unsigned);

// The mask encodes the four order comparisons and their four complements.
static unsigned expected_mask(int less, int greater)
{
    return less ? 195 : greater ? 60 : 90;
}

int main(void)
{
    static const int signed_values[] = {-2147483647 - 1, -1, 0, 1, 2147483647};
    static const unsigned values[] = {0, 1, 0x7fffffffU, 0x80000000U, 0xffffffffU};
    for (unsigned i = 0; i < 5; ++i) {
        for (unsigned j = 0; j < 5; ++j) {
            unsigned expected = expected_mask(i < j, i > j);
            if (signed_words(signed_values[i], signed_values[j]) != expected)
                return 1;
            if (unsigned_words(values[i], values[j]) != expected)
                return 2;
            unsigned long lhs = 0xaaaaaaaa00000000UL | values[i];
            unsigned long rhs = 0x5555555500000000UL | values[j];
            if (signed_narrowed(lhs, rhs) != (unsigned)((int)values[i] < (int)values[j]))
                return 3;
            if (unsigned_narrowed(lhs, rhs) != (unsigned)(i >= j))
                return 4;
        }
    }
    if (literal_words(-2147483647 - 1, 0xffffffffU) != 13)
        return 5;
    if (literal_words(0, 0x80000000U) != 6)
        return 6;
    if (literal_words(-1, 0x7fffffffU) != 0)
        return 7;
    return 0;
}
