// Separate effects in the two branch senses keep the typed comparisons
// visible in WHIRL at -O0.
template<class Word>
unsigned compare_words(Word lhs, Word rhs)
{
    unsigned mask = 0;
    if (lhs < rhs) mask |= 1;
    if (lhs <= rhs) mask |= 2;
    if (lhs > rhs) mask |= 4;
    if (lhs >= rhs) mask |= 8;
    if (!(lhs < rhs)) mask |= 16;
    if (!(lhs <= rhs)) mask |= 32;
    if (!(lhs > rhs)) mask |= 64;
    if (!(lhs >= rhs)) mask |= 128;
    return mask;
}

extern "C" unsigned signed_words(int lhs, int rhs)
{
    return compare_words(lhs, rhs);
}

extern "C" unsigned unsigned_words(unsigned lhs, unsigned rhs)
{
    return compare_words(lhs, rhs);
}

// The peers pass valid XLEN arguments with distinct upper words.
// These comparisons must use the explicitly narrowed width.
extern "C" unsigned signed_narrowed(unsigned long lhs, unsigned long rhs)
{
    if (static_cast<int>(lhs) < static_cast<int>(rhs)) return 1;
    return 0;
}

extern "C" unsigned unsigned_narrowed(unsigned long lhs, unsigned long rhs)
{
    if (static_cast<unsigned>(lhs) >= static_cast<unsigned>(rhs)) return 1;
    return 0;
}

// Exercise literals on either side, including the unsigned sign boundary.
extern "C" unsigned literal_words(int signed_value, unsigned unsigned_value)
{
    unsigned mask = 0;
    if (signed_value < -2147483647) mask |= 1;
    if (0 <= signed_value) mask |= 2;
    if (unsigned_value >= 0x80000000U) mask |= 4;
    if (0xffffffffU <= unsigned_value) mask |= 8;
    return mask;
}
