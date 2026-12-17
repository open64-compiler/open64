/* Reach late multiplication from a direct array, or the old divide gate. */
#ifdef CHECK_DIVIDE
unsigned quotient(unsigned lhs, unsigned rhs)
{
    return lhs / rhs;
}
#else
struct Triple { unsigned char value[3]; };
struct Triple triples[4];

struct Triple *select_triple(unsigned index)
{
    return &triples[index];
}
#endif
