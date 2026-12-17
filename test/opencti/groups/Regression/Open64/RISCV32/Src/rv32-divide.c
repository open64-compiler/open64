/* Preserve the RV32I runtime-helper diagnostic for ordinary division. */
unsigned quotient(unsigned lhs, unsigned rhs)
{
    return lhs / rhs;
}
