/* Preserve the diagnostic for the separate two-word RV32 calling convention. */
unsigned long long rv32_wide_multiply(unsigned long long lhs, unsigned long long rhs)
{
    return lhs * rhs;
}
