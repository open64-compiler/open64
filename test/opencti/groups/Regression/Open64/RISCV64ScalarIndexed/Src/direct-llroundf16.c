/* Return the long long result of a by-value binary16 call to a separate caller. */
long long direct_llroundf16(_Float16 value)
{
    return __builtin_llroundf16(value);
}
