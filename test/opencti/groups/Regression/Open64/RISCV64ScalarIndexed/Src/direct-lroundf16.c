/* Return the long result of a by-value binary16 call to a separate caller. */
long direct_lroundf16(_Float16 value)
{
    return __builtin_lroundf16(value);
}
