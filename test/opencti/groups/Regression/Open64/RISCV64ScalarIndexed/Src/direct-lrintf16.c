/* Return the long result of a by-value binary16 call to a separate caller. */
long direct_lrintf16(_Float16 value)
{
    return __builtin_lrintf16(value);
}
