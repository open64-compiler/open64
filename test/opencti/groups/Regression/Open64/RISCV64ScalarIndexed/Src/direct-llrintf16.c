/* Return the long long result of a by-value binary16 call to a separate caller. */
long long direct_llrintf16(_Float16 value)
{
    return __builtin_llrintf16(value);
}
