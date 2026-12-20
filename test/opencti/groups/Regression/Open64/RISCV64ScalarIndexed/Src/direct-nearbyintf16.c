/* Return the _Float16 result of a by-value binary16 call to a separate caller. */
_Float16 direct_nearbyintf16(_Float16 value)
{
    return __builtin_nearbyintf16(value);
}
