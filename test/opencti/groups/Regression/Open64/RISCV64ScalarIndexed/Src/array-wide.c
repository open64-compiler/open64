/* A 64-bit integer is outside the exact intermediate conversion contract. */
void store_wide(_Float16 *out, long value)
{
    *out = (_Float16)value;
}
