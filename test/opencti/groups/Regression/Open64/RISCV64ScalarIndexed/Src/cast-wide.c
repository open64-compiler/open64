/* The supported half-to-integer path ends at 64 bits. */
void convert_wide(__int128 *out, _Float16 *src)
{
    *out = (__int128)*src;
}
