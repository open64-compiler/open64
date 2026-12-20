/* A named ABI carrier cannot be updated as a two-byte memory object. */
void modify(const _Float16 *source, _Float16 value)
{
    value += source[0];
}
