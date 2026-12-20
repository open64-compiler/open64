/* A second initializer must retain the complete signed XLEN input. */
void wide(_Float16 *out, long value)
{
    _Float16 a[7] = {1, value};
    *out = a[1];
}
