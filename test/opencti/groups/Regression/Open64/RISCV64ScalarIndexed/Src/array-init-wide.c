/* Reject an unsupported element even after a valid first initializer. */
void wide(_Float16 *out, long value)
{
    _Float16 a[7] = {1, value};
    *out = a[1];
}
