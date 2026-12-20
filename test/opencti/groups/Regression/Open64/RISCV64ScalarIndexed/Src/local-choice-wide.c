/* Only the selected arm may read the pointer or convert the XLEN input. */
void wide(_Float16 *out, int flag, _Float16 *input, long value)
{
    _Float16 selected = flag ? *input : (_Float16)value;
    *out = selected;
}
