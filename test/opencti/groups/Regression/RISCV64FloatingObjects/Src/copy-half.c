void copy_half(_Float16 *out, const _Float16 *in, unsigned long index)
{
    out[index] = in[index];
}

void copy_half_pair(_Float16 *out, const _Float16 *in, unsigned long index)
{
    out[index] = in[index];
    out[index + 1] = in[index + 1];
}
