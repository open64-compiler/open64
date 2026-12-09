void half_sum(_Float16 *out, const _Float16 *left, const _Float16 *right,
              unsigned long i)
{
    out[i] = left[i] + right[i];
}

void half_copy(_Float16 *out, const _Float16 *in, unsigned long i)
{
    out[i] = in[i];
}
