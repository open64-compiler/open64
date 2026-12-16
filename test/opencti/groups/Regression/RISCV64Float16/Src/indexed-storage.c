void half_sum(_Float16 *out, const _Float16 *left, const _Float16 *right,
              unsigned long i)
{
    out[i] = left[i] + right[i];
}

void half_copy(_Float16 *out, const _Float16 *in, unsigned long i)
{
    out[i] = in[i];
}

/* Exercise automatic binary16 storage in a function with an integer result. */
int half_volatile_copy(_Float16 *out, const _Float16 *in, unsigned long i)
{
    volatile _Float16 initialized = in[i];
    volatile _Float16 temporary;
    temporary = initialized;
    out[i] = temporary;
    return 17;
}
