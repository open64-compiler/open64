volatile _Float16 observed_half = -0.0f16;

void copy_volatile_global(_Float16 *out, const _Float16 *in, unsigned long index)
{
    out[index] = observed_half;
    observed_half = in[index];
}
