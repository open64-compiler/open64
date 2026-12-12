unsigned long rvv_masked_add_u32(unsigned int *restrict out, const unsigned int *lhs,
                                 const unsigned int *rhs, const unsigned int *mask,
                                 unsigned long count)
{
    unsigned long index = 0;
    while (index < count) {
        if (mask[index] != 0U) {
            out[index] = lhs[index] + rhs[index];
        }
        ++index;
    }
    return count;
}
