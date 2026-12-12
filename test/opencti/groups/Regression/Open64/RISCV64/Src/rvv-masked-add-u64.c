unsigned long rvv_masked_add_u64(unsigned long *restrict out, const unsigned long *lhs,
                                 const unsigned long *rhs, const unsigned long *mask,
                                 unsigned long count)
{
    unsigned long index = 0;
    while (index < count) {
        if (mask[index] != 0UL) {
            out[index] = lhs[index] + rhs[index];
        }
        ++index;
    }
    return count;
}
