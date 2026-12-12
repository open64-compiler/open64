unsigned long rvv_add_u64(unsigned long *restrict out, const unsigned long *lhs,
                          const unsigned long *rhs, unsigned long count)
{
    unsigned long index = 0;
    while (index < count) {
        out[index] = lhs[index] + rhs[index];
        ++index;
    }
    return count;
}
