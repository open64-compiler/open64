unsigned long rvv_add_u32(unsigned int *restrict out, const unsigned int *lhs,
                          const unsigned int *rhs, unsigned long count)
{
    unsigned long index = 0;
    while (index < count) {
        out[index] = lhs[index] + rhs[index];
        ++index;
    }
    return count;
}
