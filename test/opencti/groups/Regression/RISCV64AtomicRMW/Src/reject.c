/* A nonconstant memory order requires explicit dispatch in RV64 CG. */
unsigned operation(unsigned *p, unsigned value, int order)
{
    return __atomic_fetch_add(p, value, order);
}
