/* Each definition isolates one unsupported compare-exchange order. */
#if defined(DYNAMIC_ORDER)
_Bool invalid(unsigned *p, unsigned *expected, unsigned desired, int order)
{
    return __atomic_compare_exchange_n(p, expected, desired, 0, order, __ATOMIC_RELAXED);
}
#else
_Bool invalid(unsigned *p, unsigned *expected, unsigned desired)
{
    return __atomic_compare_exchange_n(p, expected, desired, 0, __ATOMIC_SEQ_CST, __ATOMIC_RELEASE);
}
#endif
