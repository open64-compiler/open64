/* One separate capability boundary per invocation. */
#if defined(CAS)
_Bool operation(unsigned *p, unsigned *expected, unsigned desired)
{
    return __atomic_compare_exchange_n(p, expected, desired, 0, __ATOMIC_SEQ_CST, __ATOMIC_ACQUIRE);
}
#elif defined(DYNAMIC_ORDER)
unsigned operation(unsigned *p, unsigned value, int order)
{
    return __atomic_fetch_add(p, value, order);
}
#endif
