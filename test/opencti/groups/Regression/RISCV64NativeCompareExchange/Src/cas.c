_Bool cas_word(_Atomic unsigned *p, unsigned *expected, unsigned desired)
{
    return __c11_atomic_compare_exchange_strong(p, expected, desired, __ATOMIC_SEQ_CST, __ATOMIC_ACQUIRE);
}
_Bool cas_xlen(unsigned long *p, unsigned long *expected, unsigned long desired)
{
    return __atomic_compare_exchange_n(p, expected, desired, 1, __ATOMIC_RELEASE, __ATOMIC_RELAXED);
}
void cas_discard(unsigned *p, unsigned *expected, unsigned desired)
{
    (void)__atomic_compare_exchange_n(p, expected, desired, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE);
}

/* GNU by-address compare-exchange must fetch the desired word before LR. */
_Bool cas_indirect(int *p, int *expected, int *desired)
{
    return __atomic_compare_exchange(p, expected, desired, 0, __ATOMIC_ACQUIRE, __ATOMIC_RELAXED);
}

/* Capture an address-taken formal in its ABI home. Observe both updated words. */
int cas_formals(int target, int expected, int desired)
{
    (void)__atomic_compare_exchange_n(&target, &expected, desired, 0, __ATOMIC_RELEASE, __ATOMIC_ACQUIRE);
    return target ^ expected;
}
