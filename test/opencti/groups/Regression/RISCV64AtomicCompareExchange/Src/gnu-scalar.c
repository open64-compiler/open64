_Bool compare_word(volatile unsigned *object, unsigned *expected, unsigned desired)
{
    return __atomic_compare_exchange_n(object, expected, desired, 0,
                                       __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE);
}

void discard_doubleword(long *object, long *expected, long desired)
{
    __atomic_compare_exchange_n(object, expected, desired, 0,
                                __ATOMIC_SEQ_CST, __ATOMIC_RELAXED);
}
