_Bool cas_byte(_Atomic signed char *p, signed char *expected, signed char desired)
{
    return __c11_atomic_compare_exchange_strong(p, expected, desired, __ATOMIC_SEQ_CST, __ATOMIC_ACQUIRE);
}

_Bool cas_half(unsigned short *p, unsigned short *expected, unsigned short desired)
{
    return __atomic_compare_exchange_n(p, expected, desired, 1, __ATOMIC_RELAXED, __ATOMIC_RELAXED);
}

void cas_byte_discard(unsigned char *p, unsigned char *expected, unsigned char desired)
{
    (void)__atomic_compare_exchange_n(p, expected, desired, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE);
}

_Bool cas_half_indirect(short *p, short *expected, short *desired)
{
    return __atomic_compare_exchange(p, expected, desired, 0, __ATOMIC_RELEASE, __ATOMIC_ACQUIRE);
}
