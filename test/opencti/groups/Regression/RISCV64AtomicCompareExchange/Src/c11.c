_Bool compare_weak_halfword(_Atomic short *object, short *expected, short desired)
{
    return __c11_atomic_compare_exchange_weak(object, expected, desired,
                                            __ATOMIC_ACQUIRE, __ATOMIC_RELAXED);
}

_Bool compare_strong_byte(_Atomic unsigned char *object, unsigned char *expected,
                          unsigned char desired)
{
    return __c11_atomic_compare_exchange_strong(object, expected, desired,
                                              __ATOMIC_RELEASE, __ATOMIC_RELAXED);
}
