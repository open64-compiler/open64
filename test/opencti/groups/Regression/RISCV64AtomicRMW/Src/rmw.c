/* Native word and doubleword RMWs with both result conventions. */

unsigned c11_add_acq_rel(_Atomic unsigned *p, unsigned value)
{
    return __c11_atomic_fetch_add(p, value, __ATOMIC_ACQ_REL);
}

unsigned add_fetch_release(unsigned *p, unsigned value)
{
    return __atomic_add_fetch(p, value, __ATOMIC_RELEASE);
}

unsigned long fetch_sub_acquire(unsigned long *p, unsigned long value)
{
    return __atomic_fetch_sub(p, value, __ATOMIC_ACQUIRE);
}

void fetch_xor_discard(unsigned long *p, unsigned long value)
{
    (void)__atomic_fetch_xor(p, value, __ATOMIC_SEQ_CST);
}

unsigned and_fetch_relaxed(unsigned *p, unsigned value)
{
    return __atomic_and_fetch(p, value, __ATOMIC_RELAXED);
}

unsigned long or_fetch_consume(unsigned long *p, unsigned long value)
{
    return __atomic_or_fetch(p, value, __ATOMIC_CONSUME);
}

unsigned long exchange_seq(unsigned long *p, unsigned long value)
{
    return __atomic_exchange_n(p, value, __ATOMIC_SEQ_CST);
}

unsigned home_update(unsigned home, unsigned value)
{
    return __atomic_sub_fetch(&home, value, __ATOMIC_RELAXED);
}
