unsigned long lp64d_atomic_add(unsigned long *p, unsigned long delta)
{
    return __sync_fetch_and_add(p, delta);
}
