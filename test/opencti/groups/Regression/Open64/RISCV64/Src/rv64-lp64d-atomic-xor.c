unsigned long lp64d_atomic_xor(unsigned long *p, unsigned long mask)
{
    return __sync_fetch_and_xor(p, mask);
}
