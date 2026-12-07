unsigned long atomic_fetch_add64(unsigned long *p, unsigned long delta)
{
    return __sync_fetch_and_add(p, delta);
}
