typedef unsigned __int128 wide;

#if defined(C11)
wide load_wide(_Atomic wide *p)
{
    return __c11_atomic_load(p, __ATOMIC_RELAXED);
}
#elif defined(GNU_SCALAR)
wide load_wide(wide *p)
{
    return __atomic_load_n(p, __ATOMIC_RELAXED);
}
#elif defined(GNU_ADDRESS)
struct pair {
    unsigned long low, high;
};

void load_wide(struct pair *p, struct pair *out)
{
    __atomic_load(p, out, __ATOMIC_ACQUIRE);
}
#elif defined(LEGACY)
wide exchange_wide(wide *p, wide expected, wide desired)
{
    return __sync_val_compare_and_swap(p, expected, desired);
}
#endif
