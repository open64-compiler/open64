long legacy_compare_exchange(long *object, long expected, long desired)
{
    return __sync_val_compare_and_swap(object, expected, desired);
}
