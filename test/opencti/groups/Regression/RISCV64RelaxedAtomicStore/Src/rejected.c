/* Each invocation selects a single unsupported store contract. */
#if defined(ACQUIRE)
void store(int *ptr, int value)
{
    __atomic_store_n(ptr, value, __ATOMIC_ACQUIRE);
}
#elif defined(DYNAMIC_ORDER)
void store(int *ptr, int value, int order)
{
    __atomic_store_n(ptr, value, order);
}
#elif defined(COMPUTED_ADDRESS)
void store(int *ptr, int value, int index)
{
    __atomic_store_n(ptr + index, value, __ATOMIC_RELAXED);
}
#endif
