/* Independent RV64 relaxed stores through register formals and stack homes. */

void store_word(unsigned int *dest, unsigned int value)
{
    __atomic_store_n(dest, value, __ATOMIC_RELAXED);
}

void store_word_at_offset(unsigned int *dest, unsigned int value)
{
    __atomic_store_n(dest + 1, value, __ATOMIC_RELAXED);
}

void store_xlen(unsigned long value, volatile unsigned long *dest)
{
    __atomic_store_n(dest, value, __ATOMIC_RELAXED);
}

void forward_updated_word(int home, int *dest, int value)
{
    /* A later source-level read must observe the write to the formal home. */
    __atomic_store_n(&home, value, __ATOMIC_RELAXED);
    __atomic_store_n(dest, home, __ATOMIC_RELAXED);
}

void forward_updated_xlen(unsigned long *before, unsigned long home,
                          unsigned long value, unsigned long *after)
{
    __atomic_store_n(before, home, __ATOMIC_RELAXED);
    __atomic_store_n(&home, value, __ATOMIC_RELAXED);
    __atomic_store_n(after, home, __ATOMIC_RELAXED);
}

void store_order(int *first, int *second)
{
    __atomic_store_n(first, -1, __ATOMIC_RELAXED);
    __atomic_store_n(second, -127, __ATOMIC_RELAXED);
}
