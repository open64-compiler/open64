unsigned cas_local_word(unsigned *p, unsigned seed, unsigned desired)
{
    unsigned expected = seed;
    unsigned replacement = desired;
    (void)__atomic_compare_exchange(p, &expected, &replacement, 0, __ATOMIC_RELAXED, __ATOMIC_RELAXED);
    return expected;
}

unsigned cas_conditional_word(unsigned *p, const unsigned *alternative, int choose_alternative,
                              unsigned desired)
{
    unsigned expected = choose_alternative ? *alternative : *p;
    unsigned replacement = desired;
    (void)__atomic_compare_exchange(p, &expected, &replacement, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE);
    return expected;
}
