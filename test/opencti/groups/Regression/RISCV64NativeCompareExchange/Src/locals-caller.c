unsigned cas_local_word(unsigned *, unsigned, unsigned);
unsigned cas_conditional_word(unsigned *, const unsigned *, int, unsigned);

int check_cas(void)
{
    unsigned value = 0xf3455678U;
    if (cas_local_word(&value, 19, 42) != 0xf3455678U || value != 0xf3455678U)
        return 1;
    if (cas_local_word(&value, 0xf3455678U, 42) != 0xf3455678U || value != 42)
        return 2;

    /* The false arm must be the only evaluated arm with a null alternative. */
    if (cas_conditional_word(&value, (const unsigned *)0, 0, 0x89ab4567U) != 42 ||
        value != 0x89ab4567U)
        return 3;
    const unsigned alternative = 101;
    if (cas_conditional_word(&value, &alternative, 1, 7) != 0x89ab4567U ||
        value != 0x89ab4567U)
        return 4;
    return 0;
}
