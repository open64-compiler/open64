void exchange_byte(unsigned char *target, unsigned char *desired, unsigned char *old)
{
    __atomic_exchange(target, desired, old, __ATOMIC_RELAXED);
}

void exchange_half(short *target, short *desired, short *old)
{
    __atomic_exchange(target, desired, old, __ATOMIC_ACQ_REL);
}

void exchange_word(unsigned *target, unsigned *desired, unsigned *old)
{
    __atomic_exchange(target, desired, old, __ATOMIC_RELEASE);
}

void exchange_xlen(unsigned long *target, unsigned long *desired, unsigned long *old)
{
    __atomic_exchange(target, desired, old, __ATOMIC_SEQ_CST);
}
