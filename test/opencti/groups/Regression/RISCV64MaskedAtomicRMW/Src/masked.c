unsigned char byte_fetch_add(unsigned char *p, unsigned char value)
{
    return __atomic_fetch_add(p, value, __ATOMIC_RELAXED);
}

unsigned char byte_fetch_sub(unsigned char *p, unsigned char value)
{
    return __atomic_fetch_sub(p, value, __ATOMIC_RELEASE);
}

unsigned char byte_and_fetch(unsigned char *p, unsigned char value)
{
    return __atomic_and_fetch(p, value, __ATOMIC_ACQUIRE);
}

unsigned char byte_exchange(unsigned char *p, unsigned char value)
{
    return __atomic_exchange_n(p, value, __ATOMIC_ACQ_REL);
}

short half_add_fetch(short *p, short value)
{
    return __atomic_add_fetch(p, value, __ATOMIC_SEQ_CST);
}

unsigned short half_fetch_or(unsigned short *p, unsigned short value)
{
    return __atomic_fetch_or(p, value, __ATOMIC_CONSUME);
}

unsigned short half_xor_fetch(unsigned short *p, unsigned short value)
{
    return __atomic_xor_fetch(p, value, __ATOMIC_RELAXED);
}

void half_discard_nand(unsigned short *p, unsigned short value)
{
    (void)__atomic_fetch_nand(p, value, __ATOMIC_ACQ_REL);
}

unsigned short half_nand_fetch(unsigned short *p, unsigned short value)
{
    return __atomic_nand_fetch(p, value, __ATOMIC_SEQ_CST);
}
