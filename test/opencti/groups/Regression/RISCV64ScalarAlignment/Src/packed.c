struct __attribute__((packed)) packed_word {
    unsigned char prefix;
    unsigned long value;
};

struct __attribute__((packed)) packed_half {
    unsigned char prefix;
    unsigned short value;
};

struct __attribute__((packed)) packed_int {
    unsigned char prefix;
    unsigned int value;
};

unsigned long load_word(const struct packed_word *p)
{
    return p->value;
}

unsigned long store_word(struct packed_word *p, unsigned long value)
{
    p->value = value;
    return value;
}

unsigned long load_half(const struct packed_half *p)
{
    return p->value;
}

unsigned long store_half(struct packed_half *p, unsigned long value)
{
    p->value = (unsigned short)value;
    return value;
}

unsigned long load_int(const struct packed_int *p)
{
    return p->value;
}

unsigned long store_int(struct packed_int *p, unsigned long value)
{
    p->value = (unsigned int)value;
    return value;
}

int return_int(void)
{
    return -17;
}

unsigned int return_unsigned(void)
{
    return 0xfedcba98U;
}
