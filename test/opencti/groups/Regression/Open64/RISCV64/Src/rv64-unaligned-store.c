unsigned long offset_store(unsigned long *base, unsigned long value)
{
    ((struct __attribute__((packed)) { unsigned long word; } *)((char *)base + 1))->word = value;
    return value;
}
