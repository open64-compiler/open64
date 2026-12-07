unsigned long offset_load(unsigned long *base)
{
    return ((struct __attribute__((packed)) { unsigned long word; } *)((char *)base + 1))->word;
}
