void *pass_first_pointer(void *first, void *other)
{
    return first;
}

void *pass_late_pointer(unsigned long tag, void *other, void *selected)
{
    return selected;
}

unsigned long read_tp_bits(void)
{
    /* The register read must also work as an integer expression. */
    return (unsigned long)__builtin_thread_pointer();
}
