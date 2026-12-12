double reject_fp_return(double a, double b)
{
    return a + b;
}

unsigned long reject_fp_expression(unsigned long a, unsigned long b)
{
    return (unsigned long)((double)a + (double)b);
}

unsigned long reject_atomic_rmw(unsigned long *p)
{
    __sync_fetch_and_add(p, 1);
    return 42;
}

unsigned long reject_atomic_fence(void)
{
    __atomic_thread_fence(__ATOMIC_SEQ_CST);
    return 42;
}

unsigned long reject_variadic(long a, long b, ...)
{
    return a + b;
}

extern unsigned long variadic_external(long a, long b, ...);

unsigned long reject_variadic_call(unsigned long a, unsigned long b)
{
    variadic_external(a, b);
    return 42;
}

struct Payload {
    unsigned long x, y, z, w;
};

unsigned long reject_aggregate(struct Payload payload)
{
    return 42;
}

unsigned long reject_inline_asm(void)
{
    __asm__ volatile("nop");
    return 42;
}
