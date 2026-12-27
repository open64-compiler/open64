/* A GCC-compiled caller verifies both the near arm and the far target. */
extern unsigned long branch_guard(unsigned long, volatile unsigned long *);

static int verify(void)
{
    volatile unsigned long value = 42;
    if (branch_guard(0, &value) != 42 || value != 42) return 1;
    if (branch_guard(1, &value) != 554 || value != 554) return 2;
    return 0;
}

void _start(void)
{
    register long status __asm__("a0") = verify();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
