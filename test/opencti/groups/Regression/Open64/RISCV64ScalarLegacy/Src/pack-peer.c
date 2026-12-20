/* Compare scalar packing with fixed bit patterns. packw sign-extends bit 31. */
extern unsigned long foo1(unsigned int, unsigned int);
extern unsigned long foo2(unsigned char, unsigned char);
extern unsigned long foo3(unsigned short, unsigned short);

static int check(void)
{
    if (foo1(0x89abcdefU, 0xfedcba98U) != 0xfedcba9889abcdefUL)
        return 1;
    if (foo2(0xab, 0xcd) != 0xcdabUL)
        return 2;
    if (foo3(0x1234, 0x8000) != 0xffffffff80001234UL)
        return 3;
    return foo3(0xffff, 0x7fff) != 0x7fffffffUL;
}

void _start(void)
{
    register long status __asm__("a0") = check();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
