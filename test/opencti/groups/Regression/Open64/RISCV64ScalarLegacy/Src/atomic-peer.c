/* GCC reference caller. Exercise pointer-to-integer conversion at the
   actual atomic object width, including truncation and both sign bits. */
#ifdef SUBWORD
typedef short operand;
typedef unsigned short bits;
#else
typedef int operand;
typedef unsigned int bits;
#endif
extern void foo(operand *, operand *);

static int check(void)
{
    _Alignas(4) operand lanes[4] = { 123, 7, -33, 19 };
    foo(lanes + 1, (operand *)0x100000003UL);
    if (lanes[0] != 123 || lanes[1] != 10 || lanes[2] != -33 || lanes[3] != 19)
        return 1;
    foo(lanes + 1, (operand *)0xfffffffffffffffdUL);
    if (lanes[0] != 123 || lanes[1] != 7 || lanes[2] != -33 || lanes[3] != 19)
        return 2;
    lanes[1] = (operand)(((bits)-1) >> 1);
    foo(lanes + 1, (operand *)1UL);
    return (bits)lanes[1] != (bits)((bits)1 << (sizeof(bits)*8 - 1)) ||
           lanes[0] != 123 || lanes[2] != -33 || lanes[3] != 19;
}

void _start(void)
{
    register long status __asm__("a0") = check();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
