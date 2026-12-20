/* RV32 pack concatenates low halfwords; packh concatenates low bytes. */
extern unsigned int foo1(unsigned short, unsigned short);
extern unsigned int foo2(unsigned char, unsigned char);
void _start(void)
{
    register long status __asm__("a0") =
        foo1(0x1234, 0xfedc) != 0xfedc1234UL ||
        foo2(0xab, 0xcd) != 0xcdabUL;
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
