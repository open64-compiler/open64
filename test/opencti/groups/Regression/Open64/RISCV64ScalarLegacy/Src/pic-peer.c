/* A freestanding entry for the upstream PIC predefined-macro test. */
extern int main(void);
void _start(void)
{
    register long status __asm__("a0") = main();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
